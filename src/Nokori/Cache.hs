-- | The cache: what an entry holds, when it may be used, its codec, and the
-- files that store it.
--
-- An entry holds only a source's normalized answer (or a not-applicable
-- verdict, or the rate-limit marker), its source, the fingerprint of the
-- identity that produced it and when it was fetched. It is used only for
-- the same source and fingerprint, within its time to live, when it is not
-- dated in the future and has the current format. Files live in one
-- directory of mode 0700, are created with mode 0600 and replaced
-- atomically.
module Nokori.Cache
  ( Entry (..)
  , EntryContent (..)
  , Decision (..)
  , decide
  , cacheFormat
  , encodeEntry
  , decodeEntry
  , cacheDirectory
  , CacheFiles (..)
  , realCacheFiles
  ) where

import Control.Exception (IOException, bracketOnError, try)
import Control.Monad (unless, when)
import Data.Aeson ((.:), (.:?))
import qualified Data.Aeson as A
import qualified Data.Aeson.Types as A
import Data.Bits ((.&.))
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Maybe (fromMaybe)
import Data.Ratio (denominator, numerator, (%))
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time (NominalDiffTime, UTCTime, diffUTCTime)
import System.Directory (createDirectoryIfMissing, removeFile, renameFile)
import System.Posix.Directory (createDirectory)
import System.FilePath (isAbsolute, takeDirectory, (</>))
import System.IO (hClose)
import System.Posix.Files (fileMode, getSymbolicLinkStatus, isDirectory, setFileMode)
import System.Posix.Temp (mkstemp)

import Nokori.Json (Json (..), render)
import Nokori.Model
import Nokori.Money (Currency, Money (..), currencyCode, parseCurrency)
import Nokori.Seam.Files (FileRead (..), readRegularBounded)
import Data.Time.Format.ISO8601 (iso8601ParseM, iso8601Show)

-- | The current entry format. Entries of another format are misses.
cacheFormat :: Int
cacheFormat = 1

data Entry = Entry
  { entrySource :: !SourceId
  , entryFingerprint :: !Text
  , entryFetchedAt :: !UTCTime
  , entryContent :: !EntryContent
  }
  deriving stock (Eq, Show)

data EntryContent
  = StoredAnswer !Snapshot
  | StoredInapplicable !NaReason
  | -- | The source answered HTTP 429: do not ask again within the TTL.
    StoredRateLimited
  deriving stock (Eq, Show)

-- | What a lookup gives.
data Decision = Hit !SourceOutcome !NominalDiffTime | Miss
  deriving stock (Eq, Show)

-- | Whether an entry may answer for this source and fingerprint at this
-- instant: same source and fingerprint, fetched no later than now and at
-- most the TTL ago.
decide :: UTCTime -> NominalDiffTime -> SourceId -> Text -> Maybe Entry -> Decision
decide now ttl src fp = \case
  Just e
    | entrySource e == src
    , entryFingerprint e == fp
    , age >= 0
    , age <= ttl ->
        Hit (outcome (entryContent e)) age
    where
      age = diffUTCTime now (entryFetchedAt e)
  _ -> Miss
  where
    outcome = \case
      StoredAnswer s -> Answered s
      StoredInapplicable na -> Inapplicable na
      StoredRateLimited -> Failed FailUnavailable ReasonRateLimited

-- ---------------------------------------------------------------------------
-- Codec

encodeEntry :: Entry -> ByteString
encodeEntry e =
  TE.encodeUtf8 . render $
    JObject
      [ ("format", JNumber (T.pack (show cacheFormat)))
      , ("source", JString (sourceKey (entrySource e)))
      , ("fingerprint", JString (entryFingerprint e))
      , ("fetched_at", JString (exactInstant (entryFetchedAt e)))
      , ("content", content (entryContent e))
      ]
  where
    content = \case
      StoredAnswer s -> JObject [("kind", JString "answer"), ("snapshot", snapshotJson s)]
      StoredInapplicable na -> JObject [("kind", JString "not_applicable"), ("reason", JString (naReasonCode na))]
      StoredRateLimited -> JObject [("kind", JString "rate_limited")]

-- | Exact rationals as "numerator/denominator".
ratio :: Rational -> Json
ratio r = JString (T.pack (show (numerator r) <> "/" <> show (denominator r)))

optRatio :: Maybe Rational -> Json
optRatio = maybe JNull ratio

optInstant :: Maybe UTCTime -> Json
optInstant = maybe JNull (JString . exactInstant)

snapshotJson :: Snapshot -> Json
snapshotJson s =
  JObject
    [ ("fetched_at", JString (exactInstant (snapFetchedAt s)))
    , ("plan", maybe JNull JString (snapPlan s))
    , ("ignored", JNumber (T.pack (show (snapIgnored s))))
    , ("notes", JArray (map note (snapNotes s)))
    , ("metrics", JArray [JObject [("id", JString (metricKey m)), ("state", stateJson st)] | (m, st) <- snapMetrics s])
    ]
  where
    note = \case
      NoteLimitReached t -> JObject [("kind", JString "limit_reached"), ("code", JString (reachedTypeCode t))]
      NoteCredits c -> JObject [("kind", JString "credits"), ("credits", credits c)]
    credits = \case
      CreditsUnlimited -> JString "unlimited"
      CreditsBalance b -> JObject [("balance", ratio b)]
      CreditsNone -> JString "none"
      CreditsUnrecognized -> JString "unrecognized"

stateJson :: MetricState -> Json
stateJson = \case
  Absent a -> JObject [("kind", JString "absent"), ("absence", absenceJson a)]
  Reported (ValueWindow w) ->
    JObject
      [ ("kind", JString "window")
      , ("name", JString (windowName w))
      , ("used", ratio (percentValue (windowUsed w)))
      , ("reset_at", optInstant (windowResetAt w))
      , ("minutes", maybe JNull (JNumber . T.pack . show) (windowMinutes w))
      ]
  Reported (ValueQuota q) ->
    JObject
      ( [ ("kind", JString "quota")
        , ("name", JString (quotaName q))
        , ("unit", JString (quotaUnit q))
        , ("reset_at", optInstant (quotaResetAt q))
        ]
          <> case quotaAmount q of
            QuotaUnlimited -> [("unlimited", JBool True)]
            QuotaLimited u l r p ->
              [ ("unlimited", JBool False)
              , ("used", optRatio u)
              , ("limit", optRatio l)
              , ("remaining", optRatio r)
              , ("remaining_percent", ratio (percentValue p))
              ]
      )
  Reported (ValueSpend sp) ->
    JObject
      [ ("kind", JString "spend")
      , ("amount", ratio (moneyAmount (spendAmount sp)))
      , ("currency", JString (currencyCode (moneyCurrency (spendAmount sp))))
      , ("source", JString (spendSourceKey (spendSource sp)))
      , ("selected_by", JString (selectedByKey (spendSelectedBy sp)))
      , ("scope", JString (scopeKey (spendScope sp)))
      , ("period", maybe JNull period (spendPeriod sp))
      , ("limit", limitJson (spendLimit sp))
      , ("data_as_of", JString (exactInstant (spendDataAsOf sp)))
      , ("freshness", JString (freshnessKey (spendFreshness sp)))
      , ("notes", JArray [JString (spendNoteCode n) | n <- spendNotes sp])
      ]
  where
    period p = JObject [("start", JString (exactInstant (periodStart p))), ("end", JString (exactInstant (periodEnd p)))]
    limitJson = \case
      LimitEnforced (Money a c) o ->
        JObject [("state", JString "enforced"), ("amount", ratio a), ("currency", JString (currencyCode c)), ("origin", JString (limitOriginKey o))]
      LimitUnavailable r -> JObject [("state", JString "unavailable"), ("reason", reasonJson r)]
      other -> JObject [("state", JString (limitStateKey other))]

absenceJson :: Absence -> Json
absenceJson = \case
  NotApplicable r -> JObject [("state", JString "not_applicable"), ("code", JString (naReasonCode r))]
  Unknown (UnknownLimitReached t) -> JObject [("state", JString "unknown"), ("code", JString "limit_reached"), ("reached", JString (reachedTypeCode t))]
  Unknown r -> JObject [("state", JString "unknown"), ("code", JString (unknownReasonCode r))]
  Unavailable r -> JObject [("state", JString "unavailable"), ("reason", reasonJson r)]

reasonJson :: Reason -> Json
reasonJson r =
  JObject
    ( [("code", JString (reasonCode r))]
        <> case r of
          ReasonExitStatus n -> [("number", JNumber (T.pack (show n)))]
          ReasonHttpStatus n -> [("number", JNumber (T.pack (show n)))]
          ReasonServerError n -> [("number", JNumber (T.pack (show n)))]
          ReasonBillingKeyUnset v -> [("variable", JString v)]
          _ -> []
    )

-- | A corrupt, foreign or unknown entry is Nothing.
decodeEntry :: ByteString -> Maybe Entry
decodeEntry bytes = A.decodeStrict bytes >>= A.parseMaybe entryP

entryP :: A.Value -> A.Parser Entry
entryP = A.withObject "entry" $ \o -> do
  fmt <- o .: "format"
  unless (fmt == cacheFormat) (fail "format")
  src <- o .: "source" >>= enumP sourceTable
  Entry src
    <$> o .: "fingerprint"
    <*> (o .: "fetched_at" >>= instantP)
    <*> (o .: "content" >>= contentP)
  where
    contentP = A.withObject "content" $ \c -> do
      kind <- c .: "kind"
      case (kind :: Text) of
        "answer" -> StoredAnswer <$> (c .: "snapshot" >>= snapshotP)
        "not_applicable" -> StoredInapplicable <$> (c .: "reason" >>= enumP naTable)
        "rate_limited" -> pure StoredRateLimited
        _ -> fail "kind"

snapshotP :: A.Value -> A.Parser Snapshot
snapshotP = A.withObject "snapshot" $ \o ->
  Snapshot
    <$> (o .: "fetched_at" >>= instantP)
    <*> (o .: "metrics" >>= mapM metricP)
    <*> o .:? "plan"
    <*> (o .: "notes" >>= mapM noteP)
    <*> o .: "ignored"
  where
    metricP = A.withObject "metric" $ \m -> (,) <$> (m .: "id" >>= metricIdP) <*> (m .: "state" >>= stateP)
    noteP = A.withObject "note" $ \n -> do
      kind <- n .: "kind"
      case (kind :: Text) of
        "limit_reached" -> NoteLimitReached <$> (n .: "code" >>= enumP reachedTable)
        "credits" -> NoteCredits <$> (n .: "credits" >>= creditsP)
        _ -> fail "note"
    creditsP = \case
      A.String "unlimited" -> pure CreditsUnlimited
      A.String "none" -> pure CreditsNone
      A.String "unrecognized" -> pure CreditsUnrecognized
      A.Object c -> CreditsBalance <$> (c .: "balance" >>= ratioP)
      _ -> fail "credits"

metricIdP :: Text -> A.Parser MetricId
metricIdP t = case lookup t fixed of
  Just m -> pure m
  Nothing
    | Just s <- T.stripPrefix "copilot.other_quotas." t -> pure (CopilotOther s)
    | Just s <- T.stripPrefix "claude.other_weekly." t -> pure (ClaudeOtherWeekly s)
    | otherwise -> fail "metric"
  where
    fixed = [(metricKey m, m) | m <- [CodexFiveHour, CodexWeekly, CopilotPremium, ClaudeFiveHour, ClaudeWeekly, ClaudeFableWeekly, ClaudeSpend]]

stateP :: A.Value -> A.Parser MetricState
stateP = A.withObject "state" $ \o -> do
  kind <- o .: "kind"
  case (kind :: Text) of
    "absent" -> Absent <$> (o .: "absence" >>= absenceP)
    "window" ->
      fmap (Reported . ValueWindow) $
        Window
          <$> o .: "name"
          <*> (mkPercent <$> (o .: "used" >>= ratioP))
          <*> (o .:? "reset_at" >>= traverse instantP)
          <*> o .:? "minutes"
    "quota" -> do
      unlimited <- o .: "unlimited"
      amount <-
        if unlimited
          then pure QuotaUnlimited
          else
            QuotaLimited
              <$> (o .:? "used" >>= traverse ratioP)
              <*> (o .:? "limit" >>= traverse ratioP)
              <*> (o .:? "remaining" >>= traverse ratioP)
              <*> (mkPercent <$> (o .: "remaining_percent" >>= ratioP))
      fmap (Reported . ValueQuota) $
        Quota <$> o .: "name" <*> o .: "unit" <*> pure amount <*> (o .:? "reset_at" >>= traverse instantP)
    "spend" ->
      fmap (Reported . ValueSpend) $
        Spend
          <$> (Money <$> (o .: "amount" >>= ratioP) <*> (o .: "currency" >>= currencyP))
          <*> (o .: "source" >>= enumP spendSourceTable)
          <*> (o .: "selected_by" >>= enumP selectedTable)
          <*> (o .: "scope" >>= enumP scopeTable)
          <*> (o .:? "period" >>= traverse periodP)
          <*> (o .: "limit" >>= limitP)
          <*> (o .: "data_as_of" >>= instantP)
          <*> (o .: "freshness" >>= enumP freshnessTable)
          <*> (o .: "notes" >>= mapM (enumP [(spendNoteCode n, n) | n <- [NoteZeroMayBeUnavailable, NoteLimitAutoRaised]]))
    _ -> fail "state"
  where
    periodP = A.withObject "period" $ \p -> Period CalendarMonthUtc <$> (p .: "start" >>= instantP) <*> (p .: "end" >>= instantP)
    limitP = A.withObject "limit" $ \l -> do
      st <- l .: "state"
      case (st :: Text) of
        "enforced" ->
          LimitEnforced
            <$> (Money <$> (l .: "amount" >>= ratioP) <*> (l .: "currency" >>= currencyP))
            <*> (l .: "origin" >>= enumP originTable)
        "unlimited" -> pure LimitUnlimited
        "not_applicable" -> pure LimitNotApplicable
        "unknown" -> pure LimitUnknown
        "unavailable" -> LimitUnavailable <$> (l .: "reason" >>= reasonP)
        _ -> fail "limit"

absenceP :: A.Value -> A.Parser Absence
absenceP = A.withObject "absence" $ \o -> do
  st <- o .: "state"
  case (st :: Text) of
    "not_applicable" -> NotApplicable <$> (o .: "code" >>= enumP naTable)
    "unknown" -> do
      code <- o .: "code"
      case (code :: Text) of
        "limit_reached" -> Unknown . UnknownLimitReached <$> (o .: "reached" >>= enumP reachedTable)
        _ -> Unknown <$> enumP [(unknownReasonCode r, r) | r <- [UnknownNotReported, UnknownNoDataForPeriod, UnknownUnsupportedCurrency]] code
    "unavailable" -> Unavailable <$> (o .: "reason" >>= reasonP)
    _ -> fail "absence"

reasonP :: A.Value -> A.Parser Reason
reasonP = A.withObject "reason" $ \o -> do
  code <- o .: "code"
  case (code :: Text) of
    "exit_status" -> ReasonExitStatus <$> o .: "number"
    "http_status" -> ReasonHttpStatus <$> o .: "number"
    "server_error" -> ReasonServerError <$> o .: "number"
    "billing_key_unset" -> ReasonBillingKeyUnset <$> o .: "variable"
    _ -> enumP [(reasonCode r, r) | r <- plainReasons] code
  where
    plainReasons =
      [ ReasonNotInstalled, ReasonStartFailed, ReasonNotLoggedIn, ReasonAuthRejected, ReasonCredentialExpired, ReasonCredentialUnavailable
      , ReasonIdentityUnknown, ReasonTimeout, ReasonProtocolError, ReasonRpcError
      , ReasonRateLimited, ReasonNetworkError, ReasonTlsTrustUnavailable, ReasonResponseTooLarge, ReasonAttributionMismatch
      , ReasonBillingUserIdMissing, ReasonBillingKeyNotConfigured, ReasonBillingKindUndecidable, ReasonSpendLimitsNotSupported, ReasonAdminKeyRejected, ReasonNoSource, ReasonInternal
      ]

enumP :: [(Text, a)] -> Text -> A.Parser a
enumP table t = maybe (fail "enum") pure (lookup t table)

sourceTable :: [(Text, SourceId)]
sourceTable = [(sourceKey s, s) | s <- [SourceCodexAppServer, SourceCopilotUser, SourceClaudeSession, SourceClaudeEnterprise, SourceClaudeConsole, SourceClaudeAdmin]]

naTable :: [(Text, NaReason)]
naTable = [(naReasonCode r, r) | r <- [NaNoFiveHourLimit, NaNotSubscriptionLogin, NaUsageCreditsDisabled, NaNoCopilotAccess]]

reachedTable :: [(Text, ReachedType)]
reachedTable =
  [ (reachedTypeCode r, r)
  | r <- [ReachedRateLimit, ReachedOwnerCreditsDepleted, ReachedMemberCreditsDepleted, ReachedOwnerUsageLimit, ReachedMemberUsageLimit, ReachedUnrecognized]
  ]

spendSourceTable :: [(Text, SpendSource)]
spendSourceTable = [(spendSourceKey s, s) | s <- [SourceMemberSession, SourceEnterpriseSpendLimits, SourceConsoleCostAnalytics]]

selectedTable :: [(Text, SelectedBy)]
selectedTable = [(selectedByKey s, s) | s <- [SelectedByActiveLogin, SelectedByConfiguredUserId]]

scopeTable :: [(Text, Scope)]
scopeTable = [(scopeKey s, s) | s <- [ScopePersonal, ScopeUnverified]]

freshnessTable :: [(Text, Freshness)]
freshnessTable = [(freshnessKey f, f) | f <- [FreshnessLive, FreshnessDelayed]]

originTable :: [(Text, LimitOrigin)]
originTable = [(limitOriginKey o, o) | o <- [OriginLogin, OriginUser, OriginSeatTier, OriginGroup, OriginOrganization, OriginUnrecognized]]

currencyP :: Text -> A.Parser Currency
currencyP t = maybe (fail "currency") pure (parseCurrency t)

-- | Instants with their full precision, so that an entry reads back equal.
exactInstant :: UTCTime -> Text
exactInstant = T.pack . iso8601Show

instantP :: Text -> A.Parser UTCTime
instantP t
  | T.length t > 64 = fail "instant"
  | otherwise = maybe (fail "instant") pure (iso8601ParseM (T.unpack t))

-- | "n/d" with at most 80 digits each and d > 0.
ratioP :: Text -> A.Parser Rational
ratioP t = case T.splitOn "/" t of
  [n, d] | ok n True, ok d False, let d' = read (T.unpack d) :: Integer, d' > 0 -> pure (read (T.unpack n) % d')
  _ -> fail "ratio"
  where
    ok s signed =
      let digits = if signed then fromMaybe s (T.stripPrefix "-" s) else s
      in not (T.null digits) && T.length digits <= 80 && T.all (`elem` ['0' .. '9']) digits

-- ---------------------------------------------------------------------------
-- Files

-- | @$XDG_CACHE_HOME/nokori-meter@ when that variable is an absolute path,
-- otherwise @$HOME/.cache/nokori-meter@; nothing when neither is usable.
cacheDirectory :: Maybe String -> Maybe String -> Maybe FilePath
cacheDirectory xdg home = case xdg of
  Just d | not (null d) && isAbsolute d -> Just (d </> "nokori-meter")
  _ -> case home of
    Just h | not (null h) -> Just (h </> ".cache" </> "nokori-meter")
    _ -> Nothing

-- | The cache's file operations, a seam for tests.
data CacheFiles = CacheFiles
  { loadEntry :: SourceId -> IO (Maybe Entry)
  , saveEntry :: Entry -> IO ()
  }

-- | Entries larger than this are not read.
maxEntryBytes :: Int
maxEntryBytes = 1048576

-- | One file per source in the directory. Reads never create anything; a
-- write creates the directory with mode 0700 (and narrows an existing
-- one), writes a new file of mode 0600 and renames it over the entry.
-- A directory that is a symbolic link or not a directory is not used.
realCacheFiles :: FilePath -> CacheFiles
realCacheFiles dir =
  CacheFiles
    { loadEntry = \src -> do
        ok <- usableDirectory
        if not ok
          then pure Nothing
          else do
            -- an entry that others could have written is not used
            fileOk <- notWritableByOthers (entryPath src)
            r <- readRegularBounded (entryPath src) maxEntryBytes
            pure $ case r of
              FileContent b | fileOk -> decodeEntry b
              _ -> Nothing
    , saveEntry = \e -> do
        _ <- try (save e) :: IO (Either IOException ())
        pure ()
    }
  where
    entryPath src = dir </> T.unpack (sourceKey src) <> ".json"
    usableDirectory = do
      st <- try (getSymbolicLinkStatus dir)
      pure $ case st of
        Right s -> isDirectory s && fileMode s .&. 0o022 == 0
        Left (_ :: IOException) -> False
    notWritableByOthers path = do
      st <- try (getSymbolicLinkStatus path)
      pure $ case st of
        Right s -> fileMode s .&. 0o022 == 0
        Left (_ :: IOException) -> False
    save e = do
      st <- try (getSymbolicLinkStatus dir)
      case st of
        Left (_ :: IOException) -> do
          createDirectoryIfMissing True (takeDirectory dir)
          -- created with mode 0700 (the umask can only narrow it further),
          -- then set exactly
          createDirectory dir 0o700
          setFileMode dir 0o700
        Right s -> do
          unless (isDirectory s) (ioError (userError "cache path is not a directory"))
          when (fileMode s .&. 0o777 /= 0o700) (setFileMode dir 0o700)
      let target = entryPath (entrySource e)
      -- a new file of mode 0600 with a unique name, renamed over the entry
      bracketOnError
        (mkstemp (dir </> ("." <> T.unpack (sourceKey (entrySource e)) <> ".")))
        (\(temp, h) -> hClose h >> removeFile temp)
        (\(temp, h) -> BS.hPut h (encodeEntry e) >> hClose h >> renameFile temp target)
