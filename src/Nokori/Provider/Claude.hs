-- | Claude through the active Claude Code login: identity, credential, the
-- usage request and its normalization.
--
-- Identity is Claude Code's own: its identity file names the account,
-- organization and plan; on a cache miss @claude auth status --json@ gives
-- the verdict on the login method (except in mode "subscription"). The
-- token comes from the macOS Keychain item Claude Code uses, elsewhere
-- from its credentials file; it is never refreshed, stays in memory and
-- is sent only in the usage request's header.
module Nokori.Provider.Claude
  ( ClaudeEnv (..)
  , resolveClaudeEnv
  , keychainService
  , overrideVariables
  , Identity (..)
  , parseIdentity
  , AuthStatus (..)
  , parseAuthStatus
  , Credential
  , parseCredential
  , credentialExpiresAt
  , credentialSubscription
  , credentialTier
  , UsageContext (..)
  , usageContext
  , normalizeUsage
  , ClaudeSeams (..)
  , sessionJob
  , authStatusLimits
  , keychainLimits
  , usageRequest
  , securityProgram
  ) where

import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import Data.Char (isAsciiLower, isAsciiUpper)
import Data.List (mapAccumL)
import Data.List (sort)
import Data.Maybe (catMaybes, fromMaybe, isJust)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Text.Normalize (NormalizationMode (NFC), normalize)
import Data.Time (UTCTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import qualified Data.Aeson as A
import System.Exit (ExitCode (..))
import System.FilePath ((</>))

import Crypto.Hash (SHA256 (..), hashWith)
import Nokori.Config (ClaudeMode (..), modeKey)
import Nokori.Coordinator (Job (..), sessionTtl)
import Nokori.Fingerprint (fingerprint)
import Nokori.Model
import Nokori.Money (Currency, Money (..), fromMinor, parseCurrency)
import Nokori.Provider.Json
import Nokori.Seam.Files
import Nokori.Seam.Http
import Nokori.Seam.Process
import Nokori.Time (parseInstant)
import Nokori.Token (isLabel, slugify)
import Nokori.Version (versionText)

-- ---------------------------------------------------------------------------
-- Locations

-- | Where Claude Code keeps its login, as the environment says.
data ClaudeEnv = ClaudeEnv
  { claudeConfigDir :: !FilePath
  , claudeIdentityFile :: !FilePath
  , claudeCredentialsFile :: !FilePath
  , claudeKeychainService :: !(Maybe Text)
  -- ^ Nothing when a directory variable is set but empty: then no item is
  -- read at all, never the default one
  , claudeOverrides :: ![String]
  }
  deriving stock (Eq, Show)

-- | The environment variables that can change which login Claude Code
-- uses, or where it keeps it. Their names (never their values) enter the
-- fingerprint.
overrideVariables :: [String]
overrideVariables =
  [ "ANTHROPIC_API_KEY"
  , "ANTHROPIC_AUTH_TOKEN"
  , "CLAUDE_CODE_OAUTH_TOKEN"
  , "CLAUDE_CODE_USE_BEDROCK"
  , "CLAUDE_CODE_USE_VERTEX"
  , "CLAUDE_CODE_USE_FOUNDRY"
  , "CLAUDE_CONFIG_DIR"
  , "CLAUDE_SECURESTORAGE_CONFIG_DIR"
  ]

-- | The configuration directory is @CLAUDE_CONFIG_DIR@ or @~/.claude@; the
-- identity file is @.claude.json@ in @CLAUDE_CONFIG_DIR@ when set, else in
-- the home directory; the credentials file is in the configuration
-- directory. Nothing without a usable home or configuration directory.
resolveClaudeEnv :: (String -> Maybe String) -> Maybe ClaudeEnv
resolveClaudeEnv var = do
  let configured = nonEmpty "CLAUDE_CONFIG_DIR"
      home = nonEmpty "HOME"
  configDir <- maybe ((</> ".claude") <$> home) Just configured
  identityDir <- maybe home Just configured
  pure
    ClaudeEnv
      { claudeConfigDir = configDir
      , claudeIdentityFile = identityDir </> ".claude.json"
      , claudeCredentialsFile = configDir </> ".credentials.json"
      , claudeKeychainService = keychainService (var "CLAUDE_SECURESTORAGE_CONFIG_DIR") (var "CLAUDE_CONFIG_DIR")
      , claudeOverrides = sort [v | v <- overrideVariables, isJust (nonEmpty v)]
      }
  where
    nonEmpty v = case var v of
      Just s | not (null s) -> Just s
      _ -> Nothing

-- | The Keychain item Claude Code uses: @Claude Code-credentials@, with
-- @-@ and the first 8 hexadecimal digits of the SHA-256 of the NFC form of
-- the directory when @CLAUDE_SECURESTORAGE_CONFIG_DIR@ is set, or else when
-- @CLAUDE_CONFIG_DIR@ is set. A variable that is set but empty names no
-- item (Nothing): nokori then reads no item, never the default one.
keychainService :: Maybe String -> Maybe String -> Maybe Text
keychainService secureStorage configDir = case secureStorage of
  Just "" -> Nothing
  Just dir -> Just (base <> suffix dir)
  Nothing -> case configDir of
    Just "" -> Nothing
    Just dir -> Just (base <> suffix dir)
    Nothing -> Just base
  where
    base = "Claude Code-credentials"
    suffix dir = "-" <> T.take 8 (T.pack (show (hashWith SHA256 (TE.encodeUtf8 (normalize NFC (T.pack dir))))))

-- ---------------------------------------------------------------------------
-- Identity, auth status and credential

-- | The active login as Claude Code's identity file names it.
data Identity = Identity
  { identityAccount :: !(Maybe Text)
  , identityOrganization :: !(Maybe Text)
  , identityEmail :: !(Maybe Text)
  , identityOrgType :: !(Maybe Text)
  , identityPlanName :: !(Maybe Text)
  , identityRateTier :: !(Maybe Text)
  }
  deriving stock (Eq)

-- | The identity file's @oauthAccount@: @Just Nothing@ when there is none
-- (an absent login is a value), @Nothing@ when the file is not a JSON
-- object or @oauthAccount@ is not an object. Empty strings count as
-- missing fields.
parseIdentity :: ByteString -> Maybe (Maybe Identity)
parseIdentity bytes = do
  o <- parseObject bytes
  case field "oauthAccount" o of
    Nothing -> Just Nothing
    Just A.Null -> Just Nothing
    Just (A.Object a) ->
      let str k = case field k a >>= text of
            Just t | not (T.null t) -> Just t
            _ -> Nothing
      in Just (Just (Identity (str "accountUuid") (str "organizationUuid") (str "emailAddress") (str "organizationType") (str "planDisplayName") (str "organizationRateLimitTier")))
    Just _ -> Nothing

-- | What @claude auth status --json@ says.
data AuthStatus = AuthStatus
  { authLoggedIn :: !Bool
  , authMethod :: !(Maybe Text)
  , authOrgId :: !(Maybe Text)
  , authEmail :: !(Maybe Text)
  , authSubscription :: !(Maybe Text)
  , authPlanTier :: !(Maybe Text)
  }
  deriving stock (Eq)

parseAuthStatus :: ByteString -> Maybe AuthStatus
parseAuthStatus bytes = do
  o <- parseObject bytes
  loggedIn <- field "loggedIn" o >>= bool
  let str k = field k o >>= text
  pure (AuthStatus loggedIn (str "authMethod") (str "orgId") (str "email") (str "subscriptionType") (str "planTier"))

-- | The stored login. The token has no Show instance and is used only in
-- the request header.
data Credential = Credential
  { credentialToken :: !ByteString
  , credentialExpiresAt :: !(Maybe UTCTime)
  , credentialSubscription :: !(Maybe Text)
  , credentialTier :: !(Maybe Text)
  }

parseCredential :: ByteString -> Maybe Credential
parseCredential bytes = do
  o <- parseObject bytes
  c <- object "claudeAiOauth" o
  token <- field "accessToken" c >>= text
  if T.null token || T.any (\ch -> ch < '!' || ch > '~') token
    then Nothing
    else
      Just
        Credential
          { credentialToken = TE.encodeUtf8 token
          , credentialExpiresAt = field "expiresAt" c >>= integer >>= millis
          , credentialSubscription = field "subscriptionType" c >>= text
          , credentialTier = field "rateLimitTier" c >>= text
          }
  where
    millis ms
      | ms < 0 || ms > 253402300799000 = Nothing
      | otherwise = Just (posixSecondsToUTCTime (fromRational (toRational ms / 1000)))

-- ---------------------------------------------------------------------------
-- Normalization

-- | What the usage answer is read against.
data UsageContext = UsageContext
  { contextUltra :: !Bool
  , contextIndividual :: !Bool
  , contextServesSpend :: !Bool
  , contextPlan :: !(Maybe Text)
  }
  deriving stock (Eq, Show)

-- | A login is identified as Ultra by Claude Code's plan label or tier;
-- as an individual subscription by its organization type.
usageContext :: Identity -> Maybe AuthStatus -> Maybe Credential -> Bool -> UsageContext
usageContext ident auth cred servesSpend =
  UsageContext
    { contextUltra =
        identityPlanName ident == Just "Ultra"
          || (authPlanTier =<< auth) == Just "max_20x"
          || (credentialTier =<< cred) == Just "default_claude_max_20x"
    , contextIndividual = identityOrgType ident `elem` map Just ["claude_pro", "claude_max"]
    , contextServesSpend = servesSpend
    , contextPlan = identityPlanName ident >>= \p -> if isLabel p then Just p else Nothing
    }

-- | Keys of the usage answer that nokori reads or knows to ignore; other
-- keys with a value are counted as ignored.
knownKeys :: [Text]
knownKeys =
  [ "five_hour", "seven_day", "seven_day_opus", "seven_day_sonnet", "seven_day_oauth_apps", "limits", "spend"
  , "extra_usage", "weekly_scoped_shares", "seven_day_breakdown", "meter", "member_dashboard_available"
  ]

-- | The usage answer as a snapshot. Weekly from @limits[weekly_all]@,
-- else @seven_day@; Fable weekly from @limits[weekly_scoped, fable]@;
-- other scoped weekly entries and the legacy per-model keys as other
-- weekly windows, @limits[]@ taking precedence for the same slug. The
-- five-hour window when reported; not applicable only on an Ultra login
-- whose non-empty @limits[]@ are all of recognized kinds and that reports
-- none; otherwise left unknown. Member-session spend from @spend@, else
-- @extra_usage@.
normalizeUsage :: UTCTime -> UsageContext -> Obj -> Snapshot
normalizeUsage now ctx o =
  Snapshot
    { snapFetchedAt = now
    , snapMetrics = catMaybes [fiveHour] <> catMaybes [weekly] <> catMaybes [fable] <> others <> [spendMetric | contextServesSpend ctx]
    , snapPlan = contextPlan ctx
    , snapNotes = []
    , snapIgnored = length unknownKinds + nonObjects + length unknownKeys
    }
  where
    rawLimits = case field "limits" o of
      Just (A.Array xs) -> foldr (:) [] xs
      _ -> []
    limits = [x | A.Object x <- rawLimits]
    -- entries that are not objects are of no recognized kind
    nonObjects = length rawLimits - length limits
    kindOf l = field "kind" l >>= text
    recognized k = k `elem` map Just ["weekly_all", "weekly_scoped"]
    unknownKinds = [l | l <- limits, not (recognized (kindOf l))]
    unknownKeys = [k | (k, v) <- pairs o, k `notElem` knownKeys, v /= A.Null]
    scopeKey' l = field "scope_key" l >>= text
    displayName l = field "scope" l >>= asObject >>= object "model" >>= field "display_name" >>= text
    asObject = \case
      A.Object x -> Just x
      _ -> Nothing
    -- a window from a limits entry
    limitWindow name l = do
      pct <- field "percent" l >>= number
      pure (Window name (mkPercent pct) (field "resets_at" l >>= text >>= parseInstant) (Just 10080))
    -- a window from a legacy key
    legacyWindow key name minutes = do
      e <- object key o
      pct <- field "utilization" e >>= number
      pure (Window name (mkPercent pct) (field "resets_at" e >>= text >>= parseInstant) (Just minutes))
    reported m w = (m, Reported (ValueWindow w))
    weekly =
      reported ClaudeWeekly
        <$> case [w | l <- limits, kindOf l == Just "weekly_all", Just w <- [limitWindow "weekly" l]] of
          (w : _) -> Just w
          [] -> legacyWindow "seven_day" "weekly" 10080
    scoped = [l | l <- limits, kindOf l == Just "weekly_scoped"]
    fable =
      case [l | l <- scoped, scopeKey' l == Just "fable"] of
        (l : _) -> reported ClaudeFableWeekly <$> limitWindow ("weekly (" <> labelOr "Fable" (displayName l) <> ")") l
        [] -> Nothing
    -- scoped windows with a usable percentage, in list order; a slug that
    -- an earlier entry already took gets _2, _3, ...
    fromLimits =
      snd . mapAccumL unique [] $
        [ (slugify (fromMaybe (fromMaybe "" (displayName l)) (scopeKey' l)), l)
        | l <- scoped
        , scopeKey' l /= Just "fable"
        , isJust (field "percent" l >>= number)
        ]
    unique used (base, l) =
      let slug = head' base [c | c <- base : [base <> "_" <> T.pack (show n) | n <- [2 :: Int ..]], c `notElem` used]
      in ( slug : used
         , case limitWindow ("weekly (" <> labelOr slug (displayName l) <> ")") l of
             Just w -> reported (ClaudeOtherWeekly slug) w
             Nothing -> (ClaudeOtherWeekly slug, Absent (Unknown UnknownNotReported))
         )
    head' d = \case
      (x : _) -> x
      [] -> d
    fromLegacy =
      [ reported (ClaudeOtherWeekly slug) w
      | (key, slug, name) <- [("seven_day_sonnet", "sonnet", "weekly (sonnet)"), ("seven_day_opus", "opus", "weekly (opus)"), ("seven_day_oauth_apps", "oauth_apps", "weekly (oauth apps)")]
      , Just w <- [legacyWindow key name 10080]
      ]
    others = dedupe (fromLimits <> fromLegacy)
    dedupe = go []
      where
        go _ [] = []
        go seen ((m, st) : rest)
          | m `elem` seen = go seen rest
          | otherwise = (m, st) : go (m : seen) rest
    -- reported when usable; not applicable only when five_hour is null or
    -- absent on an Ultra login whose listed limits are all recognized;
    -- a present but unusable five_hour stays unknown
    fiveHour
      | isNull (field "five_hour" o) =
          if contextUltra ctx && not (null rawLimits) && nonObjects == 0 && null unknownKinds
            then Just (ClaudeFiveHour, Absent (NotApplicable NaNoFiveHourLimit))
            else Nothing
      | otherwise = reported ClaudeFiveHour <$> legacyWindow "five_hour" "5h" 300
    labelOr fallback = \case
      Just l | isLabel l -> l
      _ -> fallback
    spendMetric = (ClaudeSpend, memberSpend now ctx o)

-- | The login's own usage credits: @spend@, else @extra_usage@, else
-- unknown. Either one disabled makes the metric not applicable. Amounts
-- are exact from the minor units and their exponent; a reported limit is
-- enforced for this login, a null one unknown. No period is reported, so
-- no budget is compared. Personal only on an individual subscription.
memberSpend :: UTCTime -> UsageContext -> Obj -> MetricState
memberSpend now ctx o
  | Just sp <- object "spend" o = case field "enabled" sp >>= bool of
      Just False -> Absent (NotApplicable NaUsageCreditsDisabled)
      _ ->
        let limit = case field "limit" sp of
              v | isNull v -> Just LimitUnknown
              Just (A.Object l) -> (`LimitEnforced` OriginLogin) <$> minorMoney l
              _ -> Nothing
        in case (object "used" sp >>= minorMoney, limit) of
             (Just amount, Just lim) | sameCurrency amount lim -> Reported (ValueSpend (spend amount lim))
             _ -> Absent (Unknown UnknownNotReported)
  | Just ex <- object "extra_usage" o = case field "is_enabled" ex >>= bool of
      Just False -> Absent (NotApplicable NaUsageCreditsDisabled)
      Just True ->
        let money key = do
              places <- field "decimal_places" ex >>= integer
              currency <- field "currency" ex >>= text >>= providerCurrency
              minor <- field key ex >>= number
              (`Money` currency) <$> fromMinor minor places
            limit = case field "monthly_limit" ex of
              v | isNull v -> Just LimitUnknown
              _ -> (`LimitEnforced` OriginLogin) <$> money "monthly_limit"
        in case (money "used_credits", limit) of
             (Just amount, Just lim) -> Reported (ValueSpend (spend amount lim))
             _ -> Absent (Unknown UnknownNotReported)
      Nothing -> Absent (Unknown UnknownNotReported)
  | otherwise = Absent (Unknown UnknownNotReported)
  where
    sameCurrency amount = \case
      LimitEnforced m _ -> moneyCurrency m == moneyCurrency amount
      _ -> True
    spend amount lim =
      Spend
        { spendAmount = amount
        , spendSource = SourceMemberSession
        , spendSelectedBy = SelectedByActiveLogin
        , spendScope = if contextIndividual ctx then ScopePersonal else ScopeUnverified
        , spendPeriod = Nothing
        , spendLimit = lim
        , spendDataAsOf = now
        , spendFreshness = FreshnessLive
        , spendNotes = []
        }

-- | @{amount_minor, currency, exponent}@ as money. Every part is
-- required: a missing or unreadable currency or exponent is no money at
-- all, never dollars.
minorMoney :: Obj -> Maybe Money
minorMoney m = do
  minor <- field "amount_minor" m >>= number
  e <- field "exponent" m >>= integer
  currency <- field "currency" m >>= text >>= providerCurrency
  amount <- fromMinor minor e
  pure (Money amount currency)

-- | A currency code from a provider: three ASCII letters in either case.
providerCurrency :: Text -> Maybe Currency
providerCurrency t
  | T.length t == 3 && T.all (\ch -> isAsciiUpper ch || isAsciiLower ch) t = parseCurrency (T.toUpper t)
  | otherwise = Nothing

-- ---------------------------------------------------------------------------
-- The session job

-- | What the session source needs from the outside.
data ClaudeSeams = ClaudeSeams
  { seamProcesses :: Processes
  , seamFiles :: Files
  , seamHttp :: IO Http
  , seamClock :: IO UTCTime
  , seamDarwin :: Bool
  , seamRemoveEnv :: [String]
  }

securityProgram :: FilePath
securityProgram = "/usr/bin/security"

-- | 5 seconds for @claude auth status@; at most 64 KiB.
authStatusLimits :: Limits
authStatusLimits = Limits 5 65536 65536 4096

-- | 5 seconds for a Keychain read; at most 64 KiB.
keychainLimits :: Limits
keychainLimits = Limits 5 65536 65536 4096

-- | The bound on Claude Code's identity file.
maxIdentityBytes :: Int
maxIdentityBytes = 16777216

-- | The usage request: the bearer token, the beta header and an honest
-- User-Agent.
usageRequest :: ByteString -> Request
usageRequest token =
  Request
    "/api/oauth/usage"
    []
    [ ("authorization", "Bearer " <> token)
    , ("anthropic-beta", "oauth-2025-04-20")
    , ("user-agent", "nokori-meter/" <> TE.encodeUtf8 versionText)
    , ("accept", "application/json")
    ]

-- | The session source as a job.
--
-- Its cache identity is computed every run without starting a vendor
-- tool: the identity file's account, the override names, the mode and the
-- credential's state (on macOS the Keychain item's modification date, read
-- with one @security@ call without @-w@; elsewhere a stat of the
-- credentials file). An absent account or credential is a value of it;
-- only state that exists but cannot be read leaves the source uncached.
--
-- On a miss, outside mode "subscription", @claude auth status --json@
-- decides: not logged in is auth_error, another method not applicable;
-- for a claude.ai login the local account must have both ids and agree
-- with it on organization and email, the credential must be readable and
-- current, and its subscription type must equal auth status's; any field
-- a comparison needs that is missing means identity_unknown, and no
-- request is made. In mode "subscription" there is no auth status, and an
-- absent account or credential is auth_error.
sessionJob :: ClaudeSeams -> ClaudeEnv -> ClaudeMode -> Bool -> IO Job
sessionJob seams env mode servesSpend =
  pure
    Job
      { jobSource = SourceClaudeSession
      , jobTtl = sessionTtl
      , jobIdentity = identity
      , jobFetch = fetch
      }
  where
    service = claudeKeychainService env
    files = seamFiles seams
    procs = seamProcesses seams
    removeEnv = seamRemoveEnv seams
    unknownIdentity = Failed FailUnavailable ReasonIdentityUnknown
    notLoggedIn = Failed FailAuth ReasonNotLoggedIn
    credentialUnavailable = Failed FailUnavailable ReasonCredentialUnavailable
    -- Step 1, every run, no vendor tool: the identity file. Nothing when it
    -- exists but cannot be read or parsed; Just Nothing when it or its
    -- oauthAccount is absent.
    readIdentity = do
      r <- readFileBounded files (claudeIdentityFile env) maxIdentityBytes
      pure $ case r of
        FileMissing -> Just Nothing
        FileContent b -> parseIdentity b
        _ -> Nothing
    -- The credential's state for the fingerprint: the Keychain item's
    -- modification date ("no item" is a value) or the credentials file's
    -- stat ("none" is a value). Nothing when it cannot be read.
    credentialState
      | seamDarwin seams = case service of
          Nothing -> pure Nothing
          Just svc -> do
            r <- capture procs (Spec securityProgram ["find-generic-password", "-s", T.unpack svc] removeEnv) keychainLimits
            pure $ case r of
              Right (Captured ExitSuccess out _) -> case filter ("\"mdat\"" `BS.isInfixOf`) (BC.lines out) of
                (l : _) -> Just l
                [] -> Nothing
              Right (Captured (ExitFailure 44) _ _) -> Just "no item"
              _ -> Nothing
      | otherwise = do
          st <- statFile files (claudeCredentialsFile env)
          pure . Just . BC.pack $ maybe "none" (\x -> show (stampDevice x, stampInode x, stampSize x, stampMtimeNs x)) st
    -- The fingerprint, or Nothing (not cached) when local state cannot be
    -- read; never a verdict.
    identity = do
      ident <- readIdentity
      case ident of
        Nothing -> pure Nothing
        Just account -> do
          st <- credentialState
          pure $ do
            s' <- st
            Just . fingerprint $
              [ "claude-session-2"
              , BC.pack (claudeConfigDir env)
              , TE.encodeUtf8 (if seamDarwin seams then fromMaybe "-" service else T.pack (claudeCredentialsFile env))
              ]
                <> accountParts account
                <> [ BC.pack (unwords (claudeOverrides env))
                   , TE.encodeUtf8 (modeKey mode)
                   , s'
                   ]
    accountParts = \case
      Nothing -> ["no oauthAccount"]
      Just i -> "oauthAccount" : map (maybe "-" TE.encodeUtf8) [identityAccount i, identityOrganization i, identityOrgType i, identityPlanName i, identityRateTier i]
    hasIds i = isJust (identityAccount i) && isJust (identityOrganization i)
    fetch = do
      ident <- readIdentity
      case mode of
        -- no auth status: the stored subscription login itself
        ModeSubscription -> case ident of
          Nothing -> pure unknownIdentity
          Just Nothing -> pure notLoggedIn
          Just (Just i)
            | not (hasIds i) -> pure unknownIdentity
            | otherwise -> do
                cred <- readCredential
                case cred of
                  CredAbsent -> pure notLoggedIn
                  CredUnreadable -> pure credentialUnavailable
                  CredOk c -> withCredential i Nothing c
        _ -> do
          -- Step 2: the login method, on a miss
          verdict <- authVerdict
          case verdict of
            Left outcome -> pure outcome
            -- Step 3: a claude.ai login; the local identity must be
            -- established and agree with what auth status says
            Right auth -> case ident of
              Just (Just i)
                | hasIds i, agrees i auth -> do
                    cred <- readCredential
                    case cred of
                      CredOk c -> withCredential i (Just auth) c
                      _ -> pure credentialUnavailable
              _ -> pure unknownIdentity
    -- every compared field must be present on both sides
    agrees i a = same (identityOrganization i) (authOrgId a) && same (identityEmail i) (authEmail a)
    same a b = case (a, b) of
      (Just x, Just y) -> x == y
      _ -> False
    authVerdict = do
      r <- capture procs (Spec "claude" ["auth", "status", "--json"] removeEnv) authStatusLimits
      pure $ case r of
        Left ProgramNotFound -> Left (Failed FailUnavailable ReasonNotInstalled)
        Left SpawnRefused -> Left (Failed FailError ReasonStartFailed)
        Left TimedOut -> Left (Failed FailError ReasonTimeout)
        Left OutputTooLarge -> Left (Failed FailError ReasonResponseTooLarge)
        Left EndOfOutput -> Left (Failed FailError ReasonProtocolError)
        Right (Captured _ out _) -> case parseAuthStatus out of
          Nothing -> Left (Failed FailError ReasonProtocolError)
          Just a
            | not (authLoggedIn a) -> Left notLoggedIn
            | authMethod a /= Just "claude.ai" -> Left (Inapplicable NaNotSubscriptionLogin)
            | otherwise -> Right a
    readCredential
      | seamDarwin seams = case service of
          Nothing -> pure CredUnreadable
          Just svc -> do
            r <- capture procs (Spec securityProgram ["find-generic-password", "-s", T.unpack svc, "-w"] removeEnv) keychainLimits
            pure $ case r of
              Right (Captured ExitSuccess out _) -> maybe CredUnreadable CredOk (parseCredential out)
              Right (Captured (ExitFailure 44) _ _) -> CredAbsent
              _ -> CredUnreadable
      | otherwise = do
          r <- readFileBounded files (claudeCredentialsFile env) 1048576
          pure $ case r of
            FileMissing -> CredAbsent
            FileContent b -> maybe CredUnreadable CredOk (parseCredential b)
            _ -> CredUnreadable
    withCredential i auth c = do
      now <- seamClock seams
      let subscriptionAgrees = case auth of
            Nothing -> True
            Just a -> case (credentialSubscription c, authSubscription a) of
              (Just x, Just y) -> T.toLower x == T.toLower y
              _ -> False
          -- the plan-level check: compared when both sides name a tier
          tierMismatch = case (credentialTier c, identityRateTier i) of
            (Just x, Just y) -> T.toLower x /= T.toLower y
            _ -> False
      case credentialExpiresAt c of
        Just e | e <= now -> pure (Failed FailAuth ReasonCredentialExpired)
        _
          | not subscriptionAgrees || tierMismatch -> pure unknownIdentity
          | otherwise -> do
              http <- seamHttp seams
              r <- httpGet http (usageRequest (credentialToken c))
              done <- seamClock seams
              pure $ case r of
                Left HttpTimeout -> Failed FailUnavailable ReasonTimeout
                Left HttpNetwork -> Failed FailUnavailable ReasonNetworkError
                Left HttpTooLarge -> Failed FailError ReasonResponseTooLarge
                Left HttpTrustUnavailable -> Failed FailUnavailable ReasonTlsTrustUnavailable
                Left HttpRefused -> Failed FailError ReasonInternal
                Right (Response status body)
                  | status == 200 -> case parseObject body of
                      Just o -> Answered (normalizeUsage done (usageContext i auth (Just c) servesSpend) o)
                      Nothing -> Failed FailError ReasonProtocolError
                  | status == 401 || status == 403 -> Failed FailAuth ReasonAuthRejected
                  | status == 429 -> Failed FailUnavailable ReasonRateLimited
                  | status >= 500 && status <= 599 -> Failed FailUnavailable (ReasonServerError status)
                  | otherwise -> Failed FailError (ReasonHttpStatus status)

-- | A credential read: absent (no item, no file), present but unusable,
-- or the credential.
data CredRead = CredAbsent | CredUnreadable | CredOk Credential
