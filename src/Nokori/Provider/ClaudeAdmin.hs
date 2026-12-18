-- | Claude admin billing, through the organization's admin key: a Claude
-- Enterprise member's effective monthly spend limit and spend so far, or a
-- Claude Console user's cost this month. Two GET requests only, each with
-- the configured user as its filter; every row of every answer must be
-- that user's, or the result fails.
--
-- Shapes as documented on the Spend Limits API and Usage and Cost
-- Analytics API pages (read 2026-12-18); neither could be exercised live.
module Nokori.Provider.ClaudeAdmin
  ( AdminSeams (..)
  , adminJob
  , enterpriseRequest
  , consoleRequest
  , normalizeEnterprise
  , normalizeConsole
  , currencyExponent
  , apiVersion
  , analyticsBeta
  , maxPages
  ) where

import qualified Data.Aeson as A
import Data.ByteString (ByteString)
import qualified Data.ByteString.Char8 as BC
import Data.Char (isDigit)
import Data.Containers.ListUtils (nubOrd)
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time (UTCTime, defaultTimeLocale, formatTime)

import Nokori.Config (ClaudeMode, modeKey)
import Nokori.Coordinator (Job (..), billingTtl)
import Nokori.Fingerprint (fingerprint)
import Nokori.Model
import Nokori.Money (Money (..), parseCurrency, usd)
import Nokori.Provider.Json
import Nokori.Seam.Http
import Nokori.Select (AdminKind (..))
import Nokori.Time (calendarMonthUtc, parseInstant)
import Nokori.Version (versionText)

-- | What admin billing needs from the outside.
data AdminSeams = AdminSeams
  { adminHttp :: IO Http
  , adminClock :: IO UTCTime
  }

apiVersion, analyticsBeta :: ByteString
apiVersion = "2026-10-21"
analyticsBeta = "analytics-usage-cost-2026-08-24"

-- | At most this many pages per answer (100 rows each); one user's report
-- needs one.
maxPages :: Int
maxPages = 10

-- | The admin key goes in @x-api-key@ only, never in a URL.
headers :: ByteString -> [(ByteString, ByteString)]
headers key =
  [ ("x-api-key", key)
  , ("anthropic-version", apiVersion)
  , ("user-agent", "nokori-meter/" <> TE.encodeUtf8 versionText)
  , ("accept", "application/json")
  ]

-- | @GET /v1/organizations/spend_limits/effective@ for one member, monthly.
enterpriseRequest :: Text -> ByteString -> Maybe ByteString -> Request
enterpriseRequest userId key page =
  Request
    "/v1/organizations/spend_limits/effective"
    ([("user_ids[]", TE.encodeUtf8 userId), ("period[]", "monthly"), ("limit", "100")] <> maybe [] (\p -> [("page", p)]) page)
    (headers key)

-- | @GET /v1/organizations/analytics/cost@ for one actor, grouped by actor,
-- from the start of the month; no @ending_at@: the documented default is
-- "the earlier of now and starting_at + 31 days", month to date.
consoleRequest :: Text -> ByteString -> UTCTime -> Maybe ByteString -> Request
consoleRequest userId key start page =
  Request
    "/v1/organizations/analytics/cost"
    ( [ ("starting_at", BC.pack (formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%SZ" start))
      , ("actor_ids[]", TE.encodeUtf8 userId)
      , ("group_by[]", "actor")
      , ("limit", "100")
      ]
        <> maybe [] (\p -> [("page", p)]) page
    )
    (headers key <> [("anthropic-beta", analyticsBeta)])

-- | The ISO 4217 minor unit of the currencies nokori converts (ISO 4217
-- list one, published 2026-09-17); anything else is not converted.
currencyExponent :: Text -> Maybe Integer
currencyExponent code = lookup code table
  where
    table =
      [(c, 2) | c <- ["USD", "EUR", "GBP", "CAD", "AUD", "NZD", "CHF", "SEK", "NOK", "DKK", "SGD", "HKD", "CNY", "INR"]]
        <> [(c, 0) | c <- ["JPY", "KRW"]]

-- | A non-negative decimal string, exactly: digits, optionally a point and
-- more digits, at most 30 on each side (a bound against garbage, not a
-- schema). Signs, exponents and empty parts are not numbers here.
decimalString :: Text -> Maybe Rational
decimalString t = case T.splitOn "." t of
  [whole] | digits whole -> Just (fromInteger (read (T.unpack whole)))
  [whole, frac]
    | digits whole, digits frac ->
        Just (fromInteger (read (T.unpack (whole <> frac))) / 10 ^ T.length frac)
  _ -> Nothing
  where
    digits d = not (T.null d) && T.length d <= 30 && T.all isDigit d

-- | The rows of every page, or Nothing when a page has no list of objects.
rowsOf :: [Obj] -> Maybe [Obj]
rowsOf = fmap concat . mapM page
  where
    page o = case field "data" o of
      Just (A.Array xs) -> mapM asObject (foldr (:) [] xs)
      _ -> Nothing
    asObject = \case
      A.Object x -> Just x
      _ -> Nothing

userActor :: Text -> Maybe Obj -> Bool
userActor userId = \case
  Just a -> (field "type" a >>= text) == Just "user_actor" && (field "user_id" a >>= text) == Just userId
  Nothing -> False

snapshotOf :: UTCTime -> MetricState -> Snapshot
snapshotOf now st = Snapshot now [(ClaudeSpend, st)] Nothing [] 0

protocolError :: SourceOutcome
protocolError = Failed FailError ReasonProtocolError

-- | The Spend Limits answer for one member: every row must be that
-- member's (actor, and the scope when it names a user); among them exactly
-- one monthly row; rows of other periods are ignored.
normalizeEnterprise :: UTCTime -> Text -> [Obj] -> SourceOutcome
normalizeEnterprise now userId pages = case rowsOf pages of
  Nothing -> protocolError
  Just rows
    | not (all attributed rows) -> Failed FailError ReasonAttributionMismatch
    | otherwise -> case [r | r <- rows, (field "period" r >>= text) == Just "monthly"] of
        [r] -> maybe protocolError (Answered . snapshotOf now) (monthly r)
        _ -> protocolError
  where
    attributed r =
      userActor userId (object "actor" r)
        && case object "scope" r of
          Just s | (field "type" s >>= text) == Just "user" -> (field "user_id" s >>= text) == Just userId
          _ -> True
    monthly r = case field "currency" r >>= text of
      Just c
        | Just e <- currencyExponent c, Just currency <- parseCurrency c -> do
            spent <- field "period_to_date_spend" r >>= text >>= decimalString
            -- only an explicit null is unlimited; an absent amount is no answer
            limit <- case field "amount" r of
              Just A.Null -> Just LimitUnlimited
              Just (A.String a) -> (\n -> LimitEnforced (Money (n / 10 ^ e) currency) (origin r)) <$> decimalString a
              _ -> Nothing
            let notes =
                  [NoteZeroMayBeUnavailable | spent == 0]
                    <> [NoteLimitAutoRaised | isJust (object "auto_raise" r)]
            pure . Reported . ValueSpend $
              Spend
                { spendAmount = Money (spent / 10 ^ e) currency
                , spendSource = SourceEnterpriseSpendLimits
                , spendSelectedBy = SelectedByConfiguredUserId
                , spendScope = ScopePersonal
                , spendPeriod = Just (calendarMonthUtc now)
                , spendLimit = limit
                , spendDataAsOf = now
                , spendFreshness = FreshnessLive
                , spendNotes = notes
                }
      _ -> Just (Absent (Unknown UnknownUnsupportedCurrency))
    origin r = case object "source" r >>= field "type" >>= text of
      Just "user" -> OriginUser
      Just "seat_tier" -> OriginSeatTier
      Just "rbac_group" -> OriginGroup
      Just "organization" -> OriginOrganization
      _ -> OriginUnrecognized

-- | The cost answer for one actor this month: every row's actor must be
-- that user, every row must lie in the month (its own starting_at no
-- earlier than the month's start) and no range may come twice. Cost is in
-- US cents, as documented; any other currency is not converted. Delayed
-- data, as of the export's refresh instant; no rows, or no export for the
-- period yet, means no data, never zero.
normalizeConsole :: UTCTime -> Text -> [Obj] -> SourceOutcome
normalizeConsole now userId pages = case rowsOf pages of
  Nothing -> protocolError
  Just rows
    | not (all (\r -> userActor userId (object "group" r >>= object "actor")) rows) -> Failed FailError ReasonAttributionMismatch
    | otherwise -> case mapM range rows of
        Nothing -> protocolError
        Just ranges
          | any ((< periodStart period) . fst) ranges || length (nubOrd ranges) /= length ranges -> protocolError
          | otherwise -> case (refreshed, rows) of
              (Just at', _ : _) | at' >= periodStart period -> maybe protocolError (Answered . snapshotOf now) (spend at' rows)
              _ -> Answered (snapshotOf now (Absent (Unknown UnknownNoDataForPeriod)))
  where
    period = calendarMonthUtc now
    range r = (,) <$> (field "starting_at" r >>= text >>= parseInstant) <*> (field "ending_at" r >>= text >>= parseInstant)
    -- the earliest refresh instant of the pages; none if a page has none
    refreshed = do
      ts <- mapM (\o -> field "data_refreshed_at" o >>= text >>= parseInstant) pages
      case ts of
        [] -> Nothing
        _ -> Just (minimum ts)
    cost r = do
      c <- object "cost" r
      code <- field "currency" c >>= text
      amount <- field "amount" c >>= text >>= decimalString
      pure (code, amount)
    spend at' rows = do
      costs <- mapM cost rows
      pure $
        if all ((== "USD") . fst) costs
          then
            Reported . ValueSpend $
              Spend
                { spendAmount = Money (sum (map snd costs) / 100) usd
                , spendSource = SourceConsoleCostAnalytics
                , spendSelectedBy = SelectedByConfiguredUserId
                , spendScope = ScopePersonal
                , spendPeriod = Just period
                , spendLimit = LimitUnknown
                , spendDataAsOf = at'
                , spendFreshness = FreshnessDelayed
                , spendNotes = []
                }
          else Absent (Unknown UnknownUnsupportedCurrency)

-- | How an HTTP failure or an unexpected status reads.
httpOutcome :: HttpFailure -> SourceOutcome
httpOutcome = \case
  HttpTimeout -> Failed FailUnavailable ReasonTimeout
  HttpNetwork -> Failed FailUnavailable ReasonNetworkError
  HttpTooLarge -> Failed FailError ReasonResponseTooLarge
  HttpTrustUnavailable -> Failed FailUnavailable ReasonTlsTrustUnavailable
  HttpRefused -> Failed FailError ReasonInternal

statusOutcome :: AdminKind -> Response -> SourceOutcome
statusOutcome kind (Response status body)
  | status == 401 || status == 403 = Failed FailAuth ReasonAdminKeyRejected
  | status == 429 = Failed FailUnavailable ReasonRateLimited
  | status >= 500 && status <= 599 = Failed FailUnavailable (ReasonServerError status)
  | status == 400, kind == AdminEnterprise, errorCode == Just "organization_type_not_supported" = Failed FailError ReasonSpendLimitsNotSupported
  | otherwise = Failed FailError (ReasonHttpStatus status)
  where
    -- compared against one documented value; never shown
    errorCode = parseObject body >>= object "error" >>= object "details" >>= field "error_code" >>= text

-- | Every page of an answer, following its cursor, at most 'maxPages'. A
-- Console cursor that expired (410) restarts the sequence once.
fetchPages :: AdminKind -> Http -> (Maybe ByteString -> Request) -> (Obj -> Either () (Maybe ByteString)) -> IO (Either SourceOutcome [Obj])
fetchPages kind http request next = go (kind == AdminConsole) Nothing [] (0 :: Int)
  where
    go canRestart cursor acc n
      | n >= maxPages = pure (Left protocolError)
      | otherwise = do
          r <- httpGet http (request cursor)
          case r of
            Left f -> pure (Left (httpOutcome f))
            Right (Response 200 body) -> case parseObject body of
              Nothing -> pure (Left protocolError)
              Just o -> case next o of
                Left () -> pure (Left protocolError)
                Right Nothing -> pure (Right (reverse (o : acc)))
                -- a cursor that names the page just read would never end
                Right (Just c)
                  | Just c == cursor -> pure (Left protocolError)
                  | otherwise -> go canRestart (Just c) (o : acc) (n + 1)
            Right (Response 410 _)
              | canRestart, isJust cursor -> go False Nothing [] 0
            Right resp -> pure (Left (statusOutcome kind resp))

-- | A cursor to send back: a short token, or the answer is not one we
-- follow.
cursorOf :: Maybe A.Value -> Either () (Maybe ByteString)
cursorOf = \case
  -- only an explicit null ends the list; an absent cursor is no answer
  Just A.Null -> Right Nothing
  Just (A.String t) | not (T.null t), T.length t <= 2048 -> Right (Just (TE.encodeUtf8 t))
  _ -> Left ()

-- | The admin billing source as a job: cached for 'billingTtl' under the
-- kind, the mode, the user and (only through the fingerprint's hash) the
-- key.
adminJob :: AdminSeams -> AdminKind -> ClaudeMode -> Text -> ByteString -> Job
adminJob seams kind mode userId key =
  Job
    { jobSource = case kind of
        AdminEnterprise -> SourceClaudeEnterprise
        AdminConsole -> SourceClaudeConsole
    , jobTtl = billingTtl
    , jobIdentity = pure (Just (fingerprint ["claude-admin-1", kindKey, TE.encodeUtf8 (modeKey mode), TE.encodeUtf8 userId, key]))
    , jobFetch = do
        now <- adminClock seams
        http <- adminHttp seams
        case kind of
          AdminEnterprise -> do
            r <- fetchPages kind http (enterpriseRequest userId key) (\o -> cursorOf (field "next_page" o))
            pure (either id (normalizeEnterprise now userId) r)
          AdminConsole -> do
            let start = periodStart (calendarMonthUtc now)
                next o = case field "has_more" o >>= bool of
                  Just True -> case cursorOf (field "next_page" o) of
                    Right Nothing -> Left ()
                    c -> c
                  Just False -> Right Nothing
                  Nothing -> Left ()
            r <- fetchPages kind http (consoleRequest userId key start) next
            pure (either id (normalizeConsole now userId) r)
    }
  where
    kindKey = case kind of
      AdminEnterprise -> "enterprise"
      AdminConsole -> "console"
