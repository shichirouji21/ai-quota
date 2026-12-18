-- | Claude admin billing: the two requests, normalization of the
-- documented shapes, paging and failures, against a recording fake HTTP.
module Test.ClaudeAdmin (tests) where

import Control.Monad (forM_)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import Data.IORef
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text.Encoding as TE
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))

import Nokori.Config (ClaudeMode (..))
import Nokori.Coordinator (Job (..), billingTtl)
import Nokori.Model
import Nokori.Money (Money (..), parseCurrency, usd)
import Nokori.Provider.ClaudeAdmin
import Nokori.Provider.Json (Obj, parseObject)
import Nokori.Seam.Http
import Nokori.Select (AdminKind (..))
import Nokori.Time (calendarMonthUtc)
import Test.Support

user :: Text
user = "user_01SYNTHETICCANARY000001"

key :: BS.ByteString
key = "sk-ant-api01-CANARY-ADMIN-KEY"

fixture :: FilePath -> IO BS.ByteString
fixture f = BS.readFile ("test/fixtures/claude/" <> f)

obj :: BS.ByteString -> IO Obj
obj b = maybe (assertFailure "not an object") pure (parseObject b)

-- | An Enterprise answer of these rows (JSON objects as text).
rowsPage :: [BS.ByteString] -> BS.ByteString
rowsPage rs = "{\"data\":[" <> BS.intercalate "," rs <> "],\"next_page\":null}"

-- | A row of the user (by id) for a period; @extra@ holds fields that
-- replace the defaults, as JSON members (",\"amount\":null").
row :: BS.ByteString -> BS.ByteString -> BS.ByteString -> BS.ByteString
row actorId period extra =
  "{" <> BS.intercalate "," [k <> ":" <> v | (k, v) <- fields, k `notElem` map fst overrides] <> extra <> "}"
  where
    fields =
      [ ("\"actor\"", "{\"type\":\"user_actor\",\"user_id\":\"" <> actorId <> "\"}")
      , ("\"scope\"", "{\"type\":\"user\",\"user_id\":\"" <> actorId <> "\"}")
      , ("\"period\"", "\"" <> period <> "\"")
      , ("\"currency\"", "\"USD\"")
      , ("\"amount\"", "\"50000\"")
      , ("\"period_to_date_spend\"", "\"100\"")
      , ("\"source\"", "{\"type\":\"user\"}")
      ]
    -- the member names in extra (",\"name\":value,..."), at depth one
    overrides = [(k, ()) | k <- memberNames extra]
    memberNames t = [k | (k, rest) <- splits t, not (BS.null rest)]
    splits t = case BS.breakSubstring ",\"" t of
      (_, r) | BS.null r -> []
      (_, r) ->
        let afterComma = BS.drop 1 r
            (name, rest) = BS.breakSubstring "\":" (BS.drop 1 afterComma)
        in ("\"" <> name <> "\"", rest) : splits (BS.drop 2 rest)

mine :: BS.ByteString
mine = TE.encodeUtf8 user

enterprise :: [BS.ByteString] -> IO SourceOutcome
enterprise pages = normalizeEnterprise at user <$> mapM obj pages

spendOf :: SourceOutcome -> Maybe MetricState
spendOf = \case
  Answered s -> lookup ClaudeSpend (snapMetrics s)
  _ -> Nothing

reportedSpend :: SourceOutcome -> Maybe Spend
reportedSpend o = case spendOf o of
  Just (Reported (ValueSpend sp)) -> Just sp
  _ -> Nothing

tests :: TestTree
tests =
  testGroup
    "claude admin billing"
    [ testGroup "requests" requestTests
    , testGroup "enterprise spend limits" enterpriseTests
    , testGroup "currencies" currencyTests
    , testGroup "console cost" consoleTests
    , testGroup "the job" jobTests
    ]

-- ---------------------------------------------------------------------------

requestTests :: [TestTree]
requestTests =
  [ testCase "enterprise: the user and the monthly period on every page; the key only in x-api-key" $ do
      let r1 = enterpriseRequest user key Nothing
          r2 = enterpriseRequest user key (Just "CURSOR-1")
      requestPath r1 @?= "/v1/organizations/spend_limits/effective"
      requestQuery r1 @?= [("user_ids[]", mine), ("period[]", "monthly"), ("limit", "100")]
      requestQuery r2 @?= [("user_ids[]", mine), ("period[]", "monthly"), ("limit", "100"), ("page", "CURSOR-1")]
      requestHeaders r1
        @?= [("x-api-key", key), ("anthropic-version", "2026-10-21"), ("user-agent", "nokori-meter/1.0.0"), ("accept", "application/json")]
      assertBool "the key is in no path or query" (not (any (BS.isInfixOf "CANARY-ADMIN") (requestPath r1 : map snd (requestQuery r2))))
  , testCase "console: from 00:00 UTC on the first of the month, no ending_at, the actor filter and grouping" $ do
      let r = consoleRequest user key (utc 2026 12 1 0 0 0) Nothing
      requestPath r @?= "/v1/organizations/analytics/cost"
      requestQuery r @?= [("starting_at", "2026-12-01T00:00:00Z"), ("actor_ids[]", mine), ("group_by[]", "actor"), ("limit", "100")]
      requestHeaders r
        @?= [ ("x-api-key", key), ("anthropic-version", "2026-10-21"), ("user-agent", "nokori-meter/1.0.0")
            , ("accept", "application/json"), ("anthropic-beta", "analytics-usage-cost-2026-08-24") ]
      assertBool "no ending_at" (not (any ((== "ending_at") . fst) (requestQuery r)))
  , testCase "console: the start sent at the month, leap-February and year boundaries" $
      forM_
        [ (utc 2026 12 31 23 59 59, "2026-12-01T00:00:00Z")
        , (utc 2027 1 1 0 0 0, "2027-01-01T00:00:00Z")
        , (utc 2027 1 1 0 30 0, "2027-01-01T00:00:00Z")
        , (utc 2028 2 29 23 59 59, "2028-02-01T00:00:00Z")
        , (utc 2028 3 1 0 0 0, "2028-03-01T00:00:00Z")
        , (utc 2027 2 28 12 0 0, "2027-02-01T00:00:00Z")
        ]
        $ \(now, want) -> do
          let start = periodStart (calendarMonthUtc now)
          lookup "starting_at" (requestQuery (consoleRequest user key start Nothing)) @?= Just want
  ]

-- ---------------------------------------------------------------------------

enterpriseTests :: [TestTree]
enterpriseTests =
  [ testCase "one monthly row: spend and enforced limit exact, inherited from the seat tier, this month, personal" $ do
      o <- fixture "spend_limits_monthly.json" >>= enterprise . pure
      reportedSpend o
        @?= Just
          Spend
            { spendAmount = Money 314.025 usd
            , spendSource = SourceEnterpriseSpendLimits
            , spendSelectedBy = SelectedByConfiguredUserId
            , spendScope = ScopePersonal
            , spendPeriod = Just (calendarMonthUtc at)
            , spendLimit = LimitEnforced (Money 500 usd) OriginSeatTier
            , spendDataAsOf = at
            , spendFreshness = FreshnessLive
            , spendNotes = []
            }
  , testCase "monthly, daily and weekly rows of the user: the monthly one counts; an automatic raise is noted" $ do
      o <- fixture "spend_limits_periods.json" >>= enterprise . pure
      fmap (\sp -> (spendAmount sp, spendLimit sp, spendNotes sp)) (reportedSpend o)
        @?= Just (Money 412.80125 usd, LimitEnforced (Money 1000 usd) OriginUser, [NoteLimitAutoRaised])
  , testCase "no monthly row, or two: the result fails" $ do
      none <- enterprise [rowsPage [row mine "daily" "", row mine "weekly" ""]]
      two <- enterprise [rowsPage [row mine "monthly" "", row mine "monthly" ""]]
      empty <- enterprise [rowsPage []]
      (none, two, empty) @?= (Failed FailError ReasonProtocolError, Failed FailError ReasonProtocolError, Failed FailError ReasonProtocolError)
  , testCase "a foreign row among the user's: attribution_mismatch" $ do
      o <- enterprise [rowsPage [row mine "monthly" "", row "user_01SOMEONEELSE" "daily" ""]]
      o @?= Failed FailError ReasonAttributionMismatch
  , testCase "a missing actor, a key as actor, or a user scope naming someone else: attribution_mismatch" $
      forM_
        [ "{\"period\":\"monthly\",\"currency\":\"USD\",\"amount\":\"1\",\"period_to_date_spend\":\"0\"}"
        , "{\"actor\":{\"type\":\"scoped_api_key_actor\",\"scoped_api_key_id\":\"k\"},\"period\":\"monthly\",\"currency\":\"USD\",\"amount\":\"1\",\"period_to_date_spend\":\"0\"}"
        , "{\"actor\":{\"type\":\"user_actor\",\"user_id\":\"" <> mine <> "\"},\"scope\":{\"type\":\"user\",\"user_id\":\"user_01OTHER\"},\"period\":\"monthly\",\"currency\":\"USD\",\"amount\":\"1\",\"period_to_date_spend\":\"0\"}"
        , "{\"actor\":{\"type\":\"user_actor\",\"user_id\":\"" <> mine <> "X\"},\"period\":\"monthly\",\"currency\":\"USD\",\"amount\":\"1\",\"period_to_date_spend\":\"0\"}"
        ]
        $ \r -> enterprise [rowsPage [r]] >>= (@?= Failed FailError ReasonAttributionMismatch)
  , testCase "an actor of another type that carries the configured id: attribution_mismatch" $ do
      o <- enterprise [rowsPage [row mine "monthly" (",\"actor\":{\"type\":\"scoped_api_key_actor\",\"user_id\":\"" <> mine <> "\",\"scoped_api_key_id\":\"k\"}")]]
      o @?= Failed FailError ReasonAttributionMismatch
  , testCase "a monthly row without an amount member fails; only an explicit null is unlimited" $ do
      absent <- enterprise [rowsPage ["{\"actor\":{\"type\":\"user_actor\",\"user_id\":\"" <> mine <> "\"},\"period\":\"monthly\",\"currency\":\"USD\",\"period_to_date_spend\":\"100\"}"]]
      explicit <- enterprise [rowsPage [row mine "monthly" ",\"amount\":null"]]
      (absent, fmap spendLimit (reportedSpend explicit)) @?= (Failed FailError ReasonProtocolError, Just LimitUnlimited)
  , testCase "a scope of another kind (seat tier) is the user's own row (control)" $ do
      o <- enterprise [rowsPage ["{\"actor\":{\"type\":\"user_actor\",\"user_id\":\"" <> mine <> "\"},\"scope\":{\"type\":\"seat_tier\",\"seat_tier\":\"x\"},\"period\":\"monthly\",\"currency\":\"USD\",\"amount\":\"1\",\"period_to_date_spend\":\"1\"}"]]
      assertBool (show o) (isJust (reportedSpend o))
  , testCase "amount null is unlimited, \"0\" an enforced zero" $ do
      unl <- enterprise [rowsPage [row mine "monthly" ",\"amount\":null"]]
      zero <- enterprise [rowsPage [row mine "monthly" ",\"amount\":\"0\""]]
      map (fmap spendLimit . reportedSpend) [unl, zero] @?= [Just LimitUnlimited, Just (LimitEnforced (Money 0 usd) OriginUser)]
  , testCase "every documented origin, and any other is enforced as unrecognized" $
      forM_
        [ ("user", OriginUser)
        , ("seat_tier", OriginSeatTier)
        , ("rbac_group", OriginGroup)
        , ("organization", OriginOrganization)
        , ("workspace", OriginUnrecognized)
        , ("usage_tier", OriginUnrecognized)
        , ("something_new", OriginUnrecognized)
        ]
        $ \(src, want) -> do
          o <- enterprise [rowsPage [row mine "monthly" (",\"source\":{\"type\":\"" <> src <> "\"}")]]
          fmap spendLimit (reportedSpend o) @?= Just (LimitEnforced (Money 500 usd) want)
  , testCase "a spend reading of zero carries its note" $ do
      o <- enterprise [rowsPage [row mine "monthly" ",\"period_to_date_spend\":\"0\""]]
      fmap spendNotes (reportedSpend o) @?= Just [NoteZeroMayBeUnavailable]
  , testCase "amounts and spends with more decimals than the page's example are exact, not failures" $ do
      o1 <- enterprise [rowsPage [row mine "monthly" ",\"period_to_date_spend\":\"41280.1250\""]]
      o2 <- enterprise [rowsPage [row mine "monthly" ",\"period_to_date_spend\":\"41280.125\""]]
      o3 <- enterprise [rowsPage [row mine "monthly" ",\"amount\":\"50000.5\",\"period_to_date_spend\":\"0.000000001\""]]
      (fmap spendAmount (reportedSpend o1), fmap spendAmount (reportedSpend o2)) @?= (Just (Money 412.80125 usd), Just (Money 412.80125 usd))
      fmap (\sp -> (spendLimit sp, spendAmount sp)) (reportedSpend o3) @?= Just (LimitEnforced (Money 500.005 usd) OriginUser, Money 0.00000000001 usd)
  , testCase "malformed amounts fail the result, never a number" $
      forM_ ["\"-1\"", "\"+1\"", "\"1e3\"", "\"\"", "\".5\"", "\"5.\"", "12", "\"abc\"", "\"1." <> BC.replicate 31 '1' <> "\""] $ \a -> do
        o <- enterprise [rowsPage [row mine "monthly" (",\"amount\":" <> a)]]
        o @?= Failed FailError ReasonProtocolError
  , testCase "a spend given as a number, with a sign, an exponent or a comma fails" $
      forM_ ["1", "\"-3\"", "\"+3\"", "\"1,5\"", "\"1e2\"", "\"1." <> BC.replicate 31 '0' <> "\""] $ \a -> do
        o <- enterprise [rowsPage [row mine "monthly" (",\"period_to_date_spend\":" <> a)]]
        o @?= Failed FailError ReasonProtocolError
  ]

-- ---------------------------------------------------------------------------

currencyTests :: [TestTree]
currencyTests =
  [ testCase "USD, EUR (two decimals) and JPY (none) convert exactly" $
      forM_ [("USD", 123.45), ("EUR", 123.45), ("JPY", 12345)] $ \(c, amount) -> do
        o <- enterprise [rowsPage [row mine "monthly" (",\"currency\":\"" <> c <> "\",\"period_to_date_spend\":\"12345\"")]]
        currency <- maybe (assertFailure "currency") pure (parseCurrency (TE.decodeUtf8 c))
        fmap spendAmount (reportedSpend o) @?= Just (Money amount currency)
  , testCase "an unlisted or malformed currency: spend unknown with its own reason, never converted" $
      forM_ ["ZAR", "XAU", "usd", "US", "", "U$D"] $ \c -> do
        o <- enterprise [rowsPage [row mine "monthly" (",\"currency\":\"" <> c <> "\"")]]
        spendOf o @?= Just (Absent (Unknown UnknownUnsupportedCurrency))
  , testCase "the table follows ISO 4217's minor units" $
      map currencyExponent ["USD", "EUR", "GBP", "CHF", "CNY", "INR", "JPY", "KRW", "BHD", "CLP"] @?= map Just [2, 2, 2, 2, 2, 2, 0, 0] <> [Nothing, Nothing]
  ]

-- ---------------------------------------------------------------------------

consolePage :: BS.ByteString -> BS.ByteString -> BS.ByteString -> BS.ByteString
consolePage rows refreshed more =
  "{\"data\":[" <> rows <> "],\"data_refreshed_at\":" <> refreshed <> ",\"has_more\":" <> more <> ",\"next_page\":null}"

costRow :: BS.ByteString -> BS.ByteString -> BS.ByteString
costRow actorId amount = costRowAt actorId amount "2026-12-01T00:00:00Z" "USD"

-- | A cost row of the actor, starting at the given instant, in a currency.
costRowAt :: BS.ByteString -> BS.ByteString -> BS.ByteString -> BS.ByteString -> BS.ByteString
costRowAt actorId amount start currency =
  "{\"cost\":{\"amount\":\"" <> amount <> "\",\"currency\":\"" <> currency <> "\"},\"starting_at\":\"" <> start
    <> "\",\"ending_at\":\"2026-12-17T10:00:00Z\",\"group\":{\"actor\":{\"type\":\"user_actor\",\"user_id\":\"" <> actorId <> "\"}}}"

console :: [BS.ByteString] -> IO SourceOutcome
console pages = normalizeConsole at user <$> mapM obj pages

consoleTests :: [TestTree]
consoleTests =
  [ testCase "the month's cost: exact from fractional cents, delayed as of the export, limit unknown, this month" $ do
      o <- fixture "analytics_cost_month.json" >>= console . pure
      reportedSpend o
        @?= Just
          Spend
            { spendAmount = Money 412.8 usd
            , spendSource = SourceConsoleCostAnalytics
            , spendSelectedBy = SelectedByConfiguredUserId
            , spendScope = ScopePersonal
            , spendPeriod = Just (calendarMonthUtc at)
            , spendLimit = LimitUnknown
            , spendDataAsOf = utc 2026 12 17 10 0 0
            , spendFreshness = FreshnessDelayed
            , spendNotes = []
            }
  , testCase "rows of different ranges over several pages add up exactly" $ do
      o <- console [consolePage (costRow mine "100.000001") "\"2026-12-17T10:00:00Z\"" "true", consolePage (costRowAt mine "0.999999" "2026-12-02T00:00:00Z" "USD") "\"2026-12-17T10:00:00Z\"" "false"]
      fmap spendAmount (reportedSpend o) @?= Just (Money 1.01 usd)
  , testCase "no export for the period yet: no data, not zero" $ do
      none <- console [consolePage "" "null" "false"]
      before <- console [consolePage "" "\"2026-11-30T23:00:00Z\"" "false"]
      map spendOf [none, before] @?= replicate 2 (Just (Absent (Unknown UnknownNoDataForPeriod)))
  , testCase "no rows is no data, whatever the refresh instant (a mistyped user id never shows $0)" $ do
      o <- console [consolePage "" "\"2026-12-17T10:00:00Z\"" "false"]
      spendOf o @?= Just (Absent (Unknown UnknownNoDataForPeriod))
  , testCase "a row that starts before the period, or two rows of the same range, fail the result" $ do
      early <- console [consolePage (costRowAt mine "1" "2026-11-30T23:00:00Z" "USD") "\"2026-12-17T10:00:00Z\"" "false"]
      twice <- console [consolePage (costRow mine "1") "\"2026-12-17T10:00:00Z\"" "true", consolePage (costRow mine "1") "\"2026-12-17T10:00:00Z\"" "false"]
      noStart <- console [consolePage ("{\"cost\":{\"amount\":\"1\",\"currency\":\"USD\"},\"group\":{\"actor\":{\"type\":\"user_actor\",\"user_id\":\"" <> mine <> "\"}}}") "\"2026-12-17T10:00:00Z\"" "false"]
      (early, twice, noStart) @?= (Failed FailError ReasonProtocolError, Failed FailError ReasonProtocolError, Failed FailError ReasonProtocolError)
  , testCase "an actor of another type that carries the configured id: attribution_mismatch" $ do
      o <- console [consolePage ("{\"cost\":{\"amount\":\"1\",\"currency\":\"USD\"},\"starting_at\":\"2026-12-01T00:00:00Z\",\"group\":{\"actor\":{\"type\":\"service_account_actor\",\"user_id\":\"" <> mine <> "\"}}}") "\"2026-12-17T10:00:00Z\"" "false"]
      o @?= Failed FailError ReasonAttributionMismatch
  , testCase "a row of another actor, or with no actor: attribution_mismatch" $
      forM_ [costRow "user_01OTHER" "1", "{\"cost\":{\"amount\":\"1\",\"currency\":\"USD\"},\"group\":{\"actor\":null}}", "{\"cost\":{\"amount\":\"1\",\"currency\":\"USD\"},\"group\":{}}"] $ \r -> do
        o <- console [consolePage (costRow mine "1" <> "," <> r) "\"2026-12-17T10:00:00Z\"" "false"]
        o @?= Failed FailError ReasonAttributionMismatch
  , testCase "Console cost is USD only: another currency, even one of the table, or a mix, is unsupported" $
      forM_
        [ [costRowAt mine "1" "2026-12-01T00:00:00Z" "JPY"]
        , [costRowAt mine "1" "2026-12-01T00:00:00Z" "EUR"]
        , [costRow mine "1", costRowAt mine "1" "2026-12-02T00:00:00Z" "EUR"]
        , [costRowAt mine "1" "2026-12-01T00:00:00Z" "usd"]
        ]
        $ \rows -> do
          o <- console [consolePage (BS.intercalate "," rows) "\"2026-12-17T10:00:00Z\"" "false"]
          spendOf o @?= Just (Absent (Unknown UnknownUnsupportedCurrency))
  , testCase "cost amounts: exact to any reasonable precision; numbers, signs and exponents fail" $ do
      fine <- console [consolePage (costRow mine "1.12345678") "\"2026-12-17T10:00:00Z\"" "false"]
      fmap spendAmount (reportedSpend fine) @?= Just (Money 0.0112345678 usd)
      forM_ ["-1", "1e2", "", "1." <> BC.replicate 31 '1'] $ \a -> do
        o <- console [consolePage (costRow mine a) "\"2026-12-17T10:00:00Z\"" "false"]
        o @?= Failed FailError ReasonProtocolError
      n <- console [consolePage ("{\"cost\":{\"amount\":5,\"currency\":\"USD\"},\"starting_at\":\"2026-12-01T00:00:00Z\",\"group\":{\"actor\":{\"type\":\"user_actor\",\"user_id\":\"" <> mine <> "\"}}}") "\"2026-12-17T10:00:00Z\"" "false"]
      n @?= Failed FailError ReasonProtocolError
  ]

-- ---------------------------------------------------------------------------
-- The job against a recording fake HTTP

-- | Answers in order (the last one repeats); every request recorded.
fakeHttp :: [Either HttpFailure Response] -> IO (IO Http, IORef [Request])
fakeHttp answers = do
  queue <- newIORef answers
  seen <- newIORef []
  let get r = do
        modifyIORef' seen (<> [r])
        atomicModifyIORef' queue $ \case
          [a] -> ([a], a)
          (a : rest) -> (rest, a)
          [] -> ([], Left HttpNetwork)
  pure (pure (Http get), seen)

runJob :: AdminKind -> [Either HttpFailure Response] -> IO (SourceOutcome, [Request])
runJob kind answers = do
  (http, seen) <- fakeHttp answers
  o <- jobFetch (adminJob (AdminSeams http (pure at)) kind ModeAuto user key)
  (,) o <$> readIORef seen

ok :: BS.ByteString -> Either HttpFailure Response
ok = Right . Response 200

jobTests :: [TestTree]
jobTests =
  [ testCase "enterprise: two pages followed with the cursor unchanged and the filters on both" $ do
      p2 <- fixture "spend_limits_monthly.json"
      let p1 = "{\"data\":[],\"next_page\":\"CURSOR=1/abc\"}"
      (o, reqs) <- runJob AdminEnterprise [ok p1, ok p2]
      assertBool (show o) (isJust (reportedSpend o))
      map (lookup "page" . requestQuery) reqs @?= [Nothing, Just "CURSOR=1/abc"]
      map (lookup "user_ids[]" . requestQuery) reqs @?= replicate 2 (Just mine)
      map (lookup "period[]" . requestQuery) reqs @?= replicate 2 (Just "monthly")
  , testCase "a sequence that never ends stops at the page bound" $ do
      (o, reqs) <- runJob AdminEnterprise [ok ("{\"data\":[],\"next_page\":\"c" <> BC.pack (show i) <> "\"}") | i <- [1 .. maxPages + 5]]
      (o, length reqs) @?= (Failed FailError ReasonProtocolError, maxPages)
  , testCase "a cursor equal to the one just sent fails at once" $ do
      (o, reqs) <- runJob AdminEnterprise [ok "{\"data\":[],\"next_page\":\"again\"}"]
      (o, length reqs) @?= (Failed FailError ReasonProtocolError, 2)
  , testCase "an Enterprise page without next_page fails; only an explicit null ends the list" $ do
      limits <- fixture "spend_limits_monthly.json"
      let withoutNext = BS.take (BS.length limits - BS.length ",\n  \"next_page\": null\n}\n") limits <> "\n}\n"
      assertBool "the fixture ends as expected" (",\n  \"next_page\": null\n}\n" `BS.isSuffixOf` limits)
      (o, _) <- runJob AdminEnterprise [ok withoutNext]
      o @?= Failed FailError ReasonProtocolError
  , testCase "a foreign row on the second page: attribution_mismatch, both kinds" $ do
      let other = "user_01SOMEONEELSE"
      (e, _) <- runJob AdminEnterprise [ok "{\"data\":[],\"next_page\":\"P2\"}", ok (rowsPage [row other "daily" ""])]
      let c1 = consolePage (costRow mine "1") "\"2026-12-17T10:00:00Z\"" "true" `withNext` "P2"
      (c, _) <- runJob AdminConsole [ok c1, ok (consolePage (costRowAt other "1" "2026-12-02T00:00:00Z" "USD") "\"2026-12-17T10:00:00Z\"" "false")]
      (e, c) @?= (Failed FailError ReasonAttributionMismatch, Failed FailError ReasonAttributionMismatch)
  , testCase "through the job: the start sent, and an export before it, at the month, leap-February and year boundaries" $
      forM_
        [ (utc 2026 12 31 23 59 59, "2026-12-01T00:00:00Z", "2026-11-30T23:00:00Z")
        , (utc 2027 1 1 0 0 0, "2027-01-01T00:00:00Z", "2026-12-31T23:00:00Z")
        , (utc 2027 1 1 0 30 0, "2027-01-01T00:00:00Z", "2026-12-31T23:59:59Z")
        , (utc 2028 2 29 23 59 59, "2028-02-01T00:00:00Z", "2028-01-31T20:00:00Z")
        , (utc 2028 3 1 0 0 0, "2028-03-01T00:00:00Z", "2028-02-29T23:00:00Z")
        ]
        $ \(clock, start, before) -> do
          (http, seen) <- fakeHttp [ok (consolePage "" ("\"" <> before <> "\"") "false")]
          o <- jobFetch (adminJob (AdminSeams http (pure clock)) AdminConsole ModeConsole user key)
          reqs <- readIORef seen
          (map (lookup "starting_at" . requestQuery) reqs, spendOf o) @?= ([Just start], Just (Absent (Unknown UnknownNoDataForPeriod)))
  , testCase "console: an expired cursor (410) restarts from the first page once" $ do
      p1 <- pure (consolePage (costRow mine "100") "\"2026-12-17T10:00:00Z\"" "true" `withNext` "C1")
      done <- fixture "analytics_cost_month.json"
      (o, reqs) <- runJob AdminConsole [ok p1, Right (Response 410 ""), ok done]
      fmap spendAmount (reportedSpend o) @?= Just (Money 412.8 usd)
      map (lookup "page" . requestQuery) reqs @?= [Nothing, Just "C1", Nothing]
  , testCase "console: a second expired cursor fails without looping" $ do
      let p1 = consolePage (costRow mine "100") "\"2026-12-17T10:00:00Z\"" "true" `withNext` "C1"
      (o, reqs) <- runJob AdminConsole [ok p1, Right (Response 410 ""), ok p1, Right (Response 410 "")]
      (o, length reqs) @?= (Failed FailError (ReasonHttpStatus 410), 4)
  , testCase "console: has_more without a cursor, or no has_more at all, fails" $ do
      (o1, _) <- runJob AdminConsole [ok (consolePage "" "null" "true")]
      (o2, _) <- runJob AdminConsole [ok "{\"data\":[],\"data_refreshed_at\":null}"]
      (o1, o2) @?= (Failed FailError ReasonProtocolError, Failed FailError ReasonProtocolError)
  , testCase "HTTP answers and failures, for both kinds; bodies are never shown" $
      forM_ [AdminEnterprise, AdminConsole] $ \kind ->
        forM_
          [ (Right (Response 401 "CANARY-BODY"), Failed FailAuth ReasonAdminKeyRejected)
          , (Right (Response 403 "{\"error\":{\"message\":\"needs read:spend_limits CANARY\"}}"), Failed FailAuth ReasonAdminKeyRejected)
          , (Right (Response 404 ""), Failed FailError (ReasonHttpStatus 404))
          , (Right (Response 429 ""), Failed FailUnavailable ReasonRateLimited)
          , (Right (Response 503 ""), Failed FailUnavailable (ReasonServerError 503))
          , (Right (Response 400 "{\"error\":{\"type\":\"invalid_request_error\",\"message\":\"CANARY\"}}"), Failed FailError (ReasonHttpStatus 400))
          , (Right (Response 200 "<html>"), Failed FailError ReasonProtocolError)
          , (Left HttpTimeout, Failed FailUnavailable ReasonTimeout)
          , (Left HttpNetwork, Failed FailUnavailable ReasonNetworkError)
          , (Left HttpTrustUnavailable, Failed FailUnavailable ReasonTlsTrustUnavailable)
          , (Left HttpTooLarge, Failed FailError ReasonResponseTooLarge)
          ]
          $ \(answer, want) -> do
            (o, reqs) <- runJob kind [answer]
            (o, length reqs) @?= (want, 1)
  , testCase "enterprise: the documented organization-type error gets its own advice; only that exact code" $ do
      let body c = "{\"type\":\"error\",\"error\":{\"type\":\"invalid_request_error\",\"message\":\"CANARY\",\"details\":{\"error_code\":\"" <> c <> "\"}}}"
      (o1, _) <- runJob AdminEnterprise [Right (Response 400 (body "organization_type_not_supported"))]
      (o2, _) <- runJob AdminEnterprise [Right (Response 400 (body "Organization_Type_Not_Supported"))]
      (o3, _) <- runJob AdminConsole [Right (Response 400 (body "organization_type_not_supported"))]
      (o4, _) <- runJob AdminEnterprise [Right (Response 400 "{\"type\":\"error\",\"error\":{\"type\":\"invalid_request_error\",\"message\":\"organization_type_not_supported\"}}")]
      (o5, _) <- runJob AdminEnterprise [Right (Response 403 (body "organization_type_not_supported"))]
      (o6, _) <- runJob AdminEnterprise [Right (Response 404 (body "organization_type_not_supported"))]
      (o1, o2, o3) @?= (Failed FailError ReasonSpendLimitsNotSupported, Failed FailError (ReasonHttpStatus 400), Failed FailError (ReasonHttpStatus 400))
      (o4, o5, o6) @?= (Failed FailError (ReasonHttpStatus 400), Failed FailAuth ReasonAdminKeyRejected, Failed FailError (ReasonHttpStatus 404))
  , testCase "the cache identity: billing period, and a fingerprint of kind, mode, user and key" $ do
      let ident k m u s = jobIdentity (adminJob (AdminSeams (pure (Http (const (pure (Left HttpNetwork))))) (pure at)) k m u s)
      base <- ident AdminEnterprise ModeAuto user key
      same <- ident AdminEnterprise ModeAuto user key
      others <- sequence [ident AdminConsole ModeAuto user key, ident AdminEnterprise ModeEnterprise user key, ident AdminEnterprise ModeAuto "user_01OTHER" key, ident AdminEnterprise ModeAuto user "sk-ant-api01-OTHER"]
      assertBool "an identity" (isJust base)
      (base == same, filter (== base) others) @?= (True, [])
      assertBool "the key is not in the identity" (not (any (maybe False (BS.isInfixOf "CANARY" . BC.pack . show)) (base : others)))
      jobTtl (adminJob (AdminSeams (pure (Http (const (pure (Left HttpNetwork))))) (pure at)) AdminConsole ModeAuto user key) @?= billingTtl
  , testCase "the cache identity is the SHA-256 of the length-prefixed parts (known answers)" $ do
      let ident k m s' = jobIdentity (adminJob (AdminSeams (pure (Http (const (pure (Left HttpNetwork))))) (pure at)) k m user s')
      e <- ident AdminEnterprise ModeAuto key
      c <- ident AdminConsole ModeConsole "sk-ant-admin01-CANARY"
      (e, c)
        @?= ( Just "1dc92a74ab534a76ad7b9fbb403475234d25e41d3e9fa60d8e6f1d0ad00786c3"
            , Just "201ed7b1209c2e8030fee4db3756490084ad5dfa94bb3c492666352dd1d8d855"
            )
  ]
  where
    withNext page cursor = BS.take (BS.length page - BS.length "\"next_page\":null}") page <> "\"next_page\":\"" <> cursor <> "\"}"
