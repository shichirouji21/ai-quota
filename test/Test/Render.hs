module Test.Render (tests) where

import qualified Data.Aeson as A
import qualified Data.Aeson.Key as K
import qualified Data.Aeson.KeyMap as KM
import qualified Data.Aeson.Types as A
import qualified Data.ByteString.Lazy as BL
import Data.Char (isAscii, isControl)
import Data.Maybe (fromMaybe)
import Data.Scientific (Scientific)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time (UTCTime)
import Data.Time.Format.ISO8601 (iso8601ParseM)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))

import Nokori.Config (defaultConfig)
import Nokori.Model
import Nokori.Money (Money (..), usd)
import Nokori.Render.Common
import Nokori.Render.Debug (renderDebug)
import Nokori.Render.Human
import Nokori.Render.Json (renderJson)
import Nokori.Render.Statusline (renderStatusline)
import Nokori.Select (assembleReport)
import Test.Support

tests :: TestTree
tests =
  testGroup
    "renderers"
    [ testGroup "unchanged from the previous implementation" baselineTests
    , testGroup "every format shows the same metrics" consistencyTests
    , testGroup "status line" statuslineTests
    , testGroup "JSON" jsonTests
    , testGroup "human" humanTests
    , testGroup "debug" debugTests
    ]

-- ---------------------------------------------------------------------------
-- Baseline bytes

data GoldenWindow = GoldenWindow Text Scientific (Maybe Text) (Maybe Integer)

loadGolden :: IO A.Object
loadGolden = do
  bytes <- BL.readFile "test/golden/baseline-renderings.json"
  either assertFailure pure (A.eitherDecode bytes)

field :: (A.FromJSON a) => Text -> A.Object -> A.Parser a
field k o = o A..: K.fromText k

baselineTests :: [TestTree]
baselineTests =
  [ testCase "progress bars" $ do
      g <- loadGolden
      bars <- parse g (field "bars" >=> mapM barCase)
      [(u, progressBar True (mkPercent (toRational u)), progressBar False (mkPercent (toRational u))) | (u, _, _) <- bars] @?= bars
  , testCase "window rows of the default view" $ do
      g <- loadGolden
      cases <- parse g (field "human_codex")
      mapM_ (checkHuman cases) ["basic", "dst", "noreset"]
  , testCase "compact window line" $ do
      g <- loadGolden
      cases <- parse g (field "human_codex")
      compactCases <- parse g (field "compact_codex")
      mapM_
        ( \name -> do
            (now, report) <- codexFromGolden cases name
            expected <- parse compactCases (field name)
            renderCompact (RenderEnv now copenhagen False) [report] @?= expected
        )
        ["basic", "dst", "noreset"]
  ]
  where
    (>=>) f k x = f x >>= k
    parse :: A.Object -> (A.Object -> A.Parser a) -> IO a
    parse o p = either assertFailure pure (A.parseEither p o)
    barCase :: A.Value -> A.Parser (Scientific, Text, Text)
    barCase = A.withObject "bar" $ \o -> (,,) <$> o A..: "used" <*> o A..: "unicode" <*> o A..: "ascii"
    checkHuman cases name = do
      (now, report) <- codexFromGolden cases name
      c <- parse cases (field name)
      expectedU <- parse c (field "unicode")
      expectedA <- parse c (field "ascii")
      -- the previous heading was "AI QUOTAS"; the rows are unchanged
      rows (renderHuman (RenderEnv now copenhagen True) [report]) @?= rows expectedU
      rows (renderHuman (RenderEnv now copenhagen False) [report]) @?= rows expectedA
    rows = filter ("  " `T.isPrefixOf`) . T.lines

codexFromGolden :: A.Object -> Text -> IO (UTCTime, ProviderReport)
codexFromGolden cases name = do
  c <- either assertFailure pure (A.parseEither (field name) cases)
  (nowText, ws) <- either assertFailure pure (A.parseEither (\o -> (,) <$> field "now" o <*> (field "windows" o >>= mapM goldenWindow)) c)
  now <- maybe (assertFailure "now") pure (iso nowText)
  metrics <-
    sequence
      [ do
          reset <- traverse (maybe (assertFailure "reset") pure . iso) r
          pure (metric, Reported (ValueWindow (Window n (mkPercent (toRational u)) reset m)))
      | (metric, GoldenWindow n u r m) <- zip [CodexFiveHour, CodexWeekly] ws
      ]
  pure (now, assembleReport defaultConfig Codex [answered SourceCodexAppServer metrics])
  where
    iso :: Text -> Maybe UTCTime
    iso = iso8601ParseM . T.unpack . T.replace "+00:00" "Z"
    goldenWindow = A.withObject "window" $ \o ->
      GoldenWindow <$> o A..: "name" <*> o A..: "used" <*> o A..: "reset" <*> o A..: "minutes"

-- ---------------------------------------------------------------------------
-- Metric selection happens once: the same metrics in every format

reportsWith :: [(MetricId, MetricState)] -> [ProviderReport]
reportsWith claudeMetrics =
  [ codexReport
  , copilotReport
  , assembleReport defaultConfig Claude [answered SourceClaudeSession claudeMetrics]
  ]

consistencyTests :: [TestTree]
consistencyTests =
  [ testCase "a disabled metric appears in no format" $ do
      let withFable = reportsWith [(ClaudeWeekly, window "weekly" 54 Nothing Nothing), (ClaudeFableWeekly, window "weekly (Fable)" 12 Nothing Nothing)]
          withoutFable =
            [ r {reportMetrics = filter ((/= ClaudeFableWeekly) . fst) (reportMetrics r)}
            | r <- withFable
            ]
      assertBool "fable present" (all (T.isInfixOf "Fable") [human withFable] && "fable:12%" `T.isInfixOf` renderStatusline withFable)
      assertBool "fable in json" ("claude.fable_weekly" `T.isInfixOf` renderJson at withFable)
      mapM_
        (\(name, out) -> assertBool (name <> " still shows Fable") (not (T.isInfixOf "able" out)))
        [ ("human", human withoutFable)
        , ("compact", renderCompact (renderEnv False) withoutFable)
        , ("statusline", renderStatusline withoutFable)
        , ("json", renderJson at withoutFable)
        ]
  , testCase "every reported or absent metric appears in every format" $ do
      let report = claudeReport (Just 100)
          reports = [report]
          ids = map fst (reportMetrics report)
      ids @?= [ClaudeFiveHour, ClaudeWeekly, ClaudeFableWeekly, ClaudeSpend]
      let j = renderJson at reports
      mapM_ (\m -> assertBool (T.unpack (metricKey m)) (metricKey m `T.isInfixOf` j)) ids
      let s = renderStatusline reports
      mapM_ (\l -> assertBool (T.unpack l) ((l <> ":") `T.isInfixOf` s)) ["5h", "wk", "fable", "spend"]
      let c = renderCompact (renderEnv False) reports
      mapM_ (\l -> assertBool (T.unpack l) (l `T.isInfixOf` c)) ["5h n/a", "weekly 54%", "weekly (Fable) 12%", "spend $41.28/~$100.00"]
  ]
  where
    human = renderHuman (renderEnv False)

-- ---------------------------------------------------------------------------
-- Status line

statuslineTests :: [TestTree]
statuslineTests =
  [ testCase "reference shape" $
      renderStatusline [codexReport, copilotReport, claudeReport (Just 100)]
        @?= "codex 5h:27% wk:59% | copilot premium:12% | claude 5h:n/a wk:54% fable:12% spend:$41.28/~$100.00\n"
  , testCase "removing a provider leaves the other cells unchanged" $ do
      let full = cells (renderStatusline [codexReport, copilotReport, claudeReport Nothing])
          withoutCopilot = cells (renderStatusline [codexReport, claudeReport Nothing])
      withoutCopilot @?= filter (not . ("copilot" `T.isPrefixOf`)) full
  , testCase "removing a metric leaves the other values unchanged" $ do
      let full = T.words (renderStatusline [claudeReport Nothing])
          r = claudeReport Nothing
          less = T.words (renderStatusline [r {reportMetrics = filter ((/= ClaudeWeekly) . fst) (reportMetrics r)}])
      less @?= filter (not . ("wk:" `T.isPrefixOf`)) full
  , testCase "failure tokens" $
      renderStatusline
        [ failedReport Codex SourceCodexAppServer FailAuth ReasonAuthRejected
        , failedReport Copilot SourceCopilotUser FailUnavailable ReasonNotInstalled
        , failedReport Claude SourceClaudeSession FailError ReasonTimeout
        ]
        @?= "codex auth | copilot unavail | claude err\n"
  , testCase "absence tokens are never numbers" $
      renderStatusline
        [ assembleReport defaultConfig Codex
            [answered SourceCodexAppServer [(CodexFiveHour, Absent (Unknown (UnknownLimitReached ReachedMemberCreditsDepleted)))]]
        , assembleReport defaultConfig Claude
            [answered SourceClaudeSession [(ClaudeFiveHour, Absent (NotApplicable NaNoFiveHourLimit))]]
        ]
        @?= "codex 5h:!! wk:- | claude 5h:n/a wk:- fable:- spend:-\n"
  , testCase "enforced, unlimited and unverified spend" $
      map
        (\sp -> renderStatusline [assembleReport defaultConfig Claude [answered SourceClaudeSession [(ClaudeSpend, Reported (ValueSpend sp))]]])
        [ sessionSpend 12.34 (LimitEnforced (Money 500 usd) OriginLogin) ScopeUnverified
        , (consoleSpend 41.28) {spendLimit = LimitUnlimited}
        , sessionSpend 0.5 LimitUnknown ScopePersonal
        ]
        @?= [ "claude 5h:- wk:- fable:- spend?:$12.34/$500.00\n"
            , "claude 5h:- wk:- fable:- spend:$41.28/unl\n"
            , "claude 5h:- wk:- fable:- spend:$0.50\n"
            ]
  , testCase "derived labels never take a fixed label" $
      renderStatusline
        [ assembleReport defaultConfig Copilot
            [answered SourceCopilotUser [(CopilotOther "premium", quota "premium" 1 10 9 90 Nothing)]]
        ]
        @?= "copilot premium:- other_premium:10%\n"
  , testCase "unlimited quotas are left out" $
      renderStatusline [copilotReport] @?= "copilot premium:12%\n"
  , testCase "only printable ASCII" $ do
      let s = renderStatusline [codexReport, copilotReport, claudeReport (Just 100)]
      assertBool "ascii" (T.all (\c -> isAscii c && (c == '\n' || not (isControl c))) s)
  ]
  where
    cells = map T.strip . T.splitOn "|" . T.strip

-- ---------------------------------------------------------------------------
-- JSON

decodeJson :: Text -> IO A.Value
decodeJson t = either assertFailure pure (A.eitherDecodeStrict (TE.encodeUtf8 t))

at' :: [Text] -> A.Value -> Maybe A.Value
at' [] v = Just v
at' (k : ks) (A.Object o) = KM.lookup (K.fromText k) o >>= at' ks
at' (k : ks) (A.Array a) = case reads (T.unpack k) of
  [(i, "")] | i >= 0 && i < length a -> at' ks (a `idx` i)
  _ -> Nothing
  where
    idx xs i = foldr const A.Null (drop i (foldr (:) [] xs))
at' _ _ = Nothing

jsonTests :: [TestTree]
jsonTests =
  [ testCase "top level: schema_version, generated_at, providers in order" $ do
      let t = renderJson at [codexReport, copilotReport]
      v <- decodeJson t
      at' ["schema_version"] v @?= Just (A.Number 2)
      at' ["generated_at"] v @?= Just (A.String "2026-12-17T12:00:00Z")
      assertBool "order" (T.breakOn "\"codex\"" t < T.breakOn "\"copilot\"" t)
  , testCase "windows keep the previous field names" $ do
      v <- decodeJson (renderJson at [codexReport])
      at' ["providers", "codex", "windows", "0", "name"] v @?= Just (A.String "5h")
      at' ["providers", "codex", "windows", "0", "used_percent"] v @?= Just (A.Number 27)
      at' ["providers", "codex", "windows", "0", "remaining_percent"] v @?= Just (A.Number 73)
      at' ["providers", "codex", "windows", "0", "reset_at"] v @?= Just (A.String "2026-12-17T16:20:00Z")
      at' ["providers", "codex", "windows", "0", "duration_minutes"] v @?= Just (A.Number 300)
      at' ["providers", "codex", "windows", "0", "metric"] v @?= Just (A.String "codex.five_hour")
  , testCase "quotas keep the previous field names, unlimited listed" $ do
      v <- decodeJson (renderJson at [copilotReport])
      at' ["providers", "copilot", "quotas", "0", "used"] v @?= Just (A.Number 123)
      at' ["providers", "copilot", "quotas", "0", "limit"] v @?= Just (A.Number 1000)
      at' ["providers", "copilot", "quotas", "0", "remaining"] v @?= Just (A.Number 877)
      at' ["providers", "copilot", "quotas", "0", "remaining_percent"] v @?= Just (A.Number 87.7)
      at' ["providers", "copilot", "quotas", "1", "name"] v @?= Just (A.String "chat")
      at' ["providers", "copilot", "quotas", "1", "unlimited"] v @?= Just (A.Bool True)
      at' ["providers", "copilot", "quotas", "1", "remaining_percent"] v @?= Just A.Null
  , testCase "spend object" $ do
      v <- decodeJson (renderJson at [claudeReport (Just 100)])
      let sp k = at' ("providers" : "claude" : "spend" : k) v
      sp ["amount"] @?= Just (A.String "41.28")
      sp ["currency"] @?= Just (A.String "USD")
      sp ["source"] @?= Just (A.String "console_cost_analytics")
      sp ["selected_by"] @?= Just (A.String "configured_user_id")
      sp ["scope"] @?= Just (A.String "personal")
      sp ["period", "kind"] @?= Just (A.String "calendar_month_utc")
      sp ["period", "start"] @?= Just (A.String "2026-12-01T00:00:00Z")
      sp ["period", "end"] @?= Just (A.String "2027-01-01T00:00:00Z")
      sp ["limit", "state"] @?= Just (A.String "unknown")
      sp ["budget", "amount"] @?= Just (A.String "100.00")
      sp ["budget", "informational"] @?= Just (A.Bool True)
      sp ["percent_used"] @?= Just (A.Number 41.28)
      sp ["percent_basis"] @?= Just (A.String "informational_budget")
      sp ["data_as_of"] @?= Just (A.String "2026-12-17T10:00:00Z")
      sp ["freshness"] @?= Just (A.String "delayed")
  , testCase "money stays exact" $ do
      let r = assembleReport defaultConfig Claude [answered SourceClaudeConsole [(ClaudeSpend, Reported (ValueSpend (consoleSpend 412.80123456)))]]
      v <- decodeJson (renderJson at [r])
      at' ["providers", "claude", "spend", "amount"] v @?= Just (A.String "412.80123456")
  , testCase "absent metrics are listed with state and reason, never as numbers" $ do
      v <- decodeJson (renderJson at [claudeReport Nothing])
      at' ["providers", "claude", "absent", "0", "metric"] v @?= Just (A.String "claude.five_hour")
      at' ["providers", "claude", "absent", "0", "state"] v @?= Just (A.String "not_applicable")
      at' ["providers", "claude", "absent", "0", "reason"] v @?= Just (A.String "no_five_hour_limit")
  , testCase "a failed provider has its reason code and fixed message" $ do
      v <- decodeJson (renderJson at [failedReport Copilot SourceCopilotUser FailAuth ReasonNotLoggedIn])
      at' ["providers", "copilot", "status"] v @?= Just (A.String "auth_error")
      at' ["providers", "copilot", "reason", "code"] v @?= Just (A.String "not_logged_in")
      at' ["providers", "copilot", "reason", "message"] v @?= Just (A.String "not logged in; run `gh auth login`")
  , testCase "there is no raw member" $
      assertBool "raw" (not ("\"raw\"" `T.isInfixOf` renderJson at [codexReport, copilotReport, claudeReport (Just 1)]))
  , testCase "output is ASCII even for non-ASCII labels" $ do
      let r = assembleReport defaultConfig Claude [answered SourceClaudeSession [(ClaudeWeekly, window "w\x00f6\&chentlich \x2603" 1 Nothing Nothing)]]
          t = renderJson at [r]
      assertBool "ascii" (T.all isAscii t)
      v <- decodeJson t
      at' ["providers", "claude", "windows", "0", "name"] v @?= Just (A.String "w\x00f6\&chentlich \x2603")
  , testCase "a cache hit shows its age" $ do
      let r = assembleReport defaultConfig Codex [SourceRun SourceCodexAppServer (Answered (snapshot [])) (FromCache 12.7) Nothing]
      v <- decodeJson (renderJson at [r])
      at' ["providers", "codex", "sources", "0", "from_cache"] v @?= Just (A.Bool True)
      at' ["providers", "codex", "sources", "0", "cache_age_seconds"] v @?= Just (A.Number 12)
  ]

-- ---------------------------------------------------------------------------
-- Human

humanTests :: [TestTree]
humanTests =
  [ testCase "unlimited quotas are left out of human and compact output" $ do
      assertBool "human" (not ("chat" `T.isInfixOf` renderHuman (renderEnv False) [copilotReport]))
      assertBool "compact" (not ("chat" `T.isInfixOf` renderCompact (renderEnv False) [copilotReport]))
  , testCase "heading names Nokori Meter" $
      take 1 (T.lines (renderHuman (renderEnv False) [codexReport])) @?= ["NOKORI METER"]
  , testCase "a failed provider shows its fixed reason" $
      renderHuman (renderEnv False) [failedReport Codex SourceCodexAppServer FailUnavailable ReasonNotInstalled]
        @?= "NOKORI METER\n\nCodex\n  unavailable: codex is not installed or not on PATH [not_installed]\n"
  , testCase "compact failure" $
      renderCompact (renderEnv False) [failedReport Copilot SourceCopilotUser FailAuth ReasonNotLoggedIn]
        @?= "copilot  auth_error (not logged in; run `gh auth login`)\n"
  , testCase "the scope caveat appears in human and compact output" $ do
      let r = assembleReport defaultConfig Claude [answered SourceClaudeSession [(ClaudeSpend, Reported (ValueSpend (sessionSpend 12.34 (LimitEnforced (Money 500 usd) OriginLogin) ScopeUnverified)))]]
      assertBool "human" (scopeCaveat `T.isInfixOf` renderHuman (renderEnv False) [r])
      assertBool "compact" (scopeCaveat `T.isInfixOf` renderCompact (renderEnv False) [r])
  , testCase "an informational budget is labelled as not enforced" $
      assertBool "label" ("budget (informational, not enforced)" `T.isInfixOf` renderHuman (renderEnv False) [claudeReport (Just 100)])
  , testCase "an enforced zero limit is shown as such, without a percentage" $ do
      let r = assembleReport defaultConfig Claude [answered SourceClaudeEnterprise [(ClaudeSpend, Reported (ValueSpend (consoleSpend 3) {spendLimit = LimitEnforced (Money 0 usd) OriginUser}))]]
          out = renderHuman (renderEnv False) [r]
      assertBool out' ("$0.00 enforced" `T.isInfixOf` out)
      assertBool out' (not ("% used" `T.isInfixOf` fromMaybe "" (lookupLine "spend" out)))
  , testCase "Fable is shown inside the weekly allowance" $
      assertBool "fable" ("a limit inside the weekly allowance, not in addition to it" `T.isInfixOf` renderHuman (renderEnv False) [claudeReport Nothing])
  , testCase "delayed data shows its age" $
      assertBool "age" ("delayed data as of 10:00 (2h 0m ago)" `T.isInfixOf` renderHuman (renderEnv False) [claudeReport Nothing])
  ]
  where
    out' = "output"
    lookupLine k t = case filter (T.isPrefixOf ("  " <> k)) (T.lines t) of
      (l : _) -> Just l
      [] -> Nothing

-- ---------------------------------------------------------------------------
-- Debug

debugTests :: [TestTree]
debugTests =
  [ testCase "codes, cache use and timing only" $
      renderDebug
        [ (failedReport Codex SourceCodexAppServer FailError ReasonTimeout)
            { reportSources = [SourceRun SourceCodexAppServer (Failed FailError ReasonTimeout) Fresh (Just 15.0004)] }
        , (copilotReport) {reportSources = [SourceRun SourceCopilotUser (Answered (snapshot [])) (FromCache 30) Nothing]}
        ]
        @?= T.unlines
          [ "[debug] codex: status=error reason=timeout ignored_entries=0"
          , "[debug] codex: source=codex_app_server outcome=failed:timeout cache=miss elapsed_ms=15000"
          , "[debug] copilot: status=ok reason=- ignored_entries=0"
          , "[debug] copilot: source=copilot_user outcome=answered cache=hit(age_s=30) elapsed_ms=-"
          ]
  ]
