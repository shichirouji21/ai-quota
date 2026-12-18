-- | Copilot: normalization and the @gh@ call against a fake.
module Test.Copilot (tests) where

import Control.Exception (bracket)
import qualified Data.ByteString as BS
import qualified Data.Text as T
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))

import Nokori.Model
import Nokori.Provider.Copilot
import Nokori.Provider.Json (parseObject)
import Nokori.Seam.Process
import Test.Codex (redirect)
import Test.Stub (installStubs)
import Test.Support

normalized :: BS.ByteString -> IO Snapshot
normalized bytes = maybe (assertFailure "not an object") (pure . normalizeCopilot at) (parseObject bytes)

fixture :: FilePath -> IO Snapshot
fixture f = BS.readFile ("test/fixtures/copilot" </> f) >>= normalized

tests :: TestTree
tests =
  testGroup
    "copilot"
    [ testGroup "normalization" normalizationTests
    , testGroup "stderr classification" classificationTests
    , testGroup "gh" ghTests
    ]

normalizationTests :: [TestTree]
normalizationTests =
  [ testCase "business seat: premium 123 / 1000, 877 left, reset 2026-10-01; unlimited chat and completions typed unlimited" $ do
      s <- fixture "user_business.json"
      snapPlan s @?= Just "business"
      snapMetrics s
        @?= [ (CopilotOther "chat", Reported (ValueQuota (Quota "chat" "ai_credits" QuotaUnlimited reset)))
            , (CopilotOther "completions", Reported (ValueQuota (Quota "completions" "ai_credits" QuotaUnlimited reset)))
            , (CopilotPremium, Reported (ValueQuota (Quota "premium_interactions" "premium_requests" (QuotaLimited (Just 123) (Just 1000) (Just 877) (mkPercent 87.7)) reset)))
            ]
  , testCase "individual plan: premium, chat and completions all metered" $ do
      s <- fixture "user_individual_ai_credits.json"
      map fst (snapMetrics s) @?= [CopilotOther "chat", CopilotOther "completions", CopilotPremium]
      lookup (CopilotOther "chat") (snapMetrics s)
        @?= Just (Reported (ValueQuota (Quota "chat" "ai_credits" (QuotaLimited (Just 150) (Just 400) (Just 250) (mkPercent 62.5)) (Just (utc 2026 10 15 0 0 0)))))
  , testCase "the account's login, organizations and tracking id are not kept" $ do
      s <- fixture "user_business.json"
      assertBool "no identifiers" (not (any (`T.isInfixOf` T.pack (show s)) ["REDACTED", "ExampleOrg", "Example Org"]))
  , testCase "a missing percentage is computed from entitlement and remaining" $ do
      s <- normalized (snap "{\"has_quota\":true,\"entitlement\":400,\"remaining\":100}")
      snapMetrics s @?= [(CopilotPremium, Reported (ValueQuota (Quota "premium_interactions" "premium_requests" (QuotaLimited (Just 300) (Just 400) (Just 100) (mkPercent 25)) Nothing)))]
  , testCase "a missing percentage without entitlement is unknown, never 0" $ do
      s <- normalized (snap "{\"has_quota\":true,\"remaining\":100}")
      snapMetrics s @?= [(CopilotPremium, Absent (Unknown UnknownNotReported))]
  , testCase "a zero entitlement gives no percentage" $ do
      s <- normalized (snap "{\"has_quota\":true,\"entitlement\":0,\"remaining\":0}")
      snapMetrics s @?= [(CopilotPremium, Absent (Unknown UnknownNotReported))]
  , testCase "snapshots without quota are skipped" $ do
      s <- normalized (snap "{\"has_quota\":false,\"entitlement\":400,\"remaining\":100,\"percent_remaining\":25}")
      snapMetrics s @?= []
  , testCase "an account without Copilot access: premium requests not applicable, the plan kept" $ do
      s <- fixture "user_no_access.json"
      (snapMetrics s, snapPlan s) @?= ([(CopilotPremium, Absent (NotApplicable NaNoCopilotAccess))], Just "individual")
  , testCase "no access with an empty or null snapshot object is the same" $ do
      empty <- normalized "{\"access_type_sku\":\"no_access\",\"quota_snapshots\":{}}"
      null' <- normalized "{\"access_type_sku\":\"no_access\",\"quota_snapshots\":null}"
      map snapMetrics [empty, null'] @?= replicate 2 [(CopilotPremium, Absent (NotApplicable NaNoCopilotAccess))]
  , testCase "no snapshots and another, a missing or a differently spelled sku: no metrics (premium stays unknown)" $ do
      ss <-
        mapM
          normalized
          [ "{\"copilot_plan\":\"individual\",\"access_type_sku\":\"free_limited_copilot\"}"
          , "{\"copilot_plan\":\"individual\"}"
          , "{\"access_type_sku\":\"No_Access\"}"
          , "{\"access_type_sku\":\"no_access \"}"
          , "{\"access_type_sku\":true}"
          , "{\"access_type_sku\":null}"
          ]
      map snapMetrics ss @?= replicate 6 []
  , testCase "snapshots win over the sku" $ do
      s <- normalized "{\"access_type_sku\":\"no_access\",\"quota_snapshots\":{\"premium_interactions\":{\"has_quota\":true,\"unlimited\":true}}}"
      snapMetrics s @?= [(CopilotPremium, Reported (ValueQuota (Quota "premium_interactions" "premium_requests" QuotaUnlimited Nothing)))]
  , testCase "a snapshot without quota is still a snapshot: no metrics, not n/a" $ do
      s <- normalized "{\"access_type_sku\":\"no_access\",\"quota_snapshots\":{\"chat\":{\"has_quota\":false}}}"
      snapMetrics s @?= []
  , testCase "the no-access fixture's identifiers are not kept" $ do
      s <- fixture "user_no_access.json"
      assertBool "no identifiers" (not (any (`T.isInfixOf` T.pack (show s)) ["CANARY", "canary", "alice", "98765432"]))
  , testCase "the plain date is the fallback reset, read as 00:00 UTC" $ do
      s <- normalized "{\"quota_reset_date\":\"2026-11-01\",\"quota_snapshots\":{\"premium_interactions\":{\"has_quota\":true,\"unlimited\":true}}}"
      snapMetrics s @?= [(CopilotPremium, Reported (ValueQuota (Quota "premium_interactions" "premium_requests" QuotaUnlimited (Just (utc 2026 11 1 0 0 0)))))]
  , testCase "other snapshot names become unique slugs" $ do
      s <- normalized "{\"quota_snapshots\":{\"Code Review\":{\"has_quota\":true,\"unlimited\":true},\"code_review\":{\"has_quota\":true,\"unlimited\":true},\"\\u2603\":{\"has_quota\":true,\"unlimited\":true}}}"
      map fst (snapMetrics s) @?= [CopilotOther "code_review", CopilotOther "code_review_2", CopilotOther "unnamed"]
  , testCase "gh's limits: 10 s, 1 MiB" $ (limitSeconds copilotLimits, limitTotal copilotLimits) @?= (10, 1048576)
  , testCase "plan labels pass a grammar" $
      map planLabel ["business", "individual_pro", "Copilot Pro+", "", "a@b"] @?= ["business", "individual_pro", "unrecognized", "unrecognized", "unrecognized"]
  ]
  where
    reset = Just (utc 2026 10 1 0 0 0)
    snap body = "{\"quota_snapshots\":{\"premium_interactions\":" <> body <> "}}"

classificationTests :: [TestTree]
classificationTests =
  [ testCase "not logged in" $ classifyGhFailure 4 "To get started with GitHub CLI, please run:  gh auth login" @?= Failed FailAuth ReasonNotLoggedIn
  , testCase "HTTP 401" $ classifyGhFailure 1 "gh: Bad credentials (HTTP 401)" @?= Failed FailAuth ReasonAuthRejected
  , testCase "HTTP 403" $ classifyGhFailure 1 "gh: Resource not accessible (HTTP 403)" @?= Failed FailAuth ReasonAuthRejected
  , testCase "HTTP 404" $ classifyGhFailure 1 "gh: Not Found (HTTP 404)" @?= Failed FailError (ReasonHttpStatus 404)
  , testCase "HTTP 429" $ classifyGhFailure 1 "gh: API rate limit exceeded (HTTP 429)" @?= Failed FailUnavailable ReasonRateLimited
  , testCase "HTTP 502" $ classifyGhFailure 1 "gh: Bad Gateway (HTTP 502)" @?= Failed FailUnavailable (ReasonServerError 502)
  , testCase "anything else is the exit status" $ classifyGhFailure 7 "boom" @?= Failed FailError (ReasonExitStatus 7)
  , testCase "empty stderr" $ classifyGhFailure 1 "" @?= Failed FailError (ReasonExitStatus 1)
  ]

fast :: StopTimes
fast = StopTimes 0.3 0.3 0.3

withGh :: String -> (Processes -> IO a) -> IO a
withGh scenario act = withSystemTempDirectory "gh" $ \dir -> do
  installStubs dir
  bracket newRegistry (stopAll fast) $ \reg ->
    act (redirect dir ("gh-" <> scenario) ["test/fixtures/copilot/user_business.json"] (realProcesses reg fast))

ghTests :: [TestTree]
ghTests =
  [ testCase "an answer is normalized" $ do
      r <- withGh "ok" $ \p -> fetchCopilot p [] (pure at)
      expected <- fixture "user_business.json"
      r @?= Answered expected
  , testCase "the failures" $ do
      rs <- mapM (\s -> withGh s (\p -> fetchCopilot p [] (pure at))) ["not-logged-in", "401", "403", "404", "502", "other", "garbage"]
      rs
        @?= [ Failed FailAuth ReasonNotLoggedIn
            , Failed FailAuth ReasonAuthRejected
            , Failed FailAuth ReasonAuthRejected
            , Failed FailError (ReasonHttpStatus 404)
            , Failed FailUnavailable (ReasonServerError 502)
            , Failed FailError (ReasonExitStatus 7)
            , Failed FailError ReasonProtocolError
            ]
  , testCase "gh that does not answer is cut at its deadline" $ do
      r <- withGh "hang" $ \p -> fetchCopilot p {capture = \sp _ -> capture p sp copilotLimits {limitSeconds = 1}} [] (pure at)
      r @?= Failed FailError ReasonTimeout
  , testCase "gh not on PATH is not_installed" $ withSystemTempDirectory "gh" $ \dir ->
      bracket newRegistry (stopAll fast) $ \reg -> do
        r <- fetchCopilot (redirect dir "missing-gh" [] (realProcesses reg fast)) [] (pure at)
        r @?= Failed FailUnavailable ReasonNotInstalled
  ]
