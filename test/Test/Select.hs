module Test.Select (tests) where

import Data.Text (Text)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

import Nokori.Config
import Nokori.Model
import Nokori.Money (Money (..), parseCurrency, usd)
import Nokori.Select
import Test.Support

tests :: TestTree
tests =
  testGroup
    "selection"
    [ testGroup "requested providers" requestedTests
    , testGroup "provider status over sources" statusTests
    , testGroup "metric selection" metricTests
    , testGroup "spend source" spendPlanTests
    , testGroup "spend comparison" spendViewTests
    , testGroup "exit status" exitTests
    ]

cfgWith :: (Config -> Config) -> Config
cfgWith f = f defaultConfig

claudeCfg :: (ClaudeConfig -> ClaudeConfig) -> Config
claudeCfg f = cfgWith (\c -> c {cfgClaude = f (cfgClaude c)})

requestedTests :: [TestTree]
requestedTests =
  [ testCase "all enabled providers in output order" $
      requestedProviders defaultConfig Nothing @?= Right [Codex, Copilot, Claude]
  , testCase "--provider restricts" $ requestedProviders defaultConfig (Just Copilot) @?= Right [Copilot]
  , testCase "a disabled provider is skipped" $
      requestedProviders (cfgWith (\c -> c {cfgCopilot = (cfgCopilot c) {copilotEnabled = False}})) Nothing
        @?= Right [Codex, Claude]
  , testCase "--provider on a disabled provider is an error" $
      requestedProviders (cfgWith (\c -> c {cfgCodex = (cfgCodex c) {codexEnabled = False}})) (Just Codex)
        @?= Left (ProviderDisabled Codex)
  ]

-- | The provider status rule over its sources, row by row.
statusTests :: [TestTree]
statusTests =
  [ testCase "one answered source is ok" $
      overallStatus [answered SourceCodexAppServer []] @?= (StatusOk, Nothing)
  , testCase "answered beside a failed source is ok" $
      overallStatus [failedRun SourceClaudeSession FailAuth ReasonAuthRejected, answered SourceClaudeConsole []]
        @?= (StatusOk, Nothing)
  , testCase "auth_error wins over unavailable and error" $
      overallStatus
        [ failedRun SourceClaudeSession FailError ReasonTimeout
        , failedRun SourceClaudeConsole FailUnavailable (ReasonServerError 503)
        , failedRun SourceClaudeEnterprise FailAuth ReasonAuthRejected
        ]
        @?= (StatusAuthError, Just ReasonAuthRejected)
  , testCase "unavailable wins over error" $
      overallStatus [failedRun SourceClaudeSession FailError ReasonTimeout, failedRun SourceClaudeConsole FailUnavailable ReasonRateLimited]
        @?= (StatusUnavailable, Just ReasonRateLimited)
  , testCase "only errors give error with the first reason" $
      overallStatus [failedRun SourceCodexAppServer FailError ReasonTimeout] @?= (StatusError, Just ReasonTimeout)
  , testCase "a source still running at the deadline failed with timeout" $
      overallStatus [failedRun SourceCopilotUser FailError ReasonTimeout] @?= (StatusError, Just ReasonTimeout)
  , testCase "no source can be contacted" $
      overallStatus
        [ sourceRun SourceClaudeSession (Inapplicable NaNotSubscriptionLogin)
        , sourceRun SourceClaudeAdmin (NotContactable ReasonBillingUserIdMissing)
        ]
        @?= (StatusUnavailable, Just ReasonNoSource)
  , testCase "an inapplicable session beside a failure takes the failure" $
      overallStatus [sourceRun SourceClaudeSession (Inapplicable NaNotSubscriptionLogin), failedRun SourceClaudeConsole FailAuth ReasonAuthRejected]
        @?= (StatusAuthError, Just ReasonAuthRejected)
  , testCase "ok without any window (depleted credits)" $
      reportStatus (assembleReport defaultConfig Codex [answered SourceCodexAppServer []]) @?= StatusOk
  ]

metricTests :: [TestTree]
metricTests =
  [ testCase "enabled fixed metrics in order, missing ones unknown" $
      map fst (reportMetrics (assembleReport defaultConfig Claude [answered SourceClaudeSession [(ClaudeWeekly, w)]]))
        @?= [ClaudeFiveHour, ClaudeWeekly, ClaudeFableWeekly, ClaudeSpend]
  , testCase "a metric the source did not report is unknown, not zero" $
      lookup ClaudeFiveHour (reportMetrics (assembleReport defaultConfig Claude [answered SourceClaudeSession [(ClaudeWeekly, w)]]))
        @?= Just (Absent (Unknown UnknownNotReported))
  , testCase "a disabled metric is dropped" $
      map fst (reportMetrics (assembleReport (claudeCfg (\c -> c {claudeFiveHour = False, claudeSpend = False})) Claude [answered SourceClaudeSession []]))
        @?= [ClaudeWeekly, ClaudeFableWeekly]
  , testCase "derived metrics follow the fixed ones when their group is on" $
      map fst
        (reportMetrics
           (assembleReport defaultConfig Copilot
              [answered SourceCopilotUser [(CopilotOther "chat", w), (CopilotPremium, w), (CopilotOther "completions", w)]]))
        @?= [CopilotPremium, CopilotOther "chat", CopilotOther "completions"]
  , testCase "derived metrics are dropped when their group is off" $
      map fst
        (reportMetrics
           (assembleReport (cfgWith (\c -> c {cfgCopilot = (cfgCopilot c) {copilotOther = False}})) Copilot
              [answered SourceCopilotUser [(CopilotOther "chat", w), (CopilotPremium, w)]]))
        @?= [CopilotPremium]
  , testCase "a failed source makes its metrics unavailable with its reason" $
      reportMetrics (assembleReport defaultConfig Codex [failedRun SourceCodexAppServer FailUnavailable ReasonNotInstalled])
        @?= [(CodexFiveHour, Absent (Unavailable ReasonNotInstalled)), (CodexWeekly, Absent (Unavailable ReasonNotInstalled))]
  , testCase "spend comes from the admin source when there is one" $
      lookup ClaudeSpend
        (reportMetrics
           (assembleReport defaultConfig Claude
              [ answered SourceClaudeSession [(ClaudeSpend, Absent (NotApplicable NaUsageCreditsDisabled))]
              , failedRun SourceClaudeConsole FailAuth ReasonAuthRejected
              ]))
        @?= Just (Absent (Unavailable ReasonAuthRejected))
  , testCase "spend comes from the session without an admin source" $
      lookup ClaudeSpend
        (reportMetrics (assembleReport defaultConfig Claude [answered SourceClaudeSession [(ClaudeSpend, Absent (NotApplicable NaUsageCreditsDisabled))]]))
        @?= Just (Absent (NotApplicable NaUsageCreditsDisabled))
  , testCase "an inapplicable session makes windows not applicable" $
      lookup ClaudeWeekly
        (reportMetrics
           (assembleReport defaultConfig Claude
              [sourceRun SourceClaudeSession (Inapplicable NaNotSubscriptionLogin), answered SourceClaudeConsole []]))
        @?= Just (Absent (NotApplicable NaNotSubscriptionLogin))
  , testCase "a not-contactable admin source makes spend unavailable with its reason" $
      lookup ClaudeSpend
        (reportMetrics
           (assembleReport defaultConfig Claude
              [answered SourceClaudeSession [], sourceRun SourceClaudeAdmin (NotContactable (ReasonBillingKeyUnset "MY_KEY"))]))
        @?= Just (Absent (Unavailable (ReasonBillingKeyUnset "MY_KEY")))
  , testCase "the budget is attached to Claude only" $
      map reportBudget
        [ assembleReport budgetCfg p [answered src []]
        | (p, src) <- [(Codex, SourceCodexAppServer), (Claude, SourceClaudeSession)]
        ]
        @?= [Nothing, Just 100]
  ]
  where
    w = window "x" 10 Nothing Nothing
    budgetCfg = claudeCfg (\c -> c {claudeBilling = Just (Billing Nothing Nothing (Just 100))})

spendPlanTests :: [TestTree]
spendPlanTests =
  [ testCase "spend off" $ spendPlan (cl ModeAuto Nothing Nothing) {claudeSpend = False} (const (Just key)) @?= SpendOff
  , testCase "auto without a key variable uses the session" $ spendPlan (cl ModeAuto Nothing Nothing) env @?= SpendFromSession
  , testCase "subscription mode uses the session even with billing" $
      spendPlan (cl ModeSubscription (Just "K") (Just "user_1")) env @?= SpendFromSession
  , testCase "auto with a Console key" $
      spendPlan (cl ModeAuto (Just "K") (Just "user_1")) (envKey "sk-ant-admin01-xyz") @?= SpendFromAdmin AdminConsole "K" "user_1"
  , testCase "auto with an Enterprise key" $
      spendPlan (cl ModeAuto (Just "K") (Just "user_1")) (envKey "sk-ant-api01-xyz") @?= SpendFromAdmin AdminEnterprise "K" "user_1"
  , testCase "auto with an unrecognized key cannot decide" $
      spendPlan (cl ModeAuto (Just "K") (Just "user_1")) (envKey "something-else") @?= SpendAdminNotContactable Nothing ReasonBillingKindUndecidable
  , testCase "an explicit mode decides the kind" $
      spendPlan (cl ModeEnterprise (Just "K") (Just "user_1")) (envKey "something-else") @?= SpendFromAdmin AdminEnterprise "K" "user_1"
  , testCase "an explicit mode wins over the key prefix" $
      spendPlan (cl ModeConsole (Just "K") (Just "user_1")) (envKey "sk-ant-api01-xyz") @?= SpendFromAdmin AdminConsole "K" "user_1"
  , testCase "unset key variable" $
      spendPlan (cl ModeConsole (Just "K") (Just "user_1")) (const Nothing) @?= SpendAdminNotContactable (Just AdminConsole) (ReasonBillingKeyUnset "K")
  , testCase "empty key variable" $
      spendPlan (cl ModeAuto (Just "K") (Just "user_1")) (envKey "") @?= SpendAdminNotContactable Nothing (ReasonBillingKeyUnset "K")
  , testCase "missing user id; the key is not even looked up" $
      spendPlan (cl ModeEnterprise (Just "K") Nothing) (\_ -> error "looked up")
        @?= SpendAdminNotContactable (Just AdminEnterprise) ReasonBillingUserIdMissing
  , testCase "never a silent fallback to the session when admin billing was chosen" $
      spendPlan (cl ModeAuto (Just "K") Nothing) env @?= SpendAdminNotContactable Nothing ReasonBillingUserIdMissing
  ]
  where
    key = "sk-ant-admin01-xyz" :: Text
    env = const (Just key)
    envKey v name = if name == "K" then Just v else Nothing
    cl mode keyEnv uid =
      (cfgClaude defaultConfig) {claudeMode = mode, claudeBilling = Just (Billing keyEnv uid Nothing)}

spendViewTests :: [TestTree]
spendViewTests =
  [ testCase "informational budget for monthly USD spend without a limit" $
      spendView (Just 100) (consoleSpend 41.28) @?= SpendView (Just (41.28, BasisInformationalBudget)) (Just (BudgetView 100 (Right ())))
  , testCase "no budget, no percentage" $ spendView Nothing (consoleSpend 41.28) @?= SpendView Nothing Nothing
  , testCase "an enforced limit is the basis and the budget is not compared" $
      spendView (Just 100) (consoleSpend 41.28) {spendLimit = LimitEnforced (Money 500 usd) OriginSeatTier}
        @?= SpendView (Just (8.256, BasisEnforcedLimit)) (Just (BudgetView 100 (Left NotComparedEnforcedLimit)))
  , testCase "an enforced limit of zero has no percentage" $
      viewPercent (spendView (Just 100) (consoleSpend 1) {spendLimit = LimitEnforced (Money 0 usd) OriginUser}) @?= Nothing
  , testCase "an unknown period is not compared with the budget" $
      spendView (Just 100) (sessionSpend 12 LimitUnknown ScopePersonal)
        @?= SpendView Nothing (Just (BudgetView 100 (Left NotComparedPeriodUnknown)))
  , testCase "a non-USD spend is not compared with the budget" $
      case parseCurrency "EUR" of
        Nothing -> fail "EUR"
        Just eur ->
          spendView (Just 100) (consoleSpend 41.28) {spendAmount = Money 41.28 eur}
            @?= SpendView Nothing (Just (BudgetView 100 (Left NotComparedNotUsd)))
  , testCase "an unlimited provider limit still allows the informational budget" $
      spendView (Just 100) (consoleSpend 41.28) {spendLimit = LimitUnlimited}
        @?= SpendView (Just (41.28, BasisInformationalBudget)) (Just (BudgetView 100 (Right ())))
  , testCase "an enforced limit in another currency has no percentage" $
      case parseCurrency "EUR" of
        Nothing -> fail "EUR"
        Just eur -> viewPercent (spendView Nothing (consoleSpend 41.28) {spendLimit = LimitEnforced (Money 500 eur) OriginUser}) @?= Nothing
  ]

exitTests :: [TestTree]
exitTests =
  [ testCase "any ok provider gives 0" $ exitCodeFor [codexReport, failedReport Copilot SourceCopilotUser FailAuth ReasonNotLoggedIn] @?= 0
  , testCase "all failed gives 1" $
      exitCodeFor [failedReport Codex SourceCodexAppServer FailError ReasonTimeout, failedReport Copilot SourceCopilotUser FailAuth ReasonNotLoggedIn] @?= 1
  , testCase "no provider gives 1" $ exitCodeFor [] @?= 1
  ]
