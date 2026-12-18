-- | Shared test values: instants, zones and report builders.
module Test.Support
  ( utc
  , at
  , copenhagen
  , utcZone
  , renderEnv
  , answered
  , answeredFrom
  , failedRun
  , sourceRun
  , snapshot
  , window
  , quota
  , unlimitedQuota
  , consoleSpend
  , sessionSpend
  , codexReport
  , copilotReport
  , claudeReport
  , failedReport
  ) where

import Data.Text (Text)
import Data.Time (UTCTime (..), fromGregorian, secondsToDiffTime)
import Data.Time.Zones (TZ, utcTZ)
import Data.Time.Zones.All (TZLabel (Europe__Copenhagen), tzByLabel)

import Nokori.Config (defaultConfig)
import Nokori.Model
import Nokori.Money (Money (..), usd)
import Nokori.Render.Common (RenderEnv (..))
import Nokori.Select (assembleReport)
import Nokori.Time (calendarMonthUtc)

-- | An instant from date and time of day (UTC).
utc :: Integer -> Int -> Int -> Int -> Int -> Int -> UTCTime
utc y mo d h mi s = UTCTime (fromGregorian y mo d) (secondsToDiffTime (fromIntegral (h * 3600 + mi * 60 + s)))

-- | The instant most tests treat as "now": 2026-12-17 12:00:00 UTC.
at :: UTCTime
at = utc 2026 12 17 12 0 0

copenhagen :: TZ
copenhagen = tzByLabel Europe__Copenhagen

utcZone :: TZ
utcZone = utcTZ

renderEnv :: Bool -> RenderEnv
renderEnv = RenderEnv at utcZone

sourceRun :: SourceId -> SourceOutcome -> SourceRun
sourceRun src outcome = SourceRun src outcome Fresh Nothing

answeredFrom :: SourceId -> Snapshot -> SourceRun
answeredFrom src = sourceRun src . Answered

answered :: SourceId -> [(MetricId, MetricState)] -> SourceRun
answered src ms = answeredFrom src (snapshot ms)

failedRun :: SourceId -> FailStatus -> Reason -> SourceRun
failedRun src s r = sourceRun src (Failed s r)

snapshot :: [(MetricId, MetricState)] -> Snapshot
snapshot ms = Snapshot at ms Nothing [] 0

window :: Text -> Rational -> Maybe UTCTime -> Maybe Integer -> MetricState
window n used reset minutes = Reported (ValueWindow (Window n (mkPercent used) reset minutes))

quota :: Text -> Rational -> Rational -> Rational -> Rational -> Maybe UTCTime -> MetricState
quota n used lim remaining remPct reset =
  Reported (ValueQuota (Quota n "premium_requests" (QuotaLimited (Just used) (Just lim) (Just remaining) (mkPercent remPct)) reset))

unlimitedQuota :: Text -> MetricState
unlimitedQuota n = Reported (ValueQuota (Quota n "ai_credits" QuotaUnlimited Nothing))

-- | Console spend of the given dollars in December 2026, limit unknown,
-- data as of 10:00 UTC.
consoleSpend :: Rational -> Spend
consoleSpend dollars =
  Spend
    { spendAmount = Money dollars usd
    , spendSource = SourceConsoleCostAnalytics
    , spendSelectedBy = SelectedByConfiguredUserId
    , spendScope = ScopePersonal
    , spendPeriod = Just (calendarMonthUtc at)
    , spendLimit = LimitUnknown
    , spendDataAsOf = utc 2026 12 17 10 0 0
    , spendFreshness = FreshnessDelayed
    , spendNotes = []
    }

-- | A login's own usage credits with the given limit state and scope.
sessionSpend :: Rational -> LimitState -> Scope -> Spend
sessionSpend dollars lim scope =
  Spend
    { spendAmount = Money dollars usd
    , spendSource = SourceMemberSession
    , spendSelectedBy = SelectedByActiveLogin
    , spendScope = scope
    , spendPeriod = Nothing
    , spendLimit = lim
    , spendDataAsOf = at
    , spendFreshness = FreshnessLive
    , spendNotes = []
    }

-- | Codex with both windows.
codexReport :: ProviderReport
codexReport =
  (assembleReport defaultConfig Codex
     [ answeredFrom SourceCodexAppServer
         (snapshot
            [ (CodexFiveHour, window "5h" 27 (Just (utc 2026 12 17 16 20 0)) (Just 300))
            , (CodexWeekly, window "weekly" 59 (Just (utc 2026 12 20 12 0 0)) (Just 10080))
            ])
           { snapPlan = Just "plus" }
     ])

-- | Copilot with premium requests and an unlimited chat quota.
copilotReport :: ProviderReport
copilotReport =
  assembleReport defaultConfig Copilot
    [ answeredFrom SourceCopilotUser
        (snapshot
           [ (CopilotPremium, quota "premium_interactions" 123 1000 877 87.7 (Just (utc 2027 1 1 0 0 0)))
           , (CopilotOther "chat", unlimitedQuota "chat")
           ])
          { snapPlan = Just "business" }
    ]

-- | Claude on an Ultra login with Console spend.
claudeReport :: Maybe Rational -> ProviderReport
claudeReport budget =
  (assembleReport defaultConfig Claude
     [ answeredFrom SourceClaudeSession
         (snapshot
            [ (ClaudeFiveHour, Absent (NotApplicable NaNoFiveHourLimit))
            , (ClaudeWeekly, window "weekly" 54 (Just (utc 2026 12 19 8 0 0)) (Just 10080))
            , (ClaudeFableWeekly, window "weekly (Fable)" 12 (Just (utc 2026 12 19 8 0 0)) (Just 10080))
            ])
           { snapPlan = Just "Ultra" }
     , answered SourceClaudeConsole [(ClaudeSpend, Reported (ValueSpend (consoleSpend 41.28)))]
     ])
    { reportBudget = budget }

failedReport :: ProviderId -> SourceId -> FailStatus -> Reason -> ProviderReport
failedReport p src s r = assembleReport defaultConfig p [failedRun src s r]
