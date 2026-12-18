-- | Selection: which providers a run requests, which source serves Claude
-- spend, and how source outcomes become one provider report. Metric
-- selection happens here, once; every renderer prints the result.
module Nokori.Select
  ( -- * Requested providers
    SelectionError (..)
  , requestedProviders
    -- * Claude spend source
  , AdminKind (..)
  , adminKindKey
  , SpendPlan (..)
  , spendPlan
  , adminKindFromKey
    -- * Reports
  , fixedMetrics
  , servesMetric
  , assembleReport
  , overallStatus
    -- * Spend comparison
  , PercentBasis (..)
  , percentBasisKey
  , NotCompared (..)
  , notComparedKey
  , notComparedMessage
  , BudgetView (..)
  , SpendView (..)
  , spendView
  , exitCodeFor
  ) where

import Data.Maybe (listToMaybe, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T

import Nokori.Config
import Nokori.Model
import Nokori.Money (Money (..), percentOf, usd)

-- ---------------------------------------------------------------------------
-- Requested providers

newtype SelectionError = ProviderDisabled ProviderId
  deriving stock (Eq, Show)

-- | The providers enabled by configuration, restricted by @--provider@.
requestedProviders :: Config -> Maybe ProviderId -> Either SelectionError [ProviderId]
requestedProviders cfg = \case
  Nothing -> Right (enabledProviders cfg)
  Just p
    | providerEnabled cfg p -> Right [p]
    | otherwise -> Left (ProviderDisabled p)

-- ---------------------------------------------------------------------------
-- Claude spend source

data AdminKind = AdminEnterprise | AdminConsole
  deriving stock (Eq, Show)

adminKindKey :: AdminKind -> Text
adminKindKey = \case
  AdminEnterprise -> "enterprise"
  AdminConsole -> "console"

-- | Which source serves Claude spend in this run.
data SpendPlan
  = -- | Spend is not requested.
    SpendOff
  | -- | The active login's own usage-credit amount.
    SpendFromSession
  | -- | Admin billing of a kind, for the configured user, with the key
    -- read from the named variable.
    SpendFromAdmin !AdminKind !Text !Text
  | -- | Admin billing was selected but cannot be contacted. The kind is
    -- unknown when it could not be decided.
    SpendAdminNotContactable !(Maybe AdminKind) !Reason
  deriving stock (Eq, Show)

-- | A calculation over the Claude configuration and the value of the
-- configured key variable. The variable is looked up only when the user id
-- is configured, since nothing else needs it.
spendPlan :: ClaudeConfig -> (Text -> Maybe Text) -> SpendPlan
spendPlan cl lookupVar
  | not (claudeSpend cl) = SpendOff
  | otherwise = case (claudeMode cl, keyEnv) of
      (ModeSubscription, _) -> SpendFromSession
      (ModeAuto, Nothing) -> SpendFromSession
      (ModeAuto, Just var) -> admin Nothing var
      (ModeEnterprise, Just var) -> admin (Just AdminEnterprise) var
      (ModeConsole, Just var) -> admin (Just AdminConsole) var
      (ModeEnterprise, Nothing) -> SpendAdminNotContactable (Just AdminEnterprise) ReasonBillingKeyNotConfigured
      (ModeConsole, Nothing) -> SpendAdminNotContactable (Just AdminConsole) ReasonBillingKeyNotConfigured
  where
    billing = claudeBilling cl
    keyEnv = billingKeyEnv =<< billing
    userId = billingUserId =<< billing
    admin forced var = case userId of
      Nothing -> SpendAdminNotContactable forced ReasonBillingUserIdMissing
      Just uid -> case lookupVar var of
        Nothing -> SpendAdminNotContactable forced (ReasonBillingKeyUnset var)
        Just "" -> SpendAdminNotContactable forced (ReasonBillingKeyUnset var)
        Just key -> case maybe (adminKindFromKey key) Just forced of
          Nothing -> SpendAdminNotContactable Nothing ReasonBillingKindUndecidable
          Just kind -> SpendFromAdmin kind var uid

-- | The documented key prefixes: Console admin keys and Enterprise keys.
adminKindFromKey :: Text -> Maybe AdminKind
adminKindFromKey key
  | "sk-ant-admin01-" `T.isPrefixOf` key = Just AdminConsole
  | "sk-ant-api01-" `T.isPrefixOf` key = Just AdminEnterprise
  | otherwise = Nothing

-- ---------------------------------------------------------------------------
-- Reports

-- | The fixed metrics of a provider, in display order.
fixedMetrics :: ProviderId -> [MetricId]
fixedMetrics = \case
  Codex -> [CodexFiveHour, CodexWeekly]
  Copilot -> [CopilotPremium]
  Claude -> [ClaudeFiveHour, ClaudeWeekly, ClaudeFableWeekly, ClaudeSpend]

isDerived :: MetricId -> Bool
isDerived = \case
  CopilotOther _ -> True
  ClaudeOtherWeekly _ -> True
  _ -> False

-- | Whether a source is responsible for a metric. Claude spend is served
-- by the admin source when the run has one, otherwise by the session.
servesMetric :: [SourceId] -> SourceId -> MetricId -> Bool
servesMetric runSources src m = case src of
  SourceCodexAppServer -> metricProvider m == Codex
  SourceCopilotUser -> metricProvider m == Copilot
  SourceClaudeSession
    | m == ClaudeSpend -> not (any isAdmin runSources)
    | otherwise -> metricProvider m == Claude
  SourceClaudeEnterprise -> m == ClaudeSpend
  SourceClaudeConsole -> m == ClaudeSpend
  SourceClaudeAdmin -> m == ClaudeSpend
  where
    isAdmin s = s `elem` [SourceClaudeEnterprise, SourceClaudeConsole, SourceClaudeAdmin]

-- | The provider status over its sources: any answer gives @ok@; when every
-- needed source failed, @auth_error@ wins over @unavailable@ over
-- @error@; when no source could be contacted, @unavailable@ with
-- @no_source@.
overallStatus :: [SourceRun] -> (Status, Maybe Reason)
overallStatus runs
  | any (isAnswered . runOutcome) runs = (StatusOk, Nothing)
  | not (null failures) =
      let pick fs = listToMaybe [r | (s, r) <- failures, s == fs]
      in case (pick FailAuth, pick FailUnavailable, pick FailError) of
           (Just r, _, _) -> (StatusAuthError, Just r)
           (_, Just r, _) -> (StatusUnavailable, Just r)
           (_, _, Just r) -> (StatusError, Just r)
           _ -> (StatusError, Just ReasonInternal)
  | otherwise = (StatusUnavailable, Just ReasonNoSource)
  where
    failures = [(s, r) | Failed s r <- map runOutcome runs]
    isAnswered = \case
      Answered _ -> True
      _ -> False

-- | One provider's report: status by 'overallStatus', then every enabled
-- fixed metric (a value or its typed absence) and the reported derived
-- metrics whose group is enabled.
assembleReport :: Config -> ProviderId -> [SourceRun] -> ProviderReport
assembleReport cfg p runs =
  ProviderReport
    { reportProvider = p
    , reportStatus = status
    , reportReason = reason
    , reportSources = runs
    , reportPlan = listToMaybe (mapMaybe snapPlan snaps)
    , reportMetrics = fixed <> derived
    , reportNotes = concatMap snapNotes snaps
    , reportBudget = if p == Claude then billingBudget =<< claudeBilling (cfgClaude cfg) else Nothing
    , reportIgnored = sum (map snapIgnored snaps)
    }
  where
    (status, reason) = overallStatus runs
    sources = map runSource runs
    snaps = [s | Answered s <- map runOutcome runs]
    fixed =
      [ (m, stateFor m)
      | m <- fixedMetrics p
      , metricEnabled cfg m
      ]
    derived =
      [ (m, st)
      | SourceRun src (Answered snap) _ _ <- runs
      , (m, st) <- snapMetrics snap
      , isDerived m
      , metricProvider m == p
      , servesMetric sources src m
      , metricEnabled cfg m
      ]
    stateFor m = case [r | r <- runs, servesMetric sources (runSource r) m] of
      (r : _) -> case runOutcome r of
        Answered snap -> maybe (Absent (Unknown UnknownNotReported)) id (lookup m (snapMetrics snap))
        Failed _ why -> Absent (Unavailable why)
        Inapplicable na -> Absent (NotApplicable na)
        NotContactable why -> Absent (Unavailable why)
      [] -> Absent (Unavailable ReasonInternal)

-- | 0 when at least one requested provider is ok, otherwise 1.
exitCodeFor :: [ProviderReport] -> Int
exitCodeFor reports = if any ((== StatusOk) . reportStatus) reports then 0 else 1

-- ---------------------------------------------------------------------------
-- Spend comparison

data PercentBasis = BasisEnforcedLimit | BasisInformationalBudget
  deriving stock (Eq, Show)

percentBasisKey :: PercentBasis -> Text
percentBasisKey = \case
  BasisEnforcedLimit -> "enforced_limit"
  BasisInformationalBudget -> "informational_budget"

-- | Why a configured budget is not compared with the spend.
data NotCompared = NotComparedEnforcedLimit | NotComparedPeriodUnknown | NotComparedNotUsd
  deriving stock (Eq, Show)

notComparedKey :: NotCompared -> Text
notComparedKey = \case
  NotComparedEnforcedLimit -> "enforced_limit"
  NotComparedPeriodUnknown -> "period_not_calendar_month"
  NotComparedNotUsd -> "currency_not_usd"

notComparedMessage :: NotCompared -> Text
notComparedMessage = \case
  NotComparedEnforcedLimit -> "the provider enforces a limit"
  NotComparedPeriodUnknown -> "the spend's period is not a UTC calendar month"
  NotComparedNotUsd -> "the spend is not in USD"

data BudgetView = BudgetView
  { budgetAmount :: !Rational
  , budgetCompared :: !(Either NotCompared ())
  }
  deriving stock (Eq, Show)

data SpendView = SpendView
  { viewPercent :: !(Maybe (Rational, PercentBasis))
  , viewBudget :: !(Maybe BudgetView)
  }
  deriving stock (Eq, Show)

-- | The percentage of a spend and its basis. An enforced limit above zero
-- in the spend's currency is the basis; an enforced limit of zero has no
-- percentage. Otherwise a configured budget is the basis when the period
-- is a UTC calendar month and the currency is USD. The budget never
-- replaces an enforced limit.
spendView :: Maybe Rational -> Spend -> SpendView
spendView budget sp = SpendView percent budgetView
  where
    Money amount currency = spendAmount sp
    enforced = case spendLimit sp of
      LimitEnforced (Money lim lc) _ -> Just (lim, lc)
      _ -> Nothing
    monthly = case spendPeriod sp of
      Just per -> periodKind per == CalendarMonthUtc
      Nothing -> False
    budgetCheck
      | Just _ <- enforced = Left NotComparedEnforcedLimit
      | not monthly = Left NotComparedPeriodUnknown
      | currency /= usd = Left NotComparedNotUsd
      | otherwise = Right ()
    budgetView = (\b -> BudgetView b budgetCheck) <$> budget
    percent = case enforced of
      Just (lim, lc)
        | lc == currency -> (\pct -> (pct, BasisEnforcedLimit)) <$> percentOf amount lim
        | otherwise -> Nothing
      Nothing -> case (budget, budgetCheck) of
        (Just b, Right ()) -> (\pct -> (pct, BasisInformationalBudget)) <$> percentOf amount b
        _ -> Nothing
