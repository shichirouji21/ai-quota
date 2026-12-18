-- | The normalized domain model. Everything here is plain data: providers
-- produce it from their payloads, selection assembles it, renderers print
-- it. No field holds provider text unless that text passed a grammar of
-- "Nokori.Token" or belongs to a closed set.
module Nokori.Model
  ( -- * Providers and status
    ProviderId (..)
  , allProviders
  , providerKey
  , providerTitle
  , parseProviderKey
  , Status (..)
  , statusKey
  , FailStatus (..)
  , failStatus
    -- * Reasons
  , Reason (..)
  , reasonCode
  , reasonMessage
  , reasonText
  , NaReason (..)
  , naReasonCode
  , naReasonMessage
  , UnknownReason (..)
  , unknownReasonCode
  , unknownReasonMessage
  , ReachedType (..)
  , reachedTypeCode
  , reachedTypeMessage
    -- * Metrics
  , MetricId (..)
  , metricKey
  , metricProvider
  , Absence (..)
  , absenceStateKey
  , absenceReasonCode
  , absenceMessage
  , MetricState (..)
  , Value (..)
    -- * Values
  , Percent
  , mkPercent
  , percentValue
  , Window (..)
  , windowRemaining
  , Quota (..)
  , QuotaAmount (..)
  , Spend (..)
  , SpendSource (..)
  , spendSourceKey
  , spendSourceTitle
  , SelectedBy (..)
  , selectedByKey
  , Scope (..)
  , scopeKey
  , PeriodKind (..)
  , periodKindKey
  , Period (..)
  , LimitState (..)
  , limitStateKey
  , LimitOrigin (..)
  , limitOriginKey
  , Freshness (..)
  , freshnessKey
  , SpendNote (..)
  , spendNoteCode
  , spendNoteMessage
    -- * Sources
  , SourceId (..)
  , sourceKey
  , SourceOutcome (..)
  , SourceRun (..)
  , CacheUse (..)
  , Snapshot (..)
  , ProviderNote (..)
  , Credits (..)
    -- * Reports
  , ProviderReport (..)
  ) where

import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (NominalDiffTime, UTCTime)

import Nokori.Money (Money)

-- ---------------------------------------------------------------------------
-- Providers and status

data ProviderId = Codex | Copilot | Claude
  deriving stock (Eq, Ord, Show, Enum, Bounded)

-- | Every provider, in output order.
allProviders :: [ProviderId]
allProviders = [minBound .. maxBound]

providerKey :: ProviderId -> Text
providerKey = \case
  Codex -> "codex"
  Copilot -> "copilot"
  Claude -> "claude"

providerTitle :: ProviderId -> Text
providerTitle = \case
  Codex -> "Codex"
  Copilot -> "Copilot"
  Claude -> "Claude"

parseProviderKey :: Text -> Maybe ProviderId
parseProviderKey t = lookup t [(providerKey p, p) | p <- allProviders]

data Status = StatusOk | StatusAuthError | StatusUnavailable | StatusError
  deriving stock (Eq, Ord, Show)

statusKey :: Status -> Text
statusKey = \case
  StatusOk -> "ok"
  StatusAuthError -> "auth_error"
  StatusUnavailable -> "unavailable"
  StatusError -> "error"

-- | The status of a failed source.
data FailStatus = FailAuth | FailUnavailable | FailError
  deriving stock (Eq, Ord, Show)

failStatus :: FailStatus -> Status
failStatus = \case
  FailAuth -> StatusAuthError
  FailUnavailable -> StatusUnavailable
  FailError -> StatusError

-- ---------------------------------------------------------------------------
-- Reasons: a closed set of codes with nokori's own fixed messages. Numbers
-- such as an exit or HTTP status may be included; provider text never is.

data Reason
  = ReasonNotInstalled
  | ReasonStartFailed
  | ReasonNotLoggedIn
  | ReasonAuthRejected
  | ReasonCredentialExpired
  | ReasonCredentialUnavailable
  | ReasonIdentityUnknown
  | ReasonTimeout
  | ReasonProtocolError
  | ReasonRpcError
  | ReasonExitStatus !Int
  | ReasonHttpStatus !Int
  | ReasonRateLimited
  | ReasonServerError !Int
  | ReasonNetworkError
  | ReasonTlsTrustUnavailable
  | ReasonResponseTooLarge
  | ReasonAttributionMismatch
  | ReasonBillingUserIdMissing
  | ReasonBillingKeyNotConfigured
  | ReasonBillingKeyUnset !Text
  | ReasonBillingKindUndecidable
  | ReasonSpendLimitsNotSupported
  | ReasonAdminKeyRejected
  | ReasonNoSource
  | ReasonInternal
  deriving stock (Eq, Show)

reasonCode :: Reason -> Text
reasonCode = \case
  ReasonNotInstalled -> "not_installed"
  ReasonStartFailed -> "start_failed"
  ReasonNotLoggedIn -> "not_logged_in"
  ReasonAuthRejected -> "auth_rejected"
  ReasonCredentialExpired -> "credential_expired"
  ReasonCredentialUnavailable -> "credential_unavailable"
  ReasonIdentityUnknown -> "identity_unknown"
  ReasonTimeout -> "timeout"
  ReasonProtocolError -> "protocol_error"
  ReasonRpcError -> "rpc_error"
  ReasonExitStatus _ -> "exit_status"
  ReasonHttpStatus _ -> "http_status"
  ReasonRateLimited -> "rate_limited"
  ReasonServerError _ -> "server_error"
  ReasonNetworkError -> "network_error"
  ReasonTlsTrustUnavailable -> "tls_trust_unavailable"
  ReasonResponseTooLarge -> "response_too_large"
  ReasonAttributionMismatch -> "attribution_mismatch"
  ReasonBillingUserIdMissing -> "billing_user_id_missing"
  ReasonBillingKeyNotConfigured -> "billing_key_not_configured"
  ReasonBillingKeyUnset _ -> "billing_key_unset"
  ReasonBillingKindUndecidable -> "billing_kind_undecidable"
  ReasonSpendLimitsNotSupported -> "spend_limits_not_supported"
  ReasonAdminKeyRejected -> "admin_key_rejected"
  ReasonNoSource -> "no_source"
  ReasonInternal -> "internal_error"

reasonMessage :: Reason -> Text
reasonMessage = \case
  ReasonNotInstalled -> "the vendor's command-line tool is not installed"
  ReasonStartFailed -> "the vendor's command-line tool could not be started"
  ReasonNotLoggedIn -> "not logged in with the vendor's tool"
  ReasonAuthRejected -> "the vendor rejected the stored login; log in again with the vendor's tool"
  ReasonCredentialExpired -> "the stored Claude Code login has expired; open Claude Code to renew it"
  ReasonCredentialUnavailable -> "the stored login could not be read"
  ReasonIdentityUnknown -> "cannot determine the active Claude Code identity"
  ReasonTimeout -> "no answer before the deadline"
  ReasonProtocolError -> "unexpected answer from the vendor"
  ReasonRpcError -> "the vendor's tool reported an error"
  ReasonExitStatus n -> "the vendor's tool failed with exit status " <> tshow n
  ReasonHttpStatus n -> "unexpected HTTP status " <> tshow n
  ReasonRateLimited -> "rate-limited by the vendor; retried after the cache period"
  ReasonServerError n -> "vendor server error (HTTP " <> tshow n <> ")"
  ReasonNetworkError -> "network connection failed"
  ReasonTlsTrustUnavailable -> "no trusted TLS certificates found"
  ReasonResponseTooLarge -> "the vendor's answer exceeded the size limit"
  ReasonAttributionMismatch -> "the billing data was not attributed to exactly the configured user"
  ReasonBillingUserIdMissing -> "admin billing needs providers.claude.billing.user_id"
  ReasonBillingKeyNotConfigured -> "admin billing needs providers.claude.billing.admin_key_env"
  ReasonBillingKeyUnset var -> "environment variable " <> var <> " is not set"
  ReasonBillingKindUndecidable ->
    "cannot tell an Enterprise key from a Console key; set providers.claude.mode"
  ReasonAdminKeyRejected ->
    "Anthropic rejected the admin key, or it lacks the read scope (read:spend_limits for Enterprise spend limits; a Console Admin key or read:analytics for cost)"
  ReasonSpendLimitsNotSupported ->
    "this organization has no Enterprise spend limits; for a Console organization set mode = \"console\""
  ReasonNoSource ->
    "no Claude source applies: log in to Claude Code with a subscription, or configure admin billing"
  ReasonInternal -> "internal error"
  where
    tshow :: Int -> Text
    tshow = T.pack . show

-- | The fixed message for a provider's failure, naming the vendor's tool
-- where that helps.
reasonText :: ProviderId -> Reason -> Text
reasonText p r = case (p, r) of
  (Codex, ReasonNotInstalled) -> "codex is not installed or not on PATH"
  (Copilot, ReasonNotInstalled) -> "gh (GitHub CLI) is not installed or not on PATH"
  (Claude, ReasonNotInstalled) -> "claude (Claude Code) is not installed or not on PATH"
  (Codex, ReasonNotLoggedIn) -> "not logged in; run `codex login`"
  (Copilot, ReasonNotLoggedIn) -> "not logged in; run `gh auth login`"
  (Claude, ReasonNotLoggedIn) -> "not logged in; log in with Claude Code"
  (Codex, ReasonAuthRejected) -> "Codex rejected the login; run `codex login`"
  (Copilot, ReasonAuthRejected) ->
    "GitHub rejected the login or it has no Copilot access; run `gh auth login`"
  (Claude, ReasonAuthRejected) -> "Anthropic rejected the stored login; open Claude Code to renew it"
  _ -> reasonMessage r

-- | Why a metric positively does not exist for this identity.
data NaReason
  = NaNoFiveHourLimit
  | NaNotSubscriptionLogin
  | NaUsageCreditsDisabled
  | NaNoCopilotAccess
  deriving stock (Eq, Show)

naReasonCode :: NaReason -> Text
naReasonCode = \case
  NaNoFiveHourLimit -> "no_five_hour_limit"
  NaNotSubscriptionLogin -> "not_subscription_login"
  NaUsageCreditsDisabled -> "usage_credits_disabled"
  NaNoCopilotAccess -> "no_copilot_access"

naReasonMessage :: NaReason -> Text
naReasonMessage = \case
  NaNoFiveHourLimit -> "no five-hour limit reported for this Ultra login"
  NaNotSubscriptionLogin -> "the active Claude Code login is not a subscription login"
  NaUsageCreditsDisabled -> "usage credits are not enabled for this login"
  NaNoCopilotAccess -> "this GitHub account has no Copilot access"

-- | Why an answering source left a metric without a value.
data UnknownReason
  = UnknownNotReported
  | UnknownLimitReached !ReachedType
  | UnknownNoDataForPeriod
  | UnknownUnsupportedCurrency
  deriving stock (Eq, Show)

unknownReasonCode :: UnknownReason -> Text
unknownReasonCode = \case
  UnknownNotReported -> "not_reported"
  UnknownLimitReached _ -> "limit_reached"
  UnknownNoDataForPeriod -> "no_data_for_period"
  UnknownUnsupportedCurrency -> "unsupported_currency"

unknownReasonMessage :: UnknownReason -> Text
unknownReasonMessage = \case
  UnknownNotReported -> "not reported"
  UnknownLimitReached r -> "limit reached: " <> reachedTypeMessage r
  UnknownNoDataForPeriod -> "no data reported for this period yet"
  UnknownUnsupportedCurrency -> "reported in a currency nokori does not convert"

-- | Codex's limit-reached states, a closed set.
data ReachedType
  = ReachedRateLimit
  | ReachedOwnerCreditsDepleted
  | ReachedMemberCreditsDepleted
  | ReachedOwnerUsageLimit
  | ReachedMemberUsageLimit
  | ReachedUnrecognized
  deriving stock (Eq, Show)

reachedTypeCode :: ReachedType -> Text
reachedTypeCode = \case
  ReachedRateLimit -> "rate_limit_reached"
  ReachedOwnerCreditsDepleted -> "workspace_owner_credits_depleted"
  ReachedMemberCreditsDepleted -> "workspace_member_credits_depleted"
  ReachedOwnerUsageLimit -> "workspace_owner_usage_limit_reached"
  ReachedMemberUsageLimit -> "workspace_member_usage_limit_reached"
  ReachedUnrecognized -> "unrecognized"

reachedTypeMessage :: ReachedType -> Text
reachedTypeMessage = \case
  ReachedRateLimit -> "rate-limited"
  ReachedOwnerCreditsDepleted -> "workspace out of credits"
  ReachedMemberCreditsDepleted -> "workspace out of credits (ask workspace owner to refill)"
  ReachedOwnerUsageLimit -> "workspace usage limit reached"
  ReachedMemberUsageLimit -> "workspace usage limit reached"
  ReachedUnrecognized -> "unrecognized limit state"

-- ---------------------------------------------------------------------------
-- Metrics

-- | The stable identity of a metric. Derived identities carry a slug made
-- by 'Nokori.Token.slugify'.
data MetricId
  = CodexFiveHour
  | CodexWeekly
  | CopilotPremium
  | CopilotOther !Text
  | ClaudeFiveHour
  | ClaudeWeekly
  | ClaudeFableWeekly
  | ClaudeOtherWeekly !Text
  | ClaudeSpend
  deriving stock (Eq, Ord, Show)

metricKey :: MetricId -> Text
metricKey = \case
  CodexFiveHour -> "codex.five_hour"
  CodexWeekly -> "codex.weekly"
  CopilotPremium -> "copilot.premium_requests"
  CopilotOther s -> "copilot.other_quotas." <> s
  ClaudeFiveHour -> "claude.five_hour"
  ClaudeWeekly -> "claude.weekly"
  ClaudeFableWeekly -> "claude.fable_weekly"
  ClaudeOtherWeekly s -> "claude.other_weekly." <> s
  ClaudeSpend -> "claude.spend"

metricProvider :: MetricId -> ProviderId
metricProvider = \case
  CodexFiveHour -> Codex
  CodexWeekly -> Codex
  CopilotPremium -> Copilot
  CopilotOther _ -> Copilot
  ClaudeFiveHour -> Claude
  ClaudeWeekly -> Claude
  ClaudeFableWeekly -> Claude
  ClaudeOtherWeekly _ -> Claude
  ClaudeSpend -> Claude

-- | A metric that has no value carries exactly one of these.
data Absence
  = NotApplicable !NaReason
  | Unknown !UnknownReason
  | Unavailable !Reason
  deriving stock (Eq, Show)

absenceStateKey :: Absence -> Text
absenceStateKey = \case
  NotApplicable _ -> "not_applicable"
  Unknown _ -> "unknown"
  Unavailable _ -> "unavailable"

absenceReasonCode :: Absence -> Text
absenceReasonCode = \case
  NotApplicable r -> naReasonCode r
  Unknown r -> unknownReasonCode r
  Unavailable r -> reasonCode r

-- | The absence in words, for human output.
absenceMessage :: ProviderId -> Absence -> Text
absenceMessage p = \case
  NotApplicable r -> "not applicable: " <> naReasonMessage r
  Unknown r -> "unknown: " <> unknownReasonMessage r
  Unavailable r -> "unavailable: " <> reasonText p r

data MetricState = Reported !Value | Absent !Absence
  deriving stock (Eq, Show)

data Value = ValueWindow !Window | ValueQuota !Quota | ValueSpend !Spend
  deriving stock (Eq, Show)

-- ---------------------------------------------------------------------------
-- Values

-- | A percentage, clamped to 0..100 when made.
newtype Percent = Percent Rational
  deriving stock (Eq, Ord, Show)

mkPercent :: Rational -> Percent
mkPercent = Percent . max 0 . min 100

percentValue :: Percent -> Rational
percentValue (Percent p) = p

-- | A usage window: the used share of an allowance that resets.
data Window = Window
  { windowName :: !Text
  , windowUsed :: !Percent
  , windowResetAt :: !(Maybe UTCTime)
  , windowMinutes :: !(Maybe Integer)
  }
  deriving stock (Eq, Show)

windowRemaining :: Window -> Percent
windowRemaining w = mkPercent (100 - percentValue (windowUsed w))

-- | A counted quota such as Copilot premium requests.
data Quota = Quota
  { quotaName :: !Text
  , quotaUnit :: !Text
  , quotaAmount :: !QuotaAmount
  , quotaResetAt :: !(Maybe UTCTime)
  }
  deriving stock (Eq, Show)

data QuotaAmount
  = QuotaLimited
      { quotaUsed :: !(Maybe Rational)
      , quotaLimit :: !(Maybe Rational)
      , quotaRemaining :: !(Maybe Rational)
      , quotaRemainingPercent :: !Percent
      }
  | QuotaUnlimited
  deriving stock (Eq, Show)

-- | One person's spend.
data Spend = Spend
  { spendAmount :: !Money
  , spendSource :: !SpendSource
  , spendSelectedBy :: !SelectedBy
  , spendScope :: !Scope
  , spendPeriod :: !(Maybe Period)
  , spendLimit :: !LimitState
  , spendDataAsOf :: !UTCTime
  , spendFreshness :: !Freshness
  , spendNotes :: ![SpendNote]
  }
  deriving stock (Eq, Show)

data SpendSource = SourceMemberSession | SourceEnterpriseSpendLimits | SourceConsoleCostAnalytics
  deriving stock (Eq, Show)

spendSourceKey :: SpendSource -> Text
spendSourceKey = \case
  SourceMemberSession -> "member_session"
  SourceEnterpriseSpendLimits -> "enterprise_spend_limits"
  SourceConsoleCostAnalytics -> "console_cost_analytics"

spendSourceTitle :: SpendSource -> Text
spendSourceTitle = \case
  SourceMemberSession -> "Claude Code login"
  SourceEnterpriseSpendLimits -> "Enterprise spend limits"
  SourceConsoleCostAnalytics -> "Console cost analytics"

data SelectedBy = SelectedByActiveLogin | SelectedByConfiguredUserId
  deriving stock (Eq, Show)

selectedByKey :: SelectedBy -> Text
selectedByKey = \case
  SelectedByActiveLogin -> "active_login"
  SelectedByConfiguredUserId -> "configured_user_id"

data Scope = ScopePersonal | ScopeUnverified
  deriving stock (Eq, Show)

scopeKey :: Scope -> Text
scopeKey = \case
  ScopePersonal -> "personal"
  ScopeUnverified -> "unverified"

data PeriodKind = CalendarMonthUtc
  deriving stock (Eq, Show)

periodKindKey :: PeriodKind -> Text
periodKindKey CalendarMonthUtc = "calendar_month_utc"

-- | A billing period: start inclusive, end exclusive.
data Period = Period
  { periodKind :: !PeriodKind
  , periodStart :: !UTCTime
  , periodEnd :: !UTCTime
  }
  deriving stock (Eq, Show)

-- | The provider's own limit on the spend.
data LimitState
  = LimitEnforced !Money !LimitOrigin
  | LimitUnlimited
  | LimitNotApplicable
  | LimitUnknown
  | LimitUnavailable !Reason
  deriving stock (Eq, Show)

limitStateKey :: LimitState -> Text
limitStateKey = \case
  LimitEnforced _ _ -> "enforced"
  LimitUnlimited -> "unlimited"
  LimitNotApplicable -> "not_applicable"
  LimitUnknown -> "unknown"
  LimitUnavailable _ -> "unavailable"

-- | Where an enforced limit comes from.
data LimitOrigin
  = OriginLogin
  | OriginUser
  | OriginSeatTier
  | OriginGroup
  | OriginOrganization
  | OriginUnrecognized
  deriving stock (Eq, Show)

limitOriginKey :: LimitOrigin -> Text
limitOriginKey = \case
  OriginLogin -> "login"
  OriginUser -> "user"
  OriginSeatTier -> "seat_tier"
  OriginGroup -> "group"
  OriginOrganization -> "organization"
  OriginUnrecognized -> "unrecognized"

data Freshness = FreshnessLive | FreshnessDelayed
  deriving stock (Eq, Show)

freshnessKey :: Freshness -> Text
freshnessKey = \case
  FreshnessLive -> "live"
  FreshnessDelayed -> "delayed"

data SpendNote = NoteZeroMayBeUnavailable | NoteLimitAutoRaised
  deriving stock (Eq, Show)

spendNoteCode :: SpendNote -> Text
spendNoteCode = \case
  NoteZeroMayBeUnavailable -> "zero_may_be_unavailable"
  NoteLimitAutoRaised -> "limit_auto_raised"

spendNoteMessage :: SpendNote -> Text
spendNoteMessage = \case
  NoteZeroMayBeUnavailable -> "the provider may report zero while the reading is temporarily unavailable"
  NoteLimitAutoRaised -> "the limit was raised automatically and will be reverted later"

-- ---------------------------------------------------------------------------
-- Sources

data SourceId
  = SourceCodexAppServer
  | SourceCopilotUser
  | SourceClaudeSession
  | SourceClaudeEnterprise
  | SourceClaudeConsole
  | SourceClaudeAdmin
  deriving stock (Eq, Ord, Show)

sourceKey :: SourceId -> Text
sourceKey = \case
  SourceCodexAppServer -> "codex_app_server"
  SourceCopilotUser -> "copilot_user"
  SourceClaudeSession -> "claude_session"
  SourceClaudeEnterprise -> "enterprise_spend_limits"
  SourceClaudeConsole -> "console_cost_analytics"
  SourceClaudeAdmin -> "admin_billing"

-- | What one source produced in this run.
data SourceOutcome
  = -- | The source answered.
    Answered !Snapshot
  | -- | The source was needed and failed.
    Failed !FailStatus !Reason
  | -- | The source positively does not apply to this identity.
    Inapplicable !NaReason
  | -- | The source cannot be contacted until something is configured.
    NotContactable !Reason
  deriving stock (Eq, Show)

-- | Whether an answer came from nokori's cache, and its age.
data CacheUse = Fresh | FromCache !NominalDiffTime
  deriving stock (Eq, Show)

data SourceRun = SourceRun
  { runSource :: !SourceId
  , runOutcome :: !SourceOutcome
  , runCache :: !CacheUse
  , runElapsed :: !(Maybe NominalDiffTime)
  }
  deriving stock (Eq, Show)

-- | A source's normalized answer: what is stored in the cache.
data Snapshot = Snapshot
  { snapFetchedAt :: !UTCTime
  , snapMetrics :: ![(MetricId, MetricState)]
  , snapPlan :: !(Maybe Text)
  , snapNotes :: ![ProviderNote]
  , snapIgnored :: !Int
  }
  deriving stock (Eq, Show)

-- | Provider facts shown beside the metrics.
data ProviderNote
  = NoteLimitReached !ReachedType
  | NoteCredits !Credits
  deriving stock (Eq, Show)

data Credits = CreditsUnlimited | CreditsBalance !Rational | CreditsNone | CreditsUnrecognized
  deriving stock (Eq, Show)

-- ---------------------------------------------------------------------------
-- Reports

-- | One provider, ready to render: status, sources and the selected
-- metrics in display order. Renderers show exactly these metrics.
data ProviderReport = ProviderReport
  { reportProvider :: !ProviderId
  , reportStatus :: !Status
  , reportReason :: !(Maybe Reason)
  , reportSources :: ![SourceRun]
  , reportPlan :: !(Maybe Text)
  , reportMetrics :: ![(MetricId, MetricState)]
  , reportNotes :: ![ProviderNote]
  , reportBudget :: !(Maybe Rational)
  , reportIgnored :: !Int
  }
  deriving stock (Eq, Show)
