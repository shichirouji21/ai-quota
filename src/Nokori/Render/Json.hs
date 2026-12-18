-- | JSON output, schema version 2. Every member is modeled here; no
-- provider payload passes through.
module Nokori.Render.Json
  ( renderJson
  , schemaVersion
  ) where

import Data.Maybe (mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (UTCTime)

import Nokori.Json
import Nokori.Model
import Nokori.Money (Money (..), currencyCode)
import Nokori.Render.Common (exactDecimal)
import Nokori.Select
import Nokori.Time (formatInstant)

schemaVersion :: Int
schemaVersion = 2

renderJson :: UTCTime -> [ProviderReport] -> Text
renderJson now reports =
  render
    ( JObject
        [ ("schema_version", JNumber (T.pack (show schemaVersion)))
        , ("generated_at", instant now)
        , ("providers", JObject [(providerKey (reportProvider r), provider r) | r <- reports])
        ]
    )
    <> "\n"

instant :: UTCTime -> Json
instant = JString . formatInstant

optInstant :: Maybe UTCTime -> Json
optInstant = maybe JNull instant

provider :: ProviderReport -> Json
provider r =
  JObject
    [ ("status", JString (statusKey (reportStatus r)))
    , ("reason", maybe JNull (reasonJson (reportProvider r)) (reportReason r))
    , ("plan", maybe JNull JString (reportPlan r))
    , ("sources", JArray (map source (reportSources r)))
    , ("windows", JArray (mapMaybe window metrics))
    , ("quotas", JArray (mapMaybe quota metrics))
    , ("spend", spendJson)
    , ("absent", JArray (mapMaybe absent metrics))
    , ("limit_reached", maybe JNull reached (firstJust limitReached))
    , ("credits", maybe JNull credits (firstJust creditsNote))
    ]
  where
    metrics = reportMetrics r
    notes = reportNotes r
    firstJust f = case mapMaybe f notes of
      (x : _) -> Just x
      [] -> Nothing
    limitReached = \case
      NoteLimitReached t -> Just t
      _ -> Nothing
    creditsNote = \case
      NoteCredits c -> Just c
      _ -> Nothing
    spendJson = case [(m, sp) | (m, Reported (ValueSpend sp)) <- metrics] of
      ((m, sp) : _) -> spend (reportBudget r) m sp
      [] -> JNull
    absent (m, st) = case st of
      Absent a ->
        Just
          ( JObject
              [ ("metric", JString (metricKey m))
              , ("state", JString (absenceStateKey a))
              , ("reason", JString (absenceReasonCode a))
              , ("message", JString (absenceMessage (reportProvider r) a))
              ]
          )
      Reported _ -> Nothing

reasonJson :: ProviderId -> Reason -> Json
reasonJson p why = JObject [("code", JString (reasonCode why)), ("message", JString (reasonText p why))]

source :: SourceRun -> Json
source run =
  JObject
    ( [("source", JString (sourceKey (runSource run)))]
        <> outcome
        <> cache
    )
  where
    outcome = case runOutcome run of
      Answered snap -> [("outcome", JString "answered"), ("fetched_at", instant (snapFetchedAt snap))]
      Failed _ why -> [("outcome", JString "failed"), ("reason", JString (reasonCode why))]
      Inapplicable na -> [("outcome", JString "not_applicable"), ("reason", JString (naReasonCode na))]
      NotContactable why -> [("outcome", JString "not_contactable"), ("reason", JString (reasonCode why))]
    cache = case runCache run of
      Fresh -> [("from_cache", JBool False)]
      FromCache age -> [("from_cache", JBool True), ("cache_age_seconds", JNumber (T.pack (show (max 0 (truncate age :: Integer)))))]

window :: (MetricId, MetricState) -> Maybe Json
window (m, st) = case st of
  Reported (ValueWindow w) ->
    Just
      ( JObject
          ( [ ("metric", JString (metricKey m))
            , ("name", JString (windowName w))
            , ("used_percent", number (percentValue (windowUsed w)))
            , ("remaining_percent", number (percentValue (windowRemaining w)))
            , ("reset_at", optInstant (windowResetAt w))
            , ("duration_minutes", maybe JNull (JNumber . T.pack . show) (windowMinutes w))
            ]
              <> [("within", JString (metricKey ClaudeWeekly)) | m == ClaudeFableWeekly]
          )
      )
  _ -> Nothing

quota :: (MetricId, MetricState) -> Maybe Json
quota (m, st) = case st of
  Reported (ValueQuota q) ->
    Just . JObject $
      [ ("metric", JString (metricKey m))
      , ("name", JString (quotaName q))
      , ("unit", JString (quotaUnit q))
      ]
        <> case quotaAmount q of
          QuotaUnlimited ->
            [ ("unlimited", JBool True)
            , ("used", JNull)
            , ("limit", JNull)
            , ("remaining", JNull)
            , ("used_percent", JNull)
            , ("remaining_percent", JNull)
            ]
          QuotaLimited used lim remaining remPct ->
            [ ("unlimited", JBool False)
            , ("used", maybe JNull number used)
            , ("limit", maybe JNull number lim)
            , ("remaining", maybe JNull number remaining)
            , ("used_percent", number (100 - percentValue remPct))
            , ("remaining_percent", number (percentValue remPct))
            ]
        <> [("reset_at", optInstant (quotaResetAt q))]
  _ -> Nothing

spend :: Maybe Rational -> MetricId -> Spend -> Json
spend budget m sp =
  JObject
    [ ("metric", JString (metricKey m))
    , ("source", JString (spendSourceKey (spendSource sp)))
    , ("selected_by", JString (selectedByKey (spendSelectedBy sp)))
    , ("scope", JString (scopeKey (spendScope sp)))
    , ("amount", JString (exactDecimal amount))
    , ("currency", JString (currencyCode currency))
    , ("period", maybe JNull period (spendPeriod sp))
    , ("limit", limitJson (spendLimit sp))
    , ("budget", maybe JNull budgetJson (viewBudget view))
    , ("percent_used", maybe JNull (number . fst) (viewPercent view))
    , ("percent_basis", maybe JNull (JString . percentBasisKey . snd) (viewPercent view))
    , ("data_as_of", instant (spendDataAsOf sp))
    , ("freshness", JString (freshnessKey (spendFreshness sp)))
    , ("notes", JArray [JString (spendNoteCode n) | n <- spendNotes sp])
    ]
  where
    Money amount currency = spendAmount sp
    view = spendView budget sp
    period per =
      JObject
        [ ("kind", JString (periodKindKey (periodKind per)))
        , ("start", instant (periodStart per))
        , ("end", instant (periodEnd per))
        ]
    limitJson = \case
      LimitEnforced (Money lim lc) o ->
        JObject
          [ ("state", JString "enforced")
          , ("amount", JString (exactDecimal lim))
          , ("currency", JString (currencyCode lc))
          , ("origin", JString (limitOriginKey o))
          ]
      LimitUnavailable why -> JObject [("state", JString "unavailable"), ("reason", JString (reasonCode why))]
      other -> JObject [("state", JString (limitStateKey other))]
    budgetJson (BudgetView b compared) =
      JObject
        ( [ ("amount", JString (exactDecimal b))
          , ("currency", JString "USD")
          , ("informational", JBool True)
          , ("compared", JBool (either (const False) (const True) compared))
          ]
            <> either (\why -> [("not_compared_reason", JString (notComparedKey why))]) (const []) compared
        )

reached :: ReachedType -> Json
reached t = JObject [("code", JString (reachedTypeCode t)), ("message", JString (reachedTypeMessage t))]

credits :: Credits -> Json
credits = \case
  CreditsUnlimited -> JObject [("state", JString "unlimited")]
  CreditsBalance b -> JObject [("state", JString "balance"), ("balance", JString (exactDecimal b))]
  CreditsNone -> JObject [("state", JString "none")]
  CreditsUnrecognized -> JObject [("state", JString "unrecognized")]
