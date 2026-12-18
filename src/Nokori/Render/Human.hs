-- | Human output: the default sectioned view and the compact one-line-per-
-- provider view. Both print exactly the metrics of each report.
module Nokori.Render.Human
  ( renderHuman
  , renderCompact
  , scopeCaveat
  ) where

import Data.List (minimumBy)
import Data.Maybe (catMaybes, mapMaybe)
import Data.Ord (comparing)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (diffUTCTime, utctDay)

import Nokori.Model
import Nokori.Money (Money (..), formatFixed, formatMoney)
import Nokori.Render.Common
import Nokori.Select
import Nokori.Time (formatClock, formatDate, humanizeAgo)

-- | The words every human format uses for a spend whose personal scope is
-- not verified.
scopeCaveat :: Text
scopeCaveat = "usage credits reported for this login; personal scope not verified"

-- ---------------------------------------------------------------------------
-- Default view

renderHuman :: RenderEnv -> [ProviderReport] -> Text
renderHuman env reports =
  T.unlines (["NOKORI METER", ""] <> joinBlank (map (section env) reports))
  where
    joinBlank [] = []
    joinBlank [x] = x
    joinBlank (x : xs) = x <> [""] <> joinBlank xs

section :: RenderEnv -> ProviderReport -> [Text]
section env r =
  providerTitle (reportProvider r) : case reportStatus r of
    StatusOk -> body
    st -> ["  " <> statusKey st <> ": " <> failureText r]
  where
    p = reportProvider r
    -- unlimited quotas are listed in JSON only
    metricRows = [(humanLabel m st, m, st) | (m, st) <- reportMetrics r, not (unlimited st)]
    unlimited = \case
      Reported (ValueQuota q) -> quotaAmount q == QuotaUnlimited
      _ -> False
    extraRows =
      maybe [] (\pl -> [("plan", pl)]) (reportPlan r)
        <> mapMaybe noteRow (reportNotes r)
    -- the previous layout: labels padded to 8 columns; longer labels get one space
    width = max 8 (maximum (0 : map (\(l, _, _) -> T.length l) metricRows <> map (T.length . fst) extraRows) + 1)
    padTo l = l <> T.replicate (width - T.length l) " "
    indent = T.replicate (2 + width) " "
    body =
      concatMap (\(l, m, st) -> metricLines env p (padTo l) indent m st (reportBudget r)) metricRows
        <> ["  " <> padTo l <> v | (l, v) <- extraRows]
    noteRow = \case
      NoteLimitReached t -> Just ("limit", "limit reached: " <> reachedTypeMessage t)
      NoteCredits c -> case c of
        CreditsUnlimited -> Just ("credits", "unlimited")
        CreditsBalance b -> Just ("credits", exactDecimal b)
        CreditsNone -> Nothing
        CreditsUnrecognized -> Just ("credits", "unrecognized")

failureText :: ProviderReport -> Text
failureText r = case reportReason r of
  Just why -> reasonText (reportProvider r) why <> " [" <> reasonCode why <> "]"
  Nothing -> "no reason reported"

metricLines :: RenderEnv -> ProviderId -> Text -> Text -> MetricId -> MetricState -> Maybe Rational -> [Text]
metricLines env p label indent m st budget = case st of
  Absent a -> ["  " <> label <> absenceMessage p a]
  Reported (ValueWindow w) ->
    ("  " <> label <> progressBar (envUnicode env) (windowUsed w) <> "  "
       <> leftPad 5 (percentText 1 (windowUsed w)) <> "% used  reset " <> resetText env (windowResetAt w))
      : [indent <> "a limit inside the weekly allowance, not in addition to it" | isFable m]
  Reported (ValueQuota q) -> case quotaAmount q of
    QuotaUnlimited -> []
    QuotaLimited used lim _ remPct ->
      let usedPct = mkPercent (100 - percentValue remPct)
          reset = case quotaResetAt q of
            Nothing -> ""
            Just _ -> "  reset " <> resetText env (quotaResetAt q)
      in [ "  " <> label <> progressBar (envUnicode env) usedPct <> "  "
             <> leftPad 5 (percentText 1 usedPct) <> "% used  "
             <> countText used <> " / " <> countText lim <> reset
         ]
  Reported (ValueSpend sp) -> spendLines env label indent sp budget

leftPad :: Int -> Text -> Text
leftPad n t = T.replicate (n - T.length t) " " <> t

spendLines :: RenderEnv -> Text -> Text -> Spend -> Maybe Rational -> [Text]
spendLines env label indent sp budget =
  ("  " <> label <> headline)
    : map (indent <>) (catMaybes [limitLine, budgetLine, Just periodLine, Just sourceLine, caveatLine] <> noteLines)
  where
    view = spendView budget sp
    amount = formatMoney (spendAmount sp)
    currency = moneyCurrency (spendAmount sp)
    budgetMoney b = formatMoney (Money b currency)
    headline = case viewPercent view of
      Just (pct, basis) ->
        let pp = mkPercent pct
        in progressBar (envUnicode env) pp <> "  " <> leftPad 5 (formatFixed 1 pct) <> "% used  " <> amount <> " of "
             <> case basis of
                  BasisEnforcedLimit -> limitAmount <> " limit"
                  BasisInformationalBudget ->
                    maybe "?" budgetMoney budget <> " budget (informational, not enforced)"
      Nothing -> amount <> " used"
    limitAmount = case spendLimit sp of
      LimitEnforced lim _ -> formatMoney lim
      _ -> "?"
    limitLine = case (viewPercent view, spendLimit sp) of
      (Just (_, BasisEnforcedLimit), LimitEnforced _ o) -> Just ("limit   enforced (" <> originWords o <> ")")
      (_, LimitEnforced lim o)
        | moneyAmount lim == 0 ->
            Just ("limit   " <> formatMoney lim <> " enforced (" <> originWords o <> "): nothing beyond included usage")
        | otherwise -> Just ("limit   " <> formatMoney lim <> " enforced (" <> originWords o <> ")")
      (_, LimitUnlimited) -> Just "limit   unlimited"
      (_, LimitNotApplicable) -> Just "limit   not applicable"
      (_, LimitUnknown) -> Just "limit   unknown"
      (_, LimitUnavailable why) -> Just ("limit   unavailable: " <> reasonMessage why)
    budgetLine = case viewBudget view of
      Just (BudgetView b (Left why)) ->
        Just ("budget  " <> budgetMoney b <> " informational, not compared: " <> notComparedMessage why)
      _ -> Nothing
    periodLine = case spendPeriod sp of
      Just per ->
        "period  " <> formatDate (utctDay (periodStart per)) <> " to " <> formatDate (utctDay (periodEnd per))
          <> " (calendar month, UTC)"
      Nothing -> "period  not reported by this source"
    sourceLine =
      "source  " <> spendSourceTitle (spendSource sp) <> selectedWords (spendSelectedBy sp) <> ", "
        <> freshnessWords (spendFreshness sp) <> " as of " <> formatClock (envZone env) (spendDataAsOf sp)
        <> " (" <> humanizeAgo (diffUTCTime (envNow env) (spendDataAsOf sp)) <> ")"
    caveatLine = if spendScope sp == ScopeUnverified then Just ("scope   " <> scopeCaveat) else Nothing
    noteLines = ["note    " <> spendNoteMessage n | n <- spendNotes sp]
    selectedWords = \case
      SelectedByActiveLogin -> ""
      SelectedByConfiguredUserId -> " for the configured user id"
    freshnessWords = \case
      FreshnessLive -> "live data"
      FreshnessDelayed -> "delayed data"

originWords :: LimitOrigin -> Text
originWords = \case
  OriginLogin -> "for this login"
  OriginUser -> "set for this user"
  OriginSeatTier -> "from the seat tier"
  OriginGroup -> "from a group"
  OriginOrganization -> "organization default"
  OriginUnrecognized -> "origin not recognized"

-- ---------------------------------------------------------------------------
-- Compact view

renderCompact :: RenderEnv -> [ProviderReport] -> Text
renderCompact env reports = T.unlines (map (compactLine env) reports)

compactLine :: RenderEnv -> ProviderReport -> Text
compactLine env r = label <> " " <> case reportStatus r of
  StatusOk
    | null items -> "no data"
    | otherwise -> T.intercalate " \x00b7 " items <> resetSuffix
  st -> statusKey st <> " (" <> maybe "no reason reported" (reasonText p) (reportReason r) <> ")"
  where
    p = reportProvider r
    label = providerKey p <> T.replicate (8 - T.length (providerKey p)) " "
    items = mapMaybe (compactItem (reportBudget r)) (reportMetrics r)
    windows = [w | (_, Reported (ValueWindow w)) <- reportMetrics r]
    resetSuffix = case windows of
      [] -> ""
      ws ->
        let tightest = minimumBy (comparing (maybe (10 ^ (9 :: Int)) zeroAsMax . windowMinutes)) ws
        in maybe "" (", " <>) (resetDelta env (windowResetAt tightest))
    zeroAsMax n = if n == 0 then 10 ^ (9 :: Int) else n

compactItem :: Maybe Rational -> (MetricId, MetricState) -> Maybe Text
compactItem budget (m, st) = case st of
  Absent a -> Just (humanLabel m st <> " " <> compactAbsence a)
  Reported (ValueWindow w) -> Just (windowName w <> " " <> percentText 0 (windowUsed w) <> "%")
  Reported (ValueQuota q) -> case quotaAmount q of
    QuotaUnlimited -> Nothing
    QuotaLimited used lim _ remPct ->
      Just
        ( quotaName q <> " " <> countText used <> "/" <> countText lim <> " ("
            <> percentText 0 (mkPercent (100 - percentValue remPct)) <> "% used)"
        )
  Reported (ValueSpend sp) -> Just (compactSpend budget sp)

compactAbsence :: Absence -> Text
compactAbsence = \case
  NotApplicable _ -> "n/a"
  Unknown (UnknownLimitReached _) -> "limit reached"
  Unknown _ -> "unknown"
  Unavailable _ -> "unavailable"

compactSpend :: Maybe Rational -> Spend -> Text
compactSpend budget sp =
  "spend " <> amount <> limitPart <> " (" <> T.intercalate "; " (detail <> caveat) <> ")"
  where
    view = spendView budget sp
    amount = formatMoney (spendAmount sp)
    currency = moneyCurrency (spendAmount sp)
    limitPart = case (spendLimit sp, viewPercent view) of
      (LimitEnforced lim _, _) -> "/" <> formatMoney lim
      (_, Just (_, BasisInformationalBudget)) -> "/~" <> maybe "?" (\b -> formatMoney (Money b currency)) budget
      _ -> ""
    detail = case viewPercent view of
      Just (pct, BasisEnforcedLimit) -> [formatFixed 1 pct <> "% used"]
      Just (pct, BasisInformationalBudget) -> [formatFixed 1 pct <> "% of informational budget"]
      Nothing -> case spendLimit sp of
        LimitEnforced _ _ -> ["enforced limit"]
        LimitUnlimited -> ["unlimited"]
        LimitNotApplicable -> ["no limit applies"]
        LimitUnknown -> ["limit unknown"]
        LimitUnavailable _ -> ["limit unavailable"]
    caveat = [scopeCaveat | spendScope sp == ScopeUnverified]
