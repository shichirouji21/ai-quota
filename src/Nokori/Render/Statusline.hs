-- | The status line: one line of ASCII in which every cell names its
-- provider and every value names its metric, so that removing a provider
-- or a metric never changes the meaning of what remains.
--
-- > codex 5h:27% wk:59% | copilot premium:12% | claude wk:54% fable:12% spend:$41.28/~$100.00
module Nokori.Render.Statusline
  ( renderStatusline
  ) where

import Data.Char (isAscii, isControl)
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T

import Nokori.Model
import Nokori.Money (Money (..))
import Nokori.Render.Common
import Nokori.Select

renderStatusline :: [ProviderReport] -> Text
renderStatusline reports = T.filter safe (T.intercalate " | " (map cell reports)) <> "\n"
  where
    safe c = isAscii c && not (isControl c)

cell :: ProviderReport -> Text
cell r = T.unwords (providerKey (reportProvider r) : rest)
  where
    rest = case reportStatus r of
      StatusOk -> mapMaybe (item (reportBudget r)) (reportMetrics r)
      StatusAuthError -> ["auth"]
      StatusUnavailable -> ["unavail"]
      StatusError -> ["err"]

item :: Maybe Rational -> (MetricId, MetricState) -> Maybe Text
item budget (m, st) = (\v -> statusLabel m st <> ":" <> v) <$> value
  where
    value = case st of
      Absent (NotApplicable _) -> Just "n/a"
      Absent (Unknown (UnknownLimitReached _)) -> Just "!!"
      Absent _ -> Just "-"
      Reported (ValueWindow w) -> Just (percentText 0 (windowUsed w) <> "%")
      Reported (ValueQuota q) -> case quotaAmount q of
        QuotaUnlimited -> Nothing
        QuotaLimited _ _ _ remPct -> Just (percentText 0 (mkPercent (100 - percentValue remPct)) <> "%")
      Reported (ValueSpend sp) -> Just (spendValue budget sp)

spendValue :: Maybe Rational -> Spend -> Text
spendValue budget sp = statusMoney (spendAmount sp) <> suffix
  where
    view = spendView budget sp
    currency = moneyCurrency (spendAmount sp)
    suffix = case spendLimit sp of
      LimitEnforced lim _ -> "/" <> statusMoney lim
      LimitUnlimited -> "/unl"
      _ -> case (viewPercent view, budget) of
        (Just (_, BasisInformationalBudget), Just b) -> "/~" <> statusMoney (Money b currency)
        _ -> ""
