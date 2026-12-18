-- | What the renderers share: the render environment, bars, numbers,
-- reset times and metric labels.
module Nokori.Render.Common
  ( RenderEnv (..)
  , useUnicode
  , progressBar
  , percentText
  , resetText
  , resetDelta
  , exactDecimal
  , countText
  , humanLabel
  , statusLabel
  , statusMoney
  , isFable
  ) where

import Data.Ratio (denominator)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (UTCTime)
import Data.Time.Zones (TZ)

import Nokori.Model
import Nokori.Money (Money (..), currencyCode, formatFixed, roundHalfEven, usd)
import Nokori.Time (formatClock, humanizeDelta)

-- | The given instant, the local zone and whether bars use Unicode blocks.
data RenderEnv = RenderEnv
  { envNow :: !UTCTime
  , envZone :: !TZ
  , envUnicode :: !Bool
  }

-- | Unicode bars on a terminal unless @TERM=dumb@; ASCII bars otherwise.
useUnicode :: Bool -> Maybe String -> Bool
useUnicode isTerminal term = isTerminal && term /= Just "dumb"

-- | A ten-cell bar for a used percentage, rounded half to even:
-- @██░░░░░░░░@ or @[##--------]@.
progressBar :: Bool -> Percent -> Text
progressBar unicode p =
  let filled = fromInteger (roundHalfEven 0 (percentValue p / 10)) :: Int
      rest = 10 - filled
  in if unicode
       then T.replicate filled "\x2588" <> T.replicate rest "\x2591"
       else "[" <> T.replicate filled "#" <> T.replicate rest "-" <> "]"

-- | A percentage with the given number of decimals.
percentText :: Int -> Percent -> Text
percentText places = formatFixed places . percentValue

-- | @HH:MM (in 2h 31m)@ in the local zone, or @?@ without a reset time.
resetText :: RenderEnv -> Maybe UTCTime -> Text
resetText env = \case
  Nothing -> "?"
  Just t -> formatClock (envZone env) t <> " (" <> humanizeDelta (envNow env) t <> ")"

resetDelta :: RenderEnv -> Maybe UTCTime -> Maybe Text
resetDelta env = fmap (humanizeDelta (envNow env))

-- | An exact decimal with at least two decimals: @41.28@, @412.80123456@.
-- A value with no finite decimal expansion is rounded to ten decimals.
exactDecimal :: Rational -> Text
exactDecimal x = case decimalPlaces (denominator x) 0 of
  Just k -> formatFixed (max 2 (fromInteger k)) x
  Nothing -> formatFixed 10 x
  where
    decimalPlaces d k
      | d == 1 = Just (k :: Integer)
      | k > 40 = Nothing
      | otherwise = case (d `mod` 2, d `mod` 5) of
          (0, 0) -> decimalPlaces (d `div` 10) (k + 1)
          (0, _) -> decimalPlaces (d `div` 2) (k + 1)
          (_, 0) -> decimalPlaces (d `div` 5) (k + 1)
          _ -> Nothing

-- | A count for display, as a whole number; @?@ when unknown.
countText :: Maybe Rational -> Text
countText = maybe "?" (formatFixed 0)

-- | The label of a metric in human and compact output.
humanLabel :: MetricId -> MetricState -> Text
humanLabel m st = case st of
  Reported (ValueWindow w) -> windowName w
  Reported (ValueQuota q) -> quotaName q
  _ -> case m of
    CodexFiveHour -> "5h"
    CodexWeekly -> "weekly"
    CopilotPremium -> "premium_interactions"
    CopilotOther s -> s
    ClaudeFiveHour -> "5h"
    ClaudeWeekly -> "weekly"
    ClaudeFableWeekly -> "weekly (Fable)"
    ClaudeOtherWeekly s -> "weekly (" <> s <> ")"
    ClaudeSpend -> "spend"

isFable :: MetricId -> Bool
isFable = (== ClaudeFableWeekly)

-- | The label of a metric in the status line. Derived metrics use their
-- slug; a slug equal to a fixed label of the same provider gets the
-- prefix @other_@.
statusLabel :: MetricId -> MetricState -> Text
statusLabel m st = case m of
  CodexFiveHour -> case windowNameOf st of
    Just "daily" -> "day"
    _ -> "5h"
  CodexWeekly -> case windowNameOf st of
    Just "monthly" -> "mo"
    _ -> "wk"
  CopilotPremium -> "premium"
  CopilotOther s -> avoid ["premium"] s
  ClaudeFiveHour -> "5h"
  ClaudeWeekly -> "wk"
  ClaudeFableWeekly -> "fable"
  ClaudeOtherWeekly s -> avoid ["5h", "wk", "fable", "spend"] s
  ClaudeSpend -> case st of
    Reported (ValueSpend sp) | spendScope sp == ScopeUnverified -> "spend?"
    _ -> "spend"
  where
    windowNameOf = \case
      Reported (ValueWindow w) -> Just (windowName w)
      _ -> Nothing
    avoid fixed s = if s `elem` fixed then "other_" <> s else s

-- | Money in the status line, without spaces: @$41.28@ or @41.28EUR@.
statusMoney :: Money -> Text
statusMoney (Money amount currency)
  | currency == usd = (if roundHalfEven 2 amount < 0 then "-$" else "$") <> formatFixed 2 (abs amount)
  | otherwise = formatFixed 2 amount <> currencyCode currency
