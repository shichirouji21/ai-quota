-- | Exact decimal arithmetic for money and percentages. Amounts are
-- 'Rational' from parsing to display; no binary floating point touches
-- them. Rounding happens only for display, by one rule: round half to
-- even at the displayed number of decimals.
module Nokori.Money
  ( Currency
  , currencyCode
  , parseCurrency
  , usd
  , Money (..)
  , parseDecimal
  , parseBudget
  , fromMinor
  , maxExponent
  , roundHalfEven
  , formatFixed
  , formatTrimmed
  , formatMoney
  , percentOf
  ) where

import Data.Char (isAsciiUpper, isDigit)
import Data.Ratio ((%))
import Data.Text (Text)
import qualified Data.Text as T

-- | An ISO 4217 style currency code: exactly three ASCII capital letters.
newtype Currency = Currency Text
  deriving stock (Eq, Ord, Show)

currencyCode :: Currency -> Text
currencyCode (Currency c) = c

parseCurrency :: Text -> Maybe Currency
parseCurrency t
  | T.length t == 3 && T.all isAsciiUpper t = Just (Currency t)
  | otherwise = Nothing

usd :: Currency
usd = Currency "USD"

data Money = Money
  { moneyAmount :: !Rational
  , moneyCurrency :: !Currency
  }
  deriving stock (Eq, Show)

-- | A plain decimal: an optional minus sign, 1 to 30 digits, and
-- optionally a point followed by 1 to 18 digits. No exponent, no plus
-- sign, no spaces.
parseDecimal :: Text -> Maybe Rational
parseDecimal t = do
  let (neg, body) = case T.uncons t of
        Just ('-', rest) -> (True, rest)
        _ -> (False, t)
  (whole, frac) <- case T.splitOn "." body of
    [w] -> Just (w, "")
    [w, f] | not (T.null f) -> Just (w, f)
    _ -> Nothing
  if validDigits 30 whole && (T.null frac || validDigits 18 frac)
    then
      let value = digitsValue whole % 1 + digitsValue frac % (10 ^ T.length frac)
      in Just (if neg then negate value else value)
    else Nothing
  where
    validDigits limit d = not (T.null d) && T.length d <= limit && T.all isDigit d
    digitsValue d = if T.null d then 0 else read (T.unpack d) :: Integer

-- | A local budget: 1 to 12 digits, optionally a point and one or two
-- digits, greater than zero.
parseBudget :: Text -> Maybe Rational
parseBudget t = case T.splitOn "." t of
  [w] | wholeOk w -> positive (readInt w % 1)
  [w, f] | wholeOk w && fracOk f -> positive (readInt w % 1 + readInt f % (10 ^ T.length f))
  _ -> Nothing
  where
    wholeOk w = not (T.null w) && T.length w <= 12 && T.all isDigit w
    fracOk f = T.length f `elem` [1, 2] && T.all isDigit f
    readInt d = read (T.unpack d) :: Integer
    positive v = if v > 0 then Just v else Nothing

-- | The largest decimal exponent accepted for minor units.
maxExponent :: Integer
maxExponent = 18

-- | An amount given in minor units with a decimal exponent (cents have
-- exponent 2). Exponents outside 0..18 are rejected.
fromMinor :: Rational -> Integer -> Maybe Rational
fromMinor minor e
  | e < 0 || e > maxExponent = Nothing
  | otherwise = Just (minor / fromInteger (10 ^ e))

-- | The value scaled by @10^places@ and rounded half to even.
roundHalfEven :: Int -> Rational -> Integer
roundHalfEven places x =
  let scaled = x * fromInteger (10 ^ places)
      n = floor scaled :: Integer
      frac = scaled - fromInteger n
  in case compare frac (1 % 2) of
       LT -> n
       GT -> n + 1
       EQ -> if even n then n else n + 1

-- | Fixed number of decimals, rounded half to even: @formatFixed 2 12.345 == "12.34"@.
formatFixed :: Int -> Rational -> Text
formatFixed places x =
  let n = roundHalfEven places x
      sign = if n < 0 then "-" else ""
      digits = T.pack (show (abs n))
      padded = T.replicate (places + 1 - T.length digits) "0" <> digits
      (whole, frac) = T.splitAt (T.length padded - places) padded
  in sign <> whole <> (if places > 0 then "." <> frac else "")

-- | At most the given number of decimals, trailing zeros removed:
-- @formatTrimmed 2 27 == "27"@, @formatTrimmed 2 12.30 == "12.3"@.
formatTrimmed :: Int -> Rational -> Text
formatTrimmed places x =
  let fixed = formatFixed places x
  in if places > 0 && T.any (== '.') fixed
       then T.dropWhileEnd (== '.') (T.dropWhileEnd (== '0') fixed)
       else fixed

-- | Money for display: @$41.28@ for USD, @41.28 EUR@ for another currency.
formatMoney :: Money -> Text
formatMoney (Money amount currency)
  | currency == usd = (if roundHalfEven 2 amount < 0 then "-$" else "$") <> formatFixed 2 (abs amount)
  | otherwise = formatFixed 2 amount <> " " <> currencyCode currency

-- | @part@ as a percentage of @whole@; undefined unless @whole > 0@.
percentOf :: Rational -> Rational -> Maybe Rational
percentOf part whole
  | whole > 0 = Just (part * 100 / whole)
  | otherwise = Nothing
