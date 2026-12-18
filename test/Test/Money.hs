module Test.Money (tests) where

import Data.Ratio ((%))
import qualified Data.Text as T
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Test.Tasty.QuickCheck (Positive (..), testProperty, (===))

import Nokori.Money

tests :: TestTree
tests =
  testGroup
    "money"
    [ testGroup
        "parseDecimal"
        [ testCase "integer" $ parseDecimal "41280" @?= Just 41280
        , testCase "six decimals of cents are exact" $ parseDecimal "41280.000001" @?= Just (41280000001 % 1000000)
        , testCase "negative" $ parseDecimal "-1.5" @?= Just (-3 % 2)
        , testCase "rejects an exponent" $ parseDecimal "1e5" @?= Nothing
        , testCase "rejects a plus sign" $ parseDecimal "+1" @?= Nothing
        , testCase "rejects surrounding space" $ parseDecimal " 1" @?= Nothing
        , testCase "rejects a trailing point" $ parseDecimal "1." @?= Nothing
        , testCase "rejects a leading point" $ parseDecimal ".5" @?= Nothing
        , testCase "rejects two signs" $ parseDecimal "--1" @?= Nothing
        , testCase "rejects NaN" $ parseDecimal "NaN" @?= Nothing
        , testCase "rejects Infinity" $ parseDecimal "Infinity" @?= Nothing
        , testCase "rejects empty" $ parseDecimal "" @?= Nothing
        , testCase "rejects non-ASCII digits" $ parseDecimal "\x0661\x0662" @?= Nothing
        , testCase "rejects more than 30 integer digits" $ parseDecimal (T.replicate 31 "9") @?= Nothing
        , testCase "rejects more than 18 decimals" $ parseDecimal ("0." <> T.replicate 19 "1") @?= Nothing
        , testProperty "reads back what formatFixed 6 writes" $ \n ->
            let x = fromInteger n / 1000000 :: Rational
            in parseDecimal (formatFixed 6 x) === Just x
        ]
    , testGroup
        "parseBudget"
        [ testCase "two decimals" $ parseBudget "100.00" @?= Just 100
        , testCase "one decimal" $ parseBudget "99.5" @?= Just (199 % 2)
        , testCase "whole number" $ parseBudget "100" @?= Just 100
        , testCase "smallest positive" $ parseBudget "0.01" @?= Just (1 % 100)
        , testCase "rejects zero" $ parseBudget "0.00" @?= Nothing
        , testCase "rejects three decimals" $ parseBudget "1.005" @?= Nothing
        , testCase "rejects negative" $ parseBudget "-5" @?= Nothing
        , testCase "rejects a currency sign" $ parseBudget "$100" @?= Nothing
        , testCase "rejects an exponent" $ parseBudget "1e2" @?= Nothing
        , testCase "rejects 13 integer digits" $ parseBudget "1000000000000" @?= Nothing
        , testCase "rejects empty" $ parseBudget "" @?= Nothing
        ]
    , testGroup
        "rounding and formatting"
        [ testCase "half to even, down" $ formatFixed 2 (12345 % 1000) @?= "12.34"
        , testCase "half to even, up" $ formatFixed 2 (12355 % 1000) @?= "12.36"
        , testCase "above half rounds up" $ formatFixed 2 (123451 % 10000) @?= "12.35"
        , testCase "negative half to even" $ formatFixed 2 (-12345 % 1000) @?= "-12.34"
        , testCase "small values keep a leading zero" $ formatFixed 2 (5 % 1000) @?= "0.00"
        , testCase "one decimal" $ formatFixed 1 (4128 % 100) @?= "41.3"
        , testCase "no decimals" $ formatFixed 0 (275 % 10) @?= "28"
        , testCase "trimmed" $ map (formatTrimmed 2) [27, 123 % 10, 4128 % 100, 1 % 3] @?= ["27", "12.3", "41.28", "0.33"]
        , testCase "USD" $ formatMoney (Money (4128 % 100) usd) @?= "$41.28"
        , testCase "negative USD" $ formatMoney (Money (-1) usd) @?= "-$1.00"
        , testCase "other currency" $ fmap (\c -> formatMoney (Money 5 c)) (parseCurrency "EUR") @?= Just "5.00 EUR"
        , testCase "currency codes" $ map parseCurrency ["usd", "US", "USDX", ""] @?= [Nothing, Nothing, Nothing, Nothing]
        ]
    , testGroup
        "minor units"
        [ testCase "cents" $ fromMinor 1234 2 @?= Just (1234 % 100)
        , testCase "fractional minor units stay exact" $ fromMinor (12345 % 10) 2 @?= Just (12345 % 1000)
        , testCase "negative exponent rejected" $ fromMinor 1 (-1) @?= Nothing
        , testCase "huge exponent rejected" $ fromMinor 1 19 @?= Nothing
        , testProperty "summing cent amounts is exact" $ \xs ->
            let cents = map (\(Positive n) -> n) xs :: [Integer]
            in sum (map (\c -> fromInteger c / 100) cents) === (fromInteger (sum cents) / 100 :: Rational)
        ]
    , testGroup
        "percentages"
        [ testCase "part of a whole" $ percentOf 41 100 @?= Just 41
        , testCase "zero whole has no percentage" $ percentOf 41 0 @?= Nothing
        , testCase "negative whole has no percentage" $ percentOf 41 (-1) @?= Nothing
        ]
    ]
