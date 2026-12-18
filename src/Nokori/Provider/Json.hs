-- | Reading provider JSON safely: numbers become exact values only within
-- bounds (an exponent like 1e1000000000 is refused, not expanded), labels
-- pass a grammar, and anything else is absent.
module Nokori.Provider.Json
  ( Obj
  , parseObject
  , field
  , pairs
  , object
  , number
  , integer
  , text
  , bool
  , isNull
  ) where

import qualified Data.Aeson as A
import qualified Data.Aeson.Key as K
import qualified Data.Aeson.KeyMap as KM
import Data.ByteString (ByteString)
import Data.Scientific (Scientific, base10Exponent, coefficient, toBoundedInteger)
import Data.Text (Text)

type Obj = KM.KeyMap A.Value

-- | A JSON object, or Nothing for anything else (including malformed bytes).
parseObject :: ByteString -> Maybe Obj
parseObject bytes = case A.decodeStrict bytes of
  Just (A.Object o) -> Just o
  _ -> Nothing

field :: Text -> Obj -> Maybe A.Value
field k = KM.lookup (K.fromText k)

-- | The members of an object, in key order.
pairs :: Obj -> [(Text, A.Value)]
pairs o = [(K.toText k, v) | (k, v) <- KM.toList o]

object :: Text -> Obj -> Maybe Obj
object k o = case field k o of
  Just (A.Object x) -> Just x
  _ -> Nothing

-- | An exact number, when its decimal exponent is within -30..30 and its
-- coefficient has at most 40 digits.
number :: A.Value -> Maybe Rational
number = \case
  A.Number s -> exact s
  _ -> Nothing

exact :: Scientific -> Maybe Rational
exact s
  | abs (base10Exponent s) > 30 = Nothing
  | abs (coefficient s) >= 10 ^ (40 :: Int) = Nothing
  | otherwise = Just (toRational s)

-- | An integer that fits in 64 bits.
integer :: A.Value -> Maybe Integer
integer = \case
  A.Number s | abs (base10Exponent s) <= 30 -> fromIntegral <$> (toBoundedInteger s :: Maybe Int)
  _ -> Nothing

text :: A.Value -> Maybe Text
text = \case
  A.String t -> Just t
  _ -> Nothing

bool :: A.Value -> Maybe Bool
bool = \case
  A.Bool b -> Just b
  _ -> Nothing

isNull :: Maybe A.Value -> Bool
isNull = \case
  Nothing -> True
  Just A.Null -> True
  _ -> False
