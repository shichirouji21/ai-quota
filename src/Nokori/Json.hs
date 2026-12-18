-- | A small JSON writer with ordered object members. Output is pure ASCII:
-- every character outside printable ASCII is written as a @\\u@ escape,
-- so the bytes do not depend on the locale.
module Nokori.Json
  ( Json (..)
  , render
  , number
  ) where

import Data.Char (ord)
import Data.Text (Text)
import qualified Data.Text as T
import Numeric (showHex)

import Nokori.Money (formatTrimmed)

data Json
  = JObject [(Text, Json)]
  | JArray [Json]
  | JString Text
  | JNumber Text
  | JBool Bool
  | JNull
  deriving stock (Eq, Show)

-- | A number from an exact value, at most two decimals, rounded half to
-- even, trailing zeros removed.
number :: Rational -> Json
number = JNumber . formatTrimmed 2

-- | Pretty-printed with two-space indentation, ending without a newline.
render :: Json -> Text
render = T.concat . go 0
  where
    go :: Int -> Json -> [Text]
    go ind = \case
      JObject [] -> ["{}"]
      JArray [] -> ["[]"]
      JObject members ->
        ["{\n"]
          <> joinWith ",\n" [ [pad (ind + 1), quote k, ": "] <> go (ind + 1) v | (k, v) <- members ]
          <> ["\n", pad ind, "}"]
      JArray items ->
        ["[\n"]
          <> joinWith ",\n" [ pad (ind + 1) : go (ind + 1) v | v <- items ]
          <> ["\n", pad ind, "]"]
      JString s -> [quote s]
      JNumber n -> [n]
      JBool b -> [if b then "true" else "false"]
      JNull -> ["null"]
    pad n = T.replicate (2 * n) " "
    joinWith sep = concat . sepBy sep
    sepBy _ [] = []
    sepBy _ [x] = [x]
    sepBy sep (x : xs) = x : [sep] : sepBy sep xs

quote :: Text -> Text
quote s = "\"" <> T.concatMap esc s <> "\""
  where
    esc c = case c of
      '"' -> "\\\""
      '\\' -> "\\\\"
      '\n' -> "\\n"
      '\r' -> "\\r"
      '\t' -> "\\t"
      _
        | ord c >= 0x20 && ord c < 0x7f -> T.singleton c
        | ord c > 0xffff ->
            let v = ord c - 0x10000
            in u4 (0xd800 + v `div` 0x400) <> u4 (0xdc00 + v `mod` 0x400)
        | otherwise -> u4 (ord c)
    u4 n = let h = T.pack (showHex n "") in "\\u" <> T.replicate (4 - T.length h) "0" <> h
