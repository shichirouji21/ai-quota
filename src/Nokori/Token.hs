-- | Grammars for text that comes from outside nokori: provider labels,
-- metric slugs, environment variable names and billing user ids. Text that
-- fails a grammar is never shown; a fixed label is used instead.
module Nokori.Token
  ( isLabel
  , label
  , slugify
  , slugMaxLength
  , isEnvVarName
  , isUserId
  ) where

import Data.Char (isAsciiLower, isAsciiUpper, isDigit, toLower)
import Data.Text (Text)
import qualified Data.Text as T

-- | A short display label: 1 to 32 characters of ASCII letters, digits,
-- space, @.@ and @-@, starting with a letter or digit.
isLabel :: Text -> Bool
isLabel t = case T.uncons t of
  Nothing -> False
  Just (c, _) ->
    T.length t <= 32 && isAlnum c && T.all labelChar t
  where
    labelChar ch = isAlnum ch || ch == ' ' || ch == '.' || ch == '-'

-- | The label itself when it passes 'isLabel'.
label :: Text -> Maybe Text
label t = if isLabel t then Just t else Nothing

slugMaxLength :: Int
slugMaxLength = 32

-- | The slug rule for metric names derived from provider names: ASCII
-- letters are lower-cased, digits are kept, every other character becomes
-- @_@; runs of @_@ collapse, leading and trailing @_@ are dropped, the
-- result is cut to 32 characters, and an empty result becomes @unnamed@.
slugify :: Text -> Text
slugify t =
  let mapped = T.map step t
      collapsed = T.intercalate "_" (filter (not . T.null) (T.splitOn "_" mapped))
      cut = T.dropWhileEnd (== '_') (T.take slugMaxLength collapsed)
  in if T.null cut then "unnamed" else cut
  where
    step c
      | isAsciiUpper c = toLower c
      | isAsciiLower c || isDigit c = c
      | otherwise = '_'

-- | An environment variable name: an ASCII letter or @_@, then letters,
-- digits or @_@; at most 128 characters.
isEnvVarName :: Text -> Bool
isEnvVarName t = case T.uncons t of
  Nothing -> False
  Just (c, rest) ->
    T.length t <= 128
      && (isAsciiUpper c || isAsciiLower c || c == '_')
      && T.all (\ch -> isAlnum ch || ch == '_') rest

-- | A billing user id: 1 to 64 ASCII letters, digits, @_@ or @-@.
isUserId :: Text -> Bool
isUserId t =
  not (T.null t) && T.length t <= 64 && T.all (\ch -> isAlnum ch || ch == '_' || ch == '-') t

isAlnum :: Char -> Bool
isAlnum c = isAsciiUpper c || isAsciiLower c || isDigit c
