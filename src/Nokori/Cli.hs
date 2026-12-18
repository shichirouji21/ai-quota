-- | Command-line arguments: a pure parse into a command or a usage error.
-- Error messages quote an argument only when it is a short, plain option
-- name or provider name, so that a pasted secret is never echoed.
module Nokori.Cli
  ( Format (..)
  , Options (..)
  , Command (..)
  , UsageError (..)
  , parseArgs
  , usageErrorText
  , helpText
  ) where

import Data.Char (isAsciiLower)
import Data.Text (Text)
import qualified Data.Text as T

import Nokori.Model (ProviderId, parseProviderKey)

data Format = FormatHuman | FormatCompact | FormatJson | FormatStatusline
  deriving stock (Eq, Show)

data Options = Options
  { optFormat :: !Format
  , optProvider :: !(Maybe ProviderId)
  , optNoCache :: !Bool
  , optDebug :: !Bool
  }
  deriving stock (Eq, Show)

data Command = ShowHelp | ShowVersion | Run !Options
  deriving stock (Eq, Show)

data UsageError
  = UnknownOption !(Maybe Text)
  | UnexpectedArgument !Int
  | MissingProvider
  | InvalidProvider !(Maybe Text)
  deriving stock (Eq, Show)

data Flags = Flags
  { fJson :: !Bool
  , fStatusline :: !Bool
  , fCompact :: !Bool
  , fProvider :: !(Maybe ProviderId)
  , fNoCache :: !Bool
  , fDebug :: !Bool
  }

-- | @--help@ (or @-h@) anywhere wins, then @--version@; otherwise the
-- first invalid argument is the error. @--json@ wins over
-- @--statusline@, which wins over human output; @--compact@ changes only
-- human output. A repeated @--provider@: the last one counts.
parseArgs :: [Text] -> Either UsageError Command
parseArgs args
  | any (`elem` ["--help", "-h"]) args = Right ShowHelp
  | "--version" `elem` args = Right ShowVersion
  | otherwise = Run . toOptions <$> go (1 :: Int) args (Flags False False False Nothing False False)
  where
    go _ [] fl = Right fl
    go i (a : rest) fl = case a of
      "--json" -> go (i + 1) rest fl {fJson = True}
      "--statusline" -> go (i + 1) rest fl {fStatusline = True}
      "--compact" -> go (i + 1) rest fl {fCompact = True}
      "--no-cache" -> go (i + 1) rest fl {fNoCache = True}
      "--debug" -> go (i + 1) rest fl {fDebug = True}
      "--provider" -> case rest of
        (v : rest') -> provider v >>= \p -> go (i + 2) rest' fl {fProvider = Just p}
        [] -> Left MissingProvider
      _
        | Just v <- T.stripPrefix "--provider=" a -> provider v >>= \p -> go (i + 1) rest fl {fProvider = Just p}
        | "-" `T.isPrefixOf` a && a /= "-" -> Left (UnknownOption (plainOption a))
        | otherwise -> Left (UnexpectedArgument i)
    provider v = maybe (Left (InvalidProvider (plainWord v))) Right (parseProviderKey v)
    toOptions fl =
      Options
        { optFormat =
            if fJson fl
              then FormatJson
              else
                if fStatusline fl
                  then FormatStatusline
                  else if fCompact fl then FormatCompact else FormatHuman
        , optProvider = fProvider fl
        , optNoCache = fNoCache fl
        , optDebug = fDebug fl
        }

plainOption :: Text -> Maybe Text
plainOption a = case T.stripPrefix "--" a of
  Just body
    | not (T.null body) && T.length body <= 30 && T.all (\c -> isAsciiLower c || c == '-') body -> Just a
  _ -> Nothing

plainWord :: Text -> Maybe Text
plainWord v
  | not (T.null v) && T.length v <= 16 && T.all isAsciiLower v = Just v
  | otherwise = Nothing

usageErrorText :: UsageError -> Text
usageErrorText = \case
  UnknownOption (Just o) -> "unknown option " <> o
  UnknownOption Nothing -> "unknown option"
  UnexpectedArgument i -> "unexpected argument at position " <> T.pack (show i)
  MissingProvider -> "--provider needs a value: codex, copilot or claude"
  InvalidProvider (Just v) -> "unknown provider " <> v <> "; expected codex, copilot or claude"
  InvalidProvider Nothing -> "unknown provider; expected codex, copilot or claude"

helpText :: Text
helpText =
  T.unlines
    [ "Usage: nokori [OPTIONS]"
    , ""
    , "Nokori Meter: remaining AI quota and personal spend for Codex,"
    , "GitHub Copilot and Claude, read from the vendors' own logins."
    , ""
    , "Options:"
    , "  --json              JSON output (schema_version 2)"
    , "  --statusline        one self-describing line for status bars and scripts"
    , "  --compact           one line per provider (human output)"
    , "  --provider NAME     only this provider: codex, copilot or claude"
    , "  --no-cache          neither read nor write the cache"
    , "  --debug             per-provider status, reason codes, cache use and"
    , "                      timing on stderr"
    , "  --version           print the version"
    , "  -h, --help          print this help"
    , ""
    , "Configuration (optional): $XDG_CONFIG_HOME/nokori-meter/config.toml,"
    , "otherwise ~/.config/nokori-meter/config.toml."
    , ""
    , "Exit status: 0 when at least one requested provider answered, 1 when"
    , "none did, 2 for invalid arguments or configuration."
    ]
