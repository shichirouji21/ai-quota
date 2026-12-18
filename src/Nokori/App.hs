-- | The program as one function over its seams. The executable passes the
-- real seams; tests pass recording fakes and check arguments,
-- configuration, selection, output and exit codes end to end.
module Nokori.App
  ( World (..)
  , ConfigRead (..)
  , Fetch
  , run
  , configPath
  , displayPath
  ) where

import Control.Exception (SomeAsyncException, SomeException, fromException, throwIO, try)
import qualified Data.Text as T
import Data.Text (Text)
import Data.Time (UTCTime)
import Data.Time.Zones (TZ)
import Data.ByteString (ByteString)
import Data.List (dropWhileEnd)
import System.FilePath ((</>), isAbsolute)

import Nokori.Cli
import Nokori.Config
import Nokori.Model
import Nokori.Render.Common (RenderEnv (..), useUnicode)
import Nokori.Render.Debug (renderDebug)
import Nokori.Render.Human (renderCompact, renderHuman)
import Nokori.Render.Json (renderJson)
import Nokori.Render.Statusline (renderStatusline)
import Nokori.Select
import Nokori.Version (versionText)

-- | Reading the configuration file.
data ConfigRead = ConfigMissing | ConfigUnreadable | ConfigTooLarge | ConfigBytes !ByteString

-- | Provider access: the source runs of each requested provider, in the
-- given order. Called only after arguments and configuration are valid.
type Fetch = Config -> Bool -> [ProviderId] -> IO [(ProviderId, [SourceRun])]

-- | Everything the program reads from or writes to the outside.
data World = World
  { worldEnv :: String -> IO (Maybe String)
  , worldReadConfig :: FilePath -> IO ConfigRead
  , worldNow :: IO UTCTime
  , worldZone :: IO TZ
  , worldStdoutIsTerminal :: IO Bool
  , worldOut :: Text -> IO ()
  , worldErr :: Text -> IO ()
  , worldFetch :: Fetch
  }

-- | Run with the given arguments; the result is the exit status. One
-- catch-all turns any unexpected synchronous failure into a fixed message
-- and 1. Asynchronous exceptions (Ctrl-C, a deadline) pass through.
run :: World -> [Text] -> IO Int
run world args = do
  result <- try (runChecked world args)
  case result of
    Right code -> pure code
    Left (e :: SomeException)
      | Just (_ :: SomeAsyncException) <- fromException e -> throwIO e
      | otherwise -> do
          _ <- try (worldErr world "nokori: internal error\n") :: IO (Either SomeException ())
          pure 1

runChecked :: World -> [Text] -> IO Int
runChecked world args = case parseArgs args of
  Left err -> usage (usageErrorText err <> "\nTry 'nokori --help'.")
  Right ShowHelp -> worldOut world helpText >> pure 0
  Right ShowVersion -> worldOut world ("nokori " <> versionText <> "\n") >> pure 0
  Right (Run opts) -> do
    xdg <- worldEnv world "XDG_CONFIG_HOME"
    home <- worldEnv world "HOME"
    case configPath xdg home of
      Nothing -> withConfig opts defaultConfig "the configuration file"
      Just path -> do
        let shown = displayPath home path
        contents <- worldReadConfig world path
        case contents of
          ConfigMissing -> withConfig opts defaultConfig shown
          ConfigUnreadable -> usage (shown <> ": cannot read the configuration file")
          ConfigTooLarge -> usage (shown <> ": the file is larger than 64 KiB")
          ConfigBytes bytes -> case decodeConfig bytes of
            Left errs -> usageLines (map (configErrorText shown) errs)
            Right cfg -> withConfig opts cfg shown
  where
    usage msg = usageLines [msg]
    usageLines msgs = do
      worldErr world (T.unlines ["nokori: " <> m | m <- msgs])
      pure 2
    withConfig opts cfg shown = case requestedProviders cfg (optProvider opts) of
      Left (ProviderDisabled p) ->
        usage ("provider " <> providerKey p <> " is disabled in " <> shown)
      Right providers -> do
        runs <- worldFetch world cfg (optNoCache opts) providers
        let reports = [assembleReport cfg p rs | (p, rs) <- runs]
        now <- worldNow world
        zone <- worldZone world
        terminal <- worldStdoutIsTerminal world
        term <- worldEnv world "TERM"
        let env = RenderEnv now zone (useUnicode terminal term)
        if optDebug opts then worldErr world (renderDebug reports) else pure ()
        worldOut world $ case optFormat opts of
          FormatJson -> renderJson now reports
          FormatStatusline -> renderStatusline reports
          FormatCompact -> renderCompact env reports
          FormatHuman -> renderHuman env reports
        pure (exitCodeFor reports)

configErrorText :: Text -> ConfigError -> Text
configErrorText shown e =
  shown <> maybe "" (\(l, c) -> ":" <> tshow l <> ":" <> tshow c) (errPosition e) <> ": "
    <> (if T.null (errPath e) then "" else errPath e <> ": ")
    <> errProblem e
  where
    tshow = T.pack . show

-- | @$XDG_CONFIG_HOME/nokori-meter/config.toml@ when that variable is an
-- absolute path, otherwise @$HOME/.config/nokori-meter/config.toml@;
-- nothing when neither is usable.
configPath :: Maybe String -> Maybe String -> Maybe FilePath
configPath xdg home = case xdg of
  Just d | not (null d) && isAbsolute d -> Just (d </> "nokori-meter" </> "config.toml")
  _ -> case home of
    Just h | not (null h) -> Just (h </> ".config" </> "nokori-meter" </> "config.toml")
    _ -> Nothing

-- | A path for messages, with the home directory shown as @~@.
displayPath :: Maybe String -> FilePath -> Text
displayPath home path = case home of
  Just h | not (null h), Just rest <- stripDirPrefix h path -> T.pack ("~" <> rest)
  _ -> T.pack path
  where
    stripDirPrefix h p =
      let h' = dropWhileEnd (== '/') h
      in if not (null h') && take (length h') p == h' && take 1 (drop (length h') p) == "/"
           then Just (drop (length h') p)
           else Nothing
