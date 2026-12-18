-- | The real environment seams: environment variables, the configuration
-- file, the clock, the local time zone, the terminal and the output
-- streams. Output is written as UTF-8 bytes whatever the locale.
module Nokori.System
  ( realWorld
  , readConfigFile
  , loadLocalZone
  , zoneNameOk
  ) where

import Control.Exception (IOException, SomeException, evaluate, try)
import qualified Data.ByteString as BS
import Data.Char (isAsciiLower, isAsciiUpper, isDigit)
import Data.List (isInfixOf)
import qualified Data.Text.Encoding as TE
import Data.Time (getCurrentTime)
import Data.Time.Zones (TZ, utcTZ)
import Data.Time.Zones.All (tzByName)
import Data.Time.Zones.Read (loadTZFromFile)
import System.Environment (lookupEnv)
import System.FilePath ((</>))
import System.IO (IOMode (ReadMode), hFlush, hIsTerminalDevice, stderr, stdout, withBinaryFile)
import System.IO.Error (isDoesNotExistError)
import System.Posix.Files (getFileStatus, isRegularFile)

import qualified Data.ByteString.Char8 as BC
import Nokori.App (ConfigRead (..), Fetch, World (..))
import Nokori.Config (maxConfigBytes)

realWorld :: Fetch -> World
realWorld fetch =
  World
    { worldEnv = lookupEnv
    , worldReadConfig = readConfigFile
    , worldNow = getCurrentTime
    , worldZone = loadLocalZone
    , worldStdoutIsTerminal = hIsTerminalDevice stdout
    , worldOut = \t -> BS.hPut stdout (TE.encodeUtf8 t) >> hFlush stdout
    , worldErr = \t -> BS.hPut stderr (TE.encodeUtf8 t) >> hFlush stderr
    , worldFetch = fetch
    }

-- | A missing file is 'ConfigMissing'. Anything but a readable regular
-- file is 'ConfigUnreadable'; at most one byte more than the size limit
-- is read, so a too-large file is reported, not loaded.
readConfigFile :: FilePath -> IO ConfigRead
readConfigFile path = do
  st <- try (getFileStatus path)
  case st of
    Left e
      | isDoesNotExistError e -> pure ConfigMissing
      | otherwise -> pure ConfigUnreadable
    Right status
      | not (isRegularFile status) -> pure ConfigUnreadable
      | otherwise -> do
          bytes <- try (withBinaryFile path ReadMode (\h -> BS.hGet h (maxConfigBytes + 1)))
          pure $ case bytes of
            Left (_ :: IOException) -> ConfigUnreadable
            Right b -> ConfigBytes b

-- | The local zone: @TZ@ when set (an empty value is UTC; a zone name is
-- looked up under @TZDIR@ or @/usr/share/zoneinfo@, then in the zone
-- database built into the program; an absolute path is read as a zone
-- file). When @TZ@ is unset or names no zone that can be read, the
-- system zone @/etc/localtime@; UTC when that cannot be read either.
loadLocalZone :: IO TZ
loadLocalZone = do
  tzVar <- lookupEnv "TZ"
  fromVar <- case tzVar of
    Nothing -> pure Nothing
    Just "" -> pure (Just utcTZ)
    Just v -> do
      let name = dropWhile (== ':') v
      fromFile <- case name of
        ('/' : _) -> loadFile name
        _
          | zoneNameOk name -> do
              dir <- maybe "/usr/share/zoneinfo" id <$> lookupEnv "TZDIR"
              loadFile (dir </> name)
          | otherwise -> pure Nothing
      pure $ case fromFile of
        Just z -> Just z
        Nothing | zoneNameOk name -> tzByName (BC.pack name)
        Nothing -> Nothing
  case fromVar of
    Just z -> pure z
    Nothing -> maybe utcTZ id <$> loadFile "/etc/localtime"
  where
    loadFile f = do
      r <- try (loadTZFromFile f >>= evaluate)
      pure $ case r of
        Left (_ :: SomeException) -> Nothing
        Right z -> Just z

-- | A zone name such as @Europe/Copenhagen@: ASCII letters, digits, @_@,
-- @+@, @-@ and @/@, no @..@, at most 64 characters.
zoneNameOk :: String -> Bool
zoneNameOk n =
  not (null n) && length n <= 64 && not (".." `isInfixOf` n) && take 1 n /= "/"
    && all (\c -> isAsciiLower c || isAsciiUpper c || isDigit c || c `elem` ("_+-/" :: String)) n
