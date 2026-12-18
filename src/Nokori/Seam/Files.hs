-- | The file seam for identity and credential reads: a bounded read of a
-- regular file and a file's identity stamp. Nothing else follows links to
-- devices or waits on a FIFO: only regular files are opened.
module Nokori.Seam.Files
  ( FileRead (..)
  , Stamp (..)
  , Files (..)
  , realFiles
  , readRegularBounded
  ) where

import Control.Exception (IOException, try)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import System.IO (IOMode (ReadMode), withBinaryFile)
import System.IO.Error (isDoesNotExistError)
import System.Posix.Files (deviceID, fileID, fileSize, getFileStatus, isRegularFile, modificationTimeHiRes)

data FileRead = FileMissing | FileUnreadable | FileTooLarge | FileContent !ByteString
  deriving stock (Eq, Show)

-- | Device, inode, size and modification time in nanoseconds.
data Stamp = Stamp
  { stampDevice :: !Integer
  , stampInode :: !Integer
  , stampSize :: !Integer
  , stampMtimeNs :: !Integer
  }
  deriving stock (Eq, Show)

data Files = Files
  { readFileBounded :: FilePath -> Int -> IO FileRead
  , statFile :: FilePath -> IO (Maybe Stamp)
  }

realFiles :: Files
realFiles = Files readRegularBounded statRegular

-- | Read a regular file of at most the given size.
readRegularBounded :: FilePath -> Int -> IO FileRead
readRegularBounded path limit = do
  st <- try (getFileStatus path)
  case st of
    Left e
      | isDoesNotExistError e -> pure FileMissing
      | otherwise -> pure FileUnreadable
    Right status
      | not (isRegularFile status) -> pure FileUnreadable
      | otherwise -> do
          bytes <- try (withBinaryFile path ReadMode (\h -> BS.hGet h (limit + 1)))
          pure $ case bytes of
            Left (_ :: IOException) -> FileUnreadable
            Right b
              | BS.length b > limit -> FileTooLarge
              | otherwise -> FileContent b

statRegular :: FilePath -> IO (Maybe Stamp)
statRegular path = do
  st <- try (getFileStatus path)
  pure $ case st of
    Left (_ :: IOException) -> Nothing
    Right status
      | not (isRegularFile status) -> Nothing
      | otherwise ->
          Just
            Stamp
              { stampDevice = fromIntegral (deviceID status)
              , stampInode = fromIntegral (fileID status)
              , stampSize = fromIntegral (fileSize status)
              , stampMtimeNs = truncate (modificationTimeHiRes status * 1000000000)
              }
