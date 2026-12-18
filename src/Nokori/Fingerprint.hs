-- | Irreversible identity fingerprints for cache entries.
module Nokori.Fingerprint
  ( fingerprint
  ) where

import Crypto.Hash (SHA256 (..), hashWith)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import Data.Text (Text)
import qualified Data.Text as T

-- | SHA-256, in hexadecimal, of the parts, each prefixed with its length so
-- that no two different lists of parts encode alike.
fingerprint :: [ByteString] -> Text
fingerprint parts = T.pack (show (hashWith SHA256 encoded))
  where
    encoded = BS.concat [BC.pack (show (BS.length p)) <> ":" <> p | p <- parts]
