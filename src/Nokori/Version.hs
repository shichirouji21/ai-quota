-- | The program version. Its only home is the cabal file.
module Nokori.Version
  ( versionText
  ) where

import Data.Text (Text)
import qualified Data.Text as T
import Data.Version (showVersion)
import qualified Paths_nokori_meter as Paths

versionText :: Text
versionText = T.pack (showVersion Paths.version)
