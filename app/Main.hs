module Main (main) where

import qualified Data.Text as T
import System.Environment (getArgs)
import System.Exit (ExitCode (..), exitWith)

import Nokori.App (Fetch, run)
import Nokori.System (realWorld)

main :: IO ()
main = do
  args <- map T.pack <$> getArgs
  code <- run (realWorld providerAccess) args
  exitWith (if code == 0 then ExitSuccess else ExitFailure code)

-- | Provider access is wired in a later build: at this revision a valid
-- invocation stops here with a fixed message and exit status 1.
providerAccess :: Fetch
providerAccess _ _ _ = ioError (userError "provider access is not built at this revision")
