module Main (main) where

import Control.Exception (finally)
import qualified Data.Text as T
import GHC.Clock (getMonotonicTime)
import System.Environment (getArgs)
import System.Exit (ExitCode (..), exitWith)

import Nokori.App (run)
import Nokori.Seam.Process (defaultChildSignal, defaultStopTimes, newRegistry, stopAll)
import Nokori.System (realWorld)
import Nokori.Wiring (globalDeadline, realFetch)

main :: IO ()
main = do
  start <- getMonotonicTime
  defaultChildSignal
  args <- map T.pack <$> getArgs
  registry <- newRegistry
  code <- run (realWorld (realFetch (start + globalDeadline) registry)) args `finally` stopAll defaultStopTimes registry
  exitWith (if code == 0 then ExitSuccess else ExitFailure code)
