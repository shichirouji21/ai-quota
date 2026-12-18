module Main (main) where

import System.Environment (getArgs, getProgName, lookupEnv, withArgs)
import Test.Tasty (defaultMain, testGroup)

import qualified Test.App
import qualified Test.Cache
import qualified Test.Claude
import qualified Test.ClaudeAdmin
import qualified Test.Cli
import qualified Test.Codex
import qualified Test.Config
import qualified Test.Contract
import qualified Test.Coordinator
import qualified Test.Copilot
import qualified Test.Executable
import qualified Test.Http
import qualified Test.Money
import qualified Test.Process
import qualified Test.Render
import qualified Test.Select
import qualified Test.Sources
import qualified Test.Structure
import qualified Test.Stub
import qualified Test.Time
import qualified Test.Token
import qualified Test.Wiring

main :: IO ()
main = do
  name <- getProgName
  force <- lookupEnv "NOKORI_STUB_FORCE"
  args <- getArgs
  -- One thread by default: a few tests set process environment variables
  -- that libraries read. A --num-threads given on the command line wins.
  maybe (withArgs ("--num-threads" : "1" : args) runTests) id (Test.Stub.stubMain name force)

runTests :: IO ()
runTests =
  defaultMain $
    testGroup
      "nokori"
      [ Test.Token.tests
      , Test.Money.tests
      , Test.Time.tests
      , Test.Config.tests
      , Test.Cli.tests
      , Test.Select.tests
      , Test.App.tests
      , Test.Process.tests
      , Test.Cache.tests
      , Test.Coordinator.tests
      , Test.Codex.tests
      , Test.Copilot.tests
      , Test.Claude.tests
      , Test.ClaudeAdmin.tests
      , Test.Sources.tests
      , Test.Wiring.tests
      , Test.Http.tests
      , Test.Structure.tests
      , Test.Render.tests
      , Test.Contract.tests
      , Test.Executable.tests
      ]
