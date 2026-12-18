module Main (main) where

import Test.Tasty (defaultMain, testGroup)

import qualified Test.App
import qualified Test.Cli
import qualified Test.Config
import qualified Test.Contract
import qualified Test.Executable
import qualified Test.Money
import qualified Test.Render
import qualified Test.Select
import qualified Test.Time
import qualified Test.Token

main :: IO ()
main =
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
      , Test.Render.tests
      , Test.Contract.tests
      , Test.Executable.tests
      ]
