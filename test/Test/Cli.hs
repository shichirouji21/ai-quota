module Test.Cli (tests) where

import qualified Data.Text as T
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))

import Nokori.Cli
import Nokori.Model (ProviderId (..))

tests :: TestTree
tests =
  testGroup
    "arguments"
    [ testCase "no arguments: human output, all providers" $
        parseArgs [] @?= Right (Run (Options FormatHuman Nothing False False))
    , testCase "every flag" $
        parseArgs ["--compact", "--provider", "codex", "--no-cache", "--debug"]
          @?= Right (Run (Options FormatCompact (Just Codex) True True))
    , testCase "--provider=NAME" $
        fmap runProvider (parseArgs ["--provider=claude"]) @?= Right (Just Claude)
    , testCase "the last --provider counts" $
        fmap runProvider (parseArgs ["--provider", "codex", "--provider", "copilot"]) @?= Right (Just Copilot)
    , testCase "--json wins over --statusline and --compact" $
        fmap runFormat (parseArgs ["--statusline", "--compact", "--json"]) @?= Right FormatJson
    , testCase "--statusline wins over --compact" $
        fmap runFormat (parseArgs ["--compact", "--statusline"]) @?= Right FormatStatusline
    , testCase "--help wins over everything" $ parseArgs ["--bogus", "--provider", "x", "--help"] @?= Right ShowHelp
    , testCase "-h is help" $ parseArgs ["-h"] @?= Right ShowHelp
    , testCase "--version wins over invalid arguments" $ parseArgs ["--bogus", "--version"] @?= Right ShowVersion
    , testCase "unknown option is named" $ parseArgs ["--jsno"] @?= Left (UnknownOption (Just "--jsno"))
    , testCase "an abbreviation is not accepted" $ parseArgs ["--stat"] @?= Left (UnknownOption (Just "--stat"))
    , testCase "single-dash option" $ parseArgs ["-x"] @?= Left (UnknownOption Nothing)
    , testCase "unknown provider is named when plain" $ parseArgs ["--provider", "unknown"] @?= Left (InvalidProvider (Just "unknown"))
    , testCase "provider names are case-sensitive" $ parseArgs ["--provider", "Codex"] @?= Left (InvalidProvider Nothing)
    , testCase "missing provider value" $ parseArgs ["--provider"] @?= Left MissingProvider
    , testCase "empty --provider= value" $ parseArgs ["--provider="] @?= Left (InvalidProvider Nothing)
    , testCase "a positional argument" $ parseArgs ["--json", "codex"] @?= Left (UnexpectedArgument 2)
    , testCase "+RTS is an ordinary invalid argument" $ parseArgs ["+RTS", "-s"] @?= Left (UnexpectedArgument 1)
    , testCase "a pasted secret is never echoed" $ do
        let secret = "sk-ant-api01-CANARY0123456789"
            msgs =
              [ either usageErrorText (const "") (parseArgs a)
              | a <- [[secret], ["--" <> secret], ["--provider", secret], ["--provider=" <> secret], ["-" <> secret]]
              ]
        assertBool (show msgs) (all (\m -> not (T.null m) && not ("CANARY" `T.isInfixOf` m)) msgs)
    , testCase "help names every option" $
        assertBool "help text" $
          all (`T.isInfixOf` helpText) ["--json", "--statusline", "--compact", "--provider", "--no-cache", "--debug", "--version", "--help"]
    ]
  where
    runProvider = \case
      Run o -> optProvider o
      _ -> Nothing
    runFormat = \case
      Run o -> optFormat o
      _ -> FormatHuman
