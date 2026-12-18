module Test.Config (tests) where

import Data.Bifunctor (first)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.IO as TIO
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertFailure, testCase, (@?=))

import Nokori.Config
import Nokori.Model (MetricId (..), ProviderId (..))

tests :: TestTree
tests =
  testGroup
    "configuration"
    [ testCase "an empty file is the default configuration" $ parseConfig "" @?= Right defaultConfig
    , testCase "comments only (with non-ASCII text) is the default" $
        decodeConfig (TE.encodeUtf8 "# Nokori Meter \x2014 \x6b8b\x308a\n") @?= Right defaultConfig
    , testCase "the documented example is accepted" $
        fmap (claudeBilling . cfgClaude) (parseConfig documented)
          @?= Right (Just (Billing (Just "NOKORI_ANTHROPIC_ADMIN_KEY") (Just "user_01ExampleUser") (Just 100)))
    , testCase "README's configuration example is accepted as written" $ do
        readme <- TIO.readFile "README.md"
        let block = T.unlines . takeWhile (/= "```") . drop 1 . dropWhile (/= "```toml") . drop 1 . dropWhile (/= "<!-- example: config -->") $ T.lines readme
        assertBool "the example was found" ("[providers.claude.billing]" `T.isInfixOf` block)
        fmap (\c -> (codexFiveHour (cfgCodex c), claudeMode (cfgClaude c), claudeBilling (cfgClaude c))) (parseConfig block)
          @?= Right (False, ModeAuto, Just (Billing (Just "NOKORI_ANTHROPIC_ADMIN_KEY") (Just "user_01ExampleUser") (Just 100)))
    , testGroup "switches" switchTests
    , testGroup "rejected" rejectedTests
    , testGroup "messages" messageTests
    ]

documented :: Text
documented =
  T.unlines
    [ "[providers.codex]"
    , "enabled = true"
    , "five_hour = false"
    , "weekly = true"
    , ""
    , "[providers.copilot]"
    , "enabled = true"
    , "premium_requests = true"
    , "other_quotas = true"
    , ""
    , "[providers.claude]"
    , "enabled = true"
    , "mode = \"auto\""
    , "five_hour = false"
    , "weekly = true"
    , "fable_weekly = true"
    , "other_weekly = true"
    , "spend = true"
    , ""
    , "[providers.claude.billing]"
    , "admin_key_env = \"NOKORI_ANTHROPIC_ADMIN_KEY\""
    , "user_id = \"user_01ExampleUser\""
    , "monthly_budget_usd = \"100.00\""
    ]

ok :: Text -> IO Config
ok txt = either (\e -> assertFailure ("rejected: " <> show e)) pure (parseConfig txt)

switchTests :: [TestTree]
switchTests =
  [ testCase (T.unpack key <> " = false switches off " <> show metric) $ do
      cfg <- ok ("[providers." <> prov <> "]\n" <> key <> " = false\n")
      metricEnabled cfg metric @?= False
      -- every other metric of the default stays on
      assertBool "other metrics stay on" (all (metricEnabled cfg) (filter (/= metric) allFixed))
  | (prov, key, metric) <-
      [ ("codex", "five_hour", CodexFiveHour)
      , ("codex", "weekly", CodexWeekly)
      , ("copilot", "premium_requests", CopilotPremium)
      , ("claude", "five_hour", ClaudeFiveHour)
      , ("claude", "weekly", ClaudeWeekly)
      , ("claude", "fable_weekly", ClaudeFableWeekly)
      , ("claude", "spend", ClaudeSpend)
      ]
  ]
    <> [ testCase "other_quotas = false switches off every other Copilot quota" $ do
           cfg <- ok "[providers.copilot]\nother_quotas = false\n"
           map (metricEnabled cfg) [CopilotOther "chat", CopilotOther "completions"] @?= [False, False]
       , testCase "other_weekly = false switches off every other Claude weekly window" $ do
           cfg <- ok "[providers.claude]\nother_weekly = false\n"
           map (metricEnabled cfg) [ClaudeOtherWeekly "sonnet", ClaudeOtherWeekly "opus"] @?= [False, False]
       , testCase "a disabled provider is not enabled" $ do
           cfg <- ok "[providers.copilot]\nenabled = false\n"
           enabledProviders cfg @?= [Codex, Claude]
       , testCase "dotted keys work like tables" $ do
           cfg <- ok "providers.codex.enabled = false\n"
           enabledProviders cfg @?= [Copilot, Claude]
       , testCase "mode values" $ do
           modes <- mapM (\m -> claudeMode . cfgClaude <$> ok ("[providers.claude]\nmode = \"" <> m <> "\"\n[providers.claude.billing]\nadmin_key_env = \"K\"\n"))
                      ["auto", "subscription", "enterprise", "console"]
           modes @?= [ModeAuto, ModeSubscription, ModeEnterprise, ModeConsole]
       ]
  where
    allFixed = [CodexFiveHour, CodexWeekly, CopilotPremium, ClaudeFiveHour, ClaudeWeekly, ClaudeFableWeekly, ClaudeSpend]

-- | Each rejected input with the key path and the start of the problem.
rejected :: Text -> Text -> Text -> Assertion
rejected txt path problemPrefix = case parseConfig txt of
  Right _ -> assertFailure "accepted"
  Left errs ->
    assertBool ("no error " <> show (path, problemPrefix) <> " in " <> show errs) $
      any (\e -> errPath e == path && problemPrefix `T.isPrefixOf` errProblem e) errs

rejectedTests :: [TestTree]
rejectedTests =
  [ testCase "TOML syntax error, with its position" $
      parseConfig "[providers.codex]\nenabled = \n" @?= Left [ConfigError (Just (2, 11)) "" "invalid TOML syntax"]
  , testCase "a key defined twice" $
      first (map errProblem) (parseConfig "[providers.codex]\nenabled = true\nenabled = false\n")
        @?= Left ["a key or table is defined more than once"]
  , testCase "unknown top-level table" $ rejected "[display]\ncolor = true\n" "display" "unknown key"
  , testCase "unknown provider" $ rejected "[providers.cursor]\nenabled = true\n" "providers.cursor" "unknown key"
  , testCase "unknown key in a provider" $ rejected "[providers.codex]\nfive_hours = false\n" "providers.codex.five_hours" "unknown key"
  , testCase "unknown key in billing" $
      rejected "[providers.claude.billing]\napi_key = \"x\"\n" "providers.claude.billing.api_key" "unknown key"
  , testCase "wrong type for a switch" $ rejected "[providers.codex]\nenabled = \"yes\"\n" "providers.codex.enabled" "expected true or false"
  , testCase "a switch given as an integer" $ rejected "[providers.codex]\nweekly = 1\n" "providers.codex.weekly" "expected true or false"
  , testCase "providers that is not a table" $ rejected "providers = 1\n" "providers" "expected a table"
  , testCase "unknown mode" $ rejected "[providers.claude]\nmode = \"team\"\n" "providers.claude.mode" "expected one of"
  , testCase "mode of the wrong type" $ rejected "[providers.claude]\nmode = true\n" "providers.claude.mode" "expected a string"
  , testCase "enterprise mode without a key variable" $
      rejected "[providers.claude]\nmode = \"enterprise\"\n" "providers.claude.mode" "mode \"enterprise\" or \"console\" needs"
  , testCase "console mode without a key variable" $
      rejected "[providers.claude]\nmode = \"console\"\n" "providers.claude.mode" "mode \"enterprise\" or \"console\" needs"
  , testCase "invalid variable name" $
      rejected "[providers.claude.billing]\nadmin_key_env = \"1KEY\"\n" "providers.claude.billing.admin_key_env" "expected the NAME"
  , testCase "a pasted key instead of a variable name" $
      rejected "[providers.claude.billing]\nadmin_key_env = \"sk-ant-admin01-SECRETSECRET\"\n" "providers.claude.billing.admin_key_env" "expected the NAME"
  , testCase "budget as a TOML float" $
      rejected "[providers.claude.billing]\nmonthly_budget_usd = 100.0\n" "providers.claude.billing.monthly_budget_usd" "expected a decimal string"
  , testCase "budget as a TOML integer" $
      rejected "[providers.claude.billing]\nmonthly_budget_usd = 100\n" "providers.claude.billing.monthly_budget_usd" "expected a decimal string"
  , testCase "budget of zero" $
      rejected "[providers.claude.billing]\nmonthly_budget_usd = \"0\"\n" "providers.claude.billing.monthly_budget_usd" "expected a decimal string"
  , testCase "budget with three decimals" $
      rejected "[providers.claude.billing]\nmonthly_budget_usd = \"1.005\"\n" "providers.claude.billing.monthly_budget_usd" "expected a decimal string"
  , testCase "negative budget" $
      rejected "[providers.claude.billing]\nmonthly_budget_usd = \"-5\"\n" "providers.claude.billing.monthly_budget_usd" "expected a decimal string"
  , testCase "empty user id" $
      rejected "[providers.claude.billing]\nuser_id = \"\"\n" "providers.claude.billing.user_id" "expected a billing user id"
  , testCase "user id with an address" $
      rejected "[providers.claude.billing]\nuser_id = \"alice@example.com\"\n" "providers.claude.billing.user_id" "expected a billing user id"
  , testCase "billing that is not a table" $
      rejected "[providers.claude]\nbilling = \"x\"\n" "providers.claude.billing" "expected a table"
  , testCase "every metric of an enabled provider off" $
      rejected "[providers.codex]\nfive_hour = false\nweekly = false\n" "providers.codex" "every metric is disabled"
  , testCase "every Claude metric off" $
      rejected
        "[providers.claude]\nfive_hour = false\nweekly = false\nfable_weekly = false\nother_weekly = false\nspend = false\n"
        "providers.claude"
        "every metric is disabled"
  , testCase "a disabled provider may have every metric off" $ do
      cfg <- ok "[providers.codex]\nenabled = false\nfive_hour = false\nweekly = false\n"
      enabledProviders cfg @?= [Copilot, Claude]
  , testCase "no provider enabled" $
      rejected
        "[providers.codex]\nenabled = false\n[providers.copilot]\nenabled = false\n[providers.claude]\nenabled = false\n"
        "providers"
        "no provider is enabled"
  , testCase "not UTF-8" $ decodeConfig (BS.pack [0x23, 0x20, 0xff, 0xfe, 0x0a]) @?= Left [ConfigError Nothing "" "the file is not valid UTF-8"]
  , testCase "larger than 64 KiB" $
      decodeConfig (BC.replicate (maxConfigBytes + 1) '#') @?= Left [ConfigError Nothing "" "the file is larger than 64 KiB"]
  , testCase "exactly 64 KiB of comment is accepted" $
      decodeConfig (BC.pack "#" <> BC.replicate (maxConfigBytes - 2) 'x' <> BC.pack "\n") @?= Right defaultConfig
  , testCase "a NUL byte is a syntax error" $
      first (map errProblem) (decodeConfig (BC.pack "# a\NULb\n")) @?= Left ["invalid TOML syntax"]
  , testCase "errors are sorted by position and all reported" $
      first (map errPath) (parseConfig "[providers.codex]\nweekly = 1\nfive_hour = 2\n")
        @?= Left ["providers.codex.weekly", "providers.codex.five_hour"]
  ]

-- | No error message repeats a configured value; unknown keys are quoted
-- only when they are short plain names.
messageTests :: [TestTree]
messageTests =
  [ testCase "a rejected key variable value is not echoed" $
      noCanary "[providers.claude.billing]\nadmin_key_env = \"sk-ant-admin01-CANARY0123\"\n"
  , testCase "a rejected user id is not echoed" $
      noCanary "[providers.claude.billing]\nuser_id = \"CANARY0123@example.com\"\n"
  , testCase "a rejected budget is not echoed" $
      noCanary "[providers.claude.billing]\nmonthly_budget_usd = \"CANARY0123\"\n"
  , testCase "a rejected mode is not echoed" $ noCanary "[providers.claude]\nmode = \"CANARY0123\"\n"
  , testCase "a syntax error does not echo the line" $ noCanary "[providers.claude]\nCANARY0123 = = 1\n"
  , testCase "an unknown key that is not a plain name is not quoted" $
      noCanary "[providers.claude.billing]\n\"sk-ant-CANARY0123\" = \"x\"\n"
  , testCase "an unknown key with capitals is not quoted" $ noCanary "[providers.codex]\nCANARYKEY = true\n"
  ]
  where
    noCanary txt = case parseConfig txt of
      Right _ -> assertFailure "accepted"
      Left errs ->
        let shown = T.concat [errPath e <> errProblem e | e <- errs]
        in assertBool ("canary in " <> T.unpack shown) (not ("CANARY" `T.isInfixOf` shown))
