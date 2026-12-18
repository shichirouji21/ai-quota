module Test.Token (tests) where

import qualified Data.Text as T
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Test.Tasty.QuickCheck (testProperty, (==>))

import Nokori.Token

tests :: TestTree
tests =
  testGroup
    "token grammars"
    [ testGroup
        "slugify"
        [ testCase "lower-cases and keeps digits" $ slugify "Opus4" @?= "opus4"
        , testCase "replaces and collapses other characters" $ slugify "Claude  Opus 4.5!" @?= "claude_opus_4_5"
        , testCase "trims underscores at both ends" $ slugify "__x__" @?= "x"
        , testCase "non-ASCII letters become separators" $ slugify "s\x00e9\&ance" @?= "s_ance"
        , testCase "empty result becomes unnamed" $ slugify "\x2603\x2603" @?= "unnamed"
        , testCase "empty input becomes unnamed" $ slugify "" @?= "unnamed"
        , testCase "cut to 32 characters without a trailing separator" $
            slugify (T.replicate 31 "a" <> " b") @?= T.replicate 31 "a"
        , testProperty "result is a non-empty slug of at most 32 characters" $ \s ->
            let out = slugify (T.pack s)
            in not (T.null out)
                 && T.length out <= 32
                 && T.all (\c -> c `elem` ['a' .. 'z'] || c `elem` ['0' .. '9'] || c == '_') out
                 && T.head out /= '_'
                 && T.last out /= '_'
        ]
    , testGroup
        "labels"
        [ testCase "accepts a plain label" $ isLabel "Opus 4.5" @?= True
        , testCase "accepts a hyphenated label" $ isLabel "Max-20x" @?= True
        , testCase "rejects empty" $ isLabel "" @?= False
        , testCase "rejects a leading space" $ isLabel " Fable" @?= False
        , testCase "rejects punctuation that could carry an address" $ isLabel "a@b.example" @?= False
        , testCase "rejects control characters" $ isLabel "Fable\n" @?= False
        , testCase "rejects non-ASCII" $ isLabel "F\x00e4\&ble" @?= False
        , testCase "rejects more than 32 characters" $ isLabel (T.replicate 33 "a") @?= False
        , testCase "accepts exactly 32 characters" $ isLabel (T.replicate 32 "a") @?= True
        ]
    , testGroup
        "environment variable names"
        [ testCase "accepts the documented example" $ isEnvVarName "NOKORI_ANTHROPIC_ADMIN_KEY" @?= True
        , testCase "accepts a leading underscore" $ isEnvVarName "_KEY" @?= True
        , testCase "rejects a pasted admin key" $ isEnvVarName "sk-ant-admin01-AbCdEf0123456789" @?= False
        , testCase "rejects a leading digit" $ isEnvVarName "1KEY" @?= False
        , testCase "rejects empty" $ isEnvVarName "" @?= False
        , testCase "rejects spaces" $ isEnvVarName "MY KEY" @?= False
        , testCase "rejects '='" $ isEnvVarName "A=B" @?= False
        , testCase "rejects more than 128 characters" $ isEnvVarName (T.replicate 129 "A") @?= False
        ]
    , testGroup
        "billing user ids"
        [ testCase "accepts a user id" $ isUserId "user_01AbC-xyz" @?= True
        , testCase "rejects empty" $ isUserId "" @?= False
        , testCase "rejects an email address" $ isUserId "alice@example.com" @?= False
        , testCase "rejects more than 64 characters" $ isUserId (T.replicate 65 "a") @?= False
        , testProperty "never accepts a string with a character outside the grammar" $ \s ->
            any (\c -> not (c `elem` ['a' .. 'z'] || c `elem` ['A' .. 'Z'] || c `elem` ['0' .. '9'] || c `elem` ("_-" :: String))) s
              ==> not (isUserId (T.pack s))
        ]
    ]
