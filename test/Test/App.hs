-- | The whole program with recording fakes at its seams: arguments,
-- configuration, selection, output and exit status end to end.
module Test.App (tests) where

import Control.Exception (AsyncException (UserInterrupt), throwIO, try)
import qualified Data.ByteString.Char8 as BC
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.Text (Text)
import qualified Data.Text as T
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))

import Nokori.App (ConfigRead (..), World (..), configPath, displayPath, run)
import Nokori.Model
import Test.Support

data Recorded = Recorded
  { recConfigReads :: [FilePath]
  , recFetches :: [[ProviderId]]
  , recOut :: Text
  , recErr :: Text
  }

-- | Run with a configuration file (or none) and provider answers.
runWith :: Maybe String -> [(ProviderId, [SourceRun])] -> [Text] -> IO (Int, Recorded)
runWith config answers args = do
  ref <- newIORef (Recorded [] [] "" "")
  let world =
        World
          { worldEnv = \case
              "HOME" -> pure (Just "/home/u")
              _ -> pure Nothing
          , worldReadConfig = \p -> do
              modify ref (\r -> r {recConfigReads = recConfigReads r <> [p]})
              pure (maybe ConfigMissing (ConfigBytes . BC.pack) config)
          , worldNow = pure at
          , worldZone = pure utcZone
          , worldStdoutIsTerminal = pure False
          , worldOut = \t -> modify ref (\r -> r {recOut = recOut r <> t})
          , worldErr = \t -> modify ref (\r -> r {recErr = recErr r <> t})
          , worldFetch = \_ _ ps -> do
              modify ref (\r -> r {recFetches = recFetches r <> [ps]})
              pure [(p, rs) | p <- ps, Just rs <- [lookup p answers]]
          }
  code <- run world args
  rec <- readIORef ref
  pure (code, rec)
  where
    modify :: IORef Recorded -> (Recorded -> Recorded) -> IO ()
    modify = modifyIORef'

allOk :: [(ProviderId, [SourceRun])]
allOk =
  [ (Codex, [answered SourceCodexAppServer [(CodexFiveHour, window "5h" 27 Nothing (Just 300))]])
  , (Copilot, [answered SourceCopilotUser [(CopilotPremium, quota "premium_interactions" 1 10 9 90 Nothing)]])
  , (Claude, [answered SourceClaudeSession [(ClaudeWeekly, window "weekly" 54 Nothing (Just 10080))]])
  ]

allFailed :: [(ProviderId, [SourceRun])]
allFailed =
  [ (Codex, [failedRun SourceCodexAppServer FailUnavailable ReasonNotInstalled])
  , (Copilot, [failedRun SourceCopilotUser FailAuth ReasonNotLoggedIn])
  , (Claude, [failedRun SourceClaudeSession FailError ReasonTimeout])
  ]

tests :: TestTree
tests =
  testGroup
    "program"
    [ testCase "--help reads no configuration and contacts no provider" $ do
        (code, r) <- runWith (Just "not toml") allOk ["--help"]
        (code, recConfigReads r, recFetches r, recErr r) @?= (0, [], [], "")
        assertBool "usage" ("Usage: nokori" `T.isPrefixOf` recOut r)
    , testCase "--version reads no configuration and contacts no provider" $ do
        (code, r) <- runWith (Just "not toml") allOk ["--version"]
        (code, recConfigReads r, recFetches r, recOut r) @?= (0, [], [], "nokori 1.0.0\n")
    , testCase "an argument error reads no configuration and contacts no provider" $ do
        (code, r) <- runWith Nothing allOk ["--bogus"]
        (code, recConfigReads r, recFetches r, recOut r) @?= (2, [], [], "")
    , testCase "a configuration error contacts no provider and writes nothing to stdout" $ do
        (code, r) <- runWith (Just "[providers.codex]\nenabled = 1\n") allOk []
        (code, recFetches r, recOut r) @?= (2, [], "")
        recErr r @?= "nokori: ~/.config/nokori-meter/config.toml:2:11: providers.codex.enabled: expected true or false\n"
    , testCase "--provider naming a disabled provider is a usage error without access" $ do
        (code, r) <- runWith (Just "[providers.copilot]\nenabled = false\n") allOk ["--provider", "copilot"]
        (code, recFetches r, recOut r, recErr r)
          @?= (2, [], "", "nokori: provider copilot is disabled in ~/.config/nokori-meter/config.toml\n")
    , testCase "a missing file means every provider" $ do
        (code, r) <- runWith Nothing allOk ["--statusline"]
        (code, recConfigReads r, recFetches r) @?= (0, ["/home/u/.config/nokori-meter/config.toml"], [[Codex, Copilot, Claude]])
        recOut r @?= "codex 5h:27% wk:- | copilot premium:10% | claude 5h:- wk:54% fable:- spend:-\n"
    , testCase "a disabled provider is never requested" $ do
        (_, r) <- runWith (Just "[providers.codex]\nenabled = false\n") allOk ["--json"]
        recFetches r @?= [[Copilot, Claude]]
        assertBool "no codex member" (not ("\"codex\"" `T.isInfixOf` recOut r))
    , testCase "--provider requests only that provider" $ do
        (_, r) <- runWith Nothing allOk ["--provider", "claude", "--compact"]
        recFetches r @?= [[Claude]]
        recOut r @?= "claude   5h unknown \x00b7 weekly 54% \x00b7 weekly (Fable) unknown \x00b7 spend unknown\n"
    , testCase "exit 1 when every provider failed, output still written" $ do
        (code, r) <- runWith Nothing allFailed ["--statusline"]
        (code, recOut r) @?= (1, "codex unavail | copilot auth | claude err\n")
    , testCase "exit 0 when one provider answered" $ do
        (code, _) <- runWith Nothing (take 1 allOk <> drop 1 allFailed) []
        code @?= 0
    , testCase "a switched-off metric is in no format" $ do
        let cfg = Just "[providers.codex]\nfive_hour = false\n"
        outs <- mapM (\f -> recOut . snd <$> runWith cfg allOk (f <> ["--provider", "codex"])) [[], ["--compact"], ["--statusline"], ["--json"]]
        assertBool (show outs) (not (any (\o -> "5h" `T.isInfixOf` o || "five_hour" `T.isInfixOf` o) outs))
    , testCase "--debug writes to stderr only" $ do
        (_, r) <- runWith Nothing allOk ["--debug", "--statusline"]
        assertBool "stderr" ("[debug] codex: status=ok" `T.isInfixOf` recErr r)
        assertBool "stdout" (not ("[debug]" `T.isInfixOf` recOut r))
    , testCase "a failure at a seam becomes the fixed internal error" $ do
        ref <- newIORef ""
        let world =
              World
                { worldEnv = \_ -> pure Nothing
                , worldReadConfig = \_ -> pure ConfigMissing
                , worldNow = pure at
                , worldZone = pure utcZone
                , worldStdoutIsTerminal = pure False
                , worldOut = \_ -> pure ()
                , worldErr = \t -> modifyIORef' ref (<> t)
                , worldFetch = \_ _ _ -> ioError (userError "token=CANARY-SECRET leaked")
                }
        code <- run world []
        err <- readIORef ref
        (code, err) @?= (1, "nokori: internal error\n")
    , testCase "an asynchronous exception passes through the catch-all" $ do
        let world =
              World
                { worldEnv = \_ -> pure Nothing
                , worldReadConfig = \_ -> pure ConfigMissing
                , worldNow = pure at
                , worldZone = pure utcZone
                , worldStdoutIsTerminal = pure False
                , worldOut = \_ -> pure ()
                , worldErr = \_ -> pure ()
                , worldFetch = \_ _ _ -> throwIO UserInterrupt
                }
        r <- try (run world [])
        r @?= Left UserInterrupt
    , testGroup
        "configuration path"
        [ testCase "XDG_CONFIG_HOME when absolute" $ configPath (Just "/x") (Just "/h") @?= Just "/x/nokori-meter/config.toml"
        , testCase "a relative XDG_CONFIG_HOME is ignored" $ configPath (Just "rel") (Just "/h") @?= Just "/h/.config/nokori-meter/config.toml"
        , testCase "an empty XDG_CONFIG_HOME is ignored" $ configPath (Just "") (Just "/h") @?= Just "/h/.config/nokori-meter/config.toml"
        , testCase "neither variable: no file" $ configPath Nothing Nothing @?= Nothing
        , testCase "home shown as ~" $ displayPath (Just "/h/") "/h/.config/x" @?= "~/.config/x"
        , testCase "a sibling of home is not abbreviated" $ displayPath (Just "/h") "/hx/config" @?= "/hx/config"
        ]
    ]
