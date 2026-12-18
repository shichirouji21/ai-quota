-- | Which state identifies a Codex or Copilot login for the cache.
module Test.Sources (tests) where

import Data.IORef
import Data.Maybe (isJust)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))

import Nokori.Config (defaultConfig)
import Nokori.Coordinator (Job (..), billingTtl, sessionTtl)
import Nokori.Model (ProviderId (..), SourceId (..))
import Nokori.Seam.Files
import Nokori.Seam.Http (Http (..), HttpFailure (..))
import Nokori.Seam.Process (Failure (..), Processes (..))
import Nokori.Sources (Seams (..), buildJobs, codexIdentity, copilotIdentity)
import Test.Support (at)

-- | Files with these stamps; any read of content is recorded.
fakeFiles :: IORef [(FilePath, Stamp)] -> IORef [FilePath] -> Files
fakeFiles stamps readLog =
  Files
    { readFileBounded = \p _ -> modifyIORef' readLog (p :) >> pure FileMissing
    , statFile = \p -> lookup p <$> readIORef stamps
    }

-- | The identity under an environment and stamps, and whether any file
-- content was read.
identityWith :: (Files -> (String -> Maybe String) -> IO a) -> [(String, String)] -> [(FilePath, Stamp)] -> IO (a, [FilePath])
identityWith f env stamps = do
  s <- newIORef stamps
  r <- newIORef []
  i <- f (fakeFiles s r) (`lookup` env)
  (,) i <$> readIORef r

codex :: [(String, String)] -> [(FilePath, Stamp)] -> IO (Maybe String, [FilePath])
codex env stamps = (\(i, r) -> (show <$> i, r)) <$> identityWith codexIdentity env stamps

copilot :: [(String, String)] -> [(FilePath, Stamp)] -> IO (Maybe String, [FilePath])
copilot env stamps = (\(i, r) -> (show <$> i, r)) <$> identityWith copilotIdentity env stamps

stamp :: Stamp
stamp = Stamp 1 2 3 4

tests :: TestTree
tests =
  testGroup
    "cache identity of Codex and Copilot"
    [ testCase "the cache periods: 45 s for every session source, 15 min for billing" $ do
        s <- newIORef []
        r <- newIORef []
        let seams =
              Seams
                { seamsProcesses = Processes (\_ _ -> pure (Left ProgramNotFound)) (\_ _ _ -> pure (Left SpawnRefused))
                , seamsFiles = fakeFiles s r
                , seamsHttp = pure (Http (\_ -> pure (Left HttpNetwork)))
                , seamsEnv = (`lookup` [("HOME", "/h")])
                , seamsClock = pure at
                , seamsDarwin = False
                }
        jobs <- buildJobs seams defaultConfig [Codex, Copilot, Claude]
        [(p, jobSource j, jobTtl j) | (p, js) <- jobs, j <- js]
          @?= [(Codex, SourceCodexAppServer, 45), (Copilot, SourceCopilotUser, 45), (Claude, SourceClaudeSession, 45)]
        (sessionTtl, billingTtl) @?= (45, 900)
    , testGroup
        "codex"
        [ testCase "CODEX_HOME's auth.json, stat only; the same state gives the same identity" $ do
            (a, reads1) <- codex [("HOME", "/h"), ("CODEX_HOME", "/c")] [("/c/auth.json", stamp)]
            (b, _) <- codex [("HOME", "/h"), ("CODEX_HOME", "/c")] [("/c/auth.json", stamp)]
            assertBool "an identity" (isJust a)
            (a == b, reads1) @?= (True, [])
        , testCase "without CODEX_HOME, ~/.codex" $ do
            (a, _) <- codex [("HOME", "/h")] [("/h/.codex/auth.json", stamp)]
            assertBool "an identity" (isJust a)
        , testCase "a rewritten login file is another identity" $ do
            (a, _) <- codex [("CODEX_HOME", "/c")] [("/c/auth.json", stamp)]
            (b, _) <- codex [("CODEX_HOME", "/c")] [("/c/auth.json", stamp {stampMtimeNs = 5})]
            (c, _) <- codex [("CODEX_HOME", "/c")] [("/c/auth.json", stamp {stampInode = 9})]
            (a == b, a == c) @?= (False, False)
        , testCase "another state directory with an identical stamp is another identity" $ do
            (a, _) <- codex [("CODEX_HOME", "/c")] [("/c/auth.json", stamp)]
            (b, _) <- codex [("CODEX_HOME", "/d")] [("/d/auth.json", stamp)]
            assertBool "differs" (a /= b)
        , testCase "a key variable selects another account: not cached" $ do
            rs <- mapM (\v -> fst <$> codex [("CODEX_HOME", "/c"), (v, "sk-x")] [("/c/auth.json", stamp)]) ["OPENAI_API_KEY", "CODEX_API_KEY"]
            rs @?= [Nothing, Nothing]
        , testCase "an empty key variable counts as unset" $ do
            (a, _) <- codex [("CODEX_HOME", "/c"), ("OPENAI_API_KEY", "")] [("/c/auth.json", stamp)]
            assertBool "cached" (isJust a)
        , testCase "no stored login, or no home at all: not cached" $ do
            (a, _) <- codex [("CODEX_HOME", "/c")] []
            (b, _) <- codex [] [("/.codex/auth.json", stamp)]
            (a, b) @?= (Nothing, Nothing)
        ]
    , testGroup
        "copilot"
        [ testCase "GH_CONFIG_DIR's hosts.yml, stat only; the same state gives the same identity" $ do
            (a, reads1) <- copilot [("HOME", "/h"), ("GH_CONFIG_DIR", "/g")] [("/g/hosts.yml", stamp)]
            (b, _) <- copilot [("HOME", "/h"), ("GH_CONFIG_DIR", "/g")] [("/g/hosts.yml", stamp)]
            assertBool "an identity" (isJust a)
            (a == b, reads1) @?= (True, [])
        , testCase "then an absolute XDG_CONFIG_HOME, then ~/.config/gh" $ do
            (a, _) <- copilot [("HOME", "/h"), ("XDG_CONFIG_HOME", "/x")] [("/x/gh/hosts.yml", stamp)]
            (b, _) <- copilot [("HOME", "/h"), ("XDG_CONFIG_HOME", "rel")] [("/h/.config/gh/hosts.yml", stamp)]
            (c, _) <- copilot [("HOME", "/h")] [("/h/.config/gh/hosts.yml", stamp)]
            (isJust a, isJust b, b == c) @?= (True, True, True)
        , testCase "a rewritten hosts file is another identity" $ do
            (a, _) <- copilot [("GH_CONFIG_DIR", "/g")] [("/g/hosts.yml", stamp)]
            (b, _) <- copilot [("GH_CONFIG_DIR", "/g")] [("/g/hosts.yml", stamp {stampSize = 7})]
            assertBool "differs" (a /= b)
        , testCase "another configuration directory or another host is another identity" $ do
            (a, _) <- copilot [("GH_CONFIG_DIR", "/g")] [("/g/hosts.yml", stamp), ("/k/hosts.yml", stamp)]
            (b, _) <- copilot [("GH_CONFIG_DIR", "/k")] [("/g/hosts.yml", stamp), ("/k/hosts.yml", stamp)]
            (c, _) <- copilot [("GH_CONFIG_DIR", "/g"), ("GH_HOST", "ghe.example")] [("/g/hosts.yml", stamp)]
            (a == b, a == c) @?= (False, False)
        , testCase "a token variable selects another account: not cached" $ do
            rs <- mapM (\v -> fst <$> copilot [("GH_CONFIG_DIR", "/g"), (v, "ghp_x")] [("/g/hosts.yml", stamp)]) ["GH_TOKEN", "GITHUB_TOKEN", "GH_ENTERPRISE_TOKEN", "GITHUB_ENTERPRISE_TOKEN"]
            rs @?= replicate 4 Nothing
        , testCase "no hosts file: not cached" $ do
            (a, _) <- copilot [("GH_CONFIG_DIR", "/g")] []
            a @?= Nothing
        ]
    ]
