-- | The program's own wiring: the global deadline and the sweep of every
-- child, with a real child.
module Test.Wiring (tests) where

import Control.Exception (bracket)
import Data.Either (isRight)
import GHC.Clock (getMonotonicTime)
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.Environment (setEnv, unsetEnv)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))

import Nokori.Config (decodeConfig)
import Nokori.Model
import Nokori.Seam.Process
import Nokori.Wiring (globalDeadline, wiredFetch)
import Test.Codex (redirect)
import Test.Process (lockHeld)
import Test.Stub (installStubs)

tests :: TestTree
tests =
  testGroup
    "wiring"
    [ testCase "the program's deadline is 20 s from its start" $ globalDeadline @?= 20
    , testCase "a source that outlives the deadline is cut at it, and its child and grandchild are gone when the fetch returns" $
        withSystemTempDirectory "wiring" $ \dir -> do
          installStubs dir
          let home = dir </> "home"
              lock = dir </> "lock"
          createDirectoryIfMissing True (home </> ".codex")
          writeFile (home </> ".codex" </> "auth.json") "{}"
          -- only Codex; its stub ignores SIGTERM, leaves a SIGTERM-ignoring
          -- grandchild that holds the pipe, and never answers. Its own limit
          -- (15 s) is far beyond the deadline given here (1 s).
          let cfg = either (error . show) id (decodeConfig "[providers.copilot]\nenabled = false\n[providers.claude]\nenabled = false\n")
              env = [("HOME", home), ("XDG_CACHE_HOME", dir </> "cache")]
          bracket newRegistry (stopAll defaultStopTimes) $ \reg -> do
            let procs = redirect dir "codex-hang-group" [] (realProcesses reg defaultStopTimes)
            t0 <- getMonotonicTime
            runs <- withLockVariable lock (wiredFetch procs env (t0 + 1) reg cfg True [Codex])
            t1 <- getMonotonicTime
            map (fmap (map runOutcome)) runs @?= [(Codex, [Failed FailError ReasonTimeout])]
            -- the deadline, then at most the kill grace (1.5 s + 0.5 s)
            assertBool ("elapsed " <> show (t1 - t0)) (t1 - t0 >= 1 && t1 - t0 < 1 + 2 + 0.5)
            taken <- mapM doesFileExist [lock <> ".child", lock]
            assertBool "child and grandchild took their locks (control)" (and taken)
            held <- mapM lockHeld [lock <> ".child", lock]
            held @?= [False, False]
            -- the registry is closed: nothing more can start
            r <- capture (realProcesses reg defaultStopTimes) (Spec (dir </> "stub-print") ["x"] []) (Limits 5 100 100 100)
            assertBool "nothing starts after the sweep" (not (isRight r))
    ]
  where
    -- the stub reads its lock path from the environment it inherits
    withLockVariable lock act = bracket (setLock lock) unsetLock (const act)
    setLock lock = setEnv "NOKORI_STUB_LOCK" lock
    unsetLock _ = unsetEnv "NOKORI_STUB_LOCK"
