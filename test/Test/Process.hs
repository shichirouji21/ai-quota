-- | The real process seam against stub programs.
module Test.Process
  ( tests
  , lockHeld
  , goneSoon
  ) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Exception (IOException, bracket, try)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import GHC.Clock (getMonotonicTime)
import System.Exit (ExitCode (..))
import Data.Maybe (isJust)
import System.Directory (doesFileExist)
import System.Process (CreateProcess (..), StdStream (..), createProcess, proc)
import System.FilePath ((</>))
import System.Posix.Process (ProcessStatus, getAnyProcessStatus)
import System.Posix.Types (ProcessID)
import System.IO (SeekMode (AbsoluteSeek))
import System.IO.Temp (withSystemTempDirectory)
import System.Posix.IO (LockRequest (WriteLock), OpenFileFlags (..), OpenMode (ReadWrite), closeFd, defaultFileFlags, getLock, openFd)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))

import Nokori.Seam.Process
import Test.Stub (installStubs)

fast :: StopTimes
fast = StopTimes 0.1 0.3 0.3

limits :: Double -> Limits
limits secs = Limits secs 4096 65536 1024

withStubs :: (FilePath -> Processes -> IO a) -> IO a
withStubs act = withSystemTempDirectory "nokori-proc" $ \dir -> do
  installStubs dir
  bracket newRegistry (stopAll fast) $ \reg -> act dir (realProcesses reg fast)

-- | Whether the holder of the lock is gone within 0.1 s: a member killed
-- with SIGKILL stops being visible to kill(2) when it starts exiting, and
-- the kernel releases its file locks a few milliseconds later (measured
-- on macOS: under 12 ms). A member that was not killed keeps its lock.
goneSoon :: FilePath -> IO Bool
goneSoon lock = waitUntil 0.1 (not <$> lockHeld lock)

-- | Whether some live process holds a write lock on the file (the kernel
-- releases it when the holder dies; no process id is trusted).
lockHeld :: FilePath -> IO Bool
lockHeld path = bracket (openFd path ReadWrite defaultFileFlags {creat = Just 0o600}) closeFd $ \fd -> do
  r <- getLock fd (WriteLock, AbsoluteSeek, 0, 0)
  pure (maybe False (const True) r)

waitUntil :: Double -> IO Bool -> IO Bool
waitUntil secs cond = do
  end <- (+ secs) <$> getMonotonicTime
  let loop = do
        ok <- cond
        now <- getMonotonicTime
        if ok || now >= end then pure ok else threadDelay 10000 >> loop
  loop

timed :: IO a -> IO (a, Double)
timed act = do
  t0 <- getMonotonicTime
  r <- act
  t1 <- getMonotonicTime
  pure (r, t1 - t0)

tests :: TestTree
tests =
  testGroup
    "process seam"
    [ testCase "captures stdout, the exit status and stderr" $ withStubs $ \d p -> do
        r <- capture p (Spec (d </> "stub-print") ["hello\n", "warn", "3"] []) (limits 5)
        r @?= Right (Captured (ExitFailure 3) "hello\n" "warn")
    , testCase "keeps only the first bytes of stderr" $ withStubs $ \d p -> do
        r <- capture p (Spec (d </> "stub-print") ["", "warning text", "0"] []) (limits 5) {limitStderr = 4}
        fmap capturedStderr r @?= Right "warn"
    , testCase "a missing program is ProgramNotFound" $ withStubs $ \d p -> do
        r1 <- capture p (Spec (d </> "no-such-program") [] []) (limits 5)
        r2 <- capture p (Spec "nokori-no-such-program-on-path" [] []) (limits 5)
        (r1, r2) @?= (Left ProgramNotFound, Left ProgramNotFound)
    , testCase "stdout beyond the bound is OutputTooLarge" $ withStubs $ \d p -> do
        r <- capture p (Spec (d </> "stub-big") ["100000"] []) (limits 5) {limitTotal = 1000}
        r @?= Left OutputTooLarge
    , testCase "stdout at the bound is accepted" $ withStubs $ \d p -> do
        r <- capture p (Spec (d </> "stub-big") ["1000"] []) (limits 5) {limitTotal = 1000}
        fmap (BS.length . capturedStdout) r @?= Right 1000
    , testCase "a program that does not end is cut at the deadline" $ withStubs $ \d p -> do
        (r, elapsed) <- timed (capture p (Spec (d </> "stub-sleep") [] []) (limits 0.5))
        r @?= Left TimedOut
        assertBool ("elapsed " <> show elapsed) (elapsed >= 0.5 && elapsed < 0.5 + 0.7 + 0.5)
    , testCase "a child that ignores SIGTERM is killed after the grace" $ withStubs $ \d p ->
        withSystemTempDirectory "lock" $ \tmp -> do
          let lock = tmp </> "lock"
          done <- newEmptyMVar
          _ <- forkIO (capture p (Spec (d </> "stub-ignore-term") [lock] []) (limits 1) >>= putMVar done)
          held <- waitUntil 5 (lockHeld lock)
          assertBool "the stub took its lock (control)" held
          (r, elapsed) <- timed (takeMVar done)
          r @?= Left TimedOut
          free <- not <$> lockHeld lock
          assertBool "the stub is gone" free
          assertBool ("returned " <> show elapsed <> " s after the lock was seen") (elapsed < 1 + 0.7 + 0.5)
    , testCase "a grandchild that ignores SIGTERM and holds the pipe is killed with the group" $ withStubs $ \d p ->
        withSystemTempDirectory "lock" $ \tmp -> do
          let lock = tmp </> "lock"
          done <- newEmptyMVar
          _ <- forkIO (capture p (Spec (d </> "stub-grandchild") [lock] []) (limits 1.5) >>= putMVar done)
          held <- waitUntil 5 (lockHeld lock)
          assertBool "the grandchild took its lock (control)" held
          r <- takeMVar done
          -- the program itself ended normally after 0.2 s: its output
          -- counts, and the grandchild is killed with its group at once
          fmap (\c -> (capturedExit c, capturedStdout c)) r @?= Right (ExitSuccess, "ready\n")
          free <- goneSoon lock
          assertBool "the grandchild is gone when the capture returns" free
    , testCase "a finished program's group member without pipes is killed; the capture returns at once" $ withStubs $ \d p ->
        stragglerCase d p "stub-detach"
    , testCase "a finished program's group member holding only stderr is killed; the capture returns at once" $ withStubs $ \d p ->
        stragglerCase d p "stub-detach-stderr"
    , testCase "variables named for removal are not passed to the child" $ withStubs $ \d p ->
        withSystemTempDirectory "env" $ \tmp -> do
          let out = tmp </> "env"
          r <- capture p (Spec (d </> "stub-env") [out] ["HOME"]) (limits 5)
          fmap capturedExit r @?= Right ExitSuccess
          names <- BC.lines <$> BS.readFile out
          assertBool "HOME removed" ("HOME" `notElem` names)
          assertBool "PATH kept (control)" ("PATH" `elem` names)
    , testCase "a session exchanges lines and the child reads exactly what was sent" $ withStubs $ \d p ->
        withSystemTempDirectory "rec" $ \tmp -> do
          let rec = tmp </> "rec"
          r <- session p (Spec (d </> "stub-echo-lines") [rec] []) (limits 5) $ \s -> do
            _ <- sessionSend s "first\n"
            a <- sessionReadLine s
            _ <- sessionSend s "second\n"
            b <- sessionReadLine s
            pure (a, b)
          r @?= Right (Right "echo:first", Right "echo:second")
          BS.readFile rec >>= (@?= "first\nsecond\n")
    , testCase "a session that ends early stops its child, which ignores SIGTERM, and reaps it" $ withStubs $ \d p ->
        withSystemTempDirectory "lock" $ \tmp -> do
          let lock = tmp </> "lock"
          (r, elapsed) <- timed (session p (Spec (d </> "stub-ignore-term") [lock] []) (limits 10) sessionReadLine)
          r @?= Right (Right "ready")
          taken <- doesFileExist lock
          assertBool "the stub took its lock (control)" taken
          free <- not <$> lockHeld lock
          assertBool "the stub is gone when the session returns" free
          -- the fast stop times: natural exit 0.3 s, grace 0.3 s, wait 0.3 s
          assertBool ("returned after " <> show elapsed <> " s") (elapsed < 0.3 + 0.3 + 0.3 + 1)
          zombie <- try (getAnyProcessStatus False False) :: IO (Either IOException (Maybe (ProcessID, ProcessStatus)))
          assertBool ("no unreaped child: " <> show zombie) (either (const True) (== Nothing) zombie)
    , testCase "the probe for unreaped children sees one (control)" $ withSystemTempDirectory "nokori-proc" $ \d -> do
        installStubs d
        (_, _, _, _) <- createProcess (proc (d </> "stub-print") [""]) {std_out = NoStream, std_err = NoStream}
        seen <- waitUntil 5 (either (const False) isJust <$> (try (getAnyProcessStatus False False) :: IO (Either IOException (Maybe (ProcessID, ProcessStatus)))))
        assertBool "an exited, unwaited child is seen" seen
    , testCase "a session line beyond the bound is OutputTooLarge" $ withStubs $ \d p -> do
        r <- session p (Spec (d </> "stub-big") ["5000"] []) (limits 5) {limitLine = 100} sessionReadLine
        r @?= Right (Left OutputTooLarge)
    , testCase "a session total beyond the bound is OutputTooLarge" $ withStubs $ \d p -> do
        r <- session p (Spec (d </> "stub-big") ["5000"] []) (limits 5) {limitTotal = 100} sessionReadLine
        r @?= Right (Left OutputTooLarge)
    , testCase "a session ending without a newline is EndOfOutput" $ withStubs $ \d p -> do
        r <- session p (Spec (d </> "stub-print") ["partial", "", "0"] []) (limits 5) sessionReadLine
        r @?= Right (Left EndOfOutput)
    , testCase "a session read waits only until the deadline" $ withStubs $ \d p -> do
        (r, elapsed) <- timed $ session p (Spec (d </> "stub-sleep") [] []) (limits 3) $ \s ->
          (,) <$> sessionReadLine s <*> sessionReadLine s
        r @?= Right (Right "ready", Left TimedOut)
        assertBool ("elapsed " <> show elapsed) (elapsed >= 3 && elapsed < 3 + 0.7 + 0.5)
    , testCase "a closed registry starts nothing" $ withSystemTempDirectory "nokori-proc" $ \d -> do
        installStubs d
        reg <- newRegistry
        stopAll fast reg
        r <- capture (realProcesses reg fast) (Spec (d </> "stub-print") ["x", "", "0"] []) (limits 5)
        r @?= Left SpawnRefused
    , testCase "stopAll stops a running child within the grace" $ withSystemTempDirectory "nokori-proc" $ \d ->
        withSystemTempDirectory "lock" $ \tmp -> do
          installStubs d
          reg <- newRegistry
          let lock = tmp </> "lock"
              p = realProcesses reg fast
          _ <- forkIO (() <$ session p (Spec (d </> "stub-ignore-term") [lock] []) (limits 60) (\s -> sessionReadLine s >> sessionReadLine s))
          held <- waitUntil 5 (lockHeld lock)
          assertBool "the stub took its lock (control)" held
          (_, elapsed) <- timed (stopAll fast reg)
          free <- not <$> lockHeld lock
          assertBool "the stub is gone" free
          assertBool ("stopAll took " <> show elapsed) (elapsed < 0.3 + 0.3 + 0.3)
    ]

-- | A program that leaves a SIGTERM-ignoring member in its group and ends
-- normally: the capture answers well within its limit, and the member is
-- gone when it returns.
stragglerCase :: FilePath -> Processes -> String -> IO ()
stragglerCase d p stub = withSystemTempDirectory "lock" $ \tmp -> do
  let lock = tmp </> "lock"
  (r, elapsed) <- timed (capture p (Spec (d </> stub) [lock] []) (limits 10))
  fmap (\c -> (capturedExit c, capturedStdout c)) r @?= Right (ExitSuccess, "done")
  taken <- doesFileExist lock
  assertBool "the group member took its lock (control)" taken
  free <- goneSoon lock
  assertBool "the group member is gone when the capture returns" free
  assertBool ("returned after " <> show elapsed <> " s") (elapsed < 2)

