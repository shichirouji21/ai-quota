-- | Stub programs. The test executable is also every stub: a symbolic
-- link to it named @stub-<behavior>@ runs that behavior, and one named
-- like a vendor tool (@codex@, @gh@, ...) runs the behavior named by
-- @NOKORI_STUB@, instead of the test suite. Stubs need no shell and no tool
-- on PATH, so they work in a build sandbox too.
module Test.Stub
  ( stubMain
  , installStubs
  , stubEnvironment
  ) where

import Control.Concurrent (threadDelay)
import Control.Exception (IOException, try)
import Control.Monad (forM_, forever)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import Data.List (sort)
import System.Directory (createFileLink)
import System.Environment (getArgs, getEnvironment, getExecutablePath, lookupEnv)
import System.Exit (ExitCode (..), exitWith)
import System.FilePath ((</>))
import System.IO (BufferMode (..), hFlush, hSetBinaryMode, hSetBuffering, stderr, stdin, stdout)
import System.Posix.IO (LockRequest (WriteLock), OpenFileFlags (..), OpenMode (ReadWrite), defaultFileFlags, openFd, setLock)
import System.Posix.Signals (Handler (Ignore), installHandler, sigTERM)
import System.IO (SeekMode (AbsoluteSeek))
import System.Process (CreateProcess (..), StdStream (..), createProcess, proc)

-- | Run as a stub when invoked under one of the stub names, or when
-- @NOKORI_STUB_FORCE@ is set (a stub's own children).
stubMain :: String -> Maybe String -> Maybe (IO ())
stubMain name force
  | Just behavior <- lookup name [(n, b) | (n, b) <- byName] = Just (runStub (Just behavior))
  | name `elem` stubNames || force == Just "1" = Just (runStub Nothing)
  | otherwise = Nothing

-- | Vendor names take their behavior from @NOKORI_STUB@.
stubNames :: [String]
stubNames = ["stub", "codex", "gh", "claude", "security"]

-- | @stub-<behavior>@ names select the behavior themselves; parameters
-- come as arguments.
byName :: [(String, String)]
byName = [("stub-" <> b, b) | b <- ["print", "big", "env", "sleep", "ignore-term", "grandchild", "echo-lines"]]

-- | Links to the test executable under every stub name, in the directory.
installStubs :: FilePath -> IO ()
installStubs dir = do
  self <- getExecutablePath
  forM_ (stubNames <> map fst byName) $ \n -> createFileLink self (dir </> n)

-- | Environment entries that select a vendor stub's behavior and its
-- record file.
stubEnvironment :: String -> FilePath -> [(String, String)]
stubEnvironment behavior recordFile = [("NOKORI_STUB", behavior), ("NOKORI_STUB_RECORD", recordFile)]

sleepForever :: IO ()
sleepForever = forever (threadDelay 1000000)

-- | Take a write lock on the file and keep it for the life of the process.
holdLock :: FilePath -> IO ()
holdLock "" = pure ()
holdLock path = do
  fd <- openFd path ReadWrite defaultFileFlags {creat = Just 0o600}
  setLock fd (WriteLock, AbsoluteSeek, 0, 0)

runStub :: Maybe String -> IO ()
runStub chosen = do
  mapM_ (`hSetBinaryMode` True) [stdin, stdout, stderr]
  hSetBuffering stdout NoBuffering
  behavior <- maybe (maybe "" id <$> lookupEnv "NOKORI_STUB") pure chosen
  args <- getArgs
  let arg i = if length args > i then args !! i else ""
  case behavior of
    -- arguments: stdout text, stderr text, exit status
    "print" -> do
      BS.hPut stdout (BC.pack (arg 0))
      BS.hPut stderr (BC.pack (arg 1))
      let code = if null (arg 2) then 0 else read (arg 2) :: Int
      exitWith (if code == 0 then ExitSuccess else ExitFailure code)
    -- argument: number of bytes to write
    "big" -> BS.hPut stdout (BC.replicate (read (arg 0)) 'x')
    -- argument: file to record the environment's variable names in
    "env" -> do
      vars <- getEnvironment
      BS.writeFile (arg 0) (BC.unlines (map (BC.pack . fst) (sort vars)))
    -- say ready, then never end
    "sleep" -> BC.putStrLn "ready" >> sleepForever
    -- ignore SIGTERM, hold a write lock on the file named by the first
    -- argument (if any), say ready, never end
    "ignore-term" -> do
      _ <- installHandler sigTERM Ignore Nothing
      holdLock (arg 0)
      BC.putStrLn "ready"
      sleepForever
    -- start a grandchild that inherits stdout and ignores SIGTERM, then
    -- end: only killing the whole group closes stdout
    "grandchild" -> do
      self <- getExecutablePath
      envs <- getEnvironment
      let envs' = ("NOKORI_STUB_FORCE", "1") : ("NOKORI_STUB", "ignore-term") : filter ((`notElem` ["NOKORI_STUB", "NOKORI_STUB_FORCE"]) . fst) envs
      _ <- createProcess (proc self [arg 0]) {env = Just envs', std_out = Inherit, std_in = NoStream}
      threadDelay 200000
    -- echo every line back with a prefix; record what was read
    -- argument: file to record the lines read in
    "echo-lines" -> do
      let loop = do
            r <- try (BC.hGetLine stdin)
            case r of
              Left (_ :: IOException) -> pure ()
              Right line -> do
                BS.appendFile (arg 0) (line <> "\n")
                BS.hPut stdout ("echo:" <> line <> "\n")
                hFlush stdout
                loop
      loop
    _ -> do
      BC.hPutStrLn stderr "unknown stub behavior"
      exitWith (ExitFailure 97)
