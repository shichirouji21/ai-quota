-- | Stub programs. The test executable is also every stub: a symbolic
-- link to it named @stub-<behavior>@ runs that behavior; one named @codex@
-- or @gh@ runs the scenario named by @NOKORI_STUB_CODEX@ or
-- @NOKORI_STUB_GH@, instead of the test suite. Stubs need no shell and no tool
-- on PATH, so they work in a build sandbox too.
module Test.Stub
  ( stubMain
  , installStubs
  , codexScenarios
  , ghScenarios
  ) where

import Control.Concurrent (threadDelay)
import Control.Exception (IOException, try)
import Data.IORef (newIORef, readIORef, writeIORef)
import Control.Monad (forM_, forever)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import Data.List (sort)
import System.Directory (createDirectoryIfMissing, createFileLink)
import System.Environment (getArgs, getEnvironment, getExecutablePath, getProgName, lookupEnv)
import System.Exit (ExitCode (..), exitWith)
import System.FilePath ((</>))
import System.IO (BufferMode (..), hFlush, hSetBinaryMode, hSetBuffering, stderr, stdin, stdout)
import System.Posix.IO (LockRequest (WriteLock), OpenFileFlags (..), OpenMode (ReadWrite), closeFd, defaultFileFlags, getLock, openFd, setLock)
import System.Posix.Process (executeFile)
import System.Posix.Signals (Handler (Ignore), installHandler, sigCHLD, sigTERM)
import System.IO (SeekMode (AbsoluteSeek))
import System.Process (CreateProcess (..), StdStream (..), createProcess, proc)

-- | Run as a stub when invoked under one of the stub names, or when
-- @NOKORI_STUB_FORCE@ is set (a stub's own children).
stubMain :: String -> Maybe String -> Maybe (IO ())
stubMain name force
  | Just behavior <- lookup name [(n, b) | (n, b) <- byName] = Just (runStub (Just behavior))
  | name `elem` codexScenarios || name `elem` ghScenarios = Just (runStub (Just name))
  | name `elem` stubNames || force == Just "1" = Just (runStub Nothing)
  | otherwise = Nothing

-- | Vendor names take their behavior from @NOKORI_STUB@.
stubNames :: [String]
stubNames = ["stub", "codex", "gh", "claude", "security"]

-- | @stub-<behavior>@ names select the behavior themselves; parameters
-- come as arguments.
byName :: [(String, String)]
byName = [("stub-" <> b, b) | b <- ["print", "big", "env", "sleep", "ignore-term", "grandchild", "echo-lines", "hold", "detach", "detach-stderr", "exec-ignoring-sigchld", "leak"]]

-- | Links to the test executable under every stub name, in the directory.
installStubs :: FilePath -> IO ()
installStubs dir = do
  self <- getExecutablePath
  forM_ (stubNames <> map fst byName <> codexScenarios <> ghScenarios) $ \n -> createFileLink self (dir </> n)

-- | Fake @gh api@ scenarios, also selectable by program name; the fixture
-- file then comes as the argument after the four real ones.
ghScenarios :: [String]
ghScenarios = ["gh-" <> s | s <- ["ok", "not-logged-in", "401", "403", "404", "502", "other", "garbage", "hang"]]

-- | Fake app-server scenarios, also selectable by program name; their
-- record and fixture files then come as the arguments after @--stdio@.
codexScenarios :: [String]
codexScenarios = ["codex-" <> s | s <- ["ok", "ok-batched", "rpc-error", "auth-error", "malformed", "oversized", "early-exit", "hang", "hang-group"]]


sleepForever :: IO ()
sleepForever = forever (threadDelay 1000000)

-- | Take a write lock on the file and keep it for the life of the process.
-- | Whether another process holds a write lock on the file.
lockTaken :: FilePath -> IO Bool
lockTaken path = do
  fd <- openFd path ReadWrite defaultFileFlags {creat = Just 0o600}
  r <- getLock fd (WriteLock, AbsoluteSeek, 0, 0)
  closeFd fd
  pure (maybe False (const True) r)

holdLock :: FilePath -> IO ()
holdLock "" = pure ()
holdLock path = do
  fd <- openFd path ReadWrite defaultFileFlags {creat = Just 0o600}
  setLock fd (WriteLock, AbsoluteSeek, 0, 0)

runStub :: Maybe String -> IO ()
runStub chosen = do
  mapM_ (`hSetBinaryMode` True) [stdin, stdout, stderr]
  hSetBuffering stdout NoBuffering
  name <- getProgName
  args0 <- getArgs
  -- every start is recorded first, whatever the arguments
  lookupEnv "NOKORI_STUB_STARTS" >>= mapM_ (\f -> BS.appendFile f (BC.pack (unwords (name : args0)) <> "\n"))
  lookupEnv "NOKORI_STUB_ENVLOG" >>= mapM_ (\f -> do
    vars <- getEnvironment
    BS.appendFile f (BC.pack (unwords (name <> ":" : sort (map fst vars))) <> "\n"))
  vendor <- case name of
    "codex" -> fmap ("codex-" <>) <$> lookupEnv "NOKORI_STUB_CODEX"
    "gh" -> fmap ("gh-" <>) <$> lookupEnv "NOKORI_STUB_GH"
    _ -> pure Nothing
  behavior <- maybe (maybe (maybe "" id <$> lookupEnv "NOKORI_STUB") pure vendor) pure chosen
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
    -- ignore SIGTERM, hold the lock named by the first argument, stay silent
    "hold" -> do
      _ <- installHandler sigTERM Ignore Nothing
      holdLock (arg 0)
      sleepForever
    -- start a member of its group that ignores SIGTERM, holds the lock
    -- named by the first argument and has no stdin, stdout or stderr (or,
    -- for detach-stderr, only stderr); once it holds the lock, print
    -- "done" and end normally
    b | b == "detach" || b == "detach-stderr" -> do
      self <- getExecutablePath
      envs <- getEnvironment
      let envs' = ("NOKORI_STUB_FORCE", "1") : ("NOKORI_STUB", "hold") : filter ((`notElem` ["NOKORI_STUB", "NOKORI_STUB_FORCE", "NOKORI_STUB_STARTS"]) . fst) envs
          errStream = if b == "detach-stderr" then Inherit else NoStream
      _ <- createProcess (proc self [arg 0]) {env = Just envs', std_in = NoStream, std_out = NoStream, std_err = errStream}
      let waitLock n = do
            held <- lockTaken (arg 0)
            if held || n <= (0 :: Int) then pure () else threadDelay 10000 >> waitLock (n - 1)
      waitLock 500
      BS.hPut stdout "done"
    -- a stand-in for a leaking nokori: NOKORI_STUB_LEAK on stdout, on
    -- stderr and in a file of $XDG_CACHE_HOME/nokori-meter
    "leak" -> do
      text <- maybe "" BC.pack <$> lookupEnv "NOKORI_STUB_LEAK"
      cache <- maybe "." id <$> lookupEnv "XDG_CACHE_HOME"
      createDirectoryIfMissing True (cache </> "nokori-meter")
      BS.writeFile (cache </> "nokori-meter" </> "leak.json") text
      BS.hPut stdout text
      BS.hPut stderr text
    -- ignore SIGCHLD, then become the program named by the first argument
    -- with the remaining arguments (the disposition survives exec)
    "exec-ignoring-sigchld" -> do
      _ <- installHandler sigCHLD Ignore Nothing
      executeFile (arg 0) False (drop 1 args) Nothing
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
    b | Just scenario <- stripCodex b -> fakeCodex scenario
    b | take 3 b == "gh-" -> fakeGh (drop 3 b)
    _ -> do
      BC.hPutStrLn stderr "unknown stub behavior"
      exitWith (ExitFailure 97)

stripCodex :: String -> Maybe String
stripCodex b = if take 6 b == "codex-" then Just (drop 6 b) else Nothing

-- | The exact client messages a correct client sends, written out here by
-- hand, not taken from the code under test.
expectedCodexLines :: [BS.ByteString]
expectedCodexLines =
  [ "{\"id\":1,\"method\":\"initialize\",\"params\":{\"clientInfo\":{\"name\":\"nokori-meter\",\"version\":\"1.0.0\"}}}"
  , "{\"method\":\"initialized\"}"
  , "{\"id\":2,\"method\":\"account/rateLimits/read\"}"
  ]

-- | A fake @codex app-server --stdio@. Every byte read from stdin is
-- appended to NOKORI_STUB_CODEX_RECORD (or the third argument), and what
-- it prints to NOKORI_STUB_CODEX_SENT. A line that is not the next expected
-- client message records VIOLATION and ends the fake with status 3.
fakeCodex :: String -> IO ()
fakeCodex scenario = do
  args <- getArgs
  let fromArg i = if length args > i then Just (args !! i) else Nothing
  recordFile <- maybe (fromArg 2) Just <$> lookupEnv "NOKORI_STUB_CODEX_RECORD"
  fixtureFile <- maybe (fromArg 3) Just <$> lookupEnv "NOKORI_STUB_CODEX_FIXTURE"
  sentFile <- lookupEnv "NOKORI_STUB_CODEX_SENT"
  -- what NOKORI_STUB_CODEX_STDERR names is written to stderr first
  lookupEnv "NOKORI_STUB_CODEX_STDERR" >>= mapM_ (\t -> do
    let b = BC.pack t <> "\n"
    maybe (pure ()) (`BS.appendFile` b) sentFile
    BS.hPut stderr b >> hFlush stderr)
  fixture <- maybe (pure "{}") BS.readFile fixtureFile
  buffer <- newIORef BS.empty
  let rec bytes = maybe (pure ()) (`BS.appendFile` bytes) recordFile
      say bytes = sayAll [bytes]
      -- several lines in one write
      sayAll ls = do
        let bytes = BS.concat (map (<> "\n") ls)
        maybe (pure ()) (`BS.appendFile` bytes) sentFile
        BS.hPut stdout bytes >> hFlush stdout
      -- the next line from stdin, recording raw bytes; Nothing at EOF
      nextLine = do
        buf <- readIORef buffer
        case BS.elemIndex 10 buf of
          Just i -> writeIORef buffer (BS.drop (i + 1) buf) >> pure (Just (BS.take i buf))
          Nothing -> do
            r <- try (BS.hGetSome stdin 65536)
            case r of
              Right chunk | not (BS.null chunk) -> rec chunk >> writeIORef buffer (buf <> chunk) >> nextLine
              Right _ -> pure Nothing
              Left (_ :: IOException) -> pure Nothing
      expect n = do
        l <- nextLine
        case l of
          Just line | line == expectedCodexLines !! n -> pure ()
          Nothing -> exitWith (ExitFailure 4)
          Just _ -> rec "\nVIOLATION\n" >> exitWith (ExitFailure 3)
      noiseLines =
        [ "{\"method\":\"account/rateLimits/updated\",\"params\":{}}"
        , "{\"id\":99,\"result\":{\"other\":true}}"
        , "{\"id\":\"srv-1\",\"method\":\"item/tool/requestUserInput\",\"params\":{}}"
        , ""
        ]
      noise = mapM_ say noiseLines
      initialize = expect 0 >> noise >> say "{\"id\":1,\"result\":{\"userAgent\":\"stub\"}}"
      readRequest = expect 1 >> expect 2
      untilEof = do
        l <- nextLine
        case l of
          Nothing -> pure ()
          Just _ -> rec "\nVIOLATION\n" >> exitWith (ExitFailure 3)
  case scenario of
    "ok" -> do
      initialize
      readRequest
      noise
      say ("{\"id\":2,\"result\":" <> BC.filter (/= '\n') fixture <> "}")
      untilEof
    -- the same answers, each burst of lines in a single write
    "ok-batched" -> do
      expect 0
      sayAll (noiseLines <> ["{\"id\":1,\"result\":{\"userAgent\":\"stub\"}}"])
      readRequest
      sayAll (noiseLines <> ["{\"id\":2,\"result\":" <> BC.filter (/= '\n') fixture <> "}"])
      untilEof
    "rpc-error" -> do
      initialize
      readRequest
      say "{\"id\":2,\"error\":{\"code\":-32601,\"message\":\"method not found CANARY-RPC-MESSAGE\"}}"
      untilEof
    "auth-error" -> do
      initialize
      readRequest
      say "{\"id\":2,\"error\":{\"code\":-32000,\"message\":\"not authenticated; run codex login CANARY-RPC-MESSAGE\"}}"
      untilEof
    "malformed" -> expect 0 >> say "not json at all" >> untilEof
    "oversized" -> expect 0 >> BS.hPut stdout (BC.replicate 2000000 'x') >> hFlush stdout >> sleepForever
    "early-exit" -> expect 0
    "hang" -> expect 0 >> sleepForever
    -- ignore SIGTERM, start a grandchild that ignores it too, holds the
    -- pipe and the lock named by NOKORI_STUB_LOCK, and never answer
    "hang-group" -> do
      _ <- installHandler sigTERM Ignore Nothing
      self <- getExecutablePath
      lock <- maybe "" id <$> lookupEnv "NOKORI_STUB_LOCK"
      holdLock (if null lock then "" else lock <> ".child")
      envs <- getEnvironment
      let envs' = ("NOKORI_STUB_FORCE", "1") : ("NOKORI_STUB", "hold") : filter ((`notElem` ["NOKORI_STUB", "NOKORI_STUB_FORCE"]) . fst) envs
      _ <- createProcess (proc self [lock]) {env = Just envs', std_out = Inherit, std_in = NoStream}
      expect 0
      sleepForever
    _ -> exitWith (ExitFailure 98)

-- | A fake @gh api /copilot_internal/user@: prints the fixture or fails as
-- the scenario says. Its arguments are recorded to NOKORI_STUB_GH_RECORD and
-- what it prints to NOKORI_STUB_GH_SENT.
fakeGh :: String -> IO ()
fakeGh scenario = do
  args <- getArgs
  recordFile <- lookupEnv "NOKORI_STUB_GH_RECORD"
  maybe (pure ()) (\f -> BS.appendFile f (BC.pack (unwords (take 4 args)) <> "\n")) recordFile
  fixtureFile <- maybe (if length args > 4 then Just (args !! 4) else Nothing) Just <$> lookupEnv "NOKORI_STUB_GH_FIXTURE"
  sentFile <- lookupEnv "NOKORI_STUB_GH_SENT"
  let sent b = maybe (pure ()) (`BS.appendFile` b) sentFile
      failWith code err = sent err >> BS.hPut stderr err >> exitWith (ExitFailure code)
  case scenario of
    "ok" -> maybe (pure "{}") BS.readFile fixtureFile >>= \b -> sent b >> BS.hPut stdout b
    "not-logged-in" -> failWith 4 "To get started with GitHub CLI, please run:  gh auth login\nCANARY-STDERR\n"
    "401" -> failWith 1 "gh: Bad credentials (HTTP 401)\nCANARY-STDERR\n"
    "403" -> failWith 1 "gh: Resource not accessible by integration (HTTP 403)\nCANARY-STDERR\n"
    "404" -> failWith 1 "gh: Not Found (HTTP 404)\n"
    "502" -> failWith 1 "gh: Bad Gateway (HTTP 502)\n"
    "other" -> failWith 7 "something else CANARY-STDERR\n"
    "garbage" -> BS.hPut stdout "<html>not json</html>"
    "hang" -> sleepForever
    _ -> exitWith (ExitFailure 98)

