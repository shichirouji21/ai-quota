-- | Tests of the built executable, started in a hermetic environment:
-- a temporary home, configuration and cache, an empty PATH directory and
-- @LC_ALL=C@. The executable is @NOKORI_EXE@ when set, otherwise the
-- @nokori@ that the test runner puts on PATH; when neither exists these
-- tests fail.
module Test.Executable (tests) where

import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Control.Concurrent (threadDelay)
import Data.Bits ((.&.))
import Data.List (isPrefixOf, sortOn)
import GHC.Clock (getMonotonicTime)
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, doesFileExist, findExecutable, listDirectory, makeAbsolute)
import System.Posix.Files (fileMode, getFileStatus)
import Test.Process (lockHeld)
import Test.Stub (installStubs)
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Control.Concurrent (forkIO, newEmptyMVar, putMVar, takeMVar)
import System.IO (hClose)
import System.Process (CreateProcess (..), StdStream (..), createProcess, proc, waitForProcess)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertFailure, testCase, (@?=))

tests :: TestTree
tests =
  testGroup
    "executable"
    $ endToEndTests <> [ testCase "--version" $ expect Nothing ["--version"] (ExitSuccess, "nokori 1.0.0\n", "")
    , testCase "--help does not read an invalid configuration" $ do
        (code, out, err) <- runNokori (Just invalidConfig) ["--help"]
        (code, T.take 20 out, err) @?= (ExitSuccess, "Usage: nokori [OPTIO", "")
    , testCase "--version does not read an invalid configuration" $
        expect (Just invalidConfig) ["--version"] (ExitSuccess, "nokori 1.0.0\n", "")
    , testCase "an invalid option exits 2 with nothing on stdout" $
        expect Nothing ["--bogus"] (ExitFailure 2, "", "nokori: unknown option --bogus\nTry 'nokori --help'.\n")
    , testCase "+RTS is an argument, not a runtime option" $
        expect Nothing ["+RTS", "-s", "-RTS"] (ExitFailure 2, "", "nokori: unexpected argument at position 1\nTry 'nokori --help'.\n")
    , testCase "a non-ASCII argument under LC_ALL=C" $
        expect Nothing ["--provider", "c\x00f6\&dex"] (ExitFailure 2, "", "nokori: unknown provider; expected codex, copilot or claude\nTry 'nokori --help'.\n")
    , testCase "an invalid configuration exits 2, naming file, position and key" $
        expect (Just invalidConfig) []
          ( ExitFailure 2
          , ""
          , "nokori: ~/.config/nokori-meter/config.toml:2:8: providers.claude.mode: expected one of \"auto\", \"subscription\", \"enterprise\", \"console\"\n"
          )
    , testCase "a configuration with non-ASCII comments is read under LC_ALL=C" $
        expect (Just (TE.encodeUtf8 "# \x6b8b\x308a \x2014 caf\x00e9\n[providers.codex]\nenabled = false\n")) ["--provider", "codex"]
          (ExitFailure 2, "", "nokori: provider codex is disabled in ~/.config/nokori-meter/config.toml\n")
    , testCase "a configuration that is not UTF-8" $
        expect (Just (BS.pack [0x23, 0xff, 0x0a])) []
          (ExitFailure 2, "", "nokori: ~/.config/nokori-meter/config.toml: the file is not valid UTF-8\n")
    , testCase "a configuration path that is a directory" $ do
        r <- withHermetic $ \home envs -> do
          createDirectoryIfMissing True (home </> ".config" </> "nokori-meter" </> "config.toml")
          invoke envs []
        r @?= (ExitFailure 2, "", "nokori: ~/.config/nokori-meter/config.toml: cannot read the configuration file\n")
    , testCase "XDG_CONFIG_HOME is used when absolute" $ do
        r <- withHermetic $ \home envs -> do
          let xdg = home </> "xdg"
          createDirectoryIfMissing True (xdg </> "nokori-meter")
          BS.writeFile (xdg </> "nokori-meter" </> "config.toml") "[providers.copilot]\nenabled = false\n"
          invoke (("XDG_CONFIG_HOME", xdg) : envs) ["--provider", "copilot"]
        r @?= (ExitFailure 2, "", "nokori: provider copilot is disabled in ~/xdg/nokori-meter/config.toml\n")
    ]

invalidConfig :: BS.ByteString
invalidConfig = BC.pack "[providers.claude]\nmode = \"team\"\n"

expect :: Maybe BS.ByteString -> [String] -> (ExitCode, Text, Text) -> Assertion
expect config args want = runNokori config args >>= (@?= want)

runNokori :: Maybe BS.ByteString -> [String] -> IO (ExitCode, Text, Text)
runNokori config args = withHermetic $ \home envs -> do
  case config of
    Nothing -> pure ()
    Just bytes -> do
      createDirectoryIfMissing True (home </> ".config" </> "nokori-meter")
      BS.writeFile (home </> ".config" </> "nokori-meter" </> "config.toml") bytes
  invoke envs args

-- | A fresh temporary home with every vendor and XDG location inside it.
withHermetic :: (FilePath -> [(String, String)] -> IO a) -> IO a
withHermetic action = withSystemTempDirectory "nokori-exe" $ \dir -> do
  let home = dir </> "home"
      bin = dir </> "bin"
  mapM_ (createDirectoryIfMissing True) [home, bin, dir </> "cache"]
  action
    home
    [ ("HOME", home)
    , ("XDG_CACHE_HOME", dir </> "cache")
    , ("PATH", bin)
    , ("CLAUDE_CONFIG_DIR", home </> ".claude-test")
    , ("CODEX_HOME", home </> ".codex-test")
    , ("GH_CONFIG_DIR", home </> ".gh-test")
    , ("LC_ALL", "C")
    , ("TERM", "dumb")
    ]

-- | Run with the given environment only; stdout and stderr are read as
-- bytes and decoded as UTF-8, whatever the test runner's locale.
invoke :: [(String, String)] -> [String] -> IO (ExitCode, Text, Text)
invoke envs args = do
  exe <- nokoriExe
  (Just hin, Just hout, Just herr, ph) <-
    createProcess (proc exe args) {env = Just envs, std_in = CreatePipe, std_out = CreatePipe, std_err = CreatePipe}
  hClose hin
  outVar <- newEmptyMVar
  _ <- forkIO (BS.hGetContents hout >>= putMVar outVar)
  err <- BS.hGetContents herr
  out <- takeMVar outVar
  code <- waitForProcess ph
  pure (code, TE.decodeUtf8Lenient out, TE.decodeUtf8Lenient err)

nokoriExe :: IO FilePath
nokoriExe = do
  fromEnv <- lookupEnv "NOKORI_EXE"
  case fromEnv of
    Just p | not (null p) -> pure p
    _ -> findExecutable "nokori" >>= maybe (assertFailure "no nokori executable: set NOKORI_EXE") pure

-- ---------------------------------------------------------------------------
-- End to end, with stub vendor programs on PATH

-- | A hermetic scene: a temporary home with Codex and gh logins (file
-- stamps only), stub vendor programs as the only PATH entry, a cache
-- directory, Claude disabled by configuration (its Keychain and network
-- are never reached in these tests) and no usable TLS trust.
data Scene = Scene
  { sceneDir :: FilePath
  , sceneHome :: FilePath
  , sceneCache :: FilePath
  , sceneEnv :: [(String, String)]
  }

withScene :: (Scene -> IO a) -> IO a
withScene act = withSystemTempDirectory "nokori-e2e" $ \dir -> do
  let home = dir </> "home"
      bin = dir </> "bin"
      cache = dir </> "cache"
  mapM_ (createDirectoryIfMissing True) [home </> ".codex", home </> ".gh", home </> ".config" </> "nokori-meter", bin]
  installStubs bin
  BS.writeFile (home </> ".codex" </> "auth.json") "{}"
  BS.writeFile (home </> ".gh" </> "hosts.yml") "github.com:\n"
  BS.writeFile (home </> ".config" </> "nokori-meter" </> "config.toml") "[providers.claude]\nenabled = false\n"
  codexFixture <- makeAbsolute "test/fixtures/codex/rate_limits_ok.json"
  ghFixture <- makeAbsolute "test/fixtures/copilot/user_business.json"
  act
    Scene
      { sceneDir = dir
      , sceneHome = home
      , sceneCache = cache
      , sceneEnv =
          [ ("HOME", home)
          , ("XDG_CACHE_HOME", cache)
          , ("PATH", bin)
          , ("CODEX_HOME", home </> ".codex")
          , ("GH_CONFIG_DIR", home </> ".gh")
          , ("CLAUDE_CONFIG_DIR", home </> ".claude-test")
          , ("SSL_CERT_FILE", dir </> "no-such-bundle.pem")
          , ("LC_ALL", "C")
          , ("TERM", "dumb")
          , ("TZ", "UTC")
          , ("NOKORI_STUB_CODEX", "ok")
          , ("NOKORI_STUB_CODEX_FIXTURE", codexFixture)
          , ("NOKORI_STUB_CODEX_RECORD", dir </> "codex.record")
          , ("NOKORI_STUB_CODEX_SENT", dir </> "codex.sent")
          , ("NOKORI_STUB_GH", "ok")
          , ("NOKORI_STUB_GH_FIXTURE", ghFixture)
          , ("NOKORI_STUB_GH_RECORD", dir </> "gh.record")
          , ("NOKORI_STUB_GH_SENT", dir </> "gh.sent")
          ]
      }

-- | Run nokori in the scene with some variables replaced.
runIn :: Scene -> [(String, String)] -> [String] -> IO (ExitCode, Text, Text)
runIn scene overrides = invoke (overrides <> [kv | kv@(k, _) <- sceneEnv scene, k `notElem` map fst overrides])

-- | How many times a stub vendor was started (from its record).
starts :: Scene -> String -> IO Int
starts scene vendor = do
  let f = sceneDir scene </> (vendor <> ".record")
      started = if vendor == "gh" then ("api" `BC.isPrefixOf`) else ("{\"id\":1," `BC.isPrefixOf`)
  exists <- doesFileExist f
  if not exists then pure 0 else length . filter started . BC.lines <$> BS.readFile f

-- | Replace the first occurrence.
replaceOnce :: BS.ByteString -> BS.ByteString -> BS.ByteString -> BS.ByteString
replaceOnce old new bytes =
  let (a, b) = BS.breakSubstring old bytes
  in if BS.null b then bytes else a <> new <> BS.drop (BS.length old) b

writeConfig :: Scene -> BS.ByteString -> IO ()
writeConfig scene = BS.writeFile (sceneHome scene </> ".config" </> "nokori-meter" </> "config.toml")

-- | Every file under a directory, with its contents.
filesUnder :: FilePath -> IO [(FilePath, BS.ByteString)]
filesUnder dir = do
  exists <- doesDirectoryExist dir
  if not exists
    then pure []
    else do
      names <- listDirectory dir
      concat <$> mapM (\n -> do
        let p = dir </> n
        isDir <- doesDirectoryExist p
        if isDir then filesUnder p else (\b -> [(p, b)]) <$> BS.readFile p) names

-- | The canary scan: every canary found in the given texts.
leaks :: [BS.ByteString] -> [BS.ByteString] -> [BS.ByteString]
leaks canaries texts = [c | c <- canaries, any (c `BS.isInfixOf`) texts]

endToEndTests :: [TestTree]
endToEndTests =
  [ testCase "status line from stub vendors" $ withScene $ \scene -> do
      r <- runIn scene [] ["--statusline"]
      r @?= (ExitSuccess, "codex 5h:27% wk:59% | copilot premium:12%\n", "")
  , testCase "every format under LC_ALL=C; compact output carries UTF-8 bytes" $ withScene $ \scene -> do
      json@(_, j, _) <- runIn scene [] ["--json"]
      compact@(_, c, _) <- runIn scene [] ["--compact"]
      status <- runIn scene [] ["--statusline"]
      human@(_, h, _) <- runIn scene [] []
      mapM_ (\(code, _, err) -> (code, err) @?= (ExitSuccess, "")) [json, compact, status, human]
      assertBool (T.unpack c) ("5h 27% \x00b7 weekly 59%" `T.isInfixOf` c)
      assertBool "schema" ("\"schema_version\": 2" `T.isInfixOf` j)
      assertBool "ASCII bars off a terminal" ("[###-------]" `T.isInfixOf` h)
  , testCase "a disabled provider is never started; enabled, it is (control)" $ withScene $ \scene -> do
      writeConfig scene "[providers.claude]\nenabled = false\n[providers.copilot]\nenabled = false\n"
      _ <- runIn scene [] ["--no-cache"]
      disabled <- (,) <$> starts scene "codex" <*> starts scene "gh"
      writeConfig scene "[providers.claude]\nenabled = false\n"
      _ <- runIn scene [] ["--no-cache"]
      enabled <- (,) <$> starts scene "codex" <*> starts scene "gh"
      (disabled, enabled) @?= ((1, 0), (2, 1))
  , testCase "--provider starts only that provider" $ withScene $ \scene -> do
      _ <- runIn scene [] ["--provider", "copilot", "--no-cache"]
      (,) <$> starts scene "codex" <*> starts scene "gh" >>= (@?= (0, 1))
  , testCase "a usage error and --help start nothing" $ withScene $ \scene -> do
      writeConfig scene "[providers.codex]\nenabled = \"yes\"\n"
      (code, out, _) <- runIn scene [] []
      _ <- runIn scene [] ["--help"]
      (code, out) @?= (ExitFailure 2, "")
      (,) <$> starts scene "codex" <*> starts scene "gh" >>= (@?= (0, 0))
  , testCase "a second run within the TTL starts no process; --no-cache starts them again" $ withScene $ \scene -> do
      first <- runIn scene [] ["--statusline"]
      second <- runIn scene [] ["--statusline"]
      afterHit <- (,) <$> starts scene "codex" <*> starts scene "gh"
      third <- runIn scene [] ["--statusline", "--no-cache"]
      afterBypass <- (,) <$> starts scene "codex" <*> starts scene "gh"
      (afterHit, afterBypass) @?= ((1, 1), (2, 2))
      (first, second, third) @?= (first, first, first)
  , testCase "cache directory 0700, entries 0600, one per source" $ withScene $ \scene -> do
      _ <- runIn scene [] []
      let dir = sceneCache scene </> "nokori-meter"
      names <- listDirectory dir
      let names' = filter (not . ("." `isPrefixOf`)) names
      (length names, sortOn id names') @?= (2, ["codex_app_server.json", "copilot_user.json"])
      dirMode <- fileMode' dir
      modes <- mapM (fileMode' . (dir </>)) names'
      (dirMode, modes) @?= (0o700, [0o600, 0o600])
  , testCase "a cache of the previous program is never read" $ withScene $ \scene -> do
      let old = sceneCache scene </> "ai-quota"
      createDirectoryIfMissing True old
      mapM_ (\n -> BS.writeFile (old </> n) "{\"provider\":\"codex\",\"fetched_at\":9999999999,\"status\":\"ok\",\"windows\":[]}") ["codex.json", "copilot.json"]
      r <- runIn scene [] ["--statusline"]
      r @?= (ExitSuccess, "codex 5h:27% wk:59% | copilot premium:12%\n", "")
      (,) <$> starts scene "codex" <*> starts scene "gh" >>= (@?= (1, 1))
  , testCase "a rewritten login file misses the cache" $ withScene $ \scene -> do
      _ <- runIn scene [] []
      threadDelay 20000
      BS.writeFile (sceneHome scene </> ".gh" </> "hosts.yml") "github.com:\n  user: someone-else\n"
      _ <- runIn scene [] []
      (,) <$> starts scene "codex" <*> starts scene "gh" >>= (@?= (1, 2))
  , testCase "a token variable for gh disables its cache" $ withScene $ \scene -> do
      _ <- runIn scene [("GH_TOKEN", "CANARY-GH-TOKEN")] []
      (_, out, err) <- runIn scene [("GH_TOKEN", "CANARY-GH-TOKEN")] ["--json", "--debug"]
      starts scene "gh" >>= (@?= 2)
      assertBool "token not shown" (not ("CANARY" `T.isInfixOf` (out <> err)))
  , testCase "canaries reach the providers and leave through no output, stderr or cache file" $ withScene $ \scene -> do
      let canaryDir = sceneDir scene </> "canary"
      createDirectoryIfMissing True canaryDir
      codexFixture <- BS.readFile "test/fixtures/codex/rate_limits_ok.json"
      ghFixture <- BS.readFile "test/fixtures/copilot/user_business.json"
      let codexCanary = replaceOnce "\"rateLimits\": {" "\"accountId\": \"CANARY-CODEX-ACCOUNT\", \"rateLimits\": {\"limitName\": \"CANARY-LIMIT-NAME\"," codexFixture
          ghCanary = replaceOnce "\"login\": \"REDACTED_USER\"" "\"login\": \"canary-alice-example\", \"organization_name\": \"CANARY Org Inc\", \"tracking\": \"ghu_CANARYTOKEN0123456789\"" ghFixture
          canaries = ["CANARY", "canary", "alice", "ghu_", "CANARY-CODEX-STDERR", "CANARY-RPC-MESSAGE", "CANARY-STDERR"]
      BS.writeFile (canaryDir </> "codex.json") codexCanary
      BS.writeFile (canaryDir </> "gh.json") ghCanary
      let fixtures = [("NOKORI_STUB_CODEX_FIXTURE", canaryDir </> "codex.json"), ("NOKORI_STUB_GH_FIXTURE", canaryDir </> "gh.json")]
      answers <- mapM (runIn scene fixtures) [["--debug"], ["--json", "--debug"], ["--compact"], ["--statusline"]]
      let stderrCanary = ("NOKORI_STUB_CODEX_STDERR", "CANARY-CODEX-STDERR token=sk-CANARY alice@example.com")
      failures <- mapM (runIn scene [("NOKORI_STUB_CODEX", "rpc-error"), ("NOKORI_STUB_GH", "not-logged-in"), stderrCanary]) [["--debug", "--no-cache"], ["--json", "--debug", "--no-cache"]]
      sent <- mapM (BS.readFile . (sceneDir scene </>)) ["codex.sent", "gh.sent"]
      -- each canary was in what the providers received
      leaks canaries sent @?= canaries
      cacheFiles <- filesUnder (sceneCache scene)
      assertBool "cache files written" (not (null cacheFiles))
      let outputs = concat [[TE.encodeUtf8 o, TE.encodeUtf8 e] | (_, o, e) <- answers <> failures] <> map snd cacheFiles
      leaks canaries outputs @?= []
  , testCase "a GitHub account without Copilot access, in every format" $ withScene $ \scene -> do
      noAccess <- makeAbsolute "test/fixtures/copilot/user_no_access.json"
      let run' = runIn scene [("NOKORI_STUB_GH_FIXTURE", noAccess)] . (["--provider", "copilot", "--no-cache"] <>)
      status <- run' ["--statusline"]
      compact <- run' ["--compact"]
      human <- run' []
      (jcode, json, jerr) <- run' ["--json"]
      status @?= (ExitSuccess, "copilot premium:n/a\n", "")
      compact @?= (ExitSuccess, "copilot  premium_interactions n/a\n", "")
      human
        @?= ( ExitSuccess
            , T.unlines
                [ "NOKORI METER"
                , ""
                , "Copilot"
                , "  premium_interactions not applicable: this GitHub account has no Copilot access"
                , "  plan                 individual"
                ]
            , ""
            )
      (jcode, jerr) @?= (ExitSuccess, "")
      let absent = "{\n          \"metric\": \"copilot.premium_requests\",\n          \"state\": \"not_applicable\",\n          \"reason\": \"no_copilot_access\",\n          \"message\": \"not applicable: this GitHub account has no Copilot access\"\n        }"
      assertBool (T.unpack json) (absent `T.isInfixOf` json && "\"status\": \"ok\"" `T.isInfixOf` json && "\"plan\": \"individual\"" `T.isInfixOf` json)
  , testCase "no canary of the no-access answer leaves through any format, stderr or the cache" $ withScene $ \scene -> do
      noAccess <- makeAbsolute "test/fixtures/copilot/user_no_access.json"
      fixtureBytes <- BS.readFile noAccess
      let canaries = ["CANARY", "canary", "alice", "98765432"]
      leaks canaries [fixtureBytes] @?= canaries
      answers <- mapM (runIn scene [("NOKORI_STUB_GH_FIXTURE", noAccess)] . (["--provider", "copilot"] <>)) [["--debug"], ["--json", "--debug"], ["--compact"], ["--statusline"]]
      cacheFiles <- filesUnder (sceneCache scene)
      assertBool "the answer was cached" (not (null cacheFiles))
      leaks canaries (concat [[TE.encodeUtf8 o, TE.encodeUtf8 e] | (_, o, e) <- answers] <> map snd cacheFiles) @?= []
  , testCase "the canary scan finds a leak (control)" $
      leaks ["CANARY"] ["ok", "a CANARY here"] @?= ["CANARY"]
  , testCase "exit 1 when every provider fails" $ withScene $ \scene -> do
      r <- runIn scene [("NOKORI_STUB_CODEX", "malformed"), ("NOKORI_STUB_GH", "not-logged-in")] ["--statusline"]
      r @?= (ExitFailure 1, "codex err | copilot auth\n", "")
  , testCase "a Codex that ignores SIGTERM and whose grandchild holds the pipe: Copilot intact, output in time, no process left" $ withScene $ \scene -> do
      let lock = sceneDir scene </> "lock"
          childLock = lock <> ".child"
      t0 <- getMonotonicTime
      r <- runIn scene [("NOKORI_STUB_CODEX", "hang-group"), ("NOKORI_STUB_LOCK", lock)] ["--statusline", "--no-cache"]
      t1 <- getMonotonicTime
      r @?= (ExitSuccess, "codex err | copilot premium:12%\n", "")
      -- the Codex exchange's own 15 s limit, the 2 s kill grace, start-up
      assertBool ("elapsed " <> show (t1 - t0)) (t1 - t0 >= 15 && t1 - t0 < 15 + 2.5 + 3)
      taken <- mapM doesFileExist [childLock, lock]
      assertBool "child and grandchild took their locks (control)" (and taken)
      held <- mapM lockHeld [childLock, lock]
      held @?= [False, False]
  , testCase "a Codex answering garbage leaves Copilot intact" $ withScene $ \scene -> do
      r <- runIn scene [("NOKORI_STUB_CODEX", "malformed")] ["--statusline", "--no-cache"]
      r @?= (ExitSuccess, "codex err | copilot premium:12%\n", "")
  , testCase "local times use the built-in zone database when the system has none" $ withScene $ \scene -> do
      let emptyZones = sceneDir scene </> "zoneinfo"
      createDirectoryIfMissing True emptyZones
      (_, cph, _) <- runIn scene [("TZ", "Europe/Copenhagen"), ("TZDIR", emptyZones)] ["--provider", "copilot"]
      (_, utc', _) <- runIn scene [("TZ", "UTC"), ("TZDIR", emptyZones)] ["--provider", "copilot", "--no-cache"]
      assertBool (T.unpack cph) ("reset 02:00" `T.isInfixOf` cph)
      assertBool (T.unpack utc') ("reset 00:00" `T.isInfixOf` utc')
  ]
  where
    fileMode' p = fromIntegral . (.&. 0o777) . fileMode <$> getFileStatus p :: IO Int
