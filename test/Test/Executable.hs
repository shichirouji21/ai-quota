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
import System.Directory (createDirectoryIfMissing, findExecutable)
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Control.Concurrent (forkIO, newEmptyMVar, putMVar, takeMVar)
import System.IO (hClose)
import System.Process (CreateProcess (..), StdStream (..), createProcess, proc, waitForProcess)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertFailure, testCase, (@?=))

tests :: TestTree
tests =
  testGroup
    "executable"
    [ testCase "--version" $ expect Nothing ["--version"] (ExitSuccess, "nokori 1.0.0\n", "")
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
