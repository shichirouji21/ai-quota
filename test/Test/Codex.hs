-- | Codex: normalization of the answer, and the exchange against a fake
-- app-server that records every byte it receives.
module Test.Codex
  ( tests
  , redirect
  ) where

import Control.Exception (bracket)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import qualified Data.Text as T
import Data.Time (UTCTime)
import GHC.Clock (getMonotonicTime)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))

import Nokori.Model
import Nokori.Provider.Codex
import Nokori.Provider.Json (Obj, parseObject)
import Nokori.Seam.Process
import Nokori.Time (posixSeconds)
import Test.Stub (installStubs)
import Test.Support

fixturePath :: FilePath
fixturePath = "test/fixtures/codex/rate_limits_ok.json"

obj :: BS.ByteString -> IO Obj
obj = maybe (assertFailure "not an object") pure . parseObject

normalized :: BS.ByteString -> IO (Either Reason Snapshot)
normalized bytes = normalizeCodex at <$> obj bytes

epoch :: Integer -> Maybe UTCTime
epoch = posixSeconds

tests :: TestTree
tests =
  testGroup
    "codex"
    [ testGroup "normalization" normalizationTests
    , testGroup "exchange" exchangeTests
    ]

normalizationTests :: [TestTree]
normalizationTests =
  [ testCase "the fixture: a 5h and a weekly window, the plan, no credits" $ do
      r <- BS.readFile fixturePath >>= normalized
      r
        @?= Right
          Snapshot
            { snapFetchedAt = at
            , snapMetrics =
                [ (CodexFiveHour, Reported (ValueWindow (Window "5h" (mkPercent 27) (epoch 1788445200) (Just 300))))
                , (CodexWeekly, Reported (ValueWindow (Window "weekly" (mkPercent 59) (epoch 1788696000) (Just 10080))))
                ]
            , snapPlan = Just "plus"
            , snapNotes = [NoteCredits CreditsNone]
            , snapIgnored = 0
            }
  , testCase "only a weekly primary window (the shape seen live)" $ do
      r <- normalized "{\"rateLimits\":{\"planType\":\"pro\",\"primary\":{\"usedPercent\":12,\"resetsAt\":1788696000,\"windowDurationMins\":10080},\"secondary\":null}}"
      fmap snapMetrics r @?= Right [(CodexWeekly, Reported (ValueWindow (Window "weekly" (mkPercent 12) (epoch 1788696000) (Just 10080))))]
  , testCase "windows are named and classed by duration" $ do
      r <- normalized "{\"rateLimits\":{\"primary\":{\"usedPercent\":1,\"windowDurationMins\":1440},\"secondary\":{\"usedPercent\":2,\"windowDurationMins\":43200}}}"
      fmap (map (\(m, st) -> (m, nameOf st)) . snapMetrics) r @?= Right [(CodexFiveHour, "daily"), (CodexWeekly, "monthly")]
  , testCase "duration boundaries: 720 and 721 minutes, 1440 and 1441, 11520 and 11521" $ do
      let classed m = do
            r <- normalized ("{\"rateLimits\":{\"primary\":{\"usedPercent\":1,\"windowDurationMins\":" <> BC.pack (show (m :: Int)) <> "}}}")
            pure (fmap (map (\(k, st) -> (k, nameOf st)) . snapMetrics) r)
      rs <- mapM classed [720, 721, 1440, 1441, 11520, 11521]
      rs
        @?= map Right
          [ [(CodexFiveHour, "5h")]
          , [(CodexFiveHour, "daily")]
          , [(CodexFiveHour, "daily")]
          , [(CodexWeekly, "weekly")]
          , [(CodexWeekly, "weekly")]
          , [(CodexWeekly, "monthly")]
          ]
  , testCase "without durations the primary is 5h and the secondary weekly" $ do
      r <- normalized "{\"rateLimits\":{\"primary\":{\"usedPercent\":1},\"secondary\":{\"usedPercent\":2}}}"
      fmap (map (\(m, st) -> (m, nameOf st)) . snapMetrics) r @?= Right [(CodexFiveHour, "5h"), (CodexWeekly, "weekly")]
  , testCase "two windows of one class: the second is ignored and counted" $ do
      r <- normalized "{\"rateLimits\":{\"primary\":{\"usedPercent\":1,\"windowDurationMins\":300},\"secondary\":{\"usedPercent\":2,\"windowDurationMins\":600}}}"
      fmap (\s -> (map fst (snapMetrics s), snapIgnored s)) r @?= Right ([CodexFiveHour], 1)
  , testCase "depleted credits: no windows, limit reached, credits and plan kept" $ do
      r <- normalized "{\"rateLimits\":{\"primary\":null,\"secondary\":null,\"planType\":\"team\",\"rateLimitReachedType\":\"workspace_member_credits_depleted\",\"credits\":{\"hasCredits\":false,\"unlimited\":false,\"balance\":null}}}"
      r
        @?= Right
          (snapshot
             [ (CodexFiveHour, Absent (Unknown (UnknownLimitReached ReachedMemberCreditsDepleted)))
             , (CodexWeekly, Absent (Unknown (UnknownLimitReached ReachedMemberCreditsDepleted)))
             ])
            { snapPlan = Just "team"
            , snapNotes = [NoteLimitReached ReachedMemberCreditsDepleted, NoteCredits CreditsNone]
            }
  , testCase "null windows and no limit: no metrics, still an answer" $ do
      r <- normalized "{\"rateLimits\":{\"primary\":null,\"secondary\":null,\"planType\":\"plus\",\"rateLimitReachedType\":null}}"
      fmap snapMetrics r @?= Right []
  , testCase "unrecognized plan and limit state are not echoed" $ do
      r <- normalized "{\"rateLimits\":{\"planType\":\"CANARY-PLAN\",\"rateLimitReachedType\":\"CANARY-REACHED\"}}"
      fmap (\s -> (snapPlan s, snapNotes s)) r @?= Right (Just "unrecognized", [NoteLimitReached ReachedUnrecognized])
  , testCase "credits: unlimited, a balance, garbage" $ do
      let credits b = normalized ("{\"rateLimits\":{\"credits\":" <> b <> "}}")
      rs <- mapM credits ["{\"hasCredits\":true,\"unlimited\":true,\"balance\":null}", "{\"hasCredits\":true,\"unlimited\":false,\"balance\":\"12.50\"}", "{\"hasCredits\":true,\"unlimited\":false,\"balance\":\"CANARY\"}"]
      map (fmap snapNotes) rs @?= [Right [NoteCredits CreditsUnlimited], Right [NoteCredits (CreditsBalance 12.5)], Right [NoteCredits CreditsUnrecognized]]
  , testCase "used percent is clamped; an absurd exponent drops the window" $ do
      r <- normalized "{\"rateLimits\":{\"primary\":{\"usedPercent\":150,\"windowDurationMins\":300},\"secondary\":{\"usedPercent\":1e1000000000,\"windowDurationMins\":10080}}}"
      fmap snapMetrics r @?= Right [(CodexFiveHour, Reported (ValueWindow (Window "5h" (mkPercent 100) Nothing (Just 300))))]
  , testCase "no rateLimits object is a protocol error" $ do
      rs <- mapM normalized ["{}", "{\"rateLimits\":null}", "{\"rateLimits\":[1]}"]
      rs @?= replicate 3 (Left ReasonProtocolError)
  , testCase "the account id and other fields are dropped" $ do
      r <- normalized "{\"accountId\":\"CANARY-ACCOUNT\",\"rateLimits\":{\"limitName\":\"CANARY-NAME\",\"primary\":{\"usedPercent\":5}}}"
      assertBool "no canary" (not ("CANARY" `T.isInfixOf` T.pack (show r)))
  , testCase "RPC errors: authentication words mean not logged in" $ do
      a <- obj "{\"message\":\"Not authenticated; run codex login\"}"
      b <- obj "{\"message\":\"method not found\"}"
      c <- obj "{\"code\":1}"
      map classifyRpcError [a, b, c] @?= [Failed FailAuth ReasonNotLoggedIn, Failed FailError ReasonRpcError, Failed FailError ReasonRpcError]
  ]
  where
    nameOf = \case
      Reported (ValueWindow w) -> windowName w
      _ -> "?"

-- | Run a vendor program name as the named stub in the directory, with
-- extra arguments appended. Test-only: the real tool is never resolved.
redirect :: FilePath -> String -> [String] -> Processes -> Processes
redirect dir stub extra p =
  Processes
    { capture = \sp lim -> capture p (re sp) lim
    , session = \sp lim body -> session p (re sp) lim body
    }
  where
    re sp = sp {specProgram = dir </> stub, specArgs = specArgs sp <> extra}

fast :: StopTimes
fast = StopTimes 0.3 0.3 0.3

-- | Run the client against a fake scenario; the outcome and the bytes the
-- fake received.
withFake :: String -> (Processes -> IO a) -> IO (a, BS.ByteString)
withFake scenario act = withSystemTempDirectory "codex" $ \dir -> do
  installStubs dir
  let record = dir </> "received"
  BS.writeFile record ""
  bracket newRegistry (stopAll fast) $ \reg -> do
    r <- act (redirect dir ("codex-" <> scenario) [record, fixturePath] (realProcesses reg fast))
    received <- BS.readFile record
    pure (r, received)

exactMessages :: BS.ByteString
exactMessages =
  "{\"id\":1,\"method\":\"initialize\",\"params\":{\"clientInfo\":{\"name\":\"nokori-meter\",\"version\":\"1.0.0\"}}}\n{\"method\":\"initialized\"}\n{\"id\":2,\"method\":\"account/rateLimits/read\"}\n"

exchangeTests :: [TestTree]
exchangeTests =
  [ testCase "exactly the three messages, nothing more; notifications, foreign ids and server requests ignored" $ do
      (r, received) <- withFake "ok" $ \p -> fetchCodex p [] (pure at)
      received @?= exactMessages
      expected <- BS.readFile fixturePath >>= normalized
      r @?= either (Failed FailError) Answered expected
  , testCase "the fake rejects a client that sends turn/start (control)" $ do
      (r, received) <- withFake "ok" $ \p ->
        session p (codexSpec []) codexLimits $ \s -> do
          mapM_ (sessionSend s) (take 2 clientMessages)
          _ <- sessionSend s "{\"id\":2,\"method\":\"turn/start\",\"params\":{}}\n"
          let drain = sessionReadLine s >>= either pure (const drain)
          drain
      assertBool ("violation recorded: " <> show received) ("VIOLATION" `BS.isInfixOf` received)
      r @?= Right EndOfOutput
  , testCase "lines that arrive in one write are taken one by one" $ do
      (r, received) <- withFake "ok-batched" $ \p -> fetchCodex p [] (pure at)
      received @?= exactMessages
      expected <- BS.readFile fixturePath >>= normalized
      r @?= either (Failed FailError) Answered expected
  , testCase "the exchange's limits: 15 s, 1 MiB a line, 4 MiB in all" $
      (limitSeconds codexLimits, limitLine codexLimits, limitTotal codexLimits) @?= (15, 1048576, 4194304)
  , testCase "an RPC error is rpc_error and its text is not kept" $ do
      (r, received) <- withFake "rpc-error" $ \p -> fetchCodex p [] (pure at)
      r @?= Failed FailError ReasonRpcError
      received @?= exactMessages
  , testCase "an authentication error is auth_error" $ do
      (r, _) <- withFake "auth-error" $ \p -> fetchCodex p [] (pure at)
      r @?= Failed FailAuth ReasonNotLoggedIn
  , testCase "malformed JSON is a protocol error" $ do
      (r, _) <- withFake "malformed" $ \p -> fetchCodex p [] (pure at)
      r @?= Failed FailError ReasonProtocolError
  , testCase "an oversized line is response_too_large" $ do
      (r, _) <- withFake "oversized" $ \p -> fetchCodex p [] (pure at)
      r @?= Failed FailError ReasonResponseTooLarge
  , testCase "an early exit is a protocol error" $ do
      (r, _) <- withFake "early-exit" $ \p -> fetchCodex p [] (pure at)
      r @?= Failed FailError ReasonProtocolError
  , testCase "no answer is a timeout at the exchange's deadline" $ do
      t0 <- getMonotonicTime
      (r, _) <- withFake "hang" $ \p -> fetchCodex (shortLimit p) [] (pure at)
      t1 <- getMonotonicTime
      r @?= Failed FailError ReasonTimeout
      assertBool ("elapsed " <> show (t1 - t0)) (t1 - t0 < 3 + 1.5)
  , testCase "codex not on PATH is not_installed" $ withSystemTempDirectory "codex" $ \dir ->
      bracket newRegistry (stopAll fast) $ \reg -> do
        r <- fetchCodex (redirect dir "missing-codex" [] (realProcesses reg fast)) [] (pure at)
        r @?= Failed FailUnavailable ReasonNotInstalled
  , testCase "the client info carries the package version" $
      take 1 clientMessages @?= [BC.pack "{\"id\":1,\"method\":\"initialize\",\"params\":{\"clientInfo\":{\"name\":\"nokori-meter\",\"version\":\"1.0.0\"}}}\n"]
  ]
  where
    -- the 15 s production limit, shortened for the test
    shortLimit p = p {session = \sp _ body -> session p sp codexLimits {limitSeconds = 3} body}
