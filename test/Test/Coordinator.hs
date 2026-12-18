-- | The coordinator: isolation, the deadline and the cache, with fake jobs.
module Test.Coordinator (tests) where

import Control.Concurrent (threadDelay)
import Control.Exception (uninterruptibleMask_)
import Data.IORef
import Data.Text (Text)
import Data.Time (UTCTime, addUTCTime)
import Foreign.C.Types (CUInt (..))
import GHC.Clock (getMonotonicTime)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, testCase, (@?=))

import Nokori.Cache
import Nokori.Coordinator
import Nokori.Model
import Test.Support

foreign import ccall safe "sleep" c_sleep :: CUInt -> IO CUInt

data Fake = Fake
  { fakeEntries :: IORef [(SourceId, Entry)]
  , fakeLoads :: IORef Int
  , fakeSaves :: IORef Int
  , fakeNow :: IORef UTCTime
  }

newFake :: IO Fake
newFake = Fake <$> newIORef [] <*> newIORef 0 <*> newIORef 0 <*> newIORef at

files :: Fake -> CacheFiles
files f =
  CacheFiles
    { loadEntry = \src -> modifyIORef' (fakeLoads f) (+ 1) >> lookup src <$> readIORef (fakeEntries f)
    , saveEntry = \e -> do
        modifyIORef' (fakeSaves f) (+ 1)
        modifyIORef' (fakeEntries f) (\es -> (entrySource e, e) : filter ((/= entrySource e) . fst) es)
    }

-- | A counting job.
counted :: SourceId -> IO (Maybe Text) -> IO SourceOutcome -> IO (Job, IORef Int)
counted src identity fetch = do
  n <- newIORef 0
  pure (Job src 45 identity (modifyIORef' n (+ 1) >> fetch), n)

answer :: SourceOutcome
answer = Answered (snapshot [(CodexWeekly, window "weekly" 50 Nothing Nothing)])

runWith :: Fake -> Maybe CacheFiles -> Double -> [Job] -> IO ([SourceRun], Double)
runWith fake cache secs jobs = do
  t0 <- getMonotonicTime
  rs <- runJobs (readIORef (fakeNow fake)) cache (t0 + secs) jobs
  t1 <- getMonotonicTime
  pure (rs, t1 - t0)

outcomes :: [SourceRun] -> [SourceOutcome]
outcomes = map runOutcome

caches :: [SourceRun] -> [CacheUse]
caches = map runCache

within :: Double -> Double -> Double -> Assertion
within lo hi x = assertBool ("elapsed " <> show x) (x >= lo && x < hi)

tests :: TestTree
tests =
  testGroup
    "coordinator"
    [ testCase "one run per job, in order, timed" $ do
        fake <- newFake
        (rs, _) <- runWith fake Nothing 5 [Job SourceCodexAppServer 45 (pure Nothing) (pure answer), Job SourceCopilotUser 45 (pure Nothing) (pure (Failed FailAuth ReasonNotLoggedIn))]
        map runSource rs @?= [SourceCodexAppServer, SourceCopilotUser]
        outcomes rs @?= [answer, Failed FailAuth ReasonNotLoggedIn]
        assertBool "elapsed recorded" (all ((/= Nothing) . runElapsed) rs)
    , testCase "jobs run concurrently" $ do
        fake <- newFake
        let slow = threadDelay 400000 >> pure answer
        (_, elapsed) <- runWith fake Nothing 5 [Job SourceCodexAppServer 45 (pure Nothing) slow, Job SourceCopilotUser 45 (pure Nothing) slow, Job SourceClaudeSession 45 (pure Nothing) slow]
        within 0.4 1.0 elapsed
    , testGroup
        "isolation"
        [ testCase "a job that throws fails alone" $ do
            fake <- newFake
            (rs, _) <- runWith fake Nothing 5 [Job SourceCodexAppServer 45 (pure Nothing) (ioError (userError "token=CANARY")), Job SourceCopilotUser 45 (pure Nothing) (pure answer)]
            outcomes rs @?= [Failed FailError ReasonInternal, answer]
        , testCase "a job whose answer hides an error fails alone" $ do
            fake <- newFake
            let garbage = Answered (snapshot [(CodexWeekly, error "garbage")])
            (rs, _) <- runWith fake Nothing 5 [Job SourceCodexAppServer 45 (pure Nothing) (pure garbage), Job SourceCopilotUser 45 (pure Nothing) (pure answer)]
            outcomes rs @?= [Failed FailError ReasonInternal, answer]
        , testCase "an identity that throws means not cached, and the fetch still runs" $ do
            fake <- newFake
            (j, n) <- counted SourceCodexAppServer (ioError (userError "boom")) (pure answer)
            (rs, _) <- runWith fake (Just (files fake)) 5 [j]
            outcomes rs @?= [answer]
            (,) <$> readIORef n <*> readIORef (fakeSaves fake) >>= (@?= (1, 0))
        ]
    , testGroup
        "deadline"
        [ testCase "a job that never ends is cut at the deadline; the others answer" $ do
            fake <- newFake
            (rs, elapsed) <- runWith fake Nothing 0.5 [Job SourceCodexAppServer 45 (pure Nothing) (threadDelay 60000000 >> pure answer), Job SourceCopilotUser 45 (pure Nothing) (pure answer)]
            outcomes rs @?= [Failed FailError ReasonTimeout, answer]
            within 0.5 0.8 elapsed
        , testCase "a job blocked under an uninterruptible mask cannot delay the run" $ do
            fake <- newFake
            entered <- newIORef False
            (rs, elapsed) <- runWith fake Nothing 0.5 [Job SourceCodexAppServer 45 (pure Nothing) (uninterruptibleMask_ (writeIORef entered True >> threadDelay 30000000) >> pure answer)]
            readIORef entered >>= assertBool "the job reached its blocking stage"
            outcomes rs @?= [Failed FailError ReasonTimeout]
            within 0.5 0.8 elapsed
        , testCase "a job blocked in a safe foreign call cannot delay the run" $ do
            fake <- newFake
            entered <- newIORef False
            (rs, elapsed) <- runWith fake Nothing 0.5 [Job SourceCodexAppServer 45 (pure Nothing) (writeIORef entered True >> c_sleep 30 >> pure answer)]
            readIORef entered >>= assertBool "the job reached its blocking stage"
            outcomes rs @?= [Failed FailError ReasonTimeout]
            within 0.5 0.8 elapsed
        ]
    , testGroup
        "cache"
        [ testCase "a miss fetches and stores; the same identity then hits without fetching" $ do
            fake <- newFake
            (j, n) <- counted SourceCodexAppServer (pure (Just "fp")) (pure answer)
            (r1, _) <- runWith fake (Just (files fake)) 5 [j]
            modifyIORef' (fakeNow fake) (addUTCTime 10)
            (r2, _) <- runWith fake (Just (files fake)) 5 [j]
            readIORef n >>= (@?= 1)
            (caches r1, caches r2) @?= ([Fresh], [FromCache 10])
            outcomes r2 @?= outcomes r1
            map runElapsed r2 @?= [Nothing]
        , testCase "another identity misses" $ do
            fake <- newFake
            ident <- newIORef "fp1"
            (j, n) <- counted SourceCodexAppServer (Just <$> readIORef ident) (pure answer)
            _ <- runWith fake (Just (files fake)) 5 [j]
            writeIORef ident "fp2"
            (r2, _) <- runWith fake (Just (files fake)) 5 [j]
            readIORef n >>= (@?= 2)
            caches r2 @?= [Fresh]
        , testCase "past the TTL misses" $ do
            fake <- newFake
            (j, n) <- counted SourceCodexAppServer (pure (Just "fp")) (pure answer)
            _ <- runWith fake (Just (files fake)) 5 [j]
            modifyIORef' (fakeNow fake) (addUTCTime 46)
            _ <- runWith fake (Just (files fake)) 5 [j]
            readIORef n >>= (@?= 2)
        , testCase "without the cache no identity is computed" $ do
            fake <- newFake
            calls <- newIORef (0 :: Int)
            let j = Job SourceCodexAppServer 45 (modifyIORef' calls (+ 1) >> pure (Just "fp")) (pure answer)
            (rs, _) <- runWith fake Nothing 5 [j]
            outcomes rs @?= [answer]
            readIORef calls >>= (@?= 0)
        , testCase "without the cache nothing is read or written" $ do
            fake <- newFake
            (j, n) <- counted SourceCodexAppServer (pure (Just "fp")) (pure answer)
            _ <- runWith fake Nothing 5 [j]
            _ <- runWith fake Nothing 5 [j]
            (,,) <$> readIORef n <*> readIORef (fakeLoads fake) <*> readIORef (fakeSaves fake) >>= (@?= (2, 0, 0))
        , testCase "a source without identity is neither read nor written" $ do
            fake <- newFake
            (j, n) <- counted SourceCodexAppServer (pure Nothing) (pure answer)
            _ <- runWith fake (Just (files fake)) 5 [j]
            _ <- runWith fake (Just (files fake)) 5 [j]
            (,,) <$> readIORef n <*> readIORef (fakeLoads fake) <*> readIORef (fakeSaves fake) >>= (@?= (2, 0, 0))
        , testCase "an identity that changes during the fetch stores nothing" $ do
            fake <- newFake
            ident <- newIORef "before"
            (j, _) <- counted SourceCodexAppServer (Just <$> readIORef ident) (writeIORef ident "after" >> pure answer)
            _ <- runWith fake (Just (files fake)) 5 [j]
            readIORef (fakeSaves fake) >>= (@?= 0)
        , testCase "a failure stores nothing" $ do
            fake <- newFake
            (j, _) <- counted SourceCodexAppServer (pure (Just "fp")) (pure (Failed FailUnavailable (ReasonServerError 503)))
            _ <- runWith fake (Just (files fake)) 5 [j]
            readIORef (fakeSaves fake) >>= (@?= 0)
        , testCase "a 429 leaves a marker: no second request within the TTL" $ do
            fake <- newFake
            (j, n) <- counted SourceClaudeSession (pure (Just "fp")) (pure (Failed FailUnavailable ReasonRateLimited))
            _ <- runWith fake (Just (files fake)) 5 [j]
            modifyIORef' (fakeNow fake) (addUTCTime 30)
            (r2, _) <- runWith fake (Just (files fake)) 5 [j]
            readIORef n >>= (@?= 1)
            (outcomes r2, caches r2) @?= ([Failed FailUnavailable ReasonRateLimited], [FromCache 30])
            modifyIORef' (fakeNow fake) (addUTCTime 16)
            _ <- runWith fake (Just (files fake)) 5 [j]
            readIORef n >>= (@?= 2)
        , testCase "a not-applicable verdict is stored and served" $ do
            fake <- newFake
            (j, n) <- counted SourceClaudeSession (pure (Just "fp")) (pure (Inapplicable NaNotSubscriptionLogin))
            _ <- runWith fake (Just (files fake)) 5 [j]
            (r2, _) <- runWith fake (Just (files fake)) 5 [j]
            readIORef n >>= (@?= 1)
            outcomes r2 @?= [Inapplicable NaNotSubscriptionLogin]
        , testCase "a run served entirely from cache calls no fetch" $ do
            fake <- newFake
            (a, na) <- counted SourceCodexAppServer (pure (Just "a")) (pure answer)
            (b, nb) <- counted SourceCopilotUser (pure (Just "b")) (pure answer)
            _ <- runWith fake (Just (files fake)) 5 [a, b]
            _ <- runWith fake (Just (files fake)) 5 [a, b]
            (,) <$> readIORef na <*> readIORef nb >>= (@?= (1, 1))
        ]
    ]
