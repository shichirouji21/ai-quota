-- | Runs the sources of a run concurrently, each isolated, under one
-- deadline, with the cache.
--
-- Each job runs in its own thread: identity fingerprint, cache lookup,
-- and on a miss the fetch and the fingerprint again. The calling thread
-- only waits until the deadline: it never waits for a job that is still
-- running, whatever that job is blocked in, so a slow or stuck source
-- cannot delay the run. A job still running at the deadline has failed
-- with the timeout reason. Entries are written only for answers (and for
-- not-applicable verdicts and the rate-limit marker) whose fingerprint was
-- the same before and after the fetch.
module Nokori.Coordinator
  ( Job (..)
  , runJobs
  , sessionTtl
  , billingTtl
  ) where

import Control.Concurrent (forkIO)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, readMVar, tryReadMVar)
import Control.Exception (SomeAsyncException, SomeException, evaluate, fromException, throwIO, try)
import Control.Monad (forM, forM_)
import Data.Text (Text)
import Data.Time (NominalDiffTime, UTCTime)
import GHC.Clock (getMonotonicTime)
import System.Timeout (timeout)

import Nokori.Cache
import Nokori.Model

-- | One source of the run.
data Job = Job
  { jobSource :: !SourceId
  , jobTtl :: !NominalDiffTime
  , jobIdentity :: IO (Maybe Text)
  -- ^ The identity fingerprint; Nothing means this source is not cached.
  , jobFetch :: IO SourceOutcome
  }

-- | 45 seconds for the Codex, Copilot and Claude session sources.
sessionTtl :: NominalDiffTime
sessionTtl = 45

-- | 15 minutes for the admin billing sources.
billingTtl :: NominalDiffTime
billingTtl = 900

-- | Run the jobs; the result has one run per job, in order. The deadline
-- is an instant of 'getMonotonicTime'.
runJobs :: IO UTCTime -> Maybe CacheFiles -> Double -> [Job] -> IO [SourceRun]
runJobs clock cache deadline jobs = do
  vars <- forM jobs $ \j -> do
    v <- newEmptyMVar
    _ <- forkIO (worker j >>= putMVar v)
    pure v
  -- wait for each result until the deadline; a result that arrived while
  -- waiting for an earlier job is taken without waiting
  results <- forM vars $ \v -> do
    now <- getMonotonicTime
    waited <- timeout (micros (deadline - now)) (readMVar v)
    maybe (tryReadMVar v) (pure . Just) waited
  forM_ results $ \case
    Just (_, Just entry) | Just c <- cache -> saveEntry c entry
    _ -> pure ()
  pure [maybe (timedOut j) fst r | (j, r) <- zip jobs results]
  where
    timedOut j = SourceRun (jobSource j) (Failed FailError ReasonTimeout) Fresh Nothing
    internal j = (SourceRun (jobSource j) (Failed FailError ReasonInternal) Fresh Nothing, Nothing)
    worker j = do
      r <- trySync (job j)
      pure (either (const (internal j)) id r)
    -- the identity is only for the cache: without one it is not computed
    identity j = case cache of
      Nothing -> pure Nothing
      Just _ -> either (const Nothing) id <$> trySync (jobIdentity j)
    job j = do
      fp <- identity j
      now <- clock
      lookedUp <- case (cache, fp) of
        (Just c, Just f) -> decide now (jobTtl j) (jobSource j) f <$> loadEntry c (jobSource j)
        _ -> pure Miss
      case lookedUp of
        Hit outcome age -> pure (SourceRun (jobSource j) outcome (FromCache age) Nothing, Nothing)
        Miss -> do
          t0 <- getMonotonicTime
          fetched <- trySync (jobFetch j >>= \o -> evaluate (length (show o)) >> pure o)
          t1 <- getMonotonicTime
          let outcome = either (const (Failed FailError ReasonInternal)) id fetched
          fp' <- maybe (pure Nothing) (const (identity j)) fp
          done <- clock
          let entry = do
                f <- fp
                f' <- fp'
                if f == f' then Just () else Nothing
                content <- storable outcome
                Just (Entry (jobSource j) f (fetchedAt done outcome) content)
          -- the entry is built here, in the worker, not later by the saver
          _ <- evaluate (length (show entry))
          pure (SourceRun (jobSource j) outcome Fresh (Just (realToFrac (t1 - t0))), entry)
    storable = \case
      Answered s -> Just (StoredAnswer s)
      Inapplicable na -> Just (StoredInapplicable na)
      Failed _ ReasonRateLimited -> Just StoredRateLimited
      _ -> Nothing
    fetchedAt done = \case
      Answered s -> snapFetchedAt s
      _ -> done

-- | Catch synchronous exceptions only.
trySync :: IO a -> IO (Either SomeException a)
trySync action = do
  r <- try action
  case r of
    Left e | Just (_ :: SomeAsyncException) <- fromException e -> throwIO e
    _ -> pure r

micros :: Double -> Int
micros s = max 0 (round (s * 1000000))
