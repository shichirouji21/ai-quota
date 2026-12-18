{-# LANGUAGE RankNTypes #-}

-- | The process seam: every program nokori starts goes through here.
--
-- Each child gets its own process group and is registered, under the
-- registry's lock, in the same uninterruptible step that starts it, so a
-- deadline sweep ('stopAll') can never miss a child. A child's group is
-- signalled only while the child is unreaped (checked without reaping by a
-- non-blocking @waitid(..., WNOWAIT)@), so a signal never reaches a group
-- whose number could have been reused. Stopping is: close stdin, allow a
-- short natural exit, SIGTERM to the group, SIGKILL to the group after the
-- grace, reap.
module Nokori.Seam.Process
  ( Spec (..)
  , Limits (..)
  , Failure (..)
  , Captured (..)
  , Session (..)
  , Processes (..)
  , Registry
  , newRegistry
  , stopAll
  , StopTimes (..)
  , defaultStopTimes
  , realProcesses
  , defaultChildSignal
  ) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.MVar
import Control.Exception (IOException, SomeException, catch, finally, try, uninterruptibleMask_)
import Control.Monad (forM, void, when)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.IORef
import Foreign.C.Types (CInt (..))
import GHC.Clock (getMonotonicTime)
import System.Directory (findExecutable)
import System.Environment (getEnvironment)
import System.Exit (ExitCode (..))
import System.IO (BufferMode (..), Handle, hClose, hFlush, hSetBinaryMode, hSetBuffering)
import System.IO.Error (isDoesNotExistError)
import System.Posix.Signals (Handler (Default), Signal, installHandler, nullSignal, sigCHLD, signalProcessGroup, sigKILL, sigTERM)
import System.Posix.Types (CPid (..))
import System.Process
  ( CreateProcess (..)
  , ProcessHandle
  , StdStream (..)
  , createProcess
  , getPid
  , proc
  , waitForProcess
  )
import System.Timeout (timeout)

foreign import ccall unsafe "nokori_child_terminated"
  c_child_terminated :: CPid -> IO CInt

-- | What to start: a program found on PATH (or an absolute path), its
-- arguments, and the environment variables to remove from what the child
-- inherits.
data Spec = Spec
  { specProgram :: !FilePath
  , specArgs :: ![String]
  , specRemoveEnv :: ![String]
  }
  deriving stock (Eq, Show)

-- | Bounds of one interaction, counted from the start of the program.
data Limits = Limits
  { limitSeconds :: !Double
  , limitLine :: !Int
  , limitTotal :: !Int
  , limitStderr :: !Int
  }
  deriving stock (Eq, Show)

data Failure
  = ProgramNotFound
  | SpawnRefused
  | TimedOut
  | OutputTooLarge
  | EndOfOutput
  deriving stock (Eq, Show)

-- | A program that ran to its end: exit status, stdout and the first
-- bytes of stderr (for classification only; never shown).
data Captured = Captured
  { capturedExit :: !ExitCode
  , capturedStdout :: !ByteString
  , capturedStderr :: !ByteString
  }
  deriving stock (Eq)

-- | Shows the exit status and the sizes of the output, never the output
-- (a Keychain read prints the secret).
instance Show Captured where
  showsPrec d c =
    showParen (d > 10) $
      showString "Captured "
        . showsPrec 11 (capturedExit c)
        . showString (" stdout " <> show (BS.length (capturedStdout c)) <> " bytes")
        . showString (" stderr " <> show (BS.length (capturedStderr c)) <> " bytes")

-- | A conversation with a running program over stdin and stdout.
data Session = Session
  { sessionSend :: ByteString -> IO (Either Failure ())
  , sessionReadLine :: IO (Either Failure ByteString)
  }

data Processes = Processes
  { capture :: Spec -> Limits -> IO (Either Failure Captured)
  -- ^ Start with stdin closed and read until the program ends.
  , session :: forall a. Spec -> Limits -> (Session -> IO a) -> IO (Either Failure a)
  -- ^ Start, converse, then stop the program.
  }

-- | When a stop waits: for a natural exit after stdin is closed, after
-- SIGTERM, and after SIGKILL.
data StopTimes = StopTimes
  { stopNatural :: !Double
  , stopGrace :: !Double
  , stopKillWait :: !Double
  }
  deriving stock (Eq, Show)

-- | 0.3 s for a natural exit; 1.5 s after SIGTERM and 0.5 s after SIGKILL,
-- together the 2 s kill grace.
defaultStopTimes :: StopTimes
defaultStopTimes = StopTimes 0.3 1.5 0.5

-- ---------------------------------------------------------------------------
-- Children and the registry

data Child = Child
  { childPid :: !CPid
  , childHandle :: !ProcessHandle
  , childReaped :: !(MVar (Maybe ExitCode))
  }

-- | Every child started in this run. Once closed, nothing more starts.
newtype Registry = Registry (MVar (Bool, [Child]))

newRegistry :: IO Registry
newRegistry = Registry <$> newMVar (True, [])

-- | Restore the default disposition of SIGCHLD. A program started with
-- SIGCHLD ignored would otherwise have its children reaped by the system,
-- so that their exit status is lost and a capture cannot tell they ended.
defaultChildSignal :: IO ()
defaultChildSignal = void (installHandler sigCHLD Default Nothing)

-- | Signal the child's group while the child is unreaped.
signalChild :: Child -> Signal -> IO ()
signalChild c sig = withMVar (childReaped c) $ \case
  Nothing -> signalProcessGroup sig (childPid c) `catch` \(_ :: IOException) -> pure ()
  Just _ -> pure ()

terminated :: Child -> IO Bool
terminated c = withMVar (childReaped c) $ \case
  Just _ -> pure True
  Nothing -> (/= 0) <$> c_child_terminated (childPid c)

-- | Reap the child if it has terminated; never blocks.
reapIfDone :: Child -> IO (Maybe ExitCode)
reapIfDone c = uninterruptibleMask_ $ do
  st <- takeMVar (childReaped c)
  case st of
    Just e -> putMVar (childReaped c) st >> pure (Just e)
    Nothing -> do
      done <- c_child_terminated (childPid c)
      if done == 1
        then do
          r <- try (waitForProcess (childHandle c))
          let code = either (\(_ :: SomeException) -> ExitFailure 255) id r
          putMVar (childReaped c) (Just code)
          pure (Just code)
        else putMVar (childReaped c) Nothing >> pure Nothing

waitTerminated :: Child -> Double -> IO Bool
waitTerminated c secs = do
  end <- (+ secs) <$> getMonotonicTime
  let loop = do
        t <- terminated c
        now <- getMonotonicTime
        if t || now >= end then pure t else threadDelay 5000 >> loop
  loop

stopChild :: StopTimes -> Child -> IO ()
stopChild times c = do
  _ <- waitTerminated c (stopNatural times)
  signalChild c sigTERM
  _ <- waitTerminated c (stopGrace times)
  signalChild c sigKILL
  _ <- waitTerminated c (stopKillWait times)
  void (reapIfDone c)
  awaitGroupGone c (stopKillWait times)

-- | Wait until no member of the child's group is left, at most the given
-- time. After the reap only the null signal is used: it delivers nothing,
-- so a group id that was meanwhile reused is never signalled; at worst
-- the wait runs to its end.
awaitGroupGone :: Child -> Double -> IO ()
awaitGroupGone c secs = do
  end <- (+ secs) <$> getMonotonicTime
  let loop = do
        alive <- (True <$ signalProcessGroup nullSignal (childPid c)) `catch` \(_ :: IOException) -> pure False
        now <- getMonotonicTime
        when (alive && now < end) (threadDelay 2000 >> loop)
  loop

-- | Close the registry and stop every child it holds, at most the grace
-- and the kill wait later.
stopAll :: StopTimes -> Registry -> IO ()
stopAll times (Registry reg) = do
  children <- uninterruptibleMask_ $ do
    (_, kids) <- takeMVar reg
    putMVar reg (False, kids)
    pure kids
  dones <- forM children $ \c -> do
    done <- newEmptyMVar
    _ <- forkIO (stopChild times {stopNatural = 0} c `finally` putMVar done ())
    pure done
  void . timeout (micros (stopGrace times + stopKillWait times + 0.2)) $ mapM_ takeMVar dones

-- | The program to run: a name without @/@ is looked up on PATH here, so
-- that exactly the resolved file is started.
resolve :: FilePath -> IO (Maybe FilePath)
resolve program
  | '/' `elem` program = pure (Just program)
  | otherwise = findExecutable program

spawn :: Registry -> Spec -> IO (Either Failure (Child, Handle, Handle, Handle))
spawn reg sp = do
  resolved <- resolve (specProgram sp)
  case resolved of
    Nothing -> pure (Left ProgramNotFound)
    Just path -> spawnResolved reg sp path

spawnResolved :: Registry -> Spec -> FilePath -> IO (Either Failure (Child, Handle, Handle, Handle))
spawnResolved (Registry reg) sp path = do
  inherited <- getEnvironment
  let env' = [kv | kv@(k, _) <- inherited, k `notElem` specRemoveEnv sp]
      cp =
        (proc path (specArgs sp))
          { std_in = CreatePipe
          , std_out = CreatePipe
          , std_err = CreatePipe
          , create_group = True
          , close_fds = True
          , env = Just env'
          }
  uninterruptibleMask_ $ do
    st@(open, kids) <- takeMVar reg
    if not open
      then putMVar reg st >> pure (Left SpawnRefused)
      else do
        r <- try (createProcess cp)
        case r of
          Left e -> do
            putMVar reg st
            pure (Left (if isDoesNotExistError e then ProgramNotFound else SpawnRefused))
          Right (Just hin, Just hout, Just herr, ph) -> do
            mpid <- getPid ph
            reaped <- newMVar Nothing
            case mpid of
              Just pid -> do
                let c = Child pid ph reaped
                putMVar reg (True, c : kids)
                pure (Right (c, hin, hout, herr))
              Nothing -> do
                putMVar reg st
                pure (Left SpawnRefused)
          Right _ -> putMVar reg st >> pure (Left SpawnRefused)

micros :: Double -> Int
micros s = max 0 (round (s * 1000000))

-- ---------------------------------------------------------------------------
-- Reading with bounds

-- | Read stdout to its end within the deadline and the byte bound.
readAll :: Double -> Int -> Handle -> IO (Either Failure ByteString)
readAll end bound h = go [] 0
  where
    go acc n = do
      now <- getMonotonicTime
      if now >= end
        then pure (Left TimedOut)
        else do
          r <- timeout (micros (end - now)) (try (BS.hGetSome h 65536))
          case r of
            Nothing -> pure (Left TimedOut)
            Just (Left (_ :: IOException)) -> pure (Right (BS.concat (reverse acc)))
            Just (Right chunk)
              | BS.null chunk -> pure (Right (BS.concat (reverse acc)))
              | n + BS.length chunk > bound -> pure (Left OutputTooLarge)
              | otherwise -> go (chunk : acc) (n + BS.length chunk)

-- | Keep the first bytes of stderr, drain the rest.
drainPrefix :: Int -> Handle -> IO ByteString
drainPrefix keep h = go [] 0
  where
    go acc n = do
      r <- try (BS.hGetSome h 65536)
      case r of
        Left (_ :: IOException) -> pure (BS.concat (reverse acc))
        Right chunk
          | BS.null chunk -> pure (BS.concat (reverse acc))
          | n >= keep -> go acc n
          | otherwise -> go (BS.take (keep - n) chunk : acc) (n + BS.length chunk)

-- ---------------------------------------------------------------------------
-- The real implementation

realProcesses :: Registry -> StopTimes -> Processes
realProcesses reg times =
  Processes
    { capture = realCapture reg times
    , session = realSession reg times
    }

prepare :: Handle -> Handle -> Handle -> IO ()
prepare hin hout herr = do
  mapM_ (`hSetBinaryMode` True) [hin, hout, herr]
  hSetBuffering hin (BlockBuffering Nothing)

realCapture :: Registry -> StopTimes -> Spec -> Limits -> IO (Either Failure Captured)
realCapture reg times sp lim = do
  start <- getMonotonicTime
  spawned <- spawn reg sp
  case spawned of
    Left f -> pure (Left f)
    Right (c, hin, hout, herr) -> flip finally (stopChild times c) $ do
      prepare hin hout herr
      hClose hin `catch` \(_ :: IOException) -> pure ()
      let end = start + limitSeconds lim
      outVar <- newEmptyMVar
      errVar <- newEmptyMVar
      _ <- forkIO (readAll end (limitTotal lim) hout >>= putMVar outVar)
      _ <- forkIO (drainPrefix (limitStderr lim) herr >>= putMVar errVar)
      -- until the program ends (still unreaped), stdout fails, or the
      -- deadline passes
      let await = do
            out <- tryReadMVar outVar
            case out of
              Just (Left f) -> pure (Left f)
              _ -> do
                ended <- terminated c
                now <- getMonotonicTime
                if ended
                  then pure (Right ())
                  else if now >= end then pure (Left TimedOut) else threadDelay 5000 >> await
      ended <- await
      case ended of
        Left f -> pure (Left f)
        Right () -> do
          -- The program has ended but is not reaped, so its group id is
          -- still ours: whatever it left in its group is killed now, with
          -- no grace, which also closes the pipes such members held.
          signalChild c sigKILL
          code <- reapIfDone c
          awaitGroupGone c (stopKillWait times)
          now <- getMonotonicTime
          out <- timeout (micros (max 0 (end - now))) (readMVar outVar)
          now' <- getMonotonicTime
          waited <- timeout (micros (max 0 (end - now'))) (readMVar errVar)
          err <- maybe (tryReadMVar errVar) (pure . Just) waited
          pure $ case (code, out) of
            (Just e, Just (Right bytes)) -> Right (Captured e bytes (maybe "" id err))
            (_, Just (Left f)) -> Left f
            _ -> Left TimedOut

realSession :: Registry -> StopTimes -> Spec -> Limits -> (Session -> IO a) -> IO (Either Failure a)
realSession reg times sp lim body = do
  start <- getMonotonicTime
  spawned <- spawn reg sp
  case spawned of
    Left f -> pure (Left f)
    Right (c, hin, hout, herr) -> flip finally (closeQuietly hin >> stopChild times c) $ do
      prepare hin hout herr
      _ <- forkIO (void (drainPrefix 0 herr))
      buffer <- newIORef BS.empty
      total <- newIORef (0 :: Int)
      let end = start + limitSeconds lim
          send bytes = do
            r <- try (BS.hPut hin bytes >> hFlush hin)
            pure $ case r of
              Left (_ :: IOException) -> Left EndOfOutput
              Right () -> Right ()
          readLine = do
            buf <- readIORef buffer
            case BS.elemIndex 10 buf of
              Just i -> do
                writeIORef buffer (BS.drop (i + 1) buf)
                pure (Right (BS.take i buf))
              Nothing
                | BS.length buf > limitLine lim -> pure (Left OutputTooLarge)
                | otherwise -> do
                    now <- getMonotonicTime
                    if now >= end
                      then pure (Left TimedOut)
                      else do
                        r <- timeout (micros (end - now)) (try (BS.hGetSome hout 65536))
                        case r of
                          Nothing -> pure (Left TimedOut)
                          Just (Left (_ :: IOException)) -> pure (Left EndOfOutput)
                          Just (Right chunk)
                            | BS.null chunk -> pure (Left EndOfOutput)
                            | otherwise -> do
                                n <- (+ BS.length chunk) <$> readIORef total
                                if n > limitTotal lim
                                  then pure (Left OutputTooLarge)
                                  else do
                                    writeIORef total n
                                    writeIORef buffer (buf <> chunk)
                                    readLine
      Right <$> body (Session send readLine)
  where
    closeQuietly h = hClose h `catch` \(_ :: IOException) -> pure ()
