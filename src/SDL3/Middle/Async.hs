-- | Loading files off the main thread.
--
-- SDL has its own asynchronous IO API — an @SDL_AsyncIOQueue@ and a family of
-- C callbacks. This module does not wrap it, because the same work is better
-- expressed with Haskell's own concurrency, and doing so removes three things
-- the C API forces on a caller:
--
-- * No callback has to be marshalled to a 'FunPtr' and kept alive.
-- * No shared counter or mutex is needed to collect results; 'Async' values
--   carry their own completion.
-- * Cancellation is ordinary 'cancel', not a hand-rolled flag, and an
--   exception in one worker cannot corrupt anything shared.
--
-- The shape is a small pool:
--
-- > withLoader \loader -> do
-- >   jobs <- mapM (submit loader . loadFileBytes) paths
-- >   -- draw frames; each one asks what has arrived
-- >   (ready, pending) <- pollPending jobs
-- >   -- Keep pending for the next frame.
--
-- 'pollPending' does not wait for jobs to finish.
module SDL3.Middle.Async
  ( -- * Loaders
    Loader
  , withLoader
  , newLoader

    -- * Submitting work
  , Job
  , submit
  , submitMany

    -- * Collecting results
  , pollOne
  , pollEach
  , pollPending
  , waitAll
  , cancelAll

    -- * Reading files
  , loadFileBytes
  , loadFileText
  ) where

import Control.Concurrent.Async (Async, asyncWithUnmask, cancel, waitCatch)
import Control.Concurrent.MVar (MVar, modifyMVar, modifyMVarMasked, modifyMVar_, newMVar)
import Control.Concurrent.Async qualified as Async
import Control.Exception (IOException, SomeException, bracket, catch, finally)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.IntMap.Strict qualified as IntMap

import Data.Text (Text)
import Data.Text.Encoding qualified as Text
import System.IO (IOMode (ReadMode), hFileSize, withBinaryFile)

-- | A background job, whose result can be collected when it finishes.
newtype Job a = Job (Async a)

-- | A pool of background work.
--
-- The pool tracks what is still running so 'cancelAll' can stop it; results are
-- collected with 'pollPending' or awaited with 'waitAll'.
newtype Loader = Loader (MVar (Int, IntMap.IntMap (IO ())))

-- | Run a body with a loader, cancelling anything still running afterwards.
withLoader :: (Loader -> IO a) -> IO a
withLoader body = bracket newLoader cancelAll body

-- | Create an empty loader.
newLoader :: IO Loader
newLoader = Loader <$> newMVar (0, IntMap.empty)

-- | Start a job and return a handle without waiting for its result.
--
-- An exception inside the job is captured by the 'Job' and reported when the
-- result is collected; it does not kill the program.
submit :: Loader -> IO a -> IO (Job a)
submit (Loader running) action =
  modifyMVarMasked running \(key, active) -> do
    let unregister = modifyMVar_ running \(next, jobs) -> pure (next, IntMap.delete key jobs)
    worker <- asyncWithUnmask \unmask -> unmask action `finally` unregister
    pure ((key + 1, IntMap.insert key (cancel worker) active), Job worker)

-- | Queue several jobs at once.
submitMany :: Loader -> [IO a] -> IO [Job a]
submitMany loader = mapM (submit loader)

-- | Collect the jobs that have finished, without blocking.
--
-- Returns the results in an order that is unspecified but never contains a job
-- that is still running.
pollEach :: Loader -> [Job a] -> IO [Either SomeException a]
pollEach _ jobs = fst <$> pollPending jobs

-- | Partition jobs into finished results and the jobs still pending. Pass
-- only the second list back on the next poll to handle each result once.
pollPending :: [Job a] -> IO ([Either SomeException a], [Job a])
pollPending = go [] []
 where
  go results pending [] = pure (reverse results, reverse pending)
  go results pending (job@(Job worker) : rest) = do
    outcome <- Async.poll worker
    case outcome of
      Nothing -> go results (job : pending) rest
      Just result -> go (result : results) pending rest

-- | Collect one job if it has finished.
pollOne :: Loader -> Job a -> IO (Maybe (Either SomeException a))
pollOne _ (Job worker) = Async.poll worker

-- | Wait for every given job and return their results in order.
waitAll :: [Job a] -> IO [Either SomeException a]
waitAll = mapM \(Job worker) -> waitCatch worker

-- | Cancel and wait for the jobs that are active when this call takes its
-- snapshot. Work submitted concurrently after that point is not cancelled.
cancelAll :: Loader -> IO ()
cancelAll (Loader running) = do
  active <- modifyMVar running \(next, jobs) -> pure ((next, IntMap.empty), jobs)
  sequence_ active

-- | Read a whole file, or 'Nothing' when it cannot be read.
--
-- Ordinary blocking IO: the point of this module is that a caller can run it on
-- a worker via 'submit'.
loadFileBytes :: FilePath -> IO (Maybe ByteString)
loadFileBytes path =
  ( Just <$> withBinaryFile path ReadMode \handle -> do
      size <- hFileSize handle
      ByteString.hGet handle (fromIntegral size)
  )
    `catch` \(_ :: IOException) -> pure Nothing

-- | Read a file as UTF-8 text, or 'Nothing' when it cannot be read or decoded.
loadFileText :: FilePath -> IO (Maybe Text)
loadFileText path = do
  raw <- loadFileBytes path
  pure (raw >>= either (const Nothing) Just . Text.decodeUtf8')
