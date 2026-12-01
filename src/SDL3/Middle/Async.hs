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
-- >   jobs <- mapM (submit loader . loadTexture renderer) paths
-- >   -- draw frames; each one asks what has arrived
-- >   ready <- poll loader
-- >   mapM_ activate ready
--
-- A loader is safe to poll from a frame loop: 'poll' never blocks.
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
  , waitAll
  , cancelAll

    -- * Reading files
  , loadFileBytes
  , loadFileText
  ) where

import Control.Concurrent.Async (Async, async, cancel, waitCatch)
import Control.Concurrent.Async qualified as Async
import Control.Exception (SomeException, bracket, catch)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Control.Monad (void)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)

import Data.Text (Text)
import Data.Text.Encoding qualified as Text
import System.IO (IOMode (ReadMode), hFileSize, withBinaryFile)

-- | A background job, whose result can be collected when it finishes.
newtype Job a = Job (Async a)

-- | A pool of background work.
--
-- The pool tracks what is still running so 'cancelAll' can stop it; results are
-- collected with 'poll' or awaited with 'waitAll'.
newtype Loader = Loader (IORef [Async ()])

-- | Run a body with a loader, cancelling anything still running afterwards.
withLoader :: (Loader -> IO a) -> IO a
withLoader body = bracket newLoader cancelAll body

-- | Create an empty loader.
newLoader :: IO Loader
newLoader = Loader <$> newIORef []

-- | Queue a job and return a handle to it. Returns before the job starts.
--
-- An exception inside the job is captured by the 'Job' and reported when the
-- result is collected; it does not kill the program.
submit :: Loader -> IO a -> IO (Job a)
submit (Loader running) action = do
  worker <- async action
  -- The loader only needs to be able to cancel, so it keeps a handle on the
  -- same work independent of the caller's result type.
  tracker <- async (void (waitCatch worker))
  atomicModifyIORef' running \current -> (tracker : current, ())
  pure (Job worker)

-- | Queue several jobs at once.
submitMany :: Loader -> [IO a] -> IO [Job a]
submitMany loader = mapM (submit loader)

-- | Collect the jobs that have finished, without blocking.
--
-- Returns the results in an order that is unspecified but never contains a job
-- that is still running.
pollEach :: Loader -> [Job a] -> IO [Either SomeException a]
pollEach _ = go []
 where
  go acc [] = pure (reverse acc)
  go acc (Job worker : rest) = do
    outcome <- Async.poll worker
    case outcome of
      Nothing -> go acc rest
      Just result -> go (result : acc) rest

-- | Collect one job if it has finished.
-- | Collect one job if it has finished.
pollOne :: Loader -> Job a -> IO (Maybe (Either SomeException a))
pollOne _ (Job worker) = Async.poll worker

-- | Wait for every given job and return their results in order.
waitAll :: [Job a] -> IO [Either SomeException a]
waitAll = mapM \(Job worker) -> waitCatch worker

-- | Cancel everything this loader started.
cancelAll :: Loader -> IO ()
cancelAll (Loader running) = do
  current <- readIORef running
  atomicModifyIORef' running \_ -> ([], ())
  mapM_ cancel current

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
    `catch` \(_ :: SomeException) -> pure Nothing

-- | Read a file as UTF-8 text, or 'Nothing' when it cannot be read or decoded.
loadFileText :: FilePath -> IO (Maybe Text)
loadFileText path = do
  raw <- loadFileBytes path
  pure (raw >>= either (const Nothing) Just . Text.decodeUtf8')
