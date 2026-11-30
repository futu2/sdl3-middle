-- | Port of @examples/storage/01-user@ from SDL3.
--
-- Save data without blocking the frame loop, and without holding the storage
-- handle open longer than necessary.
--
-- The C original drives this with an SDL thread, a semaphore and an atomic
-- int. Haskell has better tools for the same job, so this port uses 'forkIO'
-- and 'MVar'. The concurrency model changes; the lesson does not — keep user
-- storage open only around the write, and never block the render loop.
module Examples.Storage01User (example) where

import Control.Concurrent (forkIO)
import Control.Exception (SomeException, try)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Word (Word64)

import Examples.Common qualified as C
import Examples.Common (Env (..))

import SDL3.High
import SDL3.High.Time qualified as Time

-- | Where the worker has got to, which the window colour reflects.
data SaveState
  = Unstarted
  | Saving
  | Done (Either Text ())
  deriving stock (Eq, Show)

data State = State
  { status :: IORef SaveState
  , result :: IORef (Maybe (Either Text ()))
  }

saveFileName :: Text
saveFileName = "save.sav"

example :: C.Example
example =
  C.mkExampleWith
    "examples/storage/user"
    (Size 640 480)
    (\_ -> do
      status <- newIORef Unstarted
      result <- newIORef Nothing
      pure (State status result))
    (\_ state event -> handleEvent state event >> pure state)
    \env state -> do
      let r = env.renderer
      current <- readIORef state.status
      setDrawColor r (statusColor current)
      clearWithCurrent r
      setDrawColor r (rgb 255 255 255)
      drawDebugText r 16 16 ("Save state: " <> Text.pack (show current))
      drawDebugText r 16 40 "Left click: save the game."
      outcome <- readIORef state.result
      drawDebugText r 16 64 case outcome of
        Nothing -> "No save attempted yet."
        Just (Left message) -> "Error: " <> message
        Just (Right ()) -> "Save written successfully."
      pure state

statusColor :: SaveState -> Color
statusColor current = case current of
  Unstarted -> azure
  Saving -> yellow
  Done (Left _) -> crimson
  Done (Right _) -> lime

handleEvent :: State -> Event -> IO ()
handleEvent state event = case event of
  MouseButtonDown _ _ -> beginSave state
  _ -> pure ()

-- | Run the save on another thread so the frame loop keeps drawing.
beginSave :: State -> IO ()
beginSave state = do
  writeIORef state.status Saving
  _ <- forkIO do
    outcome <- writeSave
    writeIORef state.status (Done outcome)
    writeIORef state.result (Just outcome)
  pure ()

-- | Write the save file, holding user storage open only for the write.
writeSave :: IO (Either Text ())
writeSave = do
  attempt <-
    try @SomeException
      ( withUserStorage "sdl3-high-examples" "storage-user" \storage -> do
          ready <- waitUntilReady storage 2
          if not ready
            then pure (Left "storage never became ready")
            else do
              stamp <- Time.ticksNS
              writeStorageText storage saveFileName (Text.pack (show (stamp :: Word64)))
              exists <- fileExists storage saveFileName
              pure (if exists then Right () else Left "file was not written")
      )
  pure case attempt of
    Left exception -> Left (Text.pack (show exception))
    Right outcome -> outcome
