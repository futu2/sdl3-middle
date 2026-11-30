-- | Opens the camera and reports its format and whether frames arrive.
module Examples.CamInfo (example) where

import Control.Exception (SomeException, try)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import qualified System.IO
import Data.Text qualified as Data.Text

import Examples.Common qualified as C
import Examples.Common (Env (..))

import SDL3.High

data State = State
  { camera :: !(Maybe Camera)
  , frames :: !(IORef Int)
  }

example :: C.Example
example =
  C.mkExampleIn
    [Camera]
    "cam-info"
    (Size 640 480)
    (\_ -> do
      opened <- try @SomeException (openCamera Nothing)
      frames <- newIORef 0
      case opened of
        Left exception -> do
          System.IO.hPutStrLn System.IO.stderr ("CAMINFO: open failed: " <> show exception)
          pure (State Nothing frames)
        Right camera -> do
          permission <- permissionState camera
          format <- cameraFormat camera
          System.IO.hPutStrLn System.IO.stderr ("CAMINFO: opened permission=" <> show permission)
          System.IO.hPutStrLn System.IO.stderr ("CAMINFO: format=" <> show format)
          pure (State (Just camera) frames))
    (\_ state _ -> pure state)
    \env state -> do
      case state.camera of
        Nothing -> pure ()
        Just camera -> do
          frame <- acquireFrame camera
          case frame of
            Nothing -> pure ()
            Just surface -> do
              releaseFrame camera surface
              readIORef state.frames >>= writeIORef state.frames . (+ 1)
      count <- readIORef state.frames
      drawDebugText env.renderer 16 16 ("Frames captured: " <> Data.Text.pack (show count))
      pure state
