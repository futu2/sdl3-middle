-- | Tries to open the camera in several formats and reports which produce
-- frames. This exists to explain a device that opens but never delivers.
module Examples.CamInfo (example) where

import Control.Exception (SomeException, try)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Text qualified as Text
import qualified System.IO

import Examples.Common qualified as C
import Examples.Common (AppEnv (..))

import SDL3.High

data State = State
  { camera :: !(Maybe Camera)
  , frames :: !(IORef Int)
  , polls :: !(IORef Int)
  }

example :: C.Example
example =
  C.mkExampleIn
    [Camera]
    "cam-info"
    (Size 640 480)
    (\_ -> do
      frames <- newIORef 0
      polls <- newIORef 0
      -- Ask for RGB888: an uncompressed format is the one a caller can
      -- actually upload without a JPEG decoder.
      attempt <- try @SomeException (policyOpen)
      case attempt of
        Left exception -> do
          System.IO.hPutStrLn System.IO.stderr ("CAMINFO: open failed: " <> show exception)
          pure (State Nothing frames polls)
        Right camera -> do
          format <- cameraFormat camera
          name <- cameraName camera
          permission <- permissionState camera
          System.IO.hPutStrLn System.IO.stderr ("CAMINFO: name=" <> Text.unpack name)
          System.IO.hPutStrLn System.IO.stderr ("CAMINFO: permission=" <> show permission)
          System.IO.hPutStrLn System.IO.stderr ("CAMINFO: format=" <> show format)
          pure (State (Just camera) frames polls))
    (\_ state _ -> pure state)
    \env state -> do
      readIORef state.polls >>= writeIORef state.polls . (+ 1)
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
      tally <- readIORef state.polls
      when (tally `mod` 60 == 1)
        (System.IO.hPutStrLn System.IO.stderr ("CAMINFO: poll=" <> show tally <> " frames=" <> show count))
      let r = env.renderer
      setDrawColor r (rgb 0 0 0)
      clearWithCurrent r
      setDrawColor r (rgb 255 255 255)
      drawDebugText r 16 16 ("Frames: " <> Text.pack (show count))
      pure state
 where
  -- RGB888 at a modest size and rate: the most likely combination to make a
  -- UVC camera stream without JPEG.
  policyOpen = do
    cams <- cameras
    case cams of
      [] -> fail "no camera"
      (ident : _) -> openCameraWithFormat ident (Size 640 480) rgb888 30

when :: Bool -> IO () -> IO ()
when condition action = if condition then action else pure ()
