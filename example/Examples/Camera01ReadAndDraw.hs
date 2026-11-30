-- | Port of @examples/camera/01-read-and-draw@ from SDL3.
--
-- Opens the first camera and shows its frames. The camera runs at its own rate,
-- so most frames find nothing ready — that is normal, not an error.
--
-- One thing this port does differently: it asks for an uncompressed pixel
-- format rather than letting SDL choose. A UVC camera's default is very often
-- @MJPG@, and SDL's V4L2 backend hands those frames through compressed without
-- decoding them. A caller that uploads the surface directly then gets nothing
-- usable — in practice no frames arrive at all. Requesting @RGB888@ makes the
-- device stream raw pixels, which the renderer can take as-is.
module Examples.Camera01ReadAndDraw (example) where

import Control.Exception (SomeException, try)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Text (Text)
import Data.Text qualified as Text

import Examples.Common qualified as C
import Examples.Common (Env (..))

import SDL3.High

data State = State
  { camera :: !(Maybe Camera)
  , texture :: IORef (Maybe Texture)
  , frames :: IORef Int
  , note :: !Text
  }

example :: C.Example
example =
  C.mkExampleIn
    [Camera]
    "examples/camera/read-and-draw"
    (Size 640 480)
    (\_ -> do
      texture <- newIORef Nothing
      frames <- newIORef 0
      -- Ask for a format the renderer can upload without a JPEG decoder.
      opened <- tryOpenCamera
      case opened of
        Nothing ->
          pure
            ( State
                Nothing
                texture
                frames
                "No camera is available on this machine."
            )
        Just camera ->
          pure (State (Just camera) texture frames ""))
    (\_ state _ -> pure state)
    \env state -> do
      -- Pull whatever frame is ready; usually nothing, at 60 Hz against a
      -- 30 Hz camera.
      case state.camera of
        Nothing -> pure ()
        Just camera -> do
          frame <- acquireFrame camera
          case frame of
            Nothing -> pure ()
            Just surface -> do
              existing <- readIORef state.texture
              tex <- case existing of
                Just tex -> pure tex
                Nothing -> do
                  -- The first frame tells us the real format.
                  new <- createTextureFromSurface env.renderer (surfaceHandle surface)
                  writeIORef state.texture (Just new)
                  pure new
              uploadFrame tex surface
              releaseFrame camera surface
              readIORef state.frames >>= writeIORef state.frames . (+ 1)
      -- Draw the latest frame, or an explanation.
      let r = env.renderer
      setDrawColor r (rgb 0x99 0x99 0x99)
      clearWithCurrent r
      latest <- readIORef state.texture
      case latest of
        Just tex -> drawTexture r tex
        Nothing -> do
          setDrawColor r (rgb 255 255 255)
          drawDebugText r 16 16 "Waiting for the first camera frame..."
      drawn <- readIORef state.frames
      setDrawColor r (rgb 255 255 255)
      drawDebugText r 8 464 ("Frames received: " <> Text.pack (show drawn))
      pure state

-- | Try the formats in order, settling on the first that opens.
--
-- A camera can open in a format and still deliver nothing, so this prefers an
-- uncompressed one outright rather than trusting the device's default.
tryOpenCamera :: IO (Maybe Camera)
tryOpenCamera = do
  available <- cameras
  case available of
    [] -> pure Nothing
    (ident : _) -> do
      attempt <- try @SomeException (openCameraWithFormat ident (Size 640 480) rgb888 30)
      case attempt of
        Right camera -> pure (Just camera)
        Left _ -> do
          fallback <- try @SomeException (openCamera (Just ident))
          pure (either (const Nothing) Just fallback)

-- | Copy a camera frame's pixels into the texture.
--
-- The surface is only valid until 'releaseFrame', so its pixels are copied now
-- rather than kept.
uploadFrame :: Texture -> Surface -> IO ()
uploadFrame tex surface = do
  (pixels, pitch) <- surfacePixels surface
  let Size w h = surfaceSize surface
  updateTexture tex (Rect 0 0 w h) pixels pitch
