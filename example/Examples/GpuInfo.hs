-- | Reports GPU support and drives one cleared frame through the GPU.
--
-- This is the smoke test for the GPU stack: open a device, claim the window,
-- acquire a swap chain image, clear it, and submit. A clear needs no shader, so
-- it exercises everything except the pipeline.
module Examples.GpuInfo (example) where

import Control.Exception (SomeException, try)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Text (Text)
import Data.Text qualified as Text

import Examples.Common qualified as C
import Examples.Common ()

import SDL3.Middle

data State = State
  { status :: !Text
  , device :: !(Maybe Device)
  , frames :: !(IORef Int)
  }

example :: C.Example
example =
  C.mkExample
    "gpu-info"
    (Size 640 480)
    (\_ -> do
      frames <- newIORef 0
      opened <- try @SomeException (startGpu)
      case opened of
        Left exception -> pure (State ("GPU unavailable: " <> Text.take 60 (Text.pack (show exception))) Nothing frames)
        Right (device, driver) -> do
          pure (State ("Driver: " <> driver <> " (device opened)") (Just device) frames))
    (\_ _ _ -> pure ())
    \env state -> do
      -- One cleared frame per animation frame, so a failure shows up as a
      -- missing colour rather than as silence.
      case state.device of
        Nothing -> pure ()
        Just device -> do
          attempt <- try @SomeException (clearFrame device env.window)
          case attempt of
            Left _ -> pure ()
            Right () -> readIORef state.frames >>= writeIORef state.frames . (+ 1)
      drawn <- readIORef state.frames
      let r = env.renderer
      setDrawColor r (rgb 20 20 30)
      clearWithCurrent r
      setDrawColor r (rgb 255 255 255)
      drawDebugText r 16 16 state.status
      drawDebugText r 16 40 ("GPU frames submitted: " <> Text.pack (show drawn))

-- | Open a device, claim the window, and report the driver.
startGpu :: IO (Device, Text)
startGpu = do
  device <- openDevice
  driver <- deviceDriver device
  pure (device, driver)

-- | Record and submit one frame that clears the swap chain to a colour.
clearFrame :: Device -> Window -> IO ()
clearFrame device window = do
  command <- acquireCommandBuffer device
  image <- acquireSwapchain command window
  case image of
    Nothing -> submitCommandBuffer command
    Just swapchain -> do
      pass <-
        beginRenderPass
          command
          ColorTarget
            { target = swapchain.texture
            , clear = Just (0.2, 0.4, 0.8, 1)
            , keepContents = False
            }
      endRenderPass pass
      submitCommandBuffer command
