-- | Open a GPU device and clear its window's swapchain without shaders.
module Examples.GpuInfo (example) where

import Control.Exception (bracket, onException)
import Control.Monad (unless, when)
import Data.Text qualified as Text

import Examples.Common qualified as C
import SDL3.Middle

-- A GPU-owned swapchain must not compete with an SDL_Renderer on the same
-- window. Use a GPU-only loop and put the driver and frame count in the title.
example :: C.Example
example = C.Example
  { C.title = "gpu-info"
  , C.size = Size 640 480
  , C.subsystems = [Video, Events]
  , C.run = run Nothing
  , C.runForFrames = run . Just
  }

run :: Maybe Int -> IO ()
run budget = withSdl [Video, Events] $
  withDevice \device ->
    withWindow defaultWindowConfig {title = "gpu-info", size = Size 640 480} \window ->
      bracket (claimWindow device window) (const (releaseWindow device window)) \_ -> do
        driver <- deviceDriver device
        loop device window driver budget (0 :: Int)
 where
  loop device window driver remaining submitted = when (maybe True (> 0) remaining) do
    start <- now
    events <- pollEvents
    unless (any isQuitEvent events) do
      drew <- clearFrame device window
      let submitted' = submitted + if drew then 1 else 0
      when (drew || submitted == 0) $
        setWindowTitle window ("gpu-info: " <> driver <> " — presented " <> Text.pack (show submitted') <> " frames")
      when (maybe True (> 1) remaining) do
        nanosSince start >>= limitFrameRate 60
        loop device window driver (subtract 1 <$> remaining) submitted'

clearFrame :: Device -> Window -> IO Bool
clearFrame device window = do
  command <- acquireCommandBuffer device
  image <- acquireSwapchain command window `onException` cancelCommandBuffer command
  case image of
    Nothing -> cancelCommandBuffer command >> pure False
    Just swapchain -> do
      pass <- beginRenderPass command ColorTarget
        { target = swapchain.texture
        , clear = Just (0.2, 0.4, 0.8, 1)
        , keepContents = False
        }
      endRenderPass pass
      submitCommandBuffer command
      pure True
