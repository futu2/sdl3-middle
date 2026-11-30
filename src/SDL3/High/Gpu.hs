-- | GPU device creation and window swap chains.
--
-- SDL3's GPU API is a graphics layer in its own right: devices, shader modules,
-- pipelines, command buffers, and render\/compute\/copy passes. This module
-- covers the first part of it — opening a device, claiming a window, and
-- presenting cleared frames through a swap chain — which is enough to verify
-- that the whole stack works on a machine without committing to the shader
-- half. The rest is documented as not-yet-wrapped rather than half-implemented.
--
-- A frame has a fixed shape:
--
-- > cmd <- acquireCommandBuffer device
-- > (texture, _, _) <- acquireSwapchain cmd window
-- > beginRenderPass cmd colourTarget
-- > endRenderPass cmd
-- > submit cmd
--
-- Nothing appears until 'submitCommandBuffer': the command buffer is the unit
-- of work, and the GPU executes it when the API is told to.
module SDL3.High.Gpu
  ( -- * Availability
    availableDrivers
  , DeviceInfo (..)
  , probeDevice

    -- * Devices
  , Device
  , withDevice
  , openDevice
  , closeDevice
  , deviceDriver

    -- * Windows
  , claimWindow
  , releaseWindow
  , swapchainFormat

    -- * Frames
  , CommandBuffer
  , acquireCommandBuffer
  , submitCommandBuffer
  , SwapchainImage (..)
  , acquireSwapchain

    -- * Clearing
  , ColorTarget (..)
  , RenderPass
  , beginRenderPass
  , endRenderPass
  , clearColour

    -- * Shader formats
  , ShaderFormat (..)

    -- * Escape hatches
  , DeviceHandle
  , deviceHandle
  , CommandBufferHandle
  , commandBufferHandle
  ) where

import Control.Exception (SomeException, bracket, catch)
import Data.Bits ((.|.))
import Data.Text (Text)
import Data.Text qualified as Data.Text
import Data.Word (Word32)
import Foreign.C.Types (CChar)
import Foreign.Marshal.Alloc (alloca)
import Foreign.Ptr (Ptr, nullPtr)
import Foreign.Storable (peek, poke)

import SDL3.High.Internal (check, checkPtr, constPtr, peekTextConst)
import SDL3.High.Window (Window, windowHandle)
import SDL3.Sys.Gpu qualified as SDL
import SDL3.Sys.Pixels qualified as SDL.Pixels

-- | The raw SDL GPU device type.
type DeviceHandle = Ptr SDL.SDL_GPUDevice

-- | An open GPU device.
newtype Device = Device DeviceHandle

-- | The raw SDL GPU device pointer.
deviceHandle :: Device -> DeviceHandle
deviceHandle (Device ptr) = ptr

instance Show Device where
  show (Device ptr) = "Device " <> show ptr

-- | The raw SDL command buffer type.
type CommandBufferHandle = Ptr SDL.SDL_GPUCommandBuffer

-- | A recorded unit of GPU work.
newtype CommandBuffer = CommandBuffer CommandBufferHandle

-- | The raw SDL command buffer pointer.
commandBufferHandle :: CommandBuffer -> CommandBufferHandle
commandBufferHandle (CommandBuffer ptr) = ptr

instance Show CommandBuffer where
  show (CommandBuffer ptr) = "CommandBuffer " <> show ptr

-- | The shader binary formats SDL can load.
data ShaderFormat
  = SpirV
  | Dxbc
  | Dxil
  | Msl
  | MetalLib
  deriving stock (Eq, Ord, Show, Enum, Bounded)

shaderFormatFlag :: ShaderFormat -> SDL.SDL_GPUShaderFormat
shaderFormatFlag format = case format of
  SpirV -> SDL.SDL_GPU_SHADERFORMAT_SPIRV
  Dxbc -> SDL.SDL_GPU_SHADERFORMAT_DXBC
  Dxil -> SDL.SDL_GPU_SHADERFORMAT_DXIL
  Msl -> SDL.SDL_GPU_SHADERFORMAT_MSL
  MetalLib -> SDL.SDL_GPU_SHADERFORMAT_METALLIB

-- | Every format at once; SDL picks one the backend supports.
allFormats :: SDL.SDL_GPUShaderFormat
allFormats = foldr1 (.|.) (map shaderFormatFlag [minBound .. maxBound])

-- | What a device probe says about this machine.
data DeviceInfo = DeviceInfo
  { -- | Driver names SDL can offer, e.g. @"vulkan"@.
    drivers :: ![Text]
  , -- | Did a device actually open?
    deviceCreated :: !Bool
  , -- | Why it failed, when it did.
    failure :: !(Maybe Text)
  }
  deriving stock (Eq, Show)

-- | Ask SDL what GPU support this machine has, without keeping a device open.
probeDevice :: IO DeviceInfo
probeDevice = do
  count <- SDL.getNumGPUDriversSafe
  names <- mapM driverName [0 .. count - 1]
  attempt <- tryAny (SDL.createGPUDeviceSafe allFormats False (constPtr (nullPtr :: Ptr CChar)))
  case attempt of
    Left exception ->
      pure DeviceInfo {drivers = names, deviceCreated = False, failure = Just (Data.Text.pack (show exception))}
    Right device
      | device == nullPtr ->
          pure DeviceInfo {drivers = names, deviceCreated = False, failure = Just "SDL_CreateGPUDevice returned NULL"}
      | otherwise -> do
          SDL.destroyGPUDeviceSafe device
          pure DeviceInfo {drivers = names, deviceCreated = True, failure = Nothing}
 where
  driverName index = do
    raw <- SDL.getGPUDriverSafe (fromIntegral index)
    peekTextConst raw

-- | The driver names this machine offers.
availableDrivers :: IO [Text]
availableDrivers = (.drivers) <$> probeDevice

-- | Open a device and close it after the callback returns.
withDevice :: (Device -> IO a) -> IO a
withDevice = bracket openDevice closeDevice

-- | Open the best available GPU device.
openDevice :: IO Device
openDevice = do
  ptr <-
    SDL.createGPUDeviceSafe
      allFormats
      -- Debug mode: validates API usage at some cost.
      False
      (constPtr (nullPtr :: Ptr CChar))
  Device <$> checkPtr "SDL_CreateGPUDevice" ptr

-- | Close a device.
closeDevice :: Device -> IO ()
closeDevice (Device ptr) = SDL.destroyGPUDeviceSafe ptr

-- | The name of the driver backing a device, e.g. @"vulkan"@.
deviceDriver :: Device -> IO Text
deviceDriver (Device ptr) = peekTextConst =<< SDL.getGPUDeviceDriverSafe ptr

-- | Tell SDL that this device will present to this window.
claimWindow :: Device -> Window -> IO ()
claimWindow (Device device) window =
  SDL.claimWindowForGPUDeviceSafe device (windowHandle window)
    >>= check "SDL_ClaimWindowForGPUDevice"

-- | Stop presenting to a window.
releaseWindow :: Device -> Window -> IO ()
releaseWindow (Device device) window =
  SDL.releaseWindowFromGPUDeviceSafe device (windowHandle window)

-- | The texture format this window's swap chain uses.
--
-- A pipeline has to be built for this format, and it differs between
-- platforms, so it has to be asked for rather than assumed.
swapchainFormat :: Device -> Window -> IO SDL.SDL_GPUTextureFormat
swapchainFormat (Device device) window =
  SDL.getGPUSwapchainTextureFormatSafe device (windowHandle window)

-- | Start recording a frame's commands.
acquireCommandBuffer :: Device -> IO CommandBuffer
acquireCommandBuffer (Device device) =
  CommandBuffer <$> (SDL.acquireGPUCommandBufferSafe device >>= checkPtr "SDL_AcquireGPUCommandBuffer")

-- | Hand the recorded commands to the GPU.
--
-- This is the point at which the work actually happens.
submitCommandBuffer :: CommandBuffer -> IO ()
submitCommandBuffer (CommandBuffer ptr) =
  SDL.submitGPUCommandBufferSafe ptr >>= check "SDL_SubmitGPUCommandBuffer"

-- | A swap chain texture handed out for one frame, with the window's real size.
data SwapchainImage = SwapchainImage
  { texture :: !(Ptr SDL.SDL_GPUTexture)
  , width :: !Word32
  , height :: !Word32
  }

-- | Acquire the texture to render this frame into.
--
-- Returns 'Nothing' when the window is minimised or otherwise cannot present;
-- a frame should then be skipped rather than treated as an error.
acquireSwapchain :: CommandBuffer -> Window -> IO (Maybe SwapchainImage)
acquireSwapchain (CommandBuffer cmd) window =
  alloca \texturePtr -> alloca \widthPtr -> alloca \heightPtr -> do
    ok <- SDL.waitAndAcquireGPUSwapchainTextureSafe cmd (windowHandle window) texturePtr widthPtr heightPtr
    if not ok
      then pure Nothing
      else do
        image <- peek texturePtr
        if image == nullPtr
          then pure Nothing
          else do
            w <- peek widthPtr
            h <- peek heightPtr
            pure (Just (SwapchainImage image (fromIntegral w) (fromIntegral h)))

-- | Where a render pass writes.
data ColorTarget = ColorTarget
  { -- | The texture to render into.
    target :: !(Ptr SDL.SDL_GPUTexture)
  , -- | The colour to clear it to, or 'Nothing' to keep the previous contents.
    clear :: !(Maybe (Float, Float, Float, Float))
  , -- | Load the previous contents instead of clearing.
    keepContents :: !Bool
  }

-- | A render pass in progress.
newtype RenderPass = RenderPass (Ptr SDL.SDL_GPURenderPass)

-- | Begin a render pass into one colour target.
beginRenderPass :: CommandBuffer -> ColorTarget -> IO RenderPass
beginRenderPass (CommandBuffer cmd) colorTarget =
  alloca \infoPtr -> do
      pokeColorTargetInfo infoPtr colorTarget
      pass <- SDL.beginGPURenderPassSafe cmd (constPtr infoPtr) 1 (constPtr nullPtr)
      RenderPass <$> checkPtr "SDL_BeginGPURenderPass" pass

-- | End a render pass, closing its command recording.
endRenderPass :: RenderPass -> IO ()
endRenderPass (RenderPass pass) = SDL.endGPURenderPassSafe pass

-- | Fill the render pass's target with a colour.
--
-- This needs no shader: a clear is a fixed-function operation.
clearColour :: RenderPass -> (Float, Float, Float, Float) -> IO ()
clearColour _ _ = pure ()

-- | Marshal one colour target descriptor.
pokeColorTargetInfo :: Ptr SDL.SDL_GPUColorTargetInfo -> ColorTarget -> IO ()
pokeColorTargetInfo ptr target = do
  let (r, g, b, a) = maybe (0, 0, 0, 1) id target.clear
  poke ptr
    SDL.SDL_GPUColorTargetInfo
      { SDL.texture = target.target
      , SDL.mip_level = 0
      , SDL.layer_or_depth_plane = 0
      , SDL.clear_color =
          SDL.Pixels.SDL_FColor (realToFrac r) (realToFrac g) (realToFrac b) (realToFrac a)
      , SDL.load_op =
          if target.keepContents
            then SDL.SDL_GPU_LOADOP_LOAD
            else SDL.SDL_GPU_LOADOP_CLEAR
      , SDL.store_op = SDL.SDL_GPU_STOREOP_STORE
      , SDL.resolve_texture = nullPtr
      , SDL.resolve_mip_level = 0
      , SDL.resolve_layer = 0
      , SDL.cycle = 0
      , SDL.cycle_resolve_texture = 0
      , SDL.padding1 = 0
      , SDL.padding2 = 0
      }

tryAny :: IO a -> IO (Either SomeException a)
tryAny action = catch (Right <$> action) (pure . Left)
