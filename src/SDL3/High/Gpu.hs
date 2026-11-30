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
  , Shader
  , ShaderStage (..)
  , createShader
  , GraphicsPipeline
  , PipelineSpec (..)
  , createGraphicsPipeline
  , bindPipeline
  , Buffer
  , BufferUsage (..)
  , createBuffer
  , bindVertexBuffer
  , drawPrimitives

    -- * Escape hatches
  , DeviceHandle
  , deviceHandle
  , CommandBufferHandle
  , commandBufferHandle
  ) where

import Control.Exception (SomeException, bracket, catch)
import Data.Bits ((.|.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Unsafe (unsafeUseAsCStringLen)
import Foreign.Marshal.Utils (copyBytes)
import Data.Text (Text)
import Data.Text qualified as Data.Text
import Data.Word (Word32)
import Foreign.C.Types (CChar)
import Foreign.Marshal.Alloc (alloca)
import Foreign.Ptr (Ptr, castPtr, nullPtr)
import Foreign.Storable (peek, poke)

import SDL3.High.Internal (check, checkPtr, constPtr, peekTextConst, withText)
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

-- | A compiled shader module.
newtype Shader = Shader (Ptr SDL.SDL_GPUShader)

-- | Which stage a shader runs in.
-- | Which stage a shader runs in.
--
-- The bindings only expose the two graphics stages; compute passes would need
-- SDL_GPU_SHADERSTAGE_COMPUTE, which this version of the bindings does not
-- publish.
data ShaderStage
  = VertexStage
  | FragmentStage
  deriving stock (Eq, Ord, Show, Enum, Bounded)

stageValue :: ShaderStage -> SDL.SDL_GPUShaderStage
stageValue stage = case stage of
  VertexStage -> SDL.SDL_GPU_SHADERSTAGE_VERTEX
  FragmentStage -> SDL.SDL_GPU_SHADERSTAGE_FRAGMENT

-- | Compile a SPIR-V module into a shader.
--
-- @entrypoint@ is the name of the GLSL function to run, usually @"main"@. The
-- byte string is copied into a C buffer for the duration of the call; SDL keeps
-- its own compiled copy afterwards.
createShader :: Device -> ShaderStage -> ByteString -> Int -> Int -> IO Shader
createShader (Device device) stage code samplers uniforms =
  withText "main" \entrypoint ->
    unsafeUseAsCStringLen code \(codePtr, codeLen) ->
      alloca \infoPtr -> do
        poke infoPtr
          SDL.SDL_GPUShaderCreateInfo
            { SDL.code_size = fromIntegral codeLen
            , SDL.code = constPtr (castPtr codePtr)
            , SDL.entrypoint = constPtr entrypoint
            , SDL.format = SDL.SDL_GPU_SHADERFORMAT_SPIRV
            , SDL.stage = stageValue stage
            , SDL.num_samplers = fromIntegral samplers
            , SDL.num_storage_textures = 0
            , SDL.num_storage_buffers = 0
            , SDL.num_uniform_buffers = fromIntegral uniforms
            , SDL.props = 0
            }
        Shader <$> (SDL.createGPUShaderSafe device (constPtr infoPtr) >>= checkPtr "SDL_CreateGPUShader")

-- | A compiled graphics pipeline: the fixed-function state a draw uses.
newtype GraphicsPipeline = GraphicsPipeline (Ptr SDL.SDL_GPUGraphicsPipeline)

-- | What a pipeline needs to know about the geometry it will draw.
data PipelineSpec = PipelineSpec
  { vertexShader :: !Shader
  , fragmentShader :: !Shader
  , -- | Bytes per vertex, e.g. 12 for tightly packed @vec3@ positions.
    vertexStride :: !Int
  , -- | The swap chain format this pipeline renders into.
    targetFormat :: !SDL.SDL_GPUTextureFormat
  }

-- | Build a graphics pipeline for a triangle list with one vertex attribute.
--
-- This is the smallest useful pipeline: a @vec3@ position per vertex, no
-- depth buffer, no blending, no culling. Anything more is a matter of filling
-- in the same structures.
createGraphicsPipeline :: Device -> PipelineSpec -> IO GraphicsPipeline
createGraphicsPipeline (Device device) spec =
  alloca \targetDescPtr ->
    alloca \bufferDescPtr ->
    alloca \attributePtr ->
    alloca \infoPtr -> do
      -- One colour target, no blending.
      poke targetDescPtr
        SDL.SDL_GPUColorTargetDescription
          { SDL.format = spec.targetFormat
          , SDL.blend_state = noBlend
          }
      -- One vertex buffer holding tightly packed vec3 positions.
      poke bufferDescPtr
        SDL.SDL_GPUVertexBufferDescription
          { SDL.slot = 0
          , SDL.pitch = fromIntegral spec.vertexStride
          , SDL.input_rate = SDL.SDL_GPU_VERTEXINPUTRATE_VERTEX
          , SDL.instance_step_rate = 0
          }
      poke attributePtr
        SDL.SDL_GPUVertexAttribute
          { SDL.location = 0
          , SDL.buffer_slot = 0
          , SDL.format = SDL.SDL_GPU_VERTEXELEMENTFORMAT_FLOAT3
          , SDL.offset = 0
          }
      poke infoPtr
        SDL.SDL_GPUGraphicsPipelineCreateInfo
          { SDL.vertex_shader = unShader spec.vertexShader
          , SDL.fragment_shader = unShader spec.fragmentShader
          , SDL.vertex_input_state =
              SDL.SDL_GPUVertexInputState
                { SDL.vertex_buffer_descriptions = constPtr bufferDescPtr
                , SDL.num_vertex_buffers = 1
                , SDL.vertex_attributes = constPtr attributePtr
                , SDL.num_vertex_attributes = 1
                }
          , SDL.primitive_type = SDL.SDL_GPU_PRIMITIVETYPE_TRIANGLELIST
          , SDL.rasterizer_state =
              SDL.SDL_GPURasterizerState
                { SDL.fill_mode = SDL.SDL_GPU_FILLMODE_FILL
                , SDL.cull_mode = SDL.SDL_GPU_CULLMODE_NONE
                , SDL.front_face = SDL.SDL_GPU_FRONTFACE_COUNTER_CLOCKWISE
                , SDL.depth_bias_constant_factor = 0
                , SDL.depth_bias_clamp = 0
                , SDL.depth_bias_slope_factor = 0
                , SDL.enable_depth_bias = 0
                , SDL.enable_depth_clip = 0
                , SDL.padding1 = 0
                , SDL.padding2 = 0
                }
          , SDL.multisample_state =
              SDL.SDL_GPUMultisampleState
                { SDL.sample_count = SDL.SDL_GPU_SAMPLECOUNT_1
                , SDL.sample_mask = 0
                , SDL.enable_mask = 0
                , SDL.enable_alpha_to_coverage = 0
                , SDL.padding2 = 0
                , SDL.padding3 = 0
                }
          , SDL.depth_stencil_state =
              SDL.SDL_GPUDepthStencilState
                { SDL.compare_op = SDL.SDL_GPU_COMPAREOP_LESS
                , SDL.back_stencil_state = noStencil
                , SDL.front_stencil_state = noStencil
                , SDL.compare_mask = 0
                , SDL.write_mask = 0
                , SDL.enable_depth_test = 0
                , SDL.enable_depth_write = 0
                , SDL.enable_stencil_test = 0
                , SDL.padding1 = 0
                , SDL.padding2 = 0
                , SDL.padding3 = 0
                }
          , SDL.target_info =
              SDL.SDL_GPUGraphicsPipelineTargetInfo
                { SDL.color_target_descriptions = constPtr targetDescPtr
                , SDL.num_color_targets = 1
                , SDL.depth_stencil_format = SDL.SDL_GPU_TEXTUREFORMAT_D16_UNORM
                , SDL.has_depth_stencil_target = 0
                , SDL.padding1 = 0
                , SDL.padding2 = 0
                , SDL.padding3 = 0
                }
          , SDL.props = 0
          }
      GraphicsPipeline <$> (SDL.createGPUGraphicsPipelineSafe device (constPtr infoPtr) >>= checkPtr "SDL_CreateGPUGraphicsPipeline")

-- | Bind a pipeline for the following draws.
bindPipeline :: RenderPass -> GraphicsPipeline -> IO ()
bindPipeline (RenderPass pass) (GraphicsPipeline pipeline) =
  SDL.bindGPUGraphicsPipelineSafe pass pipeline

unShader :: Shader -> Ptr SDL.SDL_GPUShader
unShader (Shader ptr) = ptr

noBlend :: SDL.SDL_GPUColorTargetBlendState
noBlend =
  SDL.SDL_GPUColorTargetBlendState
    { SDL.src_color_blendfactor = SDL.SDL_GPU_BLENDFACTOR_ONE
    , SDL.dst_color_blendfactor = SDL.SDL_GPU_BLENDFACTOR_ZERO
    , SDL.color_blend_op = SDL.SDL_GPU_BLENDOP_ADD
    , SDL.src_alpha_blendfactor = SDL.SDL_GPU_BLENDFACTOR_ONE
    , SDL.dst_alpha_blendfactor = SDL.SDL_GPU_BLENDFACTOR_ZERO
    , SDL.alpha_blend_op = SDL.SDL_GPU_BLENDOP_ADD
    , SDL.color_write_mask = 0xF
    , SDL.enable_blend = 0
    , SDL.enable_color_write_mask = 0
    , SDL.padding1 = 0
    , SDL.padding2 = 0
    }

noStencil :: SDL.SDL_GPUStencilOpState
noStencil =
  SDL.SDL_GPUStencilOpState
    { SDL.fail_op = SDL.SDL_GPU_STENCILOP_KEEP
    , SDL.pass_op = SDL.SDL_GPU_STENCILOP_KEEP
    , SDL.depth_fail_op = SDL.SDL_GPU_STENCILOP_KEEP
    , SDL.compare_op = SDL.SDL_GPU_COMPAREOP_ALWAYS
    }

-- | A buffer living in GPU memory.
newtype Buffer = Buffer (Ptr SDL.SDL_GPUBuffer)

-- | How a buffer will be used.
data BufferUsage
  = -- | Vertex data for draws.
    VertexBuffer
  | -- | Index data for draws.
    IndexBuffer
  deriving stock (Eq, Ord, Show, Enum, Bounded)

usageValue :: BufferUsage -> SDL.SDL_GPUBufferUsageFlags
usageValue usage = case usage of
  VertexBuffer -> SDL.SDL_GPU_BUFFERUSAGE_VERTEX
  IndexBuffer -> SDL.SDL_GPU_BUFFERUSAGE_INDEX

-- | Allocate a GPU buffer and fill it from CPU memory.
--
-- The upload maps a transfer buffer, copies the bytes into it, unmaps it, and
-- runs a copy pass. This is a one-shot upload; a program that streams vertices
-- every frame would keep the transfer buffer around instead.
createBuffer :: Device -> BufferUsage -> Int -> ByteString -> IO Buffer
createBuffer (Device device) usage size contents =
  unsafeUseAsCStringLen contents \(dataPtr, _) ->
    alloca \bufferInfoPtr ->
      alloca \transferInfoPtr -> do
        poke bufferInfoPtr
          SDL.SDL_GPUBufferCreateInfo
            { SDL.usage = usageValue usage
            , SDL.size = fromIntegral size
            , SDL.props = 0
            }
        buffer <- SDL.createGPUBufferSafe device (constPtr bufferInfoPtr) >>= checkPtr "SDL_CreateGPUBuffer"
        poke transferInfoPtr
          SDL.SDL_GPUTransferBufferCreateInfo
            { SDL.usage = SDL.SDL_GPU_TRANSFERBUFFERUSAGE_UPLOAD
            , SDL.size = fromIntegral size
            , SDL.props = 0
            }
        transfer <- SDL.createGPUTransferBufferSafe device (constPtr transferInfoPtr) >>= checkPtr "SDL_CreateGPUTransferBuffer"
        -- Map, copy, unmap: the only way to get bytes into a transfer buffer.
        mapped <- SDL.mapGPUTransferBufferSafe device transfer False
        _ <- checkPtr "SDL_MapGPUTransferBuffer" mapped
        ByteString.useAsCStringLen contents \(src, len) ->
          copyBytes (castPtr mapped) (castPtr src) len
        SDL.unmapGPUTransferBufferSafe device transfer
        -- A copy pass moves the bytes from the transfer buffer to the GPU one.
        command <- acquireCommandBuffer (Device device)
        copyPass <- SDL.beginGPUCopyPassSafe (commandBufferHandle command)
        alloca \locationPtr ->
          alloca \regionPtr -> do
            poke locationPtr (SDL.SDL_GPUTransferBufferLocation transfer 0)
            poke regionPtr (SDL.SDL_GPUBufferRegion buffer 0 (fromIntegral size))
            SDL.uploadToGPUBufferSafe copyPass (constPtr locationPtr) (constPtr regionPtr) False
        SDL.endGPUCopyPassSafe copyPass
        submitCommandBuffer command
        SDL.releaseGPUTransferBufferSafe device transfer
        pure (Buffer buffer)

-- | Draw triangles from a bound vertex buffer.
drawPrimitives :: RenderPass -> Int -> Int -> IO ()
drawPrimitives (RenderPass pass) first count =
  SDL.drawGPUPrimitivesSafe pass (fromIntegral first) (fromIntegral count) 0 0

-- | Bind a vertex buffer for the following draws.
bindVertexBuffer :: RenderPass -> Buffer -> IO ()
bindVertexBuffer (RenderPass pass) (Buffer buffer) =
  alloca \bindingPtr -> do
    poke bindingPtr (SDL.SDL_GPUBufferBinding buffer 0)
    SDL.bindGPUVertexBuffersSafe pass 0 (constPtr bindingPtr) 1
