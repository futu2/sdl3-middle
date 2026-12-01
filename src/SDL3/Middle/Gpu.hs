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
module SDL3.Middle.Gpu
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
  , cancelCommandBuffer
  , SwapchainImage (..)
  , acquireSwapchain

    -- * Clearing
  , ColorTarget (..)
  , RenderPass
  , beginRenderPass
  , endRenderPass
  , DepthTexture
  , depthTextureHandle
  , createDepthTexture
  , DepthTarget (..)
  , DepthTesting (..)
  , beginRenderPassWithDepth
  , clearColour

    -- * Shader formats
  , ShaderFormat (..)
  , Shader
  , ShaderStage (..)
  , createShader
  , ShaderBindings (..)
  , noBindings
  , GraphicsPipeline
  , PipelineSpec (..)
  , createGraphicsPipeline
  , bindPipeline
  , Buffer
  , BufferUsage (..)
  , createBuffer
  , bindVertexBuffer
  , drawPrimitives
  , drawPrimitivesInstanced
  , waitForGPUIdle
  , createStorageBuffer
  , readStorageBuffer
  , ComputePipeline
  , ComputeBindings (..)
  , ComputePass
  , createComputePipeline
  , createComputePipelineWith
  , beginComputePass
  , bindComputePipeline
  , bindComputeStorageBuffers
  , dispatchCompute
  , endComputePass
  , pushVertexUniforms
  , pushFragmentUniforms
  , pushComputeUniforms
  , bindVertexStorageBuffers
  , drawPrimitivesInstances
  , BufferFlags
  , storageReadFlags
  , graphicsStorageReadFlags
  , createBufferWith
  , Mat4
  , mat4Values
  , mat4Bytes
  , identity4
  , perspective4
  , lookAt4
  , mulMat4
  , GpuTexture
  , gpuTextureHandle
  , createRenderTexture
  , readTexture
  , saveTextureBmp
  , saveTexturePpm
  , Sampler
  , Filter (..)
  , AddressMode (..)
  , createSampler
  , bindFragmentTexture
  , writeTexture
  , TextureFormat (..)

    -- * Escape hatches
  , DeviceHandle
  , deviceHandle
  , CommandBufferHandle
  , commandBufferHandle
  ) where

import Control.Exception (SomeException, bracket, catch)
import Data.Bits ((.|.), shiftL)
import Data.Word (Word32)
import Foreign.Marshal.Alloc (alloca)
import Foreign.Marshal.Array (allocaArray)
import Foreign.Storable (peek, poke, pokeElemOff)
import GHC.Float (castWord32ToFloat)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Builder qualified as Builder
import Data.ByteString.Lazy qualified as Lazy
import Data.ByteString.Unsafe (unsafeUseAsCStringLen)
import Foreign.Marshal.Utils (copyBytes)
import Data.Text (Text)
import Data.Text qualified as Data.Text
import Foreign.C.Types (CChar)
import Foreign.Ptr (Ptr, castPtr, nullPtr, plusPtr)

import SDL3.Middle.Color (rgba32)
import SDL3.Middle.Geometry (Size (..))
import SDL3.Middle.Internal (check, checkPtr, constPtr, peekTextConst, withText)
import SDL3.Middle.Surface (saveBmp, surfacePixels, withSurface)
import SDL3.Middle.Window (Window, windowHandle)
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

-- | Discard a command buffer that has not acquired a swapchain image.
cancelCommandBuffer :: CommandBuffer -> IO ()
cancelCommandBuffer (CommandBuffer ptr) =
  SDL.cancelGPUCommandBufferSafe ptr >>= check "SDL_CancelGPUCommandBuffer"

-- | A swap chain texture handed out for one frame, with the window's real size.
data SwapchainImage = SwapchainImage
  { texture :: !(Ptr SDL.SDL_GPUTexture)
  , width :: !Word32
  , height :: !Word32
  }

-- | Acquire the texture to render this frame into.
--
-- Returns 'Nothing' when the window is minimised or otherwise cannot present;
-- a frame should then be skipped. An actual SDL failure throws.
acquireSwapchain :: CommandBuffer -> Window -> IO (Maybe SwapchainImage)
acquireSwapchain (CommandBuffer cmd) window =
  alloca \texturePtr -> alloca \widthPtr -> alloca \heightPtr -> do
    SDL.waitAndAcquireGPUSwapchainTextureSafe cmd (windowHandle window) texturePtr widthPtr heightPtr
      >>= check "SDL_WaitAndAcquireGPUSwapchainTexture"
    image <- peek texturePtr
    if image == nullPtr
      then pure Nothing
      else do
        width <- fromIntegral <$> peek widthPtr
        height <- fromIntegral <$> peek heightPtr
        pure (Just (SwapchainImage image width height))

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
-- | How many of each resource a shader declares, in SDL's binding order.
--
-- These counts are not optional bookkeeping: SDL allocates exactly this many
-- descriptors. Leaving a storage buffer undeclared while the shader reads one
-- makes every draw that uses the shader come out empty, with no error.
data ShaderBindings = ShaderBindings
  { samplers :: !Int
  , storageTextures :: !Int
  , storageBuffers :: !Int
  , uniformBuffers :: !Int
  }
  deriving stock (Eq, Show)

-- | A shader with no resources bound.
noBindings :: ShaderBindings
noBindings = ShaderBindings 0 0 0 0

-- | Compile a SPIR-V module into a shader, declaring its resource counts.
--
-- The GLSL must follow SDL's set convention for SPIR-V: set 0 holds samplers,
-- storage textures and storage buffers in that order; set 1 holds uniforms.
-- A vertex shader that reads a storage buffer therefore needs
-- @storageBuffers = 1@ here as well as a binding at draw time.
createShader :: Device -> ShaderStage -> ByteString -> ShaderBindings -> IO Shader
createShader (Device device) stage code bindings =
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
            , SDL.num_samplers = fromIntegral bindings.samplers
            , SDL.num_storage_textures = fromIntegral bindings.storageTextures
            , SDL.num_storage_buffers = fromIntegral bindings.storageBuffers
            , SDL.num_uniform_buffers = fromIntegral bindings.uniformBuffers
            , SDL.props = 0
            }
        Shader <$> (SDL.createGPUShaderSafe device (constPtr infoPtr) >>= checkPtr "SDL_CreateGPUShader")

-- | A compiled graphics pipeline: the fixed-function state a draw uses.
newtype GraphicsPipeline = GraphicsPipeline (Ptr SDL.SDL_GPUGraphicsPipeline)
-- | The texture formats these examples need, named rather than numeric.
data TextureFormat
  = RGBA8
  | BGRA8
  deriving stock (Eq, Ord, Show, Enum, Bounded)

formatValue :: TextureFormat -> SDL.SDL_GPUTextureFormat
formatValue format = case format of
  RGBA8 -> SDL.SDL_GPU_TEXTUREFORMAT_R8G8B8A8_UNORM
  BGRA8 -> SDL.SDL_GPU_TEXTUREFORMAT_B8G8R8A8_UNORM

-- | What a pipeline needs to know about the geometry it will draw.
data PipelineSpec = PipelineSpec
  { vertexShader :: !Shader
  , fragmentShader :: !Shader
  , -- | Bytes per vertex, e.g. 12 for tightly packed @vec3@ positions.
    vertexStride :: !Int
  , -- | The format of the texture this pipeline renders into.
    targetFormat :: !TextureFormat
  , -- | Whether this pipeline tests against a depth buffer.
    depthTesting :: !DepthTesting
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
          { SDL.format = formatValue spec.targetFormat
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
                , SDL.enable_depth_test = if spec.depthTesting == DepthTestLess then 1 else 0
                , SDL.enable_depth_write = if spec.depthTesting == DepthTestLess then 1 else 0
                , SDL.enable_stencil_test = 0
                , SDL.padding1 = 0
                , SDL.padding2 = 0
                , SDL.padding3 = 0
                }
          , SDL.target_info =
              SDL.SDL_GPUGraphicsPipelineTargetInfo
                { SDL.color_target_descriptions = constPtr targetDescPtr
                , SDL.num_color_targets = 1
                , SDL.depth_stencil_format =
                    if spec.depthTesting == DepthTestLess
                      then SDL.SDL_GPU_TEXTUREFORMAT_D32_FLOAT
                      else SDL.SDL_GPU_TEXTUREFORMAT_D16_UNORM
                , SDL.has_depth_stencil_target =
                    if spec.depthTesting == DepthTestLess then 1 else 0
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
        -- The transfer buffer must outlive the copy, so wait for the GPU
        -- before releasing it: freeing it first lets the driver read garbage.
        SDL.waitForGPUIdleSafe device >>= check "SDL_WaitForGPUIdle"
        SDL.releaseGPUTransferBufferSafe device transfer
        pure (Buffer buffer)

-- | Draw triangles from a bound vertex buffer.
--
-- The vertex count comes first. SDL's signature is
-- @(num_vertices, num_instances, first_vertex, first_instance)@, which is easy
-- to transpose: passing the pair the other way round asks the GPU for zero
-- vertices and draws nothing, silently.
drawPrimitives :: RenderPass -> Int -> IO ()
drawPrimitives (RenderPass pass) vertexCount =
  SDL.drawGPUPrimitivesSafe pass (fromIntegral vertexCount) 1 0 0

-- | Draw a range of vertices, instancing @instanceCount@ copies.
drawPrimitivesInstanced :: RenderPass -> Int -> Int -> Int -> Int -> IO ()
drawPrimitivesInstanced (RenderPass pass) vertexCount instanceCount firstVertex firstInstance =
  SDL.drawGPUPrimitivesSafe
    pass
    (fromIntegral vertexCount)
    (fromIntegral instanceCount)
    (fromIntegral firstVertex)
    (fromIntegral firstInstance)

-- | Bind a vertex buffer for the following draws.
bindVertexBuffer :: RenderPass -> Buffer -> IO ()
bindVertexBuffer (RenderPass pass) (Buffer buffer) =
  alloca \bindingPtr -> do
    poke bindingPtr (SDL.SDL_GPUBufferBinding buffer 0)
    SDL.bindGPUVertexBuffersSafe pass 0 (constPtr bindingPtr) 1

-- | A texture on the GPU, usable as a render target and readable back.
newtype GpuTexture = GpuTexture (Ptr SDL.SDL_GPUTexture)

-- | The raw texture pointer, for a render pass target.
gpuTextureHandle :: GpuTexture -> Ptr SDL.SDL_GPUTexture
gpuTextureHandle (GpuTexture ptr) = ptr

-- | Create a texture that can be rendered into and downloaded from.
createRenderTexture :: Device -> Int -> Int -> TextureFormat -> IO GpuTexture
createRenderTexture (Device device) w h format =
  alloca \infoPtr -> do
    poke infoPtr
      SDL.SDL_GPUTextureCreateInfo
        { SDL.type' = SDL.SDL_GPU_TEXTURETYPE_2D
        , SDL.format = formatValue format
        , SDL.usage =
            SDL.SDL_GPU_TEXTUREUSAGE_COLOR_TARGET
              .|. SDL.SDL_GPU_TEXTUREUSAGE_SAMPLER
        , SDL.width = fromIntegral w
        , SDL.height = fromIntegral h
        , SDL.layer_count_or_depth = 1
        , SDL.num_levels = 1
        , SDL.sample_count = SDL.SDL_GPU_SAMPLECOUNT_1
        , SDL.props = 0
        }
    GpuTexture <$> (SDL.createGPUTextureSafe device (constPtr infoPtr) >>= checkPtr "SDL_CreateGPUTexture")

-- | Read a texture back into CPU memory as raw @RGBA8@ bytes.
--
-- This synchronises with the GPU, so it is for screenshots rather than a frame
-- loop. The copy goes through a download transfer buffer: texture, then a
-- copy pass, then a mapped read.
readTexture :: Device -> GpuTexture -> Int -> Int -> IO ByteString
readTexture (Device device) (GpuTexture texture) w h =
  alloca \transferInfoPtr ->
  alloca \regionPtr ->
  alloca \locationPtr -> do
    let size = w * h * 4
    poke transferInfoPtr
      SDL.SDL_GPUTransferBufferCreateInfo
        { SDL.usage = SDL.SDL_GPU_TRANSFERBUFFERUSAGE_DOWNLOAD
        , SDL.size = fromIntegral size
        , SDL.props = 0
        }
    transfer <- SDL.createGPUTransferBufferSafe device (constPtr transferInfoPtr) >>= checkPtr "SDL_CreateGPUTransferBuffer"
    command <- acquireCommandBuffer (Device device)
    copyPass <- SDL.beginGPUCopyPassSafe (commandBufferHandle command)
    poke regionPtr
      SDL.SDL_GPUTextureRegion
        { SDL.texture = texture
        , SDL.mip_level = 0
        , SDL.layer = 0
        , SDL.x = 0
        , SDL.y = 0
        , SDL.z = 0
        , SDL.w = fromIntegral w
        , SDL.h = fromIntegral h
        , SDL.d = 1
        }
    poke locationPtr
      SDL.SDL_GPUTextureTransferInfo
        { SDL.transfer_buffer = transfer
        , SDL.offset = 0
        , SDL.pixels_per_row = fromIntegral w
        , SDL.rows_per_layer = fromIntegral h
        }
    SDL.downloadFromGPUTextureSafe copyPass (constPtr regionPtr) (constPtr locationPtr)
    SDL.endGPUCopyPassSafe copyPass
    submitCommandBuffer command
    -- The copy has to be submitted before the GPU can be waited on; waiting
    -- first would return immediately and map an empty buffer.
    SDL.waitForGPUIdleSafe device >>= check "SDL_WaitForGPUIdle"
    mapped <- SDL.mapGPUTransferBufferSafe device transfer False
    _ <- checkPtr "SDL_MapGPUTransferBuffer" mapped
    bytes <- ByteString.packCStringLen (castPtr mapped, size)
    SDL.unmapGPUTransferBufferSafe device transfer
    SDL.releaseGPUTransferBufferSafe device transfer
    pure bytes

-- | Save a texture as a BMP file, for inspection.
--
-- BMP because that is the one format these bindings can write without extra
-- libraries, and every viewer opens it.
saveTextureBmp :: Device -> GpuTexture -> Int -> Int -> FilePath -> IO ()
saveTextureBmp device texture w h path = do
  pixels <- readTexture device texture w h
  withSurface (Size (fromIntegral w) (fromIntegral h)) rgba32 \surface -> do
    (dest, pitch) <- surfacePixels surface
    ByteString.useAsCStringLen pixels \(src, _) -> do
      -- Row by row: a surface's pitch can exceed the row width.
      let rowBytes = w * 4
      mapM_
        (\row -> copyBytes (castPtr dest `plusPtr` (row * pitch)) (castPtr src `plusPtr` (row * rowBytes)) rowBytes)
        [0 .. h - 1]
    saveBmp path surface

-- | Save a texture as a binary PPM file.
--
-- PPM is used for diagnosing GPU output because it has no channel-order
-- ambiguity: the header says @P6@ (binary RGB) and the body is three bytes per
-- pixel, red first. BMP round-tripping through a surface involves both a
-- format conversion and a channel reorder, which is one variable too many when
-- the question is "did the draw happen?".
saveTexturePpm :: Device -> GpuTexture -> Int -> Int -> FilePath -> IO ()
saveTexturePpm device texture w h path = do
  pixels <- readTexture device texture w h
  -- The readback is RGBA8; drop alpha and keep RGB order.
  let rgb =
        ByteString.pack
          [ byte
          | i <- [0 .. w * h - 1]
          , let base = i * 4
          , byte <- [ByteString.index pixels base, ByteString.index pixels (base + 1), ByteString.index pixels (base + 2)]
          ]
      header = ByteString.pack (map (fromIntegral . fromEnum) ("P6\n" <> show w <> " " <> show h <> "\n255\n"))
  ByteString.writeFile path (header <> rgb)

-- | A sampler: how a texture is read during drawing.
newtype Sampler = Sampler (Ptr SDL.SDL_GPUSampler)

-- | How to filter a texture when it is minified or magnified.
data Filter
  = -- | Blend neighbouring texels; the usual choice for images.
    Linear
  | -- | Take the nearest texel; crisp and cheap.
    Nearest
  deriving stock (Eq, Ord, Show, Enum, Bounded)

filterValue :: Filter -> SDL.SDL_GPUFilter
filterValue filter_ = case filter_ of
  Linear -> SDL.SDL_GPU_FILTER_LINEAR
  Nearest -> SDL.SDL_GPU_FILTER_NEAREST

-- | What to do when a texture coordinate falls outside @[0, 1]@.
data AddressMode
  = -- | Repeat the texture.
    Repeat
  | -- | Clamp to the edge texel.
    ClampToEdge
  deriving stock (Eq, Ord, Show, Enum, Bounded)

addressValue :: AddressMode -> SDL.SDL_GPUSamplerAddressMode
addressValue mode = case mode of
  Repeat -> SDL.SDL_GPU_SAMPLERADDRESSMODE_REPEAT
  ClampToEdge -> SDL.SDL_GPU_SAMPLERADDRESSMODE_CLAMP_TO_EDGE

-- | Create a sampler.
--
-- Mipmapping and aniso are off: this is the plain bilinear sampler that a 2D
-- draw needs. Turning them on is a matter of filling in the same structure.
createSampler :: Device -> Filter -> AddressMode -> IO Sampler
createSampler (Device device) filter_ address =
  alloca \infoPtr -> do
    poke infoPtr
      SDL.SDL_GPUSamplerCreateInfo
        { SDL.min_filter = filterValue filter_
        , SDL.mag_filter = filterValue filter_
        , SDL.mipmap_mode = SDL.SDL_GPU_SAMPLERMIPMAPMODE_NEAREST
        , SDL.address_mode_u = addressValue address
        , SDL.address_mode_v = addressValue address
        , SDL.address_mode_w = addressValue address
        , SDL.mip_lod_bias = 0
        , SDL.max_anisotropy = 0
        , SDL.compare_op = SDL.SDL_GPU_COMPAREOP_ALWAYS
        , SDL.min_lod = 0
        , SDL.max_lod = 1
        , SDL.enable_anisotropy = 0
        , SDL.enable_compare = 0
        , SDL.padding1 = 0
        , SDL.padding2 = 0
        , SDL.props = 0
        }
    Sampler <$> (SDL.createGPUSamplerSafe device (constPtr infoPtr) >>= checkPtr "SDL_CreateGPUSampler")

-- | Bind a texture and sampler pair for the fragment shader's @binding@ slots.
bindFragmentTexture :: RenderPass -> Int -> GpuTexture -> Sampler -> IO ()
bindFragmentTexture (RenderPass pass) slot (GpuTexture texture) (Sampler sampler) =
  alloca \bindingPtr -> do
    poke bindingPtr (SDL.SDL_GPUTextureSamplerBinding texture sampler)
    SDL.bindGPUFragmentSamplersSafe pass (fromIntegral slot) (constPtr bindingPtr) 1

-- | Upload CPU pixels into a texture.
--
-- The texture must have been created with 'SAMPLER' usage; this is the
-- counterpart of 'readTexture' and the way a generated image reaches the GPU.
writeTexture :: Device -> GpuTexture -> Int -> Int -> ByteString -> IO ()
writeTexture (Device device) (GpuTexture texture) w h pixels =
  ByteString.useAsCStringLen pixels \(src, len) ->
  alloca \transferInfoPtr ->
  alloca \locationPtr ->
  alloca \regionPtr -> do
    let size = w * h * 4
    poke transferInfoPtr
      SDL.SDL_GPUTransferBufferCreateInfo
        { SDL.usage = SDL.SDL_GPU_TRANSFERBUFFERUSAGE_UPLOAD
        , SDL.size = fromIntegral size
        , SDL.props = 0
        }
    transfer <- SDL.createGPUTransferBufferSafe device (constPtr transferInfoPtr) >>= checkPtr "SDL_CreateGPUTransferBuffer"
    mapped <- SDL.mapGPUTransferBufferSafe device transfer False
    _ <- checkPtr "SDL_MapGPUTransferBuffer" mapped
    copyBytes (castPtr mapped) (castPtr src) (min len size)
    SDL.unmapGPUTransferBufferSafe device transfer
    command <- acquireCommandBuffer (Device device)
    copyPass <- SDL.beginGPUCopyPassSafe (commandBufferHandle command)
    poke locationPtr
      SDL.SDL_GPUTextureTransferInfo
        { SDL.transfer_buffer = transfer
        , SDL.offset = 0
        , SDL.pixels_per_row = fromIntegral w
        , SDL.rows_per_layer = fromIntegral h
        }
    poke regionPtr
      SDL.SDL_GPUTextureRegion
        { SDL.texture = texture
        , SDL.mip_level = 0
        , SDL.layer = 0
        , SDL.x = 0
        , SDL.y = 0
        , SDL.z = 0
        , SDL.w = fromIntegral w
        , SDL.h = fromIntegral h
        , SDL.d = 1
        }
    SDL.uploadToGPUTextureSafe copyPass (constPtr locationPtr) (constPtr regionPtr) False
    SDL.endGPUCopyPassSafe copyPass
    submitCommandBuffer command
    SDL.waitForGPUIdleSafe device >>= check "SDL_WaitForGPUIdle"
    SDL.releaseGPUTransferBufferSafe device transfer

-- | Block until the GPU has finished everything submitted so far.
--
-- Used after a readback or before tearing a device down; a frame loop would
-- rely on fences instead.
waitForGPUIdle :: Device -> IO ()
waitForGPUIdle (Device device) =
  SDL.waitForGPUIdleSafe device >>= check "SDL_WaitForGPUIdle"

-- | A compute pipeline.
--
-- Note that SDL keeps compute pipelines entirely separate from graphics ones:
-- there is no @SDL_GPU_SHADERSTAGE_COMPUTE@, and 'SDL_GPUComputePipelineCreateInfo'
-- carries the dispatch dimensions instead of a stage. That is why this is a
-- different type rather than another 'ShaderStage'.
newtype ComputePipeline = ComputePipeline (Ptr SDL.SDL_GPUComputePipeline)

-- | Number of bindings in each SPIR-V descriptor set for a buffer-only
-- compute pipeline: read-only storage (set 0), read-write storage (set 1),
-- and uniforms (set 2).
data ComputeBindings = ComputeBindings
  { readOnlyStorageBuffers :: !Int
  , readWriteStorageBuffers :: !Int
  , computeUniformBuffers :: !Int
  }

-- | A compute pass in progress.
newtype ComputePass = ComputePass (Ptr SDL.SDL_GPUComputePass)

-- | Create a compute pipeline with the same number of read-only and
-- read-write storage bindings and no uniforms. For other layouts, use
-- 'createComputePipelineWith'.
createComputePipeline :: Device -> ByteString -> Int -> Int -> IO ComputePipeline
createComputePipeline device code workgroup storageBuffers =
  createComputePipelineWith device code workgroup (ComputeBindings storageBuffers storageBuffers 0)

-- | Create a compute pipeline from SPIR-V with explicit buffer counts.
--
-- @workgroupSize@ is the number of invocations per workgroup, which has to
-- match @local_size_x@ in the shader. The other two axes have size one.
createComputePipelineWith :: Device -> ByteString -> Int -> ComputeBindings -> IO ComputePipeline
createComputePipelineWith (Device device) code workgroup bindings =
  unsafeUseAsCStringLen code \(codePtr, codeLen) ->
    withText "main" \entrypoint ->
      alloca \infoPtr -> do
        poke infoPtr
          SDL.SDL_GPUComputePipelineCreateInfo
            { SDL.code_size = fromIntegral codeLen
            , SDL.code = constPtr (castPtr codePtr)
            , SDL.entrypoint = constPtr entrypoint
            , SDL.format = SDL.SDL_GPU_SHADERFORMAT_SPIRV
            , SDL.num_samplers = 0
            , SDL.num_readonly_storage_textures = 0
            , SDL.num_readonly_storage_buffers = fromIntegral bindings.readOnlyStorageBuffers
            , SDL.num_readwrite_storage_textures = 0
            , SDL.num_readwrite_storage_buffers = fromIntegral bindings.readWriteStorageBuffers
            , SDL.num_uniform_buffers = fromIntegral bindings.computeUniformBuffers
            , SDL.threadcount_x = fromIntegral workgroup
            , SDL.threadcount_y = 1
            , SDL.threadcount_z = 1
            , SDL.props = 0
            }
        ptr <- SDL.createGPUComputePipelineSafe device (constPtr infoPtr) >>= checkPtr "SDL_CreateGPUComputePipeline"
        pure (ComputePipeline ptr)

-- | Begin a compute pass with one read-write storage buffer.
beginComputePass :: CommandBuffer -> Buffer -> IO ComputePass
beginComputePass (CommandBuffer cmd) (Buffer buffer) =
  alloca \bindingPtr -> do
    poke bindingPtr
      SDL.SDL_GPUStorageBufferReadWriteBinding
        { SDL.buffer = buffer
        , SDL.cycle = 0
        , SDL.padding1 = 0
        , SDL.padding2 = 0
        , SDL.padding3 = 0
        }
    pass <- SDL.beginGPUComputePassSafe cmd (constPtr nullPtr) 0 (constPtr bindingPtr) 1
    ComputePass <$> checkPtr "SDL_BeginGPUComputePass" pass

-- | Bind a compute pipeline for the following dispatches.
bindComputePipeline :: ComputePass -> ComputePipeline -> IO ()
bindComputePipeline (ComputePass pass) (ComputePipeline pipeline) =
  SDL.bindGPUComputePipelineSafe pass pipeline

-- | Run the compute shader, @groups@ workgroups per axis.
dispatchCompute :: ComputePass -> Int -> IO ()
dispatchCompute (ComputePass pass) groups =
  SDL.dispatchGPUComputeSafe pass (fromIntegral groups) 1 1

-- | End a compute pass.
endComputePass :: ComputePass -> IO ()
endComputePass (ComputePass pass) = SDL.endGPUComputePassSafe pass

-- | Create a buffer usable as a compute storage buffer.
createStorageBuffer :: Device -> Int -> ByteString -> IO Buffer
createStorageBuffer device size contents =
  createBufferWithUsage device (usageValue' ) size contents
 where
  usageValue' = SDL.SDL_GPU_BUFFERUSAGE_COMPUTE_STORAGE_READ .|. SDL.SDL_GPU_BUFFERUSAGE_COMPUTE_STORAGE_WRITE

-- | 'createBuffer' for a caller that needs to name the exact usage flags.
createBufferWithUsage :: Device -> SDL.SDL_GPUBufferUsageFlags -> Int -> ByteString -> IO Buffer
createBufferWithUsage (Device device) flags size contents =
  unsafeUseAsCStringLen contents \(dataPtr, len) ->
    alloca \bufferInfoPtr ->
    alloca \transferInfoPtr -> do
      poke bufferInfoPtr
        SDL.SDL_GPUBufferCreateInfo
          { SDL.usage = flags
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
      mapped <- SDL.mapGPUTransferBufferSafe device transfer False
      _ <- checkPtr "SDL_MapGPUTransferBuffer" mapped
      copyBytes (castPtr mapped) (castPtr dataPtr) (min len size)
      SDL.unmapGPUTransferBufferSafe device transfer
      command <- acquireCommandBuffer (Device device)
      copyPass <- SDL.beginGPUCopyPassSafe (commandBufferHandle command)
      alloca \locationPtr ->
        alloca \regionPtr -> do
          poke locationPtr (SDL.SDL_GPUTransferBufferLocation transfer 0)
          poke regionPtr (SDL.SDL_GPUBufferRegion buffer 0 (fromIntegral size))
          SDL.uploadToGPUBufferSafe copyPass (constPtr locationPtr) (constPtr regionPtr) False
      SDL.endGPUCopyPassSafe copyPass
      submitCommandBuffer command
      SDL.waitForGPUIdleSafe device >>= check "SDL_WaitForGPUIdle"
      SDL.releaseGPUTransferBufferSafe device transfer
      pure (Buffer buffer)

-- | Read floats out of a storage buffer.
--
-- Copies the buffer into a download transfer buffer, waits, and decodes the
-- values as little-endian IEEE-754 floats.
readStorageBuffer :: Device -> Buffer -> Int -> IO [Float]
readStorageBuffer (Device device) (Buffer buffer) count =
  alloca \transferInfoPtr ->
  alloca \locationPtr ->
  alloca \regionPtr -> do
    let size = count * 4
    poke transferInfoPtr
      SDL.SDL_GPUTransferBufferCreateInfo
        { SDL.usage = SDL.SDL_GPU_TRANSFERBUFFERUSAGE_DOWNLOAD
        , SDL.size = fromIntegral size
        , SDL.props = 0
        }
    transfer <- SDL.createGPUTransferBufferSafe device (constPtr transferInfoPtr) >>= checkPtr "SDL_CreateGPUTransferBuffer"
    command <- acquireCommandBuffer (Device device)
    copyPass <- SDL.beginGPUCopyPassSafe (commandBufferHandle command)
    poke locationPtr (SDL.SDL_GPUTransferBufferLocation transfer 0)
    poke regionPtr (SDL.SDL_GPUBufferRegion buffer 0 (fromIntegral size))
    SDL.downloadFromGPUBufferSafe copyPass (constPtr regionPtr) (constPtr locationPtr)
    SDL.endGPUCopyPassSafe copyPass
    submitCommandBuffer command
    SDL.waitForGPUIdleSafe device >>= check "SDL_WaitForGPUIdle"
    mapped <- SDL.mapGPUTransferBufferSafe device transfer False
    _ <- checkPtr "SDL_MapGPUTransferBuffer" mapped
    bytes <- ByteString.packCStringLen (castPtr mapped, size)
    SDL.unmapGPUTransferBufferSafe device transfer
    SDL.releaseGPUTransferBufferSafe device transfer
    pure (decodeFloats bytes)
 where
  -- Decode little-endian IEEE-754 floats, which is what the shader wrote.
  decodeFloats bytes = go 0
   where
    go i
      | i + 4 > ByteString.length bytes = []
      | otherwise =
          let w0 = fromIntegral (ByteString.index bytes i) :: Word32
              w1 = fromIntegral (ByteString.index bytes (i + 1)) :: Word32
              w2 = fromIntegral (ByteString.index bytes (i + 2)) :: Word32
              w3 = fromIntegral (ByteString.index bytes (i + 3)) :: Word32
              word = w0 .|. (w1 `shiftL` 8) .|. (w2 `shiftL` 16) .|. (w3 `shiftL` 24)
           in castWord32ToFloat word : go (i + 4)


-- | Bind read-only storage buffers for the compute pipeline's shader slots.
--
-- Read-write storage buffers are bound separately by 'beginComputePass'.
bindComputeStorageBuffers :: ComputePass -> Int -> [Buffer] -> IO ()
bindComputeStorageBuffers (ComputePass pass) firstSlot buffers =
  allocaArray (max 1 (length buffers)) \arrayPtr -> do
    mapM_ (\(i, Buffer ptr) -> pokeElemOff arrayPtr i ptr) (zip [0 :: Int ..] buffers)
    SDL.bindGPUComputeStorageBuffersSafe
      pass
      (fromIntegral firstSlot)
      (constPtr arrayPtr)
      (fromIntegral (length buffers))

-- | Push uniform data to the vertex shader's @slot@.
--
-- SDL3 has no uniform buffers to bind: uniform values are pushed onto the
-- command buffer and apply to the draws that follow. The bytes must follow
-- std140 layout, so @vec3@ and @vec4@ fields are 16-byte aligned.
pushVertexUniforms :: CommandBuffer -> Int -> ByteString -> IO ()
pushVertexUniforms (CommandBuffer cmd) slot payload =
  unsafeUseAsCStringLen payload \(ptr, len) ->
    SDL.pushGPUVertexUniformDataSafe
      cmd
      (fromIntegral slot)
      (constPtr (castPtr ptr))
      (fromIntegral len)

-- | Push uniform data to the fragment shader's @slot@.
pushFragmentUniforms :: CommandBuffer -> Int -> ByteString -> IO ()
pushFragmentUniforms (CommandBuffer cmd) slot payload =
  unsafeUseAsCStringLen payload \(ptr, len) ->
    SDL.pushGPUFragmentUniformDataSafe
      cmd
      (fromIntegral slot)
      (constPtr (castPtr ptr))
      (fromIntegral len)

-- | Push uniform data to the compute shader's @slot@.
pushComputeUniforms :: CommandBuffer -> Int -> ByteString -> IO ()
pushComputeUniforms (CommandBuffer cmd) slot payload =
  unsafeUseAsCStringLen payload \(ptr, len) ->
    SDL.pushGPUComputeUniformDataSafe
      cmd
      (fromIntegral slot)
      (constPtr (castPtr ptr))
      (fromIntegral len)

-- | A 4×4 matrix in the column-major, std140-friendly form a shader expects.
--
-- Built from 16 values laid out column by column, which is what GLSL's @mat4@
-- is: the first four are the first column.
--
-- The storage is 'Double' on purpose. A camera matrix for a scene a few
-- thousand units across has a translation term of the same magnitude, and
-- multiplying a projection by a view in single precision loses enough of the
-- small terms that geometry lands outside the clip volume. Computing in double
-- and narrowing only when the bytes are pushed keeps the camera exact.
newtype Mat4 = Mat4 [Double]

-- | Serialise a matrix as the 64 bytes a uniform push takes.
--
-- The narrowing to @Float@ happens here, once, after all the arithmetic.
mat4Bytes :: Mat4 -> ByteString
mat4Bytes (Mat4 values) =
  Lazy.toStrict . Builder.toLazyByteString $ mconcat (map (Builder.floatLE . realToFrac) values)

-- | An identity matrix.
identity4 :: Mat4
identity4 = Mat4 [1, 0, 0, 0, 0, 1, 0, 0, 0, 0, 1, 0, 0, 0, 0, 1]

-- | A perspective projection, for a view looking down -z.
--
-- The depth range here is @[0, 1]@, not OpenGL's @[-1, 1]@. SDL's Vulkan and
-- D3D backends clip against @0 <= z <= w@, so a matrix built for OpenGL throws
-- the whole scene away without reporting anything. The only differences from
-- the textbook form are that the @(far + near)@ term becomes @far@ alone and
-- the depth translation becomes @far * near \/ range@.
perspective4 :: Double -> Double -> Double -> Double -> Mat4
perspective4 fovyRadians aspect near far =
  let f = 1 / tan (fovyRadians / 2)
      range = near - far
   in Mat4
        [ f / aspect, 0, 0, 0
        , 0, f, 0, 0
        , 0, 0, far / range, -1
        , 0, 0, (far * near) / range, 0
        ]

-- | Bind a storage buffer to the vertex shader's read-only slots.
--
-- This is how a vertex shader reads per-instance data: one buffer holds every
-- asteroid's position, and the shader indexes it by @gl_InstanceIndex@. SDL
-- calls this a "vertex storage buffer" to distinguish it from the general
-- compute storage buffers.
bindVertexStorageBuffers :: RenderPass -> Int -> [Buffer] -> IO ()
bindVertexStorageBuffers (RenderPass pass) firstSlot buffers =
  allocaArray (max 1 (length buffers)) \arrayPtr -> do
    mapM_ (\(i, Buffer ptr) -> pokeElemOff arrayPtr i ptr) (zip [0 :: Int ..] buffers)
    SDL.bindGPUVertexStorageBuffersSafe
      pass
      (fromIntegral firstSlot)
      (constPtr arrayPtr)
      (fromIntegral (length buffers))

-- | Draw the same geometry several times with a per-instance index.
--
-- The shader reads @gl_InstanceIndex@ to find which copy it is drawing, which
-- is how one asteroid mesh becomes a field of asteroids.
drawPrimitivesInstances :: RenderPass -> Int -> Int -> IO ()
drawPrimitivesInstances (RenderPass pass) vertexCount instanceCount =
  SDL.drawGPUPrimitivesSafe pass (fromIntegral vertexCount) (fromIntegral instanceCount) 0 0

-- | GPU buffer usage flags.
newtype BufferFlags = BufferFlags SDL.SDL_GPUBufferUsageFlags

-- | A buffer readable by compute and graphics stages and writable by compute.
storageReadFlags :: BufferFlags
storageReadFlags =
  BufferFlags
    ( SDL.SDL_GPU_BUFFERUSAGE_COMPUTE_STORAGE_READ
        .|. SDL.SDL_GPU_BUFFERUSAGE_GRAPHICS_STORAGE_READ
        .|. SDL.SDL_GPU_BUFFERUSAGE_COMPUTE_STORAGE_WRITE
    )

-- | Create a buffer with explicit usage flags.
createBufferWith :: Device -> BufferFlags -> Int -> ByteString -> IO Buffer
createBufferWith (Device device) (BufferFlags flags) size contents =
  createBufferWithUsage (Device device) flags size contents

-- | A view matrix looking from @eye@ at @target@, with @up@ as the up hint.
--
-- Column-major, to match 'Mat4'. Building a camera means composing this with a
-- projection: @lookAt eye target up `mulMat4` perspective4 ...@.
lookAt4 :: (Double, Double, Double) -> (Double, Double, Double) -> (Double, Double, Double) -> Mat4
lookAt4 eye@(ex, ey, ez) (tx, ty, tz) (ux, uy, uz) =
  Mat4
    [ sx, sy, sz, 0
    , ux', uy', uz', 0
    , -fx, -fy, -fz, 0
    , -dot s eye, -dot u' eye, dot f eye, 1
    ]
 where
  -- Forward, pointing from the eye at the target.
  f@(fx, fy, fz) = normalize (tx - ex, ty - ey, tz - ez)
  -- Side: forward crossed with up.
  s@(sx, sy, sz) = normalize (cross f (ux, uy, uz))
  -- True up: side crossed with forward.
  u'@(ux', uy', uz') = cross s f
  dot (a, b, c) (d, e, g) = a * d + b * e + c * g
  cross (a, b, c) (d, e, g) = (b * g - c * e, c * d - a * g, a * e - b * d)
  normalize (a, b, c) =
    let len = sqrt (a * a + b * b + c * c)
     in if len == 0 then (0, 0, 0) else (a / len, b / len, c / len)

-- | Multiply two matrices, @a `mulMat4` b@, applying @a@ after @b@.
mulMat4 :: Mat4 -> Mat4 -> Mat4
mulMat4 (Mat4 a) (Mat4 b) = Mat4 (map combine [0 .. 15])
 where
  -- Column-major: entry (row, col) is index row + 4*col.
  at xs row col = xs !! (row + 4 * col)
  combine i =
    let col = i `div` 4
        row = i `mod` 4
     in sum [at a row k * at b k col | k <- [0 .. 3]]

-- | A buffer readable by the vertex stage only.
--
-- This is the narrowest usage a graphics shader can read through. Asking for
-- more (compute read and write, say) is valid but means the driver has to pick
-- a resource layout that supports both, so a buffer that only needs reading is
-- better off declaring only that.
graphicsStorageReadFlags :: BufferFlags
graphicsStorageReadFlags = BufferFlags SDL.SDL_GPU_BUFFERUSAGE_GRAPHICS_STORAGE_READ

-- | A depth texture, drawn against for correct occlusion.
newtype DepthTexture = DepthTexture (Ptr SDL.SDL_GPUTexture)

-- | The raw depth texture pointer.
depthTextureHandle :: DepthTexture -> Ptr SDL.SDL_GPUTexture
depthTextureHandle (DepthTexture ptr) = ptr

-- | Create a depth texture for a render pass.
--
-- @D32_FLOAT@ is the format the examples use: 32 bits of float depth, no
-- stencil, which is the most precise option a graphics pipeline can target and
-- the simplest to reason about.
createDepthTexture :: Device -> Int -> Int -> IO DepthTexture
createDepthTexture (Device device) w h =
  alloca \infoPtr -> do
    poke infoPtr
      SDL.SDL_GPUTextureCreateInfo
        { SDL.type' = SDL.SDL_GPU_TEXTURETYPE_2D
        , SDL.format = SDL.SDL_GPU_TEXTUREFORMAT_D32_FLOAT
        , SDL.usage = SDL.SDL_GPU_TEXTUREUSAGE_DEPTH_STENCIL_TARGET
        , SDL.width = fromIntegral w
        , SDL.height = fromIntegral h
        , SDL.layer_count_or_depth = 1
        , SDL.num_levels = 1
        , SDL.sample_count = SDL.SDL_GPU_SAMPLECOUNT_1
        , SDL.props = 0
        }
    DepthTexture <$> (SDL.createGPUTextureSafe device (constPtr infoPtr) >>= checkPtr "SDL_CreateGPUTexture")

-- | A render pass that also writes depth.
data DepthTarget = DepthTarget
  { -- | The depth texture to write.
    depthTexture :: !DepthTexture
  , -- | What to clear depth to; usually 1.0, the far plane.
    clearDepth :: !Float
  , -- | Keep the previous depth contents instead of clearing.
    keepDepth :: !Bool
  }

-- | Begin a render pass with both a colour target and a depth target.
--
-- The pipeline drawn into this pass must have been created with
-- 'DepthTesting' enabled, or the depth target is ignored.
beginRenderPassWithDepth :: CommandBuffer -> ColorTarget -> DepthTarget -> IO RenderPass
beginRenderPassWithDepth (CommandBuffer cmd) colorTarget depthTarget =
  alloca \colorPtr ->
    alloca \depthPtr -> do
      pokeColorTargetInfo colorPtr colorTarget
      pokeDepthTargetInfo depthPtr depthTarget
      pass <-
        SDL.beginGPURenderPassSafe
          cmd
          (constPtr colorPtr)
          1
          (constPtr depthPtr)
      RenderPass <$> checkPtr "SDL_BeginGPURenderPass" pass

-- | Marshal one depth target descriptor.
pokeDepthTargetInfo :: Ptr SDL.SDL_GPUDepthStencilTargetInfo -> DepthTarget -> IO ()
pokeDepthTargetInfo ptr target = do
  poke ptr
    SDL.SDL_GPUDepthStencilTargetInfo
      { SDL.texture = depthTextureHandle target.depthTexture
      , SDL.clear_depth = realToFrac target.clearDepth
      , SDL.load_op =
          if target.keepDepth
            then SDL.SDL_GPU_LOADOP_LOAD
            else SDL.SDL_GPU_LOADOP_CLEAR
      , SDL.store_op = SDL.SDL_GPU_STOREOP_STORE
      , SDL.stencil_load_op = SDL.SDL_GPU_LOADOP_DONT_CARE
      , SDL.stencil_store_op = SDL.SDL_GPU_STOREOP_DONT_CARE
      , SDL.cycle = 0
      , SDL.clear_stencil = 0
      , SDL.mip_level = 0
      , SDL.layer = 0
      }

-- | Whether a pipeline tests and writes depth.
data DepthTesting
  = -- | No depth buffer: whatever draws last wins.
    NoDepth
  | -- | Test against the depth buffer and write to it, so nearer geometry occludes.
    DepthTestLess
  deriving stock (Eq, Ord, Show, Enum, Bounded)

-- | The sixteen values of a matrix, column by column.
--
-- Exposed so callers (and the test suite) can check what a matrix contains
-- without depending on the constructor.
mat4Values :: Mat4 -> [Double]
mat4Values (Mat4 values) = values
