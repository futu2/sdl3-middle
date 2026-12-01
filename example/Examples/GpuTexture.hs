-- | Draws a generated texture with the GPU and saves the result.
--
-- This closes the remaining gap in the GPU path: shader sampling. The texture
-- is generated on the CPU, uploaded through a transfer buffer, sampled by a
-- fragment shader at SDL's fragment-sampler slot, and read back so the pixels
-- can be checked rather than assumed.
module Examples.GpuTexture (example) where

import Control.Exception (SomeException, try)
import Data.ByteString qualified as ByteString
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Word (Word8)
import Foreign.Marshal.Alloc (mallocBytes)
import Foreign.Ptr (Ptr, castPtr)
import Foreign.Storable (pokeElemOff)
import qualified System.IO

import Examples.Common qualified as C
import Examples.Common ()

import SDL3.Middle
import SDL3.Middle.Gpu qualified as Gpu
import SDL3.Middle.Gpu.Shaders qualified as Shaders

-- | The offscreen target, and the texture being sampled.
targetSize, imageSize :: Int
targetSize = 256
imageSize = 64

data State = State
  { status :: !Text
  , device :: !(Maybe Gpu.Device)
  , pipeline :: !(IORef (Maybe Gpu.GraphicsPipeline))
  , resources :: !(Maybe Resources)
  , saved :: !(IORef Bool)
  }

data Resources = Resources
  { target :: !Gpu.GpuTexture
  , sampled :: !Gpu.GpuTexture
  , sampler :: !Gpu.Sampler
  , shaders :: !(Gpu.Shader, Gpu.Shader)
  }

example :: C.Example
example =
  C.mkExample
    "gpu-texture"
    (Size 640 480)
    (\_ -> do
      pipelineRef <- newIORef Nothing
      savedRef <- newIORef False
      built <- try @SomeException (build pipelineRef)
      case built of
        Left exception -> do
          System.IO.hPutStrLn System.IO.stderr ("GPU: setup failed: " <> show exception)
          pure (State ("setup failed: " <> Text.take 50 (Text.pack (show exception))) Nothing pipelineRef Nothing savedRef)
        Right (device, resources) -> do
          System.IO.hPutStrLn System.IO.stderr "GPU: texture scene ready"
          pure (State "Sampling a generated texture" (Just device) pipelineRef (Just resources) savedRef))
    (\_ _ _ -> pure ())
    \_ state -> do
      case (state.device, state.resources) of
        (Just device, Just resources) -> do
          attempt <- try @SomeException (renderOnce device resources state.pipeline)
          case attempt of
            Left exception -> System.IO.hPutStrLn System.IO.stderr ("GPU: render failed: " <> show exception)
            Right () -> pure ()
          done <- readIORef state.saved
          if done
            then pure ()
            else do
              result <- try @SomeException (Gpu.saveTexturePpm device resources.target targetSize targetSize "gpu-texture.ppm")
              case result of
                Left exception -> System.IO.hPutStrLn System.IO.stderr ("GPU: save failed: " <> show exception)
                Right () -> do
                  System.IO.hPutStrLn System.IO.stderr "GPU: wrote gpu-texture.ppm"
                  writeIORef state.saved True
        _ -> System.IO.hPutStrLn System.IO.stderr ("GPU: " <> Text.unpack state.status)

build :: IORef (Maybe Gpu.GraphicsPipeline) -> IO (Gpu.Device, Resources)
build _ = do
  device <- Gpu.openDevice
  vs <- Gpu.createShader device Gpu.VertexStage Shaders.texturedVertexSpirV Gpu.noBindings
  fs <- Gpu.createShader device Gpu.FragmentStage Shaders.texturedFragmentSpirV
        Gpu.noBindings {Gpu.samplers = 1}
  target <- Gpu.createRenderTexture device targetSize targetSize Gpu.RGBA8
  sampled <- Gpu.createRenderTexture device imageSize imageSize Gpu.RGBA8
  sampler <- Gpu.createSampler device Gpu.Nearest Gpu.ClampToEdge
  -- Upload a generated checkerboard.
  pixels <- checkerboard imageSize
  Gpu.writeTexture device sampled imageSize imageSize pixels
  pure (device, Resources target sampled sampler (vs, fs))

-- | A red/blue checkerboard, as RGBA8 bytes.
checkerboard :: Int -> IO ByteString.ByteString
checkerboard dimension = do
  buffer <- mallocBytes (dimension * dimension * 4) :: IO (Ptr Word8)
  mapM_ (write buffer) [0 .. dimension * dimension - 1]
  bytes <- ByteString.packCStringLen (castPtr buffer, dimension * dimension * 4)
  pure bytes
 where
  write buffer i = do
    let x = i `mod` dimension
        y = i `div` dimension
        even_ = ((x `div` 8) + (y `div` 8)) `mod` 2 == 0
        (r, g, b) = if even_ then (220, 40, 40) else (40, 60, 220)
    pokeElemOff buffer (i * 4) r
    pokeElemOff buffer (i * 4 + 1) g
    pokeElemOff buffer (i * 4 + 2) b
    pokeElemOff buffer (i * 4 + 3) 255

renderOnce :: Gpu.Device -> Resources -> IORef (Maybe Gpu.GraphicsPipeline) -> IO ()
renderOnce device resources pipelineRef = do
  existing <- readIORef pipelineRef
  pipeline <- case existing of
    Just p -> pure p
    Nothing -> do
      p <-
        Gpu.createGraphicsPipeline
          device
          Gpu.PipelineSpec
            { Gpu.vertexShader = fst resources.shaders
            , Gpu.fragmentShader = snd resources.shaders
            , Gpu.vertexStride = 0
            , Gpu.targetFormat = Gpu.RGBA8
            , Gpu.depthTesting = Gpu.NoDepth
            }
      writeIORef pipelineRef (Just p)
      pure p
  command <- Gpu.acquireCommandBuffer device
  pass <-
    Gpu.beginRenderPass
      command
      Gpu.ColorTarget
        { Gpu.target = Gpu.gpuTextureHandle resources.target
        , Gpu.clear = Just (0.05, 0.05, 0.1, 1)
        , Gpu.keepContents = False
        }
  Gpu.bindPipeline pass pipeline
  Gpu.bindFragmentTexture pass 0 resources.sampled resources.sampler
  Gpu.drawPrimitives pass 3
  Gpu.endRenderPass pass
  Gpu.submitCommandBuffer command
  Gpu.waitForGPUIdle device
