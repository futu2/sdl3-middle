-- | Draws one triangle with the GPU and saves a screenshot of it.
--
-- This exercises the whole path: device, SPIR-V shaders, graphics pipeline,
-- vertex buffer upload through a copy pass, a draw inside a render pass, and a
-- readback so the result can be inspected rather than assumed.
--
-- The render target is an offscreen texture rather than the swap chain, because
-- reading a swap chain image back is not portable; a dedicated texture with
-- the @COLOR_TARGET@ and @SAMPLER@ usages works the same everywhere.
module Examples.GpuTriangle (example) where

import Control.Exception (SomeException, try)
import Data.ByteString qualified as ByteString
import Data.ByteString.Builder qualified as Builder
import Data.ByteString.Lazy qualified as Lazy
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Text (Text)
import Data.Text qualified as Text
import qualified System.IO

import Examples.Common qualified as C
import Examples.Common ()

import SDL3.Middle
import SDL3.Middle.Gpu qualified as Gpu
import SDL3.Middle.Gpu.Shaders qualified as Shaders

width, height :: Int
width = 256
height = 256

data State = State
  { status :: !Text
  , device :: !(Maybe Gpu.Device)
  , shaders :: !(Maybe (Gpu.Shader, Gpu.Shader))
  , vertices :: !(Maybe Gpu.Buffer)
  , target :: !(Maybe Gpu.GpuTexture)
  , pipeline :: !(IORef (Maybe Gpu.GraphicsPipeline))
  , saved :: !(IORef Bool)
  }

-- | Three vertices, each a @vec3@ of floats, tightly packed.
triangleVertices :: ByteString.ByteString
triangleVertices =
  Lazy.toStrict . Builder.toLazyByteString $
    mconcat
      [ float 0.0 <> float (-0.7) <> float 0.0
      , float 0.7 <> float 0.7 <> float 0.0
      , float (-0.7) <> float 0.7 <> float 0.0
      ]
 where
  float = Builder.floatLE

example :: C.Example
example =
  C.mkExample
    "gpu-triangle"
    (Size 640 480)
    (\_ -> do
      pipelineRef <- newIORef Nothing
      savedRef <- newIORef False
      built <- try @SomeException (buildScene pipelineRef)
      case built of
        Left exception -> do
          System.IO.hPutStrLn System.IO.stderr ("GPU: setup failed: " <> show exception)
          pure (State ("GPU setup failed: " <> Text.take 50 (Text.pack (show exception))) Nothing Nothing Nothing Nothing pipelineRef savedRef)
        Right (device, vs, fs, vertices, target) -> do
          System.IO.hPutStrLn System.IO.stderr "GPU: scene ready"
          pure (State "Rendering triangle to a texture..." (Just device) (Just (vs, fs)) (Just vertices) (Just target) pipelineRef savedRef))
    (\_ _ _ -> pure ())
    \_ state -> do
      case (state.device, state.shaders, state.vertices, state.target) of
        (Just device, Just (vs, fs), Just vertices, Just target) -> do
          attempt <- try @SomeException (renderOnce device vs fs vertices target state.pipeline)
          case attempt of
            Left exception ->
              System.IO.hPutStrLn System.IO.stderr ("GPU: render failed: " <> show exception)
            Right () -> pure ()
          -- Save the result exactly once, so the file reflects a real draw.
          done <- readIORef state.saved
          if done
            then pure ()
            else do
              saved <- try @SomeException do
                Gpu.saveTexturePpm device target width height "gpu-triangle.ppm"
                Gpu.saveTextureBmp device target width height "gpu-triangle.bmp"
              case saved of
                Left exception ->
                  System.IO.hPutStrLn System.IO.stderr ("GPU: save failed: " <> show exception)
                Right () -> do
                  System.IO.hPutStrLn System.IO.stderr "GPU: wrote gpu-triangle.bmp"
                  writeIORef state.saved True
        _ -> System.IO.hPutStrLn System.IO.stderr ("GPU: " <> Text.unpack state.status)

buildScene :: IORef (Maybe Gpu.GraphicsPipeline) -> IO (Gpu.Device, Gpu.Shader, Gpu.Shader, Gpu.Buffer, Gpu.GpuTexture)
buildScene _ = do
  device <- Gpu.openDevice
  vs <- Gpu.createShader device Gpu.VertexStage Shaders.triangleVertexSpirV Gpu.noBindings
  fs <- Gpu.createShader device Gpu.FragmentStage Shaders.triangleFragmentSpirV Gpu.noBindings
  vertices <- Gpu.createBuffer device Gpu.VertexBuffer (ByteString.length triangleVertices) triangleVertices
  target <- Gpu.createRenderTexture device width height Gpu.RGBA8
  pure (device, vs, fs, vertices, target)

renderOnce :: Gpu.Device -> Gpu.Shader -> Gpu.Shader -> Gpu.Buffer -> Gpu.GpuTexture -> IORef (Maybe Gpu.GraphicsPipeline) -> IO ()
renderOnce device vs fs vertices target pipelineRef = do
  existing <- readIORef pipelineRef
  pipeline <- case existing of
    Just p -> pure p
    Nothing -> do
      p <-
        Gpu.createGraphicsPipeline
          device
          Gpu.PipelineSpec
            { Gpu.vertexShader = vs
            , Gpu.fragmentShader = fs
            , Gpu.vertexStride = 12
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
        { Gpu.target = Gpu.gpuTextureHandle target
        , Gpu.clear = Just (0.1, 0.1, 0.15, 1)
        , Gpu.keepContents = False
        }
  Gpu.bindPipeline pass pipeline
  Gpu.bindVertexBuffer pass vertices
  Gpu.drawPrimitives pass 3
  Gpu.endRenderPass pass
  Gpu.submitCommandBuffer command
