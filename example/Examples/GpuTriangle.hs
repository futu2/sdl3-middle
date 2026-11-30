-- | Draws one triangle with the GPU, end to end.
--
-- This exercises the whole path: device, SPIR-V shaders, graphics pipeline,
-- vertex buffer upload through a copy pass, and a draw inside a render pass. If
-- the triangle is missing or the wrong shape, one of those stages is suspect;
-- if it appears, all of them work.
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
import Examples.Common (Env (..))

import SDL3.High
import SDL3.High.Gpu qualified as Gpu
import SDL3.High.Gpu.Shaders qualified as Shaders

data State = State
  { status :: !Text
  , device :: !(Maybe Gpu.Device)
  , shaders :: !(Maybe (Gpu.Shader, Gpu.Shader))
  , vertices :: !(Maybe Gpu.Buffer)
  , pipeline :: !(IORef (Maybe Gpu.GraphicsPipeline))
  }

-- | Three vertices, each a @vec3@ of floats, as tightly packed bytes.
triangleVertices :: ByteString.ByteString
triangleVertices =
  Lazy.toStrict . Builder.toLazyByteString $
    mconcat
      [ float 0.0 <> float (-0.6) <> float 0.0
      , float 0.6 <> float 0.6 <> float 0.0
      , float (-0.6) <> float 0.6 <> float 0.0
      ]
 where
  -- A little-endian IEEE-754 float, which is what SPIR-V expects in a buffer.
  float :: Float -> Builder.Builder
  float = Builder.floatLE

example :: C.Example
example =
  C.mkExample
    "gpu-triangle"
    (Size 640 480)
    (\env -> do
      built <- try @SomeException (buildScene env)
      case built of
        Left exception -> do
          System.IO.hPutStrLn System.IO.stderr ("GPU: setup failed: " <> show exception)
          pure (State ("GPU setup failed: " <> Text.take 50 (Text.pack (show exception))) Nothing Nothing Nothing (error "unused"))
        Right (device, vs, fs, vertices, pipelineRef) -> do
          System.IO.hPutStrLn System.IO.stderr "GPU: scene ready"
          pure (State "GPU triangle (SPIR-V, vertex buffer, draw)" (Just device) (Just (vs, fs)) (Just vertices) pipelineRef))
    (\_ _ _ -> pure ())
    \env state -> do
      case (state.device, state.shaders, state.vertices) of
        (Just device, Just (vs, fs), Just vertices) -> do
          attempt <- try @SomeException (drawFrame env device vs fs vertices state.pipeline)
          case attempt of
            Left exception ->
              System.IO.hPutStrLn System.IO.stderr ("GPU: draw failed: " <> show exception)
            Right () -> pure ()
        _ -> pure ()
      let r = env.renderer
      setDrawColor r (rgb 255 255 255)
      drawDebugText r 8 8 state.status
      pure ()

buildScene :: Env -> IO (Gpu.Device, Gpu.Shader, Gpu.Shader, Gpu.Buffer, IORef (Maybe Gpu.GraphicsPipeline))
buildScene env = do
  device <- Gpu.openDevice
  Gpu.claimWindow device env.window
  vs <- Gpu.createShader device Gpu.VertexStage Shaders.triangleVertexSpirV 0 0
  fs <- Gpu.createShader device Gpu.FragmentStage Shaders.triangleFragmentSpirV 0 0
  vertices <- Gpu.createBuffer device Gpu.VertexBuffer (ByteString.length triangleVertices) triangleVertices
  pipelineRef <- newIORef Nothing
  pure (device, vs, fs, vertices, pipelineRef)

drawFrame :: Env -> Gpu.Device -> Gpu.Shader -> Gpu.Shader -> Gpu.Buffer -> IORef (Maybe Gpu.GraphicsPipeline) -> IO ()
drawFrame env device vs fs vertices pipelineRef = do
  format <- Gpu.swapchainFormat device env.window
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
            , Gpu.targetFormat = format
            }
      writeIORef pipelineRef (Just p)
      pure p
  command <- Gpu.acquireCommandBuffer device
  image <- Gpu.acquireSwapchain command env.window
  case image of
    Nothing -> Gpu.submitCommandBuffer command
    Just swapchain -> do
      pass <-
        Gpu.beginRenderPass
          command
          Gpu.ColorTarget
            { Gpu.target = swapchain.texture
            , Gpu.clear = Just (0.1, 0.1, 0.15, 1)
            , Gpu.keepContents = False
            }
      Gpu.bindPipeline pass pipeline
      Gpu.bindVertexBuffer pass vertices
      Gpu.drawPrimitives pass 0 3
      Gpu.endRenderPass pass
      Gpu.submitCommandBuffer command
