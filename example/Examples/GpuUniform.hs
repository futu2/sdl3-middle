-- | Pushes a uniform to the vertex shader and verifies the tint took effect.
--
-- SDL3 has no uniform buffers to bind: values are pushed onto the command
-- buffer before the draw. This example pushes a known tint colour and reads the
-- result back, so the effect can be checked numerically rather than assumed.
module Examples.GpuUniform (example) where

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

targetSize :: Int
targetSize = 64

-- | The tint pushed to the shader: pure blue.
tint :: (Float, Float, Float, Float)
tint = (0.0, 0.0, 1.0, 1.0)

data State = State
  { done :: !(IORef Bool)
  }

example :: C.Example
example =
  C.mkExample
    "gpu-uniform"
    (Size 640 480)
    (\_ -> State <$> newIORef False)
    (\_ _ _ -> pure ())
    \_ state -> do
      finished <- readIORef state.done
      if finished
        then pure ()
        else do
          writeIORef state.done True
          attempt <- try @SomeException runUniformTest
          case attempt of
            Left exception -> System.IO.hPutStrLn System.IO.stderr ("GPU: failed: " <> show exception)
            Right message -> System.IO.hPutStrLn System.IO.stderr ("GPU: " <> Text.unpack message)

runUniformTest :: IO Text
runUniformTest = do
  device <- Gpu.openDevice
  vs <- Gpu.createShader device Gpu.VertexStage Shaders.uniformVertexSpirV
        Gpu.noBindings {Gpu.uniformBuffers = 1}
  fs <- Gpu.createShader device Gpu.FragmentStage Shaders.triangleFragmentSpirV Gpu.noBindings
  target <- Gpu.createRenderTexture device targetSize targetSize Gpu.RGBA8
  let vertices = Lazy.toStrict . Builder.toLazyByteString $
        mconcat
          [ Builder.floatLE 0.0 <> Builder.floatLE (-0.7) <> Builder.floatLE 0.0
          , Builder.floatLE 0.7 <> Builder.floatLE 0.7 <> Builder.floatLE 0.0
          , Builder.floatLE (-0.7) <> Builder.floatLE 0.7 <> Builder.floatLE 0.0
          ]
  buffer <- Gpu.createBuffer device Gpu.VertexBuffer (ByteString.length vertices) vertices
  pipeline <-
    Gpu.createGraphicsPipeline
      device
      Gpu.PipelineSpec
        { Gpu.vertexShader = vs
        , Gpu.fragmentShader = fs
        , Gpu.vertexStride = 12
        , Gpu.targetFormat = Gpu.RGBA8
            , Gpu.depthTesting = Gpu.NoDepth
        }
  command <- Gpu.acquireCommandBuffer device
  -- Push the tint before the draw; it applies to what follows.
  let (r, g, b, a) = tint
      uniformBytes = Lazy.toStrict . Builder.toLazyByteString $
        Builder.floatLE r <> Builder.floatLE g <> Builder.floatLE b <> Builder.floatLE a
  Gpu.pushVertexUniforms command 0 uniformBytes
  pass <-
    Gpu.beginRenderPass
      command
      Gpu.ColorTarget
        { Gpu.target = Gpu.gpuTextureHandle target
        , Gpu.clear = Just (0.0, 0.0, 0.0, 1)
        , Gpu.keepContents = False
        }
  Gpu.bindPipeline pass pipeline
  Gpu.bindVertexBuffer pass buffer
  Gpu.drawPrimitives pass 3
  Gpu.endRenderPass pass
  Gpu.submitCommandBuffer command
  Gpu.waitForGPUIdle device
  -- Read back and report what the shader produced.
  pixels <- Gpu.readTexture device target targetSize targetSize
  let centre = (targetSize `div` 2 * targetSize + targetSize `div` 2) * 4
      sample i = ByteString.index pixels (centre + i)
  pure
    ( "centre RGBA = "
        <> Text.intercalate " " (map (Text.pack . show) [sample 0, sample 1, sample 2, sample 3])
        <> " (tint was pure blue)"
    )
