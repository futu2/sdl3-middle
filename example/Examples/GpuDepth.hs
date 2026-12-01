-- | Draws two overlapping triangles at different depths, twice.
--
-- The first run has depth testing off, so the second triangle covers the first
-- regardless of which is nearer. The second run has it on, so the red (nearer)
-- triangle wins where they overlap. Comparing the two frames is the proof that
-- the depth buffer is doing its job: the same scene comes out differently.
module Examples.GpuDepth (example) where

import Control.Exception (SomeException, try)
import Data.ByteString qualified as ByteString
import Data.ByteString.Builder qualified as Builder
import Data.ByteString.Lazy qualified as Lazy
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Word (Word8)
import qualified System.IO

import Examples.Common qualified as C
import Examples.Common ()

import SDL3.Middle
import SDL3.Middle.Gpu qualified as Gpu
import SDL3.Middle.Gpu.Shaders qualified as Shaders

targetSize :: Int
targetSize = 64

data State = State
  { done :: !(IORef Bool)
  }

example :: C.Example
example =
  C.mkExample
    "gpu-depth"
    (Size 640 480)
    (\_ -> State <$> newIORef False)
    (\_ _ _ -> pure ())
    \_ state -> do
      finished <- readIORef state.done
      if finished
        then pure ()
        else do
          writeIORef state.done True
          attempt <- try @SomeException runDepthTest
          case attempt of
            Left exception -> System.IO.hPutStrLn System.IO.stderr ("GPU: depth failed: " <> show exception)
            Right message -> System.IO.hPutStrLn System.IO.stderr ("GPU: " <> Text.unpack message)

runDepthTest :: IO Text
runDepthTest = do
  device <- Gpu.openDevice
  vs <- Gpu.createShader device Gpu.VertexStage Shaders.depthTestVertexSpirV Gpu.noBindings
  fs <- Gpu.createShader device Gpu.FragmentStage Shaders.depthTestFragmentSpirV Gpu.noBindings
  let vertices = Lazy.toStrict . Builder.toLazyByteString $
        mconcat
          [ Builder.floatLE (-0.8) <> Builder.floatLE (-0.8) <> Builder.floatLE 0.0
          , Builder.floatLE 0.8 <> Builder.floatLE (-0.8) <> Builder.floatLE 0.0
          , Builder.floatLE 0.0 <> Builder.floatLE 0.8 <> Builder.floatLE 0.0
          ]
  mesh <- Gpu.createBuffer device Gpu.VertexBuffer (ByteString.length vertices) vertices
  -- Two runs: one without depth testing, one with.
  offColour <- renderScene device vs fs mesh Gpu.NoDepth False
  onColour <- renderScene device vs fs mesh Gpu.DepthTestLess True
  pure
    ( "overlap centre without depth = " <> describe offColour
        <> "; with depth = " <> describe onColour
    )
 where
  describe (r, g, b) =
    "(" <> Text.intercalate "," (map (Text.pack . show) [r, g, b]) <> ")"

-- | Render the two triangles and sample the overlapping middle.
renderScene :: Gpu.Device -> Gpu.Shader -> Gpu.Shader -> Gpu.Buffer -> Gpu.DepthTesting -> Bool -> IO (Word8, Word8, Word8)
renderScene device vs fs mesh depthMode useDepth = do
  target <- Gpu.createRenderTexture device targetSize targetSize Gpu.RGBA8
  -- A depth texture is only needed when testing is on.
  depth <- if useDepth then Just <$> Gpu.createDepthTexture device targetSize targetSize else pure Nothing
  pipeline <-
    Gpu.createGraphicsPipeline
      device
      Gpu.PipelineSpec
        { Gpu.vertexShader = vs
        , Gpu.fragmentShader = fs
        , Gpu.vertexStride = 12
        , Gpu.targetFormat = Gpu.RGBA8
        , Gpu.depthTesting = depthMode
        }
  command <- Gpu.acquireCommandBuffer device
  let colourTarget =
        Gpu.ColorTarget
          { Gpu.target = Gpu.gpuTextureHandle target
          , Gpu.clear = Just (0.0, 0.0, 0.05, 1)
          , Gpu.keepContents = False
          }
  pass <- case depth of
    Nothing -> Gpu.beginRenderPass command colourTarget
    Just depthTexture ->
      Gpu.beginRenderPassWithDepth
        command
        colourTarget
        Gpu.DepthTarget
          { Gpu.depthTexture = depthTexture
          , Gpu.clearDepth = 1.0
          , Gpu.keepDepth = False
          }
  Gpu.bindPipeline pass pipeline
  Gpu.bindVertexBuffer pass mesh
  -- Draw the far triangle first, then the near one, so the order is the same in
  -- both runs and only depth testing differs.
  Gpu.drawPrimitivesInstances pass 3 2
  Gpu.endRenderPass pass
  Gpu.submitCommandBuffer command
  Gpu.waitForGPUIdle device
  pixels <- Gpu.readTexture device target targetSize targetSize
  let centre = (targetSize `div` 2 * targetSize + targetSize `div` 2) * 4
      at i = ByteString.index pixels (centre + i)
  pure (at 0, at 1, at 2)
