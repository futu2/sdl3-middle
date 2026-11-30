-- | Port of @examples/gpu/01-orbital-simulation@ from SDL3.
--
-- Asteroids orbit the origin under Newtonian gravity, integrated on the GPU by
-- a compute shader and drawn as instanced meshes. Everything the GPU API offers
-- is used at once: a compute pipeline, a storage buffer that both the compute
-- and vertex stages read, pushed uniforms for the simulation and the camera,
-- and an instanced draw.
--
-- The render target is an offscreen texture; its pixels are copied to the CPU
-- each frame and handed to the window's renderer as an ordinary texture. Going
-- through the swap chain instead would mean the GPU owning the window, which
-- would leave no renderer for the 2D text overlay and no way to share the app
-- loop with every other example. The cost is one readback per frame, which is
-- acceptable at this size and keeps the example readable.
module Examples.GpuOrbit (example) where

import Control.Exception (SomeException, try)
import Data.ByteString qualified as ByteString
import Data.ByteString.Builder qualified as Builder
import Data.ByteString.Lazy qualified as Lazy
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Text (Text)
import Data.Text qualified as Text
import Foreign.Ptr (castPtr)
import qualified System.IO

import Examples.Common qualified as C
import Examples.Common (AppEnv (..))

import SDL3.High
import SDL3.High.Gpu qualified as Gpu
import SDL3.High.Gpu.Shaders qualified as Shaders

-- | The offscreen render size. Small on purpose: the frame is scaled up to the
-- window, and every pixel costs a readback.
imageSize :: Int
imageSize = 256

-- | How many asteroids to simulate.
asteroidCount :: Int
asteroidCount = 2000

-- | The shared mesh each asteroid is drawn as: an octahedron, eight triangles.
meshVertices :: [Float]
meshVertices =
  [ 0, 1, 0, 1, 0, 0, 0, 0, 1
  , 0, 1, 0, 0, 0, 1, -1, 0, 0
  , 0, 1, 0, -1, 0, 0, 0, 0, -1
  , 0, 1, 0, 0, 0, -1, 1, 0, 0
  , 0, -1, 0, 0, 0, 1, 1, 0, 0
  , 0, -1, 0, 1, 0, 0, 0, 0, 1
  , 0, -1, 0, 0, 0, -1, -1, 0, 0
  , 0, -1, 0, -1, 0, 0, 0, 0, -1
  ]

-- | What the GPU side needs to keep between frames.
data Scene = Scene
  { device :: !Gpu.Device
  , compute :: !Gpu.ComputePipeline
  , pipeline :: !Gpu.GraphicsPipeline
  , storage :: !Gpu.Buffer
  , mesh :: !Gpu.Buffer
  , target :: !Gpu.GpuTexture
  , display :: !Texture
  , -- | Accumulated simulation time, in seconds, for the pushed uniform.
    clock :: !(IORef Double)
  , -- | Whether the first frame has been reported, for the diagnostics.
    reported :: !(IORef Bool)
  }

data State = State
  { scene :: !(Maybe Scene)
  , message :: !Text
  }

example :: C.Example
example =
  C.mkExample
    "gpu/orbital-simulation"
    (Size 640 480)
    (\env -> do
      built <- try @SomeException (build env)
      case built of
        Left exception -> do
          System.IO.hPutStrLn System.IO.stderr ("GPU: setup failed: " <> show exception)
          pure (State Nothing ("GPU setup failed: " <> Text.take 60 (Text.pack (show exception))))
        Right scene -> pure (State (Just scene) "Asteroids, simulated on the GPU"))
    (\_ _ _ -> pure ())
    \env state -> do
      case state.scene of
        Nothing -> drawMessage env state.message
        Just scene -> do
          result <- try @SomeException (render env scene)
          case result of
            Left exception -> do
              System.IO.hPutStrLn System.IO.stderr ("GPU: render failed: " <> show exception)
              drawMessage env ("Render failed: " <> Text.take 60 (Text.pack (show exception)))
            Right () -> pure ()

-- | Build every GPU resource once.
build :: AppEnv -> IO Scene
build env = do
  device <- Gpu.openDevice
  let bodySize = asteroidCount * 32
  seeds <- asteroidSeeds asteroidCount
  storage <- Gpu.createBufferWith device Gpu.storageReadFlags bodySize seeds
  compute <- Gpu.createComputePipeline device Shaders.orbitComputeSpirV 64 1
  vertex <- Gpu.createShader device Gpu.VertexStage Shaders.orbitVertexSpirV
    Gpu.noBindings {Gpu.storageBuffers = 1, Gpu.uniformBuffers = 1}
  fragment <- Gpu.createShader device Gpu.FragmentStage Shaders.orbitFragmentSpirV Gpu.noBindings
  target <- Gpu.createRenderTexture device imageSize imageSize Gpu.RGBA8
  pipeline <-
    Gpu.createGraphicsPipeline
      device
      Gpu.PipelineSpec
        { Gpu.vertexShader = vertex
        , Gpu.fragmentShader = fragment
        , Gpu.vertexStride = 12
        , Gpu.targetFormat = Gpu.RGBA8
        , Gpu.depthTesting = Gpu.NoDepth
        }
  meshBytes <- floats meshVertices
  mesh <- Gpu.createBuffer device Gpu.VertexBuffer (ByteString.length meshBytes) meshBytes
  display <- createTexture env.renderer rgba8888 TextureStreaming (Size (fromIntegral imageSize) (fromIntegral imageSize))
  clock <- newIORef 0
  reported <- newIORef False
  pure (Scene device compute pipeline storage mesh target display clock reported)

-- | Advance the simulation by one frame and show the result.
render :: AppEnv -> Scene -> IO ()
render env scene = do
  -- One compute step per frame, with a fixed delta so the motion is smooth and
  -- does not depend on how fast frames arrive.
  let delta = 1.0 / 60.0 :: Float
  elapsed <- readIORef scene.clock
  writeIORef scene.clock (elapsed + realToFrac delta)

  computeCommand <- Gpu.acquireCommandBuffer scene.device
  Gpu.pushComputeUniforms computeCommand 0 (uniformBytes 1.0 (fromIntegral asteroidCount) delta)
  computePass <- Gpu.beginComputePass computeCommand scene.storage
  Gpu.bindComputePipeline computePass scene.compute
  Gpu.bindComputeStorageBuffers computePass 0 [scene.storage]
  Gpu.dispatchCompute computePass (asteroidCount `div` 64 + 1)
  Gpu.endComputePass computePass
  Gpu.submitCommandBuffer computeCommand

  drawCommand <- Gpu.acquireCommandBuffer scene.device
  let camera =
        Gpu.mat4Bytes
          ( Gpu.perspective4 (pi / 3) 1.0 100.0 4000.0
              `Gpu.mulMat4` Gpu.lookAt4 (0, 900, 1200) (0, 0, 0) (0, 1, 0)
          )
  Gpu.pushVertexUniforms drawCommand 0 camera
  let colourTarget =
        Gpu.ColorTarget
          { Gpu.target = Gpu.gpuTextureHandle scene.target
          , Gpu.clear = Just (0.0, 0.0, 0.03, 1)
          , Gpu.keepContents = False
          }
  pass <- Gpu.beginRenderPass drawCommand colourTarget
  Gpu.bindPipeline pass scene.pipeline
  Gpu.bindVertexBuffer pass scene.mesh
  Gpu.bindVertexStorageBuffers pass 0 [scene.storage]
  Gpu.drawPrimitivesInstances pass (length meshVertices `div` 3) asteroidCount
  Gpu.endRenderPass pass
  Gpu.submitCommandBuffer drawCommand
  Gpu.waitForGPUIdle scene.device

  -- Copy the result into the window's texture and show it.
  pixels <- Gpu.readTexture scene.device scene.target imageSize imageSize
  reported <- readIORef scene.reported
  if reported
    then pure ()
    else do
      let lit = length [() | i <- [0, 4 .. ByteString.length pixels - 4], ByteString.index pixels i > 8]
      System.IO.hPutStrLn System.IO.stderr
        ("GPU: " <> show lit <> " of " <> show (imageSize * imageSize) <> " pixels lit")
      writeIORef scene.reported True
  ByteString.useAsCStringLen pixels \(ptr, _) ->
    updateTexture scene.display (Rect 0 0 (fromIntegral imageSize) (fromIntegral imageSize)) (castPtr ptr) imageSize
  let r = env.renderer
  setDrawColor r (rgb 0 0 0)
  clearWithCurrent r
  drawTexture r scene.display
  setDrawColor r (rgb 220 230 255)
  drawDebugText r 8 8 (Text.pack (show asteroidCount) <> " asteroids, integrated on the GPU")

-- | Report a problem on the window instead of leaving it blank.
drawMessage :: AppEnv -> Text -> IO ()
drawMessage env message = do
  let r = env.renderer
  setDrawColor r (rgb 20 20 28)
  clearWithCurrent r
  setDrawColor r (rgb 255 120 120)
  drawDebugText r 16 16 message

-- | The three floats the compute shader reads.
uniformBytes :: Float -> Float -> Float -> ByteString.ByteString
uniformBytes timescale count delta =
  Lazy.toStrict . Builder.toLazyByteString $
    Builder.floatLE timescale <> Builder.floatLE count <> Builder.floatLE delta

-- | Two vec4s per asteroid: position then velocity, both padded for std430.
--
-- A ring of radius 300 to 700, where a 'Float' still resolves positions to
-- fractions of a unit. Circular-orbit speed comes from the same GM the shader
-- uses, so the ring holds together instead of collapsing or escaping.
asteroidSeeds :: Int -> IO ByteString.ByteString
asteroidSeeds count =
  pure . Lazy.toStrict . Builder.toLazyByteString . mconcat $
    [ let angle = fromIntegral i * 0.37
          radius = 300.0 + fromIntegral (i `mod` 97) * 4.0
          speed = sqrt (3.6e5 / radius)
          tilt = 0.15
       in mconcat
            [ Builder.floatLE (radius * cos angle)
            , Builder.floatLE (radius * sin angle * tilt)
            , Builder.floatLE (radius * sin angle)
            , Builder.floatLE 0
            , Builder.floatLE (-sin angle * speed)
            , Builder.floatLE (cos angle * speed * tilt)
            , Builder.floatLE (cos angle * speed)
            , Builder.floatLE 0
            ]
    | i <- [0 .. count - 1]
    ]

floats :: [Float] -> IO ByteString.ByteString
floats values =
  pure (Lazy.toStrict (Builder.toLazyByteString (mconcat (map Builder.floatLE values))))
