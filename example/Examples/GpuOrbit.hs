-- | Port of @examples/gpu/01-orbital-simulation@ from SDL3.
--
-- Asteroids orbit the origin under Newtonian gravity, integrated on the GPU by
-- a compute shader and drawn as instanced meshes. The compute and vertex
-- stages share a storage buffer, with pushed uniforms for the simulation
-- and the camera.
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
import Data.Word (Word64)
import Foreign.Ptr (castPtr)
import qualified System.IO

import Examples.Common qualified as C

import SDL3.Middle
import SDL3.Middle.Gpu qualified as Gpu
import SDL3.Middle.Gpu.Shaders qualified as Shaders

-- | The offscreen render size. Small on purpose: the frame is scaled up to the
-- window, and every pixel costs a readback.
imageSize :: Int
imageSize = 256

-- | How many asteroids to simulate.
asteroidCount :: Int
asteroidCount = 2000

-- | Must match the compute shader's local_size_x.
workgroupSize :: Int
workgroupSize = 64

-- | The shared mesh each asteroid is drawn as: an octahedron, eight triangles.
meshVertices :: [Float]
meshVertices =
  [ 0, 1, 0, 1, 0, 0, 0, 0, 1
  , 0, 1, 0, 0, 0, 1, -1, 0, 0
  , 0, 1, 0, -1, 0, 0, 0, 0, -1
  , 0, 1, 0, 0, 0, -1, 1, 0, 0
  , 0, -1, 0, 0, 0, 1, 1, 0, 0
  , 0, -1, 0, -1, 0, 0, 0, 0, 1
  , 0, -1, 0, 0, 0, -1, -1, 0, 0
  , 0, -1, 0, 1, 0, 0, 0, 0, -1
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
  , lastTick :: !(IORef Word64)
  , -- | Whether the first frame has been reported, for the diagnostics.
    reported :: !(IORef Bool)
  }

data State = State
  { scene :: !(Maybe Scene)
  , message :: !Text
  , timescale :: !Int
  }

example :: C.Example
example =
  C.mkExampleWith
    "gpu/orbital-simulation"
    (Size 640 480)
    (\env -> do
      built <- try @SomeException (build env)
      case built of
        Left exception -> do
          System.IO.hPutStrLn System.IO.stderr ("GPU: setup failed: " <> show exception)
          pure (State Nothing ("GPU setup failed: " <> Text.take 60 (Text.pack (show exception))) 16)
        Right scene -> pure (State (Just scene) "" 16))
    (\_ state event -> pure $ case event of
      KeyDown k | k.key == KeyLeft -> state {timescale = max 1 (state.timescale `div` 2)}
                | k.key == KeyRight -> state {timescale = min 32 (state.timescale * 2)}
      _ -> state)
    \env state -> do
      case state.scene of
        Nothing -> drawMessage env state.message
        Just scene -> do
          result <- try @SomeException (render env scene state.timescale)
          case result of
            Left exception -> do
              System.IO.hPutStrLn System.IO.stderr ("GPU: render failed: " <> show exception)
              drawMessage env ("Render failed: " <> Text.take 60 (Text.pack (show exception)))
            Right () -> pure ()
      pure state

-- | Build every GPU resource once.
build :: AppEnv -> IO Scene
build env = do
  device <- Gpu.openDevice
  let bodySize = asteroidCount * 32
  seeds <- asteroidSeeds asteroidCount
  storage <- Gpu.createBufferWith device Gpu.storageReadFlags bodySize seeds
  compute <- Gpu.createComputePipelineWith device Shaders.orbitComputeSpirV workgroupSize (Gpu.ComputeBindings 0 1 1)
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
  display <- createTexture env.renderer rgba32 TextureStreaming (Size (fromIntegral imageSize) (fromIntegral imageSize))
  lastTick <- newIORef =<< ticksNS
  reported <- newIORef False
  pure (Scene device compute pipeline storage mesh target display lastTick reported)

-- | Advance the simulation by one frame and show the result.
render :: AppEnv -> Scene -> Int -> IO ()
render env scene timescale = do
  -- Use real elapsed time, but don't take a huge step after a stall.
  tick <- ticksNS
  previous <- readIORef scene.lastTick
  writeIORef scene.lastTick tick
  let delta = min (1 / 30) (fromIntegral (tick - previous) / 1e9)

  command <- Gpu.acquireCommandBuffer scene.device
  Gpu.pushComputeUniforms command 0 (uniformBytes (fromIntegral timescale) (fromIntegral asteroidCount) delta)
  computePass <- Gpu.beginComputePass command scene.storage
  Gpu.bindComputePipeline computePass scene.compute
  Gpu.dispatchCompute computePass ((asteroidCount + workgroupSize - 1) `div` workgroupSize)
  Gpu.endComputePass computePass

  let camera =
        Gpu.mat4Bytes
          ( Gpu.perspective4 (pi / 3) 1.0 100.0 4000.0
              `Gpu.mulMat4` Gpu.lookAt4 (0, 900, 1200) (0, 0, 0) (0, 1, 0)
          )
  Gpu.pushVertexUniforms command 0 camera
  let colourTarget =
        Gpu.ColorTarget
          { Gpu.target = Gpu.gpuTextureHandle scene.target
          , Gpu.clear = Just (0.0, 0.0, 0.03, 1)
          , Gpu.keepContents = False
          }
  pass <- Gpu.beginRenderPass command colourTarget
  Gpu.bindPipeline pass scene.pipeline
  Gpu.bindVertexBuffer pass scene.mesh
  Gpu.bindVertexStorageBuffers pass 0 [scene.storage]
  Gpu.drawPrimitivesInstances pass (length meshVertices `div` 3) asteroidCount
  Gpu.endRenderPass pass
  Gpu.submitCommandBuffer command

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
    updateTexture scene.display (Rect 0 0 (fromIntegral imageSize) (fromIntegral imageSize)) (castPtr ptr) (imageSize * 4)
  let r = env.renderer
  setDrawColor r (rgb 0 0 0)
  clearWithCurrent r
  -- Keep the square projection square in the 640x480 logical viewport.
  drawTextureAt r scene.display (FRect 80 0 480 480)
  setDrawColor r (rgb 220 230 255)
  drawDebugText r 8 8 (Text.pack (show asteroidCount) <> " asteroids, integrated on the GPU")
  drawDebugText r 8 24 ("Time: " <> Text.pack (show timescale) <> "x  (Left/Right to adjust)")

-- | Report a problem on the window instead of leaving it blank.
drawMessage :: AppEnv -> Text -> IO ()
drawMessage env message = do
  let r = env.renderer
  setDrawColor r (rgb 20 20 28)
  clearWithCurrent r
  setDrawColor r (rgb 255 120 120)
  drawDebugText r 16 16 message

-- | The three floats and trailing std140 padding the compute shader reads.
uniformBytes :: Float -> Float -> Float -> ByteString.ByteString
uniformBytes timescale count delta =
  Lazy.toStrict . Builder.toLazyByteString $
    Builder.floatLE timescale <> Builder.floatLE count <> Builder.floatLE delta <> Builder.floatLE 0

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
          -- Rotate both position and velocity into the same orbital plane.
          tilt = fromIntegral (i `mod` 17 - 8) * 0.025
          sinTilt = sin tilt
          cosTilt = cos tilt
       in mconcat
            [ Builder.floatLE (radius * cos angle)
            , Builder.floatLE (radius * sin angle * sinTilt)
            , Builder.floatLE (radius * sin angle * cosTilt)
            , Builder.floatLE 0
            , Builder.floatLE (-sin angle * speed)
            , Builder.floatLE (cos angle * speed * sinTilt)
            , Builder.floatLE (cos angle * speed * cosTilt)
            , Builder.floatLE 0
            ]
    | i <- [0 .. count - 1]
    ]

floats :: [Float] -> IO ByteString.ByteString
floats values =
  pure (Lazy.toStrict (Builder.toLazyByteString (mconcat (map Builder.floatLE values))))
