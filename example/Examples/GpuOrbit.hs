-- | Port of @examples/gpu/01-orbital-simulation@ from SDL3.
--
-- Asteroids orbit the Earth under Newtonian gravity, integrated on the GPU by a
-- compute shader and drawn as instanced meshes. This is the example that
-- exercises every part of the GPU API at once: a compute pipeline, a storage
-- buffer that both the compute and vertex stages read, pushed uniforms for the
-- simulation and the camera, and an instanced draw.
--
-- The C original is written for WebGPU and its shaders are WGSL. This port uses
-- GLSL compiled to SPIR-V, which is what a Vulkan device takes; the physics and
-- the drawing are the same.
module Examples.GpuOrbit (example) where

import Control.Exception (SomeException, try)
import Data.ByteString qualified as ByteString
import Data.ByteString.Builder qualified as Builder
import Data.ByteString.Lazy qualified as Lazy
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Word (Word32)
import qualified System.IO

import Examples.Common qualified as C
import Examples.Common ()

import SDL3.High
import SDL3.High.Gpu qualified as Gpu
import SDL3.High.Gpu.Shaders qualified as Shaders

-- | How many asteroids to simulate, and how many vertices the mesh has.
asteroidCount :: Int
asteroidCount = 2000

-- | The shared icosahedron-ish blob each asteroid is drawn as: a small
-- octahedron, six vertices, eight triangles' worth of positions.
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

data State = State
  { done :: !(IORef Bool)
  }

example :: C.Example
example =
  C.mkExample
    "gpu-orbital-simulation"
    (Size 640 480)
    (\_ -> State <$> newIORef False)
    (\_ _ _ -> pure ())
    \_ state -> do
      finished <- readIORef state.done
      if finished
        then pure ()
        else do
          writeIORef state.done True
          attempt <- try @SomeException runSimulation
          case attempt of
            Left exception -> System.IO.hPutStrLn System.IO.stderr ("GPU: orbit failed: " <> show exception)
            Right message -> System.IO.hPutStrLn System.IO.stderr ("GPU: " <> Text.unpack message)

runSimulation :: IO Text
runSimulation = do
  device <- Gpu.openDevice
  compute <- Gpu.createComputePipeline device Shaders.orbitComputeSpirV 64 1
  vertex <- Gpu.createShader device Gpu.VertexStage Shaders.orbitVertexSpirV
        Gpu.ShaderBindings {Gpu.samplers = 0, Gpu.storageTextures = 0, Gpu.storageBuffers = 1, Gpu.uniformBuffers = 1}
  fragment <- Gpu.createShader device Gpu.FragmentStage Shaders.orbitFragmentSpirV Gpu.noBindings
  target <- Gpu.createRenderTexture device 256 256 Gpu.RGBA8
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
  -- Each asteroid is six floats: position and velocity, as a compute buffer.
  asteroidBytes <- randomAsteroids asteroidCount
  storage <- Gpu.createBufferWith device Gpu.storageReadFlags (asteroidCount * 32) asteroidBytes
  meshBytes <- floats meshVertices
  mesh <- Gpu.createBuffer device Gpu.VertexBuffer (ByteString.length meshBytes) meshBytes
  -- One compute step with a fixed dt, so the result is reproducible.
  command <- Gpu.acquireCommandBuffer device
  Gpu.pushComputeUniforms command 0 (uniformBytes 1.0 (fromIntegral asteroidCount) 60.0)
  computePass <- Gpu.beginComputePass command storage
  Gpu.bindComputePipeline computePass compute
  Gpu.bindComputeStorageBuffers computePass 0 [storage]
  Gpu.dispatchCompute computePass (asteroidCount `div` 64 + 1)
  Gpu.endComputePass computePass
  Gpu.submitCommandBuffer command
  Gpu.waitForGPUIdle device
  -- Draw the result.
  drawCommand <- Gpu.acquireCommandBuffer device
  let projective = Gpu.perspective4 (pi / 3) 1.0 1.0 5000.0
      -- Look down on the ring from above its plane, so the whole field is in
      -- view rather than off to one side.
      view = Gpu.lookAt4 (0, 1400.0, 0) (0, 0, 0) (0, 0, 1)
      camera = Gpu.mat4Bytes (projective `Gpu.mulMat4` view)
  Gpu.pushVertexUniforms drawCommand 0 camera
  pass <-
    Gpu.beginRenderPass
      drawCommand
      Gpu.ColorTarget
        { Gpu.target = Gpu.gpuTextureHandle target
        , Gpu.clear = Just (0.0, 0.0, 0.02, 1)
        , Gpu.keepContents = False
        }
  Gpu.bindPipeline pass pipeline
  Gpu.bindVertexBuffer pass mesh
  Gpu.bindVertexStorageBuffers pass 0 [storage]
  Gpu.drawPrimitivesInstances pass (length meshVertices `div` 3) asteroidCount
  Gpu.endRenderPass pass
  Gpu.submitCommandBuffer drawCommand
  Gpu.waitForGPUIdle device
  -- Two independent questions: did compute move the data, and did anything draw?
  computed <- Gpu.readStorageBuffer device storage 8
  pixels <- Gpu.readTexture device target 256 256
  let reds = [ByteString.index pixels i | i <- [0, 4 .. ByteString.length pixels - 4]]
      lit = length [() | r <- reds, r > 5]
      brightest = if null reds then 0 else maximum reds
  pure . Text.intercalate "\nGPU: " $
    [ "first asteroid after one step = " <> Text.pack (show computed)
    , "drew " <> Text.pack (show lit) <> " lit pixels of " <> Text.pack (show (256 * 256))
        <> ", brightest red = " <> Text.pack (show brightest)
    ]

-- | Two float triples per asteroid: position, then velocity.
uniformBytes :: Float -> Float -> Float -> ByteString.ByteString
uniformBytes timescale count delta =
  Lazy.toStrict . Builder.toLazyByteString $
    Builder.floatLE timescale <> Builder.floatLE count <> Builder.floatLE delta

-- | A deterministic spread of asteroids, so runs are comparable.
randomAsteroids :: Int -> IO ByteString.ByteString
randomAsteroids count =
  pure . Lazy.toStrict . Builder.toLazyByteString . mconcat $
    [ let angle = fromIntegral i * 0.37
          radius = 300.0 + fromIntegral (i `mod` 97) * 4.0
          speed = sqrt (3.6e5 / radius)
       in mconcat
            [ -- pos.xyz, then a pad float so the vec4 alignment holds.
              Builder.floatLE (radius * cos angle)
            , Builder.floatLE (radius * sin angle * 0.15)
            , Builder.floatLE (radius * sin angle)
            , Builder.floatLE 0
            , -- vel.xyz, with its own pad.
              Builder.floatLE (-sin angle * speed)
            , Builder.floatLE (cos angle * speed * 0.15)
            , Builder.floatLE (cos angle * speed)
            , Builder.floatLE 0
            ]
    | i <- [0 .. count - 1]
    ]

floats :: [Float] -> IO ByteString.ByteString
floats values = pure (Lazy.toStrict (Builder.toLazyByteString (mconcat (map Builder.floatLE values))))
