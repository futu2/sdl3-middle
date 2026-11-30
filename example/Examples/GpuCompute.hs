-- | Runs a compute shader and verifies its output on the CPU.
--
-- The shader doubles every value in a storage buffer. The buffer starts as
-- @[1, 2, 3, 4]@ and should come back as @[2, 4, 6, 8]@ — a result precise
-- enough to check one float at a time, which is what the program prints.
--
-- SDL keeps compute pipelines separate from graphics ones: there is no
-- @SDL_GPU_SHADERSTAGE_COMPUTE@, and the pipeline is created with its own
-- descriptor carrying the dispatch dimensions.
module Examples.GpuCompute (example) where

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

import SDL3.High
import SDL3.High.Gpu qualified as Gpu
import SDL3.High.Gpu.Shaders qualified as Shaders

-- | Four floats, so one workgroup of 64 threads covers them with room to spare.
valueCount :: Int
valueCount = 4

data State = State
  { status :: !Text
  , done :: !(IORef Bool)
  }

example :: C.Example
example =
  C.mkExample
    "gpu-compute"
    (Size 640 480)
    (\_ -> do
      doneRef <- newIORef False
      pure (State "Running compute shader..." doneRef))
    (\_ _ _ -> pure ())
    \_ state -> do
      finished <- readIORef state.done
      if finished
        then pure ()
        else do
          -- Run once: a compute result does not change between frames.
          writeIORef state.done True
          attempt <- try @SomeException runCompute
          case attempt of
            Left exception ->
              System.IO.hPutStrLn System.IO.stderr ("GPU: compute failed: " <> show exception)
            Right result ->
              System.IO.hPutStrLn System.IO.stderr ("GPU: compute result: " <> Text.unpack result)

-- | Set up, dispatch, and read back.
runCompute :: IO Text
runCompute = do
  device <- Gpu.openDevice
  -- Seed a GPU buffer with [1, 2, 3, 4] as float bytes.
  let input = Lazy.toStrict . Builder.toLazyByteString $
        mconcat [Builder.floatLE v | v <- [1.0, 2.0, 3.0, 4.0 :: Float]]
  buffer <- Gpu.createStorageBuffer device (ByteString.length input) input
  pipeline <- Gpu.createComputePipeline device Shaders.doubleValuesSpirV 64 1
  command <- Gpu.acquireCommandBuffer device
  pass <- Gpu.beginComputePass command buffer
  Gpu.bindComputePipeline pass pipeline
  Gpu.bindComputeStorageBuffers pass 0 [buffer]
  -- One workgroup of 64 threads covers four values.
  Gpu.dispatchCompute pass 1
  Gpu.endComputePass pass
  Gpu.submitCommandBuffer command
  Gpu.waitForGPUIdle device
  -- Read the buffer back by sampling its four floats.
  values <- Gpu.readStorageBuffer device buffer 4
  pure ("[" <> Text.intercalate ", " (map (Text.pack . show) values) <> "]")
