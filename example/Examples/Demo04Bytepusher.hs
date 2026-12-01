-- | Port of the SDL BytePusher demo. Pass a ROM as the second argument to
-- @sdl3-middle demo/bytepusher@. Without a ROM, only the help screen is shown.
module Examples.Demo04Bytepusher (example, exampleWithRom) where

import Control.Monad (replicateM_, when)
import Data.Bits (clearBit, setBit, shiftL, shiftR, (.|.))
import Data.ByteString qualified as ByteString
import Data.Word (Word8, Word16, Word32, Word64)
import Foreign.ForeignPtr (ForeignPtr, mallocForeignPtrBytes, withForeignPtr)
import Foreign.Marshal.Utils (copyBytes, fillBytes)
import Foreign.Ptr (Ptr, castPtr)
import Foreign.Storable (peekElemOff, pokeElemOff)
import System.IO (IOMode (ReadMode), withBinaryFile)

import Examples.Common qualified as C
import SDL3.Middle

screenSide, ramSize, samplesPerFrame :: Int
screenSide = 256
ramSize = 0x1000000
samplesPerFrame = 256

nsPerSecond, framesPerSecond :: Word64
nsPerSecond = 1_000_000_000
framesPerSecond = 60

sampleSpec :: Spec
sampleSpec = defaultSpec {frequency = samplesPerFrame * fromIntegral framesPerSecond}

data Machine = Machine
  { ram :: !(ForeignPtr Word8)
  , pixels :: !(ForeignPtr Word32)
  , screen :: !Texture
  , audio :: !Stream
  , keys :: !Word16
  , accumulator :: !Word64
  , lastTick :: !Word64
  }

example :: C.Example
example = build Nothing

exampleWithRom :: FilePath -> C.Example
exampleWithRom = build . Just

build :: Maybe FilePath -> C.Example
build rom = C.mkExampleIn subsystems "examples/demo/bytepusher" (Size 512 512)
  (\env -> traverse (loadMachine env.renderer) rom)
  (\_ state event -> pure (fmap (handleEvent event) state))
  \env -> \case
    Nothing -> do
      clear env.renderer (rgb 18 22 34)
      setDrawColor env.renderer (rgb 255 255 255)
      drawDebugText env.renderer 16 16 "BytePusher: no ROM loaded."
      drawDebugText env.renderer 16 40 "sdl3-middle demo/bytepusher path.bp"
      pure Nothing
    Just vm -> Just <$> drawFrame env.renderer vm
 where
  subsystems = maybe [] (const [Audio]) rom

loadMachine :: Renderer -> FilePath -> IO Machine
loadMachine renderer path = do
  rom <- withBinaryFile path ReadMode (\file -> ByteString.hGet file (ramSize + 1))
  when (ByteString.null rom || ByteString.length rom > ramSize) $
    ioError (userError "BytePusher ROM must contain between 1 byte and 16 MiB")
  -- An instruction may start at the last byte of the 24-bit address space.
  -- The eight padding bytes cover its operands without wrapping them.
  ram <- mallocForeignPtrBytes (ramSize + 8)
  withForeignPtr ram \memory -> do
    fillBytes memory 0 (ramSize + 8)
    ByteString.useAsCStringLen rom \(source, bytes) -> copyBytes memory (castPtr source) bytes
  let side = fromIntegral screenSide
  screen <- createTexture renderer rgba8888 TextureStreaming (Size side side)
  pixels <- mallocForeignPtrBytes (screenSide * screenSide * 4)
  audio <- openPlaybackStream sampleSpec
  setStreamGain audio 0.1
  resumeStream audio
  lastTick <- ticksNS
  pure (Machine ram pixels screen audio 0 nsPerSecond lastTick)

drawFrame :: Renderer -> Machine -> IO Machine
drawFrame renderer vm = do
  stamp <- ticksNS
  -- Keep the remainder, but discard old whole frames after a long pause.
  let elapsed = min (nsPerSecond `div` 10) (stamp - vm.lastTick)
      (due, remainder) = (vm.accumulator + elapsed * framesPerSecond) `divMod` nsPerSecond
  when (due /= 0) $
    withForeignPtr vm.ram \memory -> do
      replicateM_ (fromIntegral (min 5 due)) do
        executeFrame memory vm.keys
        queueAudio vm.audio memory
      publishScreen vm memory
  clear renderer black
  drawTexture renderer vm.screen
  pure vm {accumulator = remainder, lastTick = stamp}

executeFrame :: Ptr Word8 -> Word16 -> IO ()
executeFrame memory keys = do
  pokeElemOff memory 0 (fromIntegral (keys `shiftR` 8))
  pokeElemOff memory 1 (fromIntegral keys)
  read24 memory 2 >>= step (screenSide * screenSide)
 where
  step 0 _ = pure ()
  step !remaining pc = do
    source <- read24 memory pc
    destination <- read24 memory (pc + 3)
    peekElemOff memory source >>= pokeElemOff memory destination
    -- The copy can modify the next address in this very instruction.
    next <- read24 memory (pc + 6)
    step (remaining - 1) next

read24 :: Ptr Word8 -> Int -> IO Int
read24 memory address = do
  a <- fromIntegral <$> peekElemOff memory address
  b <- fromIntegral <$> peekElemOff memory (address + 1)
  c <- fromIntegral <$> peekElemOff memory (address + 2)
  pure ((a `shiftL` 16) .|. (b `shiftL` 8) .|. c)

queueAudio :: Stream -> Ptr Word8 -> IO ()
queueAudio stream memory = do
  freeFrames <- framesToQueue stream sampleSpec (5 * samplesPerFrame)
  when (freeFrames >= samplesPerFrame) do
    high <- fromIntegral <$> peekElemOff memory 6
    low <- fromIntegral <$> peekElemOff memory 7
    let offset = (high `shiftL` 16) .|. (low `shiftL` 8)
    samples <- traverse (fmap normalized . peekElemOff memory) [offset .. offset + samplesPerFrame - 1]
    queueSamples stream samples
 where
  normalized byte = fromIntegral (if n < 128 then n else n - 256) / 128
   where n = fromIntegral byte :: Int

publishScreen :: Machine -> Ptr Word8 -> IO ()
publishScreen vm memory = do
  page <- fromIntegral <$> peekElemOff memory 5
  withForeignPtr vm.pixels \pixels -> do
    let rowStart = page * screenSide * screenSide
        side = fromIntegral screenSide
    mapM_ (\i -> peekElemOff memory (rowStart + i) >>= pokeElemOff pixels i . palette) [0 .. screenSide * screenSide - 1]
    updateTexture vm.screen (Rect 0 0 side side) pixels (screenSide * 4)
 where
  palette index
    | index >= 216 = 255
    | otherwise = (r `shiftL` 24) .|. (g `shiftL` 16) .|. (b `shiftL` 8) .|. 255
   where
    i = fromIntegral index :: Word32
    r = i `div` 36 * 51
    g = (i `div` 6 `mod` 6) * 51
    b = (i `mod` 6) * 51

handleEvent :: Event -> Machine -> Machine
handleEvent event vm = case event of
  KeyDown k -> update setBit k.key
  KeyUp k -> update clearBit k.key
  WindowEvent _ WindowFocusLost -> vm {keys = 0}
  _ -> vm
 where
  update bitOn key = case lookup key (zip keyOrder [0 ..]) of
    Just n -> vm {keys = bitOn vm.keys n}
    Nothing -> vm
  keyOrder = [Key0, Key1, Key2, Key3, Key4, Key5, Key6, Key7, Key8, Key9, KeyA, KeyB, KeyC, KeyD, KeyE, KeyF]
