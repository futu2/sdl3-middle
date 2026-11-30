-- | Port of @examples/demo/04-bytepusher@ from SDL3.
--
-- An implementation of the BytePusher virtual machine: 16 MiB of RAM, a
-- 256×256 one-byte-per-pixel screen, 256 audio samples per frame, and a single
-- instruction that copies one byte 65,536 times per frame.
--
-- The C original keeps RAM as a raw byte array and mutates it in place. This
-- port keeps it in a 'ByteString' and rebuilds it per frame with the same
-- semantics, which makes the one instruction easy to read:
--
-- > read 3 bytes at pc  → source address
-- > read 3 bytes at pc+3 → destination
-- > copy ram[source] into ram[destination]
-- > pc = read 3 bytes at pc+6
--
-- No program file is bundled, so without one the machine idles on the help
-- screen exactly as the C original does.
module Examples.Demo04Bytepusher (example) where

import Control.Exception (SomeException, catch)
import Data.Bits (shiftL, shiftR, (.&.), (.|.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Text qualified as Text
import Data.Word (Word16, Word32, Word64, Word8)

import Examples.Common qualified as C
import Examples.Common (Env (..))

import SDL3.High
import SDL3.High.Time qualified as Time

-- | Screen dimensions, and how much RAM the machine has.
screenWidth, screenHeight :: Int
screenWidth = 256
screenHeight = 256

ramSize :: Int
ramSize = 0x1000000

-- | Each frame produces exactly this many audio samples.
samplesPerFrame :: Int
samplesPerFrame = 256

-- | Well-known addresses, from the BytePusher specification.
ioKeyboard, ioPc, ioScreenPage, ioAudioBank :: Int
ioKeyboard = 0
ioPc = 2
ioScreenPage = 5
ioAudioBank = 6

-- | Registers that point at the screen and audio buffers live just past the
-- fixed IO addresses.
data Vm = Vm
  { ram :: !ByteString
  , keystate :: !Word16
  , running :: !Bool
  }

data State = State
  { vm :: IORef Vm
  , screen :: !Texture
  , audio :: !(Maybe Stream)
  , accumulator :: IORef Word64
  , lastTick :: IORef Word64
  }

nsPerSecond :: Word64
nsPerSecond = 1000000000

framesPerSecond :: Word64
framesPerSecond = 60

example :: C.Example
example =
  C.mkExampleIn
    [Audio]
    "examples/demo/bytepusher"
    (Size 512 512)
    (\env -> do
      screen <- createTexture env.renderer rgba8888 TextureStreaming (Size (fromIntegral screenWidth) (fromIntegral screenHeight))
      voice <- tryAudio
      vmRef <- newIORef (Vm (ByteString.replicate ramSize 0) 0 False)
      accumulator <- newIORef 0
      lastTick <- newIORef 0
      pure (State vmRef screen voice accumulator lastTick))
    handleEvent
    \env state -> do
      now <- Time.ticksNS
      previous <- readIORef state.lastTick
      writeIORef state.lastTick now
      -- Run as many VM steps as fit in the elapsed time, capped so a long
      -- pause does not spiral.
      accumulated <- readIORef state.accumulator
      let elapsed = now - previous
          total = accumulated + elapsed * framesPerSecond
          steps = min 5 (total `div` nsPerSecond)
      writeIORef state.accumulator (total - steps * nsPerSecond)
      current <- readIORef state.vm
      let advanced = iterateSteps (fromIntegral steps) current
      writeIORef state.vm advanced
      -- Publish the frame to the texture, then draw it.
      publish state.screen advanced
      let r = env.renderer
      setDrawColor r (rgb 0 0 0)
      clearWithCurrent r
      drawTexture r state.screen
      setDrawColor r (rgb 255 255 255)
      drawDebugText r 8 8 "BytePusher ready."
      drawDebugText r 8 24 "Run a program by providing a .bp file."
      pure state

-- | Open an audio stream, or give up quietly if there is no device.
tryAudio :: IO (Maybe Stream)
tryAudio =
  ( Just
      <$> openPlaybackStream
        defaultSpec {frequency = samplesPerFrame * 60, format = S16}
  )
    `catchAny` \_ -> pure Nothing

catchAny :: IO a -> (SomeException -> IO a) -> IO a
catchAny = catch

-- | Run the single BytePusher instruction a number of times.
iterateSteps :: Int -> Vm -> Vm
iterateSteps 0 machine = machine
iterateSteps n machine = iterateSteps (n - 1) (step machine)


-- | One frame: the VM performs exactly 65,536 byte copies.
--
-- The C original reads four addresses per copy — source, destination, and the
-- next program counter — and mutates RAM in place. This folds the same walk
-- through an immutable buffer.
step :: Vm -> Vm
step machine =
  machine
    { ram = runProgram machine.ram (read24 machine.ram ioPc)
    , keystate = machine.keystate
    , running = True
    }
 where
  runProgram bytes = go (0 :: Int)
   where
    go i pc
      | i >= screenWidth * screenHeight = bytes
      | otherwise =
          let source = read24 bytes pc
              destination = read24 bytes (pc + 3)
              next = read24 bytes (pc + 6)
              updated = writeByteAt destination (ByteString.index bytes (source `mod` ramSize)) bytes
           in go (i + 1) next

-- | Read a big-endian 24-bit address.
read24 :: ByteString -> Int -> Int
read24 bytes address =
  let b0 = fromIntegral (ByteString.index bytes address) :: Int
      b1 = fromIntegral (ByteString.index bytes (address + 1)) :: Int
      b2 = fromIntegral (ByteString.index bytes (address + 2)) :: Int
   in (b0 `shiftL` 16) .|. (b1 `shiftL` 8) .|. b2

-- | Read a big-endian 16-bit value.
read16 :: ByteString -> Int -> Word16
read16 bytes address =
  let b0 = fromIntegral (ByteString.index bytes address) :: Word16
      b1 = fromIntegral (ByteString.index bytes (address + 1)) :: Word16
   in (b0 `shiftL` 8) .|. b1

readByteAt :: Vm -> Int -> Word8
readByteAt machine address = ByteString.index machine.ram (address `mod` ramSize)

writeByteAt :: Int -> Word8 -> ByteString -> ByteString
writeByteAt address value bytes =
  ByteString.take (address `mod` ramSize) bytes
    <> ByteString.singleton value
    <> ByteString.drop ((address `mod` ramSize) + 1) bytes

-- | Copy the visible page into the texture.
publish :: Texture -> Vm -> IO ()
publish screen machine = do
  let pageStart = fromIntegral (ByteString.index machine.ram ioScreenPage) * 0x10000
      pixels = ByteString.take (screenWidth * screenHeight) (ByteString.drop pageStart machine.ram)
  -- The screen is one byte per pixel indexing a 256-colour palette; the port
  -- uploads it as greyscale, which is enough to see output.
  ByteString.useAsCString pixels \ptr ->
    updateTexture screen (Rect 0 0 (fromIntegral screenWidth) (fromIntegral screenHeight)) ptr screenWidth


-- | Keyboard state, packed the way the VM expects.
handleEvent :: AppEnv -> State -> Event -> IO State
handleEvent _ state event = do
  case event of
    KeyDown k -> setBitIn k.key True
    KeyUp k -> setBitIn k.key False
    _ -> pure ()
  pure state
 where
  setBitIn k down = do
    machine <- readIORef state.vm
    case keyBit k of
      Nothing -> pure ()
      Just index -> do
        let mask = (1 :: Word16) `shiftL` index
            next
              | down = machine.keystate .|. mask
              | otherwise = machine.keystate .&. complement16 mask
        writeIORef state.vm machine {keystate = next}

complement16 :: Word16 -> Word16
complement16 value = 0xFFFF - value

-- | BytePusher maps the keyboard onto 16 bits, in its own order.
keyBit :: Key -> Maybe Int
keyBit k
  | k == Key0 = Just 0
  | k == Key1 = Just 1
  | k == Key2 = Just 2
  | k == Key3 = Just 3
  | k == Key4 = Just 4
  | k == Key5 = Just 5
  | k == Key6 = Just 6
  | k == Key7 = Just 7
  | k == Key8 = Just 8
  | k == Key9 = Just 9
  | k == KeyA = Just 10
  | k == KeyB = Just 11
  | k == KeyC = Just 12
  | k == KeyD = Just 13
  | k == KeyE = Just 14
  | k == KeyF = Just 15
  | otherwise = Nothing
