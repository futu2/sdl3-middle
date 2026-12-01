-- | Port of the SDL BytePusher VM. By default it starts on the upstream
-- help screen. A ROM can be passed on the command line or dropped in the window.
module Examples.Demo04Bytepusher (example, exampleWithRom, exampleWithBuiltinRom) where

import Control.Exception (IOException, try)
import Control.Monad (replicateM_, when)
import Data.Bits (clearBit, setBit, shiftL, shiftR, (.|.))
import Data.ByteString qualified as ByteString
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Word (Word8, Word16, Word32, Word64)
import Foreign.ForeignPtr (ForeignPtr, mallocForeignPtrBytes, withForeignPtr)
import Foreign.Marshal.Utils (copyBytes, fillBytes)
import Foreign.Ptr (Ptr, castPtr, plusPtr)
import Foreign.Storable (peekElemOff, pokeElemOff)
import System.IO (IOMode (ReadMode), withBinaryFile)

import Examples.Common qualified as C
import SDL3.Middle
import SDL3.Sys.Keycode qualified as SDL

screenSide, ramSize, samplesPerFrame :: Int
screenSide = 256
ramSize = 0x1000000
samplesPerFrame = 256

nsPerSecond, framesPerSecond :: Word64
nsPerSecond = 1_000_000_000
framesPerSecond = 60

data Machine = Machine
  { ram :: !(ForeignPtr Word8)
  , pixels :: !(ForeignPtr Word32)
  , screen :: !Texture
  , audio :: !Stream
  , keys :: !Word16
  , accumulator :: !Word64
  , lastTick :: !Word64
  , showHelp :: !Bool
  , positional :: !Bool
  , message :: !Text
  , statusTicks :: !Int
  }

example, exampleWithBuiltinRom :: C.Example
example = build pure
exampleWithBuiltinRom = build (installRom "built-in animation" (pure builtinRom))

exampleWithRom :: FilePath -> C.Example
exampleWithRom path = build (loadRom (Text.pack path))

build :: (Machine -> IO Machine) -> C.Example
build load = C.mkExampleIn [Audio] "SDL 3 BytePusher" (Size 512 512)
  (\env -> loadMachine env >>= load)
  (\_ -> flip handleEvent)
  (\env -> drawFrame env.renderer)

loadRom :: Text -> Machine -> IO Machine
loadRom path = installRom name $ withBinaryFile (Text.unpack path) ReadMode (`ByteString.hGet` ramSize)
 where
  name = Text.takeWhileEnd (\c -> c /= '/' && c /= '\\') path

installRom :: Text -> IO ByteString.ByteString -> Machine -> IO Machine
installRom name readRom vm = withForeignPtr vm.ram \memory -> do
  fillBytes memory 0 ramSize
  result <- try @IOException readRom
  case result of
    Left _ -> pure (status ("load failed: " <> name) vm {showHelp = True})
    Right rom -> do
      ByteString.useAsCStringLen rom \(source, bytes) -> copyBytes memory (castPtr source) bytes
      clearStream vm.audio
      pure (status ("loaded " <> name) vm {showHelp = False})

status :: Text -> Machine -> Machine
status msg vm = vm {message = Text.take 31 msg, statusTicks = 3 * fromIntegral framesPerSecond}

-- | A silent animation stored as an ordinary ROM image. Page zero holds the
-- bytecode; subsequent pages hold a sequence of expanding diamond patterns.
-- The VM selects the video page and rewrites the entry point for the next
-- frame before looping on a no-op for its remaining instructions.
builtinRom :: ByteString.ByteString
builtinRom = ByteString.concat (programPage : map image [0 .. phases - 1])
 where
  phases = length colors
  ticksPerImage = 3
  pageSize = screenSide * screenSide
  -- The eight-byte header holds the keys, entry address, video page and
  -- audio bank. The bank after the last image is zero-filled by the loader.
  pageTable = 8
  header = [0, 0] <> address24 (entry 0) <> [1, fromIntegral (phases + 1), 0]
  pageNumbers = [1 .. fromIntegral phases]
  idle = pageTable + phases
  instructionSize = 9
  tickSize = 4 * instructionSize + 3
  entry tick = idle + instructionSize + tick * tickSize
  ticks = phases * ticksPerImage
  program = header <> pageNumbers <> instruction 0 0 idle <> concatMap advance [0 .. ticks - 1]
  programPage = ByteString.pack program <> ByteString.replicate (pageSize - length program) 0

  advance tick =
    instruction (pageTable + tick `div` ticksPerImage) 5 (at 1)
    <> instruction nextAddress 2 (at 2)
    <> instruction (nextAddress + 1) 3 (at 3)
    <> instruction (nextAddress + 2) 4 idle
    <> address24 (entry ((tick + 1) `mod` ticks))
   where
    at i = entry tick + i * instructionSize
    nextAddress = at 4

  instruction source destination next = address24 source <> address24 destination <> address24 next
  address24 :: Int -> [Word8]
  address24 address = map (fromIntegral . shiftR address) [16, 8, 0]

  image phase = fst (ByteString.unfoldrN pageSize pixel 0)
   where
    pixel i =
      let (y, x) = i `divMod` screenSide
          center = screenSide `div` 2
          radius = abs (x - center) + abs (y - center)
          band = (radius `div` 2 - phase) `mod` phases
      in Just (colors !! band, i + 1)
  colors = [1, 2, 3, 4, 5, 11, 17, 23, 29, 34, 33, 32, 26, 20, 14, 8]

loadMachine :: AppEnv -> IO Machine
loadMachine env = do
  let side = fromIntegral screenSide
      dims = Size side side
  bounds <- try @IOException (primaryDisplay >>= displayUsableBounds)
  let zoom = either (const 2) (\(Rect x y w h) -> max 1 (min (w - x) (h - y) * 2 `div` 3 `div` side)) bounds
  resizeWindow env.window (Size (side * zoom) (side * zoom))
  setIntegerLogicalSize env.renderer dims
  -- An instruction at the last address still has eight bytes of operands.
  ram <- mallocForeignPtrBytes (ramSize + 8)
  withForeignPtr ram \memory -> fillBytes memory 0 (ramSize + 8)
  screen <- createTexture env.renderer rgba8888 TextureStreaming dims
  setTextureNearest screen
  pixels <- mallocForeignPtrBytes (screenSide * screenSide * 4)
  audio <- openPlaybackStream defaultSpec {frequency = samplesPerFrame * fromIntegral framesPerSecond, format = S8}
  setStreamGain audio 0.1
  resumeStream audio
  driver <- rendererName env.renderer
  lastTick <- ticksNS
  pure (status ("renderer: " <> driver) (Machine ram pixels screen audio 0 nsPerSecond lastTick True False "" 0))

drawFrame :: Renderer -> Machine -> IO Machine
drawFrame renderer vm = do
  stamp <- ticksNS
  let (due, remainder) = (vm.accumulator + (stamp - vm.lastTick) * framesPerSecond) `divMod` nsPerSecond
  when (due /= 0) $ withForeignPtr vm.ram \memory -> do
    if due >= 5
      then do
        clearStream vm.audio
        replicateM_ (fromIntegral (due - 1)) (executeFrame memory vm.keys)
        runWithAudio memory
      else replicateM_ (fromIntegral due) (runWithAudio memory)
    publishScreen vm memory
  clearWithCurrent renderer
  if vm.showHelp
    then do
      label 4 4 "Drop a BytePusher file in this"
      label 8 12 "window to load and run it!"
      label 4 28 "Press ENTER to switch between"
      label 8 36 "positional and symbolic input."
    else drawTexture renderer vm.screen
  when (vm.statusTicks > 0) $ label 4 244 vm.message
  pure vm {accumulator = remainder, lastTick = stamp, statusTicks = max 0 (vm.statusTicks - fromEnum (due /= 0))}
 where
  runWithAudio memory = executeFrame memory vm.keys >> queueAudio vm.audio memory
  label x y text = do
    setDrawColor renderer black
    drawDebugText renderer (x + 1) (y + 1) text
    setDrawColor renderer white
    drawDebugText renderer x y text
    setDrawColor renderer black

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
  high <- fromIntegral <$> peekElemOff memory 6
  low <- fromIntegral <$> peekElemOff memory 7
  let offset = (high `shiftL` 16) .|. (low `shiftL` 8)
  pcm <- ByteString.packCStringLen (castPtr (memory `plusPtr` offset), samplesPerFrame)
  queueAudioBytes stream pcm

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

handleEvent :: Event -> Machine -> IO Machine
handleEvent event vm = case event of
  DropReceived _ (DropFile file) -> loadRom file vm
  KeyDown k | k.keycode == Just (SDL.SDL_Keycode (fromIntegral SDL.sDLK_RETURN)) ->
    pure (status (if vm.positional then "switched to symbolic input" else "switched to positional input")
      vm {keys = 0, positional = not vm.positional})
  KeyDown k -> pure (update setBit k)
  KeyUp k -> pure (update clearBit k)
  _ -> pure vm
 where
  update bitOn k = case button of
    Just n -> vm {keys = bitOn vm.keys n}
    Nothing -> vm
   where
    button
      | vm.positional = lookup k.key (zip [KeyX, Key1, Key2, Key3, KeyQ, KeyW, KeyE, KeyA, KeyS, KeyD, KeyZ, KeyC, Key4, KeyR, KeyF, KeyV] [0 ..])
      | otherwise = do
          SDL.SDL_Keycode symbol <- k.keycode
          lookup (fromIntegral symbol) (zip ([SDL.sDLK_0 .. SDL.sDLK_9] <> [SDL.sDLK_A .. SDL.sDLK_F]) [0 ..]
            <> zip (SDL.sDLK_KP_0 : [SDL.sDLK_KP_1 .. SDL.sDLK_KP_9]) [0 ..])
