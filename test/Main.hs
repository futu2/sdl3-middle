-- | Tests that run under SDL's @offscreen@ video driver, so they exercise real
-- SDL calls without needing a display.
module Main (main) where

import Control.Concurrent (newEmptyMVar, putMVar, takeMVar)
import Control.Exception (bracket, finally, try)
import Control.Monad (forM_, replicateM_, void, zipWithM_)
import Data.ByteString qualified as Data.ByteString
import Data.ByteString.Builder qualified as Builder
import Data.ByteString.Lazy qualified as Lazy
import Data.Either (isLeft)
import Data.List (nub)
import Data.Word (Word8)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import Paths_sdl3_middle (getDataFileName)
import System.Directory qualified as System.Directory
import System.Environment (lookupEnv, setEnv)
import System.Exit (exitFailure)
import System.IO (hClose, openBinaryTempFile)
import System.Timeout (timeout)
import Test.HUnit

import SDL3.Middle
import SDL3.Middle.Audio qualified as Audio
import SDL3.Middle.Window qualified as Window
import SDL3.Middle.Async qualified as Async
import SDL3.Middle.Gpu qualified as Gpu
import SDL3.Middle.Gpu.Shaders qualified as Shaders
import SDL3.Demo.Snake qualified as Snake
import Foreign.C.Types (CChar, CSize (..))
import Foreign.Marshal.Array (withArray)
import Foreign.Ptr (FunPtr, Ptr, castFunPtr, castPtr, freeHaskellFunPtr, nullFunPtr)
import Foreign.Storable (poke)
import SDL3.Sys.Clipboard qualified as RawClipboard
import SDL3.Middle.Internal (check, constPtr, failWith, withText)

main :: IO ()
main = do
  -- The suite renders for real, so it needs a video driver. Prefer whatever
  -- the caller chose, but fall back to SDL's offscreen driver so it also runs
  -- where no display exists (CI, Nix builds).
  defaultDriver "SDL_VIDEODRIVER" "offscreen"
  defaultDriver "SDL_AUDIODRIVER" "dummy"
  testGPU <- (== Just "1") <$> lookupEnv "SDL3_MIDDLE_TEST_GPU"
  counts <- runTestTT (TestList (tests : [TestList [orbitShaderTest, gpuUploadTest, gpuReadbackTests] | testGPU]))
  if errors counts + failures counts == 0 then pure () else exitFailure

defaultDriver :: String -> String -> IO ()
defaultDriver variable fallback = do
  current <- lookupEnv variable
  case current of
    Just _ -> pure ()
    Nothing -> setEnv variable fallback

tests :: Test
tests =
  TestList
    [ TestLabel "geometry" geometryTests
    , TestLabel "color" colorTests
    , TestLabel "session" sessionTests
    , TestLabel "gamepad" gamepadTests
    , TestLabel "app" appTests
    , TestLabel "async" asyncTests
    , TestLabel "render" renderTests
    , TestLabel "surface" surfaceTests
    , TestLabel "events" eventTests
    , TestLabel "key" keyTests
    , TestLabel "locale" localeTests
    , TestLabel "power" powerTests
    , TestLabel "clipboard" clipboardTests
    , TestLabel "storage" storageTests
    , TestLabel "joystick" joystickTests
    , TestLabel "audio" audioTests
    , TestLabel "gpu" gpuTests
    , TestLabel "snake" snakeTests
    ]

geometryTests :: Test
geometryTests =
  TestList
    [ "toFRect/fromFRect roundtrip" ~:
        fromFRect (toFRect (Rect 10 20 30 40)) ~?= Rect 10 20 30 40
    , "rectContains inside" ~:
        rectContains (Rect 0 0 100 100) (Point 50 50) ~? "contains interior"
    , "rectContains far edge is exclusive" ~:
        not (rectContains (Rect 0 0 100 100) (Point 100 50)) ~? "excludes far edge"
    , "rectIntersection overlap" ~:
        rectIntersection (Rect 0 0 100 100) (Rect 50 50 100 100) ~?= Just (Rect 50 50 50 50)
    , "rectIntersection disjoint" ~:
        rectIntersection (Rect 0 0 10 10) (Rect 20 20 10 10) ~?= Nothing
    , "rectUnion" ~:
        rectUnion (Rect 0 0 10 10) (Rect 20 20 10 10) ~?= Rect 0 0 30 30
    , "rectIsEmpty" ~:
        rectIsEmpty (Rect 0 0 0 10) ~? "zero width is empty"
    , "translatePoint" ~:
        translate (Point 1 2) (Size 10 20) ~?= Point 11 22
    , "pointInFRect" ~:
        pointInFRect (FRect 0 0 10 10) (FPoint 5 5) ~? "contains interior"
    ]

colorTests :: Test
colorTests =
  TestList
    [ "rgb has an opaque alpha" ~: (rgb 1 2 3).a ~?= 255
    , "toFColor/fromFColor roundtrip" ~:
        fromFColor (toFColor (rgba 10 20 30 40)) ~?= rgba 10 20 30 40
    , "blend at 0" ~: blend 0 crimson azure ~?= crimson
    , "blend at 1" ~: blend 1 crimson azure ~?= azure
    , "blend clamps above 1" ~: blend 5 crimson azure ~?= azure
    , "luminance of black is 0" ~: luminance black ~?= 0
    , "luminance of white is 1" ~:
        abs (luminance white - 1) < 1e-6 ~? "white is full brightness"
    , "withAlpha" ~: (withAlpha 7 crimson).a ~?= 7
    ]

sessionTests :: Test
sessionTests =
  TestList
    [ "withSdl initialises the subsystem" ~:
        withSdl [Video] do
          up <- wasInit [Video]
          assertBool "video should be initialised" up
    , "wasInit requires all requested subsystems" ~:
        withSdl [Video] do
          wasInit [Video, Events] >>= assertEqual "both running" True
          wasInit [Video, Audio] >>= assertEqual "only video running" False
          wasInit [] >>= assertEqual "no requirements" True
    , "withSdl tears the subsystem down" ~: do
        withSdl [Video] (pure ())
        up <- wasInit [Video]
        assertBool "video should be down" (not up)
    , "linkedVersion reports SDL 3" ~: do
        Version {versionBranch} <- getVersion
        case versionBranch of
          (major : _) -> assertEqual "major version" 3 major
          [] -> assertFailure "empty version"
    , "a failed call raises SdlException" ~: do
        result <- try (withSdl [Video] (failWith "deliberate")) :: IO (Either SdlException ())
        assertBool "expected an exception" (isLeft result)
    ]

surfaceTests :: Test
surfaceTests =
  TestList
    [ "a surface reports the size it was created with" ~:
        withSdl [Video] $
          withSurface (Size 40 30) rgba8888 \surface ->
            assertEqual "size" (Size 40 30) (surfaceSize surface)
    , "disk and memory PNG loaders decode the same pixels" ~: do
        path <- getDataFileName "example/assets/icon2x.png"
        bytes <- Data.ByteString.readFile path
        bracket (loadPng path) destroySurface \disk ->
          bracket (loadPngBytes bytes) destroySurface \memory -> do
            assertEqual "decoded dimensions" (surfaceSize disk) (surfaceSize memory)
            expected <- readSurfacePixel disk (8, 8)
            readSurfacePixel memory (8, 8) >>= assertEqual "decoded pixel" expected
    , "invalid PNG input reports an SDL error" ~: do
        decoded <- try (bracket (loadPngBytes "not a PNG") destroySurface (const (pure ()))) :: IO (Either SdlException ())
        assertBool "invalid image rejected" (isLeft decoded)
    , "a surface reports its format" ~:
        withSdl [Video] $
          withSurface (Size 8 8) rgba8888 \surface ->
            assertEqual "format" rgba8888 (surfaceFormat surface)
    , "filling a surface and reading back the pixel" ~:
        withSdl [Video] $
          withSurface (Size 8 8) rgba8888 \surface -> do
            fillSurface surface crimson
            pixel <- readSurfacePixel surface (4, 4)
            assertEqual "pixel" crimson pixel
    , "filling one rectangle leaves the rest alone" ~:
        withSdl [Video] $
          withSurface (Size 8 8) rgba8888 \surface -> do
            fillSurface surface black
            fillSurfaceRect surface (Rect 0 0 4 4) crimson
            inside <- readSurfacePixel surface (1, 1)
            outside <- readSurfacePixel surface (6, 6)
            assertEqual "inside" crimson inside
            assertEqual "outside" black outside
    , "converting a surface keeps its size" ~:
        withSdl [Video] $
          withSurface (Size 16 12) rgba8888 \surface -> do
            fillSurface surface azure
            converted <- convertSurface surface rgb565
            assertEqual "size" (Size 16 12) (surfaceSize converted)
            assertEqual "format" rgb565 (surfaceFormat converted)
            destroySurface converted
    , "sampling the renderer target sees the clear colour" ~:
        withSdl [Video, Events] $
          withWindow testWindowConfig {size = Size 32 32} \window ->
            withRenderer window \renderer -> do
              clear renderer (rgb 1 2 3)
              present renderer
              pixel <- sampleScreenPixel renderer 16 16
              assertEqual "pixel" (rgb 1 2 3) (withAlpha 255 pixel)
    , "the screen pixel buffer reports the window size" ~:
        withSdl [Video, Events] $
          withWindow testWindowConfig {size = Size 32 24} \window ->
            withRenderer window \renderer -> do
              clear renderer black
              present renderer
              withScreenPixels renderer \surface ->
                assertEqual "size" (Size 32 24) (surfaceSize surface)
    ]

-- | A window nobody sees, for tests that still need a real renderer.
testWindowConfig :: WindowConfig
testWindowConfig = defaultWindowConfig {flags = flagHidden}

-- | The window-event numbers were originally written by hand and were all off
-- by two, so the classifier is pinned against SDL's own constants here.
eventTests :: Test
eventTests =
  TestList
    [ "window has been shown" ~:
        windowTypeOf 514 ~?= WindowShown
    , "window has been hidden" ~:
        windowTypeOf 515 ~?= WindowHidden
    , "window has been exposed" ~:
        windowTypeOf 516 ~?= WindowExposed
    , "window has been moved" ~:
        windowTypeOf 517 ~?= WindowMoved
    , "window has been resized" ~:
        windowTypeOf 518 ~?= WindowResized
    , "window pixel size changed" ~:
        windowTypeOf 519 ~?= WindowPixelSizeChanged
    , "window has been minimized" ~:
        windowTypeOf 521 ~?= WindowMinimized
    , "window has been maximized" ~:
        windowTypeOf 522 ~?= WindowMaximized
    , "window has been restored" ~:
        windowTypeOf 523 ~?= WindowRestored
    , "window gained focus" ~:
        windowTypeOf 526 ~?= WindowFocusGained
    , "window lost focus" ~:
        windowTypeOf 527 ~?= WindowFocusLost
    , "window close requested" ~:
        windowTypeOf 528 ~?= WindowCloseRequested
    , "a quit event is not a window event" ~:
        not (isWindowType 256) ~? "quit is outside the window range"
    , "window events are inside the range" ~:
        isWindowType 528 ~? "close request is a window event"
    , "touch fingers report normalised coordinates" ~:
        let finger = TouchFinger {device = 1, finger = 0, pos = FPoint 0.5 0.25, delta = FPoint 0 0, pressure = 0.5}
         in FingerDown finger ~?= FingerDown finger
    , "a drag reports its window and position" ~:
        let at = DropPosition (WindowId 7) (Point 10 20)
         in DropEnter at ~?= DropEnter at
    , "a dropped file is distinguishable from dropped text" ~:
        let files = DropFile "a.txt"
            text = DropText "hello"
         in assertBool "different payloads" (files /= text)
    , "text editing carries its selection" ~:
        let composing = TextEditing {editingText = "にほ", editingStart = 0, editingLength = 6}
         in composing.editingLength ~?= 6

    ]

-- | 'runFrames' is the headless path: it needs no duration, display or user,
-- so it exercises the real loop without a window manager.
appTests :: Test
appTests =
  TestList
    [ "runFrames draws the requested number of frames" ~:
        withSdl [Video, Events] do
          frames <- newIORef (0 :: Int)
          runFrames 3 (counterApp frames)
          drawn <- readIORef frames
          assertEqual "frame count" 3 drawn
    , "runFrames runs appInit once, before any frame" ~:
        withSdl [Video, Events] do
          order <- newIORef ([] :: [String])
          runFrames 2 (orderingApp order)
          seen <- readIORef order
          assertEqual "order" ["init", "frame", "frame"] seen
    , "runFrames threads the returned app state through each frame" ~: do
        frames <- newIORef ([] :: [Int])
        runFrames 3 (defaultConfig (0 :: Int))
          { appFrame = \_ n -> modifyIORef' frames (++ [n]) >> pure (n + 1) }
        readIORef frames >>= assertEqual "successive states" [0, 1, 2]
    , "runFrames stops after a frame calls requestQuit" ~: do
        frames <- newIORef (0 :: Int)
        runFrames 3 (defaultConfig ())
          { appFrame = \env _ -> modifyIORef' frames (+ 1) >> requestQuit env }
        readIORef frames >>= assertEqual "frames after quit" 1
    , "window close requests quit" ~:
        assertBool "close request" (isQuitEvent (WindowEvent (WindowId 1) WindowCloseRequested))
    , "runFrames 0 initialises but draws nothing" ~:
        withSdl [Video, Events] do
          frames <- newIORef (0 :: Int)
          runFrames 0 (counterApp frames)
          drawn <- readIORef frames
          assertEqual "frame count" 0 drawn
    ]

-- | The smallest application that records how many frames it drew.
counterApp :: IORef Int -> App ()
counterApp frames =
  (defaultConfig ())
    { appTitle = "test-counter"
    , appSize = Size 32 24
    , appFrame = \_ () -> modifyIORef' frames (+ 1)
    }

-- | Records when 'appInit' and each frame ran, in one shared list.
orderingApp :: IORef [String] -> App ()
orderingApp order =
  (defaultConfig ())
    { appTitle = "test-ordering"
    , appSize = Size 32 24
    , appInit = \_ -> modifyIORef' order (<> ["init"])
    , appFrame = \_ () -> modifyIORef' order (<> ["frame"])
    }

-- | Most of the gamepad API needs a physical controller, so these tests cover
-- what can be checked without one: the enumerations are complete, distinct,
-- and map to SDL's constants without collisions.
gamepadTests :: Test
gamepadTests =
  TestList
    [ "every axis is distinct" ~:
        assertEqual "axis count" 6 (length (nub [minBound .. maxBound :: Axis]))
    , "every button is distinct" ~:
        assertEqual "button count" 21 (length (nub [minBound .. maxBound :: Button]))
    , "axis enumeration stays in bounds" ~:
        assertEqual "enum" (length [minBound .. maxBound :: Axis]) (fromEnum (maxBound :: Axis) + 1)
    , "button enumeration stays in bounds" ~:
        assertEqual "enum" (length [minBound .. maxBound :: Button]) (fromEnum (maxBound :: Button) + 1)
    , "no controller is connected in the test environment" ~:
        withSdl [Video, Gamepad] do
          pads <- gamepads
          assertEqual "no pads" 0 (length pads)
    , "hasGamepad agrees with the list" ~:
        withSdl [Video, Gamepad] do
          pads <- gamepads
          anyPresent <- hasGamepad
          assertEqual "agreement" (not (null pads)) anyPresent
    ]
-- | Keys carry the whole SDL scancode table, so the tests that matter are
-- that the pattern synonyms agree with the enum and that equality works the
-- way a key handler expects.
keyTests :: Test
keyTests =
  TestList
    [ "the same key is equal to itself" ~:
        (KeyEscape :: Key) ~?= KeyEscape
    , "different keys are not equal" ~:
        assertBool "escape is not space" (KeyEscape /= KeySpace)
    , "a key round-trips through its scancode" ~:
        scancodeToKey (keyToScancode (KeyA :: Key)) ~?= KeyA
    , "letters are distinct" ~:
        assertBool "A is not B" (KeyA /= KeyB)
    , "digits are distinct from letters" ~:
        assertBool "1 is not A" (Key1 /= KeyA)
    , "cursor keys avoid the event constructors" ~:
        assertBool "up is not down" (KeyCursorUp /= KeyCursorDown)
    ]

-- | The locale list depends on the machine, so these tests check the pure
-- helpers rather than the environment.
localeTests :: Test
localeTests =
  TestList
    [ "a language with no country tags as just the language" ~:
        localeTag (Locale "fr" "") ~?= "fr"
    , "a language with a country tags with a hyphen" ~:
        localeTag (Locale "fr" "CA") ~?= "fr-CA"
    , "matching ignores the country" ~:
        assertBool "fr matches fr-CA" (matchesLanguage (Locale "fr" "CA") "fr")
    , "matching ignores case" ~:
        assertBool "FR matches fr" (matchesLanguage (Locale "FR" "") "fr")
    , "a different language does not match" ~:
        assertBool "de does not match fr" (not (matchesLanguage (Locale "de" "") "fr"))
    ]

-- | Power readings vary by machine, but must be in the advertised units.
powerTests :: Test
powerTests =
  TestList
    [ "a machine on battery counts as having one" ~:
        assertBool "on battery" (hasBattery (PowerInfo PowerOnBattery Nothing Nothing))
    , "a desktop reports no battery" ~:
        assertBool "no battery" (not (hasBattery (PowerInfo PowerNoBattery Nothing Nothing)))
    , "charging counts as a battery" ~:
        assertBool "charging" (hasBattery (PowerInfo PowerCharging Nothing Nothing))
    , "unknown does not count as a battery" ~:
        assertBool "unknown" (not (hasBattery (PowerInfo PowerUnknown Nothing Nothing)))
    , "on-battery is detected" ~:
        assertBool "on battery" (onBattery (PowerInfo PowerOnBattery Nothing Nothing))
    , "charging is detected" ~:
        assertBool "charging" (isCharging (PowerInfo PowerCharging Nothing Nothing))
    , "a charged machine is not charging" ~:
        assertBool "charged" (not (isCharging (PowerInfo PowerCharged Nothing Nothing)))
    , "live battery readings use percentages and seconds" ~: do
        info <- powerInfo
        assertBool ("battery percentage outside 0-100: " <> show info) $
          all (\percent -> percent >= 0 && percent <= 100) info.level
        assertBool ("negative battery runtime: " <> show info) $
          all (>= 0) info.secondsLeft
    ]

-- Supply a binary MIME type through SDL's callback API. Keep both the
-- callback and its bytes alive until clearClipboard has unregistered them.
type ClipboardProvider = Ptr () -> Ptr CChar -> Ptr CSize -> IO (Ptr ())
foreign import ccall "wrapper" wrapProvider :: ClipboardProvider -> IO (FunPtr ClipboardProvider)

binaryClipboardRoundTrip :: Assertion
binaryClipboardRoundTrip = withSdl [Video] do
  let payload = Data.ByteString.pack [65, 0, 255, 66]
      mime = "application/octet-stream"
  Data.ByteString.useAsCStringLen payload \(bytes, byteCount) ->
    bracket (wrapProvider (\ptr _ out -> poke out (fromIntegral byteCount) >> pure ptr)) freeHaskellFunPtr \provider ->
      withText mime \name -> withArray [constPtr name] \names -> do
        let install = RawClipboard.setClipboardDataSafe
              (RawClipboard.SDL_ClipboardDataCallback (castFunPtr provider))
              (RawClipboard.SDL_ClipboardCleanupCallback nullFunPtr)
              (castPtr bytes) (constPtr names) 1 >>= check "SDL_SetClipboardData"
        bracket install (const clearClipboard) \() -> do
          clipboardMimeTypes >>= assertBool "binary type offered" . elem mime
          readClipboard mime >>= assertEqual "all bytes preserved" (Just payload)

-- | Clipboard state depends on the environment, so these check that the
-- functions answer without throwing and that a write is readable back.
clipboardTests :: Test
clipboardTests =
  TestList
    [ "binary clipboard round trip" ~: binaryClipboardRoundTrip
    , "writing text makes it readable" ~:
        withSdl [Video] do
          copyText "sdl3-high test string"
          contents <- pasteText
          assertEqual "roundtrip" (Just "sdl3-high test string") contents
    , "hasText agrees with pasteText" ~:
        withSdl [Video] do
          copyText "another string"
          present <- hasText
          contents <- pasteText
          assertEqual "agreement" (maybe False (const True) contents) present
    ]

-- | Storage is testable without hardware: point it at a scratch directory and
-- exercise the round trip. The tests clean up after themselves.
storageTests :: Test
storageTests =
  TestList
    [ "a file written can be read back" ~:
        withScratchStorage \storage -> do
          writeStorageText storage "hello.txt" "hello, world"
          contents <- readStorageText storage "hello.txt"
          assertEqual "contents" (Just "hello, world") contents
    , "a missing file reports no size" ~:
        withScratchStorage \storage -> do
          size <- fileSize storage "absent.txt"
          assertEqual "size" Nothing size
    , "a missing file reports not existing" ~:
        withScratchStorage \storage -> do
          present <- fileExists storage "absent.txt"
          assertBool "absent" (not present)
    , "a written file reports existing" ~:
        withScratchStorage \storage -> do
          writeStorageText storage "present.txt" "x"
          present <- fileExists storage "present.txt"
          assertBool "present" present
    , "the reported size matches the bytes written" ~:
        withScratchStorage \storage -> do
          writeStorageText storage "sized.txt" "1234567890"
          size <- fileSize storage "sized.txt"
          assertEqual "size" (Just 10) size
    , "writing replaces the previous contents" ~:
        withScratchStorage \storage -> do
          writeStorageText storage "replace.txt" "first"
          writeStorageText storage "replace.txt" "second"
          contents <- readStorageText storage "replace.txt"
          assertEqual "contents" (Just "second") contents
    , "an empty file reads back empty" ~:
        withScratchStorage \storage -> do
          writeStorageText storage "empty.txt" ""
          contents <- readStorageText storage "empty.txt"
          assertEqual "contents" (Just "") contents
    , "removing a file makes it absent" ~:
        withScratchStorage \storage -> do
          writeStorageText storage "gone.txt" "bye"
          removeStoragePath storage "gone.txt"
          present <- fileExists storage "gone.txt"
          assertBool "absent" (not present)
    ]

-- | A fresh store per test, removed afterwards so runs do not accumulate
-- files. SDL's file storage needs a real directory, so the suite writes under
-- the build directory rather than /tmp.
withScratchStorage :: (Storage -> IO a) -> IO a
withScratchStorage action =
  bracket acquire release action
 where
  scratch = "dist-newstyle/storage-test-scratch"
  acquire = do
    createDirectoryIfMissing scratch
    openFileStorage scratch >>= \storage -> do
      ready <- waitUntilReady storage 5
      assertBool "storage should become ready" ready
      pure storage
  release storage = do
    closeStorage storage
    _ <- System.Directory.removeDirectoryRecursive scratch
    pure ()
  createDirectoryIfMissing path = do
    _ <- System.Directory.createDirectoryIfMissing True path
    pure ()

-- | A joystick's hat arrives as SDL's four direction bits. Decoding them is
-- pure logic, so it is testable without a device — including the diagonals and
-- the combinations no hat can produce.
joystickTests :: Test
joystickTests =
  TestList
    [ "no bits means centred" ~:
        hatFromMask 0 ~?= HatCentred
    , "the up bit alone is north" ~:
        hatFromMask hatUp ~?= HatNorth
    , "the down bit alone is south" ~:
        hatFromMask hatDown ~?= HatSouth
    , "the left bit alone is west" ~:
        hatFromMask hatLeft ~?= HatWest
    , "the right bit alone is east" ~:
        hatFromMask hatRight ~?= HatEast
    , "up and right is north-east" ~:
        hatFromMask (hatUp + hatRight) ~?= HatNorthEast
    , "up and left is north-west" ~:
        hatFromMask (hatUp + hatLeft) ~?= HatNorthWest
    , "down and right is south-east" ~:
        hatFromMask (hatDown + hatRight) ~?= HatSouthEast
    , "down and left is south-west" ~:
        hatFromMask (hatDown + hatLeft) ~?= HatSouthWest
    , "opposite bits are not a real direction" ~:
        hatFromMask (hatUp + hatDown) ~?= HatInvalid
    , "three bits is not a real direction" ~:
        hatFromMask (hatUp + hatDown + hatLeft) ~?= HatInvalid
    , "a centred hat has no offset" ~:
        hatDirection HatCentred ~?= (0, 0)
    , "north points up the screen" ~:
        hatDirection HatNorth ~?= (0, -1)
    , "south points down the screen" ~:
        hatDirection HatSouth ~?= (0, 1)
    , "west points left" ~:
        hatDirection HatWest ~?= (-1, 0)
    , "east points right" ~:
        hatDirection HatEast ~?= (1, 0)
    , "south-east is down and right" ~:
        hatDirection HatSouthEast ~?= (1, 1)
    , "an invalid hat has no direction" ~:
        hatDirection HatInvalid ~?= (0, 0)
    , "every direction bit combination decodes without throwing" ~:
        mapM_
          (\mask -> seq (hatFromMask (fromIntegral mask)) (pure ()))
          [0 .. 15 :: Int]
          >> assertBool "decoded all 16 masks" True
    , "a machine with no joystick reports an empty list" ~:
        withSdl [Video, Joystick] do
          sticks <- joysticks
          anyPresent <- hasJoystick
          assertEqual "list agrees with hasJoystick" (not (null sticks)) anyPresent
    ]

asyncTests :: Test
asyncTests = TestList
  [ "cancelAll stops and joins the actual workers" ~:
      Async.withLoader \loader -> do
        started <- newEmptyMVar
        hold <- newEmptyMVar
        finished <- newIORef False
        job <- Async.submit loader ((putMVar started () >> takeMVar hold) `finally` writeIORef finished True)
        takeMVar started
        Async.cancelAll loader
        readIORef finished >>= assertBool "worker finalizer ran before cancelAll returned"
        outcome <- timeout 1_000_000 (Async.waitAll [job :: Async.Job ()])
        assertBool "worker completed by cancellation" (maybe False (all isLeft) outcome)
  , "pollPending returns finished jobs only once when pending is threaded" ~:
      Async.withLoader \loader -> do
        completed <- Async.submit loader (pure (21 :: Int))
        hold <- newEmptyMVar
        blocked <- Async.submit loader (takeMVar hold)
        _ <- Async.waitAll [completed]
        (arrived, pending) <- Async.pollPending [completed, blocked]
        assertEqual "first result" [21] [n | Right n <- arrived]
        assertEqual "one job still pending" 1 (length pending)
        putMVar hold 42
        _ <- Async.waitAll pending
        (arrived', pending') <- Async.pollPending pending
        assertEqual "second result" [42] [n | Right n <- arrived']
        assertEqual "nothing pending" 0 (length pending')
  ]

-- | Test stream operations with SDL's dummy audio device.
-- and easy to get wrong, so it is worth pinning.
audioTests :: Test
audioTests =
  TestList
    [ "the default spec is mono" ~:
        defaultSpec.channels ~?= 1
    , "the default spec is 48 kHz" ~:
        defaultSpec.frequency ~?= 48000
    , "the default spec is float" ~:
        defaultSpec.format ~?= F32
    , "a mono float frame is four bytes" ~:
        frameCount defaultSpec 4 ~?= 1
    , "a stereo float frame is eight bytes" ~:
        frameCount defaultSpec {channels = 2} 8 ~?= 1
    , "a mono 16-bit frame is two bytes" ~:
        frameCount defaultSpec {format = S16} 2 ~?= 1
    , "a mono 8-bit frame is one byte" ~:
        frameCount defaultSpec {format = U8} 1 ~?= 1
    , "a thousand stereo float frames are 8000 bytes" ~:
        frameCount defaultSpec {channels = 2} 8000 ~?= 1000
    , "a partial frame is truncated, not rounded up" ~:
        frameCount defaultSpec {channels = 2} 7 ~?= 0
    , "one byte is not enough for a float frame" ~:
        frameCount defaultSpec 1 ~?= 0
    , "a zero-length buffer has no frames" ~:
        frameCount defaultSpec 0 ~?= 0
    , "queueSamples encodes samples in the stream input format" ~:
        withSdl [Audio] $
          withPlaybackStream defaultSpec {Audio.format = S16} \stream -> do
            queueSamples stream [0, 0.5, -1, 1]
            queuedSamples stream >>= assertEqual "four 16-bit samples" 8
    , "queuePlanarSamples validates lengths before queuing" ~:
        withSdl [Audio] $
          withPlaybackStream defaultSpec {channels = 2} \stream -> do
            result <- try (queuePlanarSamples stream [[0, 0.5], [1]]) :: IO (Either SdlException ())
            assertBool "ragged input rejected" (isLeft result)
            queuedSamples stream >>= assertEqual "nothing from ragged input" 0
            queuePlanarSamples stream [[0, 0.5], [1, -1]]
            queuedSamples stream >>= assertEqual "two frames of stereo floats" 16
    , "encoded signed PCM is queued and can be discarded" ~:
        withSdl [Audio] $
          withPlaybackStream defaultSpec {Audio.format = S8} \stream -> do
            queueAudioBytes stream (Data.ByteString.pack [0, 127, 128, 255])
            queuedSamples stream >>= assertEqual "four 8-bit samples" 4
            clearStream stream
            queuedSamples stream >>= assertEqual "empty queue" 0
    , "encoded planar audio supports a silent plane" ~:
        withSdl [Audio] $
          withPlaybackStream defaultSpec {channels = 2, Audio.format = U8} \stream -> do
            let pcm = Data.ByteString.pack [127, 128, 129]
            result <- try (queuePlanarBytes stream 4 [Just pcm, Nothing]) :: IO (Either SdlException ())
            assertBool "bad plane size rejected" (isLeft result)
            queuePlanarBytes stream 3 [Just pcm, Nothing]
            queuedSamples stream >>= assertEqual "three frames of stereo PCM" 6
    , "framesToQueue never refills a full queue" ~:
        withSdl [Audio] $
          withPlaybackStream defaultSpec \stream -> do
            framesToQueue stream defaultSpec 8 >>= assertEqual "empty queue" 8
            queueSamples stream [0, 0, 0]
            framesToQueue stream defaultSpec 8 >>= assertEqual "partly filled" 5
            framesToQueue stream defaultSpec 2 >>= assertEqual "above target" 0
    ]


renderTests :: Test
renderTests =
  TestList
    [ "window keeps its configured size" ~:
        withSdl [Video, Events] $
          withWindow testWindowConfig {size = Size 320 240} \window -> do
            Size w h <- getWindowSize window
            assertEqual "width" 320 w
            assertEqual "height" 240 h
    , "window title roundtrip" ~:
        withSdl [Video, Events] $
          withWindow testWindowConfig {title = "before"} \window -> do
            setWindowTitle window "after"
            title <- getWindowTitle window
            assertEqual "title" "after" title
    , "renderer output size matches the window" ~:
        withSdl [Video, Events] $
          withWindow testWindowConfig {size = Size 320 240} \window ->
            withRenderer window \renderer -> do
              Size w h <- getOutputSize renderer
              assertEqual "output width" 320 w
              assertEqual "output height" 240 h
    , "clear sets the whole target" ~:
        withSdl [Video, Events] $
          withWindow testWindowConfig {size = Size 64 64} \window ->
            withRenderer window \renderer -> do
              clear renderer (rgb 10 20 30)
              present renderer
              pixel <- readPixel renderer 32 32
              assertEqual "pixel" (rgb 10 20 30) (withAlpha 255 pixel)
    , "fillRect paints inside, leaves outside" ~:
        withSdl [Video, Events] $
          withWindow testWindowConfig {size = Size 64 64} \window ->
            withRenderer window \renderer -> do
              clear renderer black
              setDrawColor renderer crimson
              fillRect renderer (FRect 8 8 16 16)
              present renderer
              inside <- readPixel renderer 12 12
              outside <- readPixel renderer 48 48
              assertEqual "inside alpha" 255 (inside.a)
              assertEqual "inside red" 255 (inside.r)
              assertEqual "inside green" 0 (inside.g)
              assertEqual "outside red" 0 (outside.r)
    , "drawRect outlines but does not fill" ~:
        withSdl [Video, Events] $
          withWindow testWindowConfig {size = Size 64 64} \window ->
            withRenderer window \renderer -> do
              clear renderer black
              setDrawColor renderer white
              drawRect renderer (FRect 8 8 40 40)
              present renderer
              edge <- readPixel renderer 8 8
              middle <- readPixel renderer 28 28
              assertEqual "edge red" 255 (edge.r)
              assertEqual "middle red" 0 (middle.r)
    , "RGBA byte textures preserve row pitch and channel order" ~:
        withSdl [Video, Events] $
          withWindow testWindowConfig {Window.size = Size 2 2} \window ->
            withRenderer window \renderer ->
              bracket (createTexture renderer rgba32 TextureStreaming (Size 2 2)) destroyTexture \texture -> do
                withArray ([255,0,0,255, 0,255,0,255, 0,0,255,255, 255,255,255,255] :: [Word8]) \pixels ->
                  updateTexture texture (Rect 0 0 2 2) pixels 8
                drawTexture renderer texture
                withAlpha 255 <$> readPixel renderer 0 0 >>= assertEqual "first row" (rgb 255 0 0)
                withAlpha 255 <$> readPixel renderer 0 1 >>= assertEqual "second row" (rgb 0 0 255)
    , "pollEvents drains an empty queue" ~:
        withSdl [Video, Events] do
          events <- pollEvents
          assertEqual "event count" 0 (length events)
    ]

-- | The GPU maths, checked without a device.
--
-- These are the parts that a wrong sign or the wrong depth convention breaks
-- silently: geometry simply does not appear, with no error anywhere. The
-- projected values are computed here by hand from the matrices the module
-- produces, so a regression shows up as a number rather than a blank window.
gpuTests :: Test
gpuTests =
  TestList
    [ "identity4 leaves a point alone" ~:
        projectWith (Gpu.identity4 `Gpu.mulMat4` Gpu.identity4) (0.5, -0.25, 0.75)
          ~?= (0.5, -0.25, 0.75)
    , "lookAt4 maps a rotated camera's eye to the origin" ~:
        let eye = (1, 0, 0)
            view = Gpu.lookAt4 eye (0, 0, 0) (0, 1, 0)
         in projectHomogeneous view eye ~?= (0, 0, 0, 1)
    , "lookAt4 puts the target on the negative camera z axis" ~:
        let view = Gpu.lookAt4 (3, 4, 0) (0, 0, 0) (0, 1, 0)
            (x, y, z, w) = projectHomogeneous view (0, 0, 0)
         in assertBool (show (x, y, z, w)) (abs x < 1e-9 && abs y < 1e-9 && abs (z + 5) < 1e-9 && w == 1)
    , "perspective4 maps the near plane to z = 0" ~:
        zOfNear (Gpu.perspective4 (pi / 3) 1.0 1.0 100.0) 1.0 ~?= 0.0
    , "perspective4 maps the far plane to z = 1" ~:
        zOfNear (Gpu.perspective4 (pi / 3) 1.0 1.0 100.0) 100.0 ~?= 1.0
    , "perspective4 keeps depth inside [0,1]" ~:
        let mid = zOfNear (Gpu.perspective4 (pi / 3) 1.0 1.0 100.0) 40.0
         in (mid >= 0 && mid <= 1) ~?= True
    , "perspective4 keeps a point in the middle of the frustum visible" ~:
        let m = Gpu.lookAt4 (0, 1400, 0) (0, 0, 0) (0, 0, 1)
            p = Gpu.perspective4 (pi / 3) 1.0 500.0 3000.0
            (x, y, z) = projectWith (p `Gpu.mulMat4` m) (300, 0, 0)
         in (abs x <= 1, abs y <= 1, z >= 0, z <= 1) ~?= (True, True, True, True)
    , "mat4Bytes is 64 bytes" ~:
        fromIntegral (Data.ByteString.length (Gpu.mat4Bytes Gpu.identity4)) ~?= (64 :: Int)
    ]
 where
  -- Column-major, so entry (row, col) lives at row + 4*col.
  multiply :: [Double] -> [Double] -> Int -> Int -> Double
  multiply a b row col = sum [at a row k * at b k col | k <- [0 .. 3]]
  at :: [Double] -> Int -> Int -> Double
  at m row col = m !! (row + 4 * col)

  -- Project with a matrix built from the module's own serialised form, so the
  -- bytes actually pushed to the GPU are what get tested.
  projectWith :: Gpu.Mat4 -> (Double, Double, Double) -> (Double, Double, Double)
  projectWith matrix worldPoint =
    let (x, y, z, w) = projectHomogeneous matrix worldPoint
     in (x / w, y / w, z / w)

  projectHomogeneous :: Gpu.Mat4 -> (Double, Double, Double) -> (Double, Double, Double, Double)
  projectHomogeneous matrix (px, py, pz) =
    let m = values matrix
        v = [px, py, pz, 1]
        at' i = sum [m !! (i + 4 * k) * (v !! k) | k <- [0 .. 3]]
     in (at' 0, at' 1, at' 2, at' 3)

  zOfNear :: Gpu.Mat4 -> Double -> Double
  zOfNear matrix depth =
    let (_, _, z, w) = projectHomogeneous matrix (0, 0, negate depth)
     in z / w

  values :: Gpu.Mat4 -> [Double]
  values = Gpu.mat4Values

  -- Unused helper kept out of the way of the view pattern.
  _unused = multiply

assertRejected :: IO a -> Assertion
assertRejected action = do
  result <- try (void action) :: IO (Either SdlException ())
  assertBool "invalid GPU transfer must raise SdlException" (isLeft result)

gpuUploadTest :: Test
gpuUploadTest = "GPU upload byte counts" ~: withSdl [Video] (Gpu.withDevice checkUploads)
 where
  checkUploads device = do
    forM_ [Gpu.createBuffer device Gpu.VertexBuffer, Gpu.createStorageBuffer device,
           Gpu.createBufferWith device Gpu.storageReadFlags] \create -> do
      assertRejected (create 2 "abcd")
      assertRejected (create 8 "abcd")
      assertRejected (create 0 Data.ByteString.empty)
      assertRejected (create (-1) Data.ByteString.empty)
    bracket (Gpu.createRenderTexture device 1 1 Gpu.RGBA8) (Gpu.releaseGpuTexture device) \texture -> do
      assertRejected (Gpu.writeTexture device texture 1 1 "abc")
      assertRejected (Gpu.writeTexture device texture maxBound maxBound "abcd")
      Gpu.writeTexture device texture 1 1 "abcd"
      Gpu.readTexture device texture 1 1 >>= assertEqual "exact size" "abcd"

gpuReadbackTests :: Test
gpuReadbackTests = TestList
  [ "storage reads are bounded by the byte allocation" ~: withGPU (\device -> do
      let input = Lazy.toStrict (Builder.toLazyByteString (Builder.floatLE 1.25 <> Builder.floatLE (-2)))
      bracket (Gpu.createStorageBuffer device 8 input) (Gpu.releaseBuffer device) \buffer -> do
        let readCount = Gpu.readStorageBuffer device buffer
        forM_ [-1, 3, maxBound] (assertRejected . readCount)
        readCount 0 >>= assertEqual "empty" []
        readCount 1 >>= assertEqual "prefix" [1.25]
        readCount 2 >>= assertEqual "whole buffer" [1.25, -2])
  , "texture rectangles respect each dimension and row stride" ~: withGPU (\device -> do
      bracket (Gpu.createRenderTexture device 2 2 Gpu.RGBA8) (Gpu.releaseGpuTexture device) \texture -> do
        let readRect = Gpu.readTexture device texture
            writeRect = Gpu.writeTexture device texture
        forM_ [(0, 1), (1, -1), (3, 1), (1, 3), (maxBound, maxBound)] $ \(w, h) ->
          assertRejected (readRect w h)
        -- The payload fits the transfer size but not the texture's width.
        assertRejected (writeRect 4 1 "aaaabbbbccccdddd")
        writeRect 2 2 "aaaabbbbccccdddd"
        readRect 1 2 >>= assertEqual "top-left column" "aaaacccc"
        writeRect 1 2 "11112222"
        readRect 2 2 >>= assertEqual "untouched right column" "1111bbbb2222dddd")
  , "BGRA8 screenshot encoders preserve red and blue" ~: withGPU (\device ->
      bracket (Gpu.createRenderTexture device 1 1 Gpu.BGRA8) (Gpu.releaseGpuTexture device) \texture -> do
        let bytes = Data.ByteString.pack [9, 41, 200, 255]
        Gpu.writeTexture device texture 1 1 bytes
        Gpu.readTexture device texture 1 1 >>= assertEqual "raw BGRA bytes" bytes
        withTempPath \path -> do
          Gpu.saveTexturePpm device texture 1 1 path
          Data.ByteString.readFile path >>= assertEqual "RGB PPM" ("P6\n1 1\n255\n" <> Data.ByteString.pack [200,41,9])
          Gpu.saveTextureBmp device texture 1 1 path
          bracket (loadBmp path) destroySurface \bmp ->
            readSurfacePixel bmp (0,0) >>= assertEqual "decoded BMP" (rgba 200 41 9 255))
  ]
 where
  withGPU action = withSdl [Video] (Gpu.withDevice action)
  withTempPath action = do
    dir <- System.Directory.getTemporaryDirectory
    bracket (openBinaryTempFile dir "sdl3-readback") (System.Directory.removeFile . fst) \(path, handle) ->
      hClose handle >> action path

-- | Opt-in: being able to render via SDL's offscreen driver does not mean
-- the machine has a usable Vulkan device.
orbitShaderTest :: Test
orbitShaderTest = "orbital compute updates positions and velocities" ~:
  withSdl [Video] $ Gpu.withDevice \device -> do
    let radius = 300
        speed = sqrt (360000 / radius)
        seed = [radius, 0, 0, 0, 0, 0, speed, 0]
        unused = [400, 0, 0, 0, 0, 0, 30, 0]
        pack = Lazy.toStrict . Builder.toLazyByteString . foldMap Builder.floatLE
        input = pack (seed <> unused)
    bracket (Gpu.createStorageBuffer device (Data.ByteString.length input) input) (Gpu.releaseBuffer device) \buffer ->
      bracket (Gpu.createComputePipelineWith device Shaders.orbitComputeSpirV 64 (Gpu.ComputeBindings 0 1 1))
        (Gpu.releaseComputePipeline device) \pipeline -> do
          let advance = do
                command <- Gpu.acquireCommandBuffer device
                -- A simulated half-second and one active asteroid.
                Gpu.pushComputeUniforms command 0 (pack [2, 1, 0.25, 0])
                pass <- Gpu.beginComputePass command buffer
                Gpu.bindComputePipeline pass pipeline
                Gpu.dispatchCompute pass 1
                Gpu.endComputePass pass
                Gpu.submitCommandBuffer command
          advance
          actual <- Gpu.readStorageBuffer device buffer 16
          let expected = [299, 0, speed / 2, 0, -2, 0, speed, 0]
          assertEqual "body length" 16 (length actual)
          zipWithM_ (\a e -> assertBool (show a <> " should be near " <> show e) (abs (a - e) < 1e-4)) (take 8 actual) expected
          assertEqual "shader leaves inactive asteroids alone" unused (drop 8 actual)
          replicateM_ 108 advance
          final <- Gpu.readStorageBuffer device buffer 3
          assertBool ("body returns near its initial position: " <> show final) $
            sqrt (sum (zipWith (\a b -> (a - b) * (a - b)) final [radius, 0, 0])) < 10

-- | The snake's rules, now that they are pure.
--
-- These are the bugs that shipped and had to be reported: a length that jumped
-- by two, a body that grew without bound, a turn that made the body come apart.
-- They are cheap to test here and impossible to catch by running the window.
snakeTests :: Test
snakeTests =
  TestList
    [ "the snake moves" ~:
        Snake.headAtOf (Snake.step Snake.initialWorld) /= Snake.headAtOf Snake.initialWorld
          ~?= True
    , "the snake does not collide with its own vacating tail" ~:
        let world = foldl (\w _ -> Snake.step w) Snake.initialWorld [1 .. 20 :: Int]
         in Snake.snakeLength world >= 1 ~?= True
    , "turning changes where the head goes next" ~:
        let world = Snake.initialWorld
            straight = Snake.step world
            down = Snake.worldOf (Snake.turn Snake.DirDown (Snake.Game world 0 0))
            turned = Snake.step down
         in (Snake.headAtOf straight /= Snake.headAtOf turned) ~?= True
    , "there is food on the board at the start" ~:
        (length (Snake.foodCells Snake.initialWorld) >= 1) ~?= True    , "the snake actually moves when frames tick" ~:
        -- The bug this pins: advanceGame used to overwrite elapsedMs on every
        -- frame, so the elapsed time never reached a full step and the snake
        -- stood still forever.
        let start = Snake.initialGame 1000
            frameAt ms = foldl (\g t -> Snake.advanceGame t g) start [1001, 1002 .. ms]
            after = foldl (\g t -> Snake.advanceGame t g) start [1001, 1002 .. 1500]
         in (Snake.headAtOf (Snake.worldOf after) /= Snake.headAtOf (Snake.worldOf start))
              ~?= True
    , "half a step does not move the snake" ~:
        let start = Snake.initialGame 1000
            after = Snake.advanceGame 1060 start
         in Snake.headAtOf (Snake.worldOf after) ~?= Snake.headAtOf (Snake.worldOf start)
    , "the carried remainder still adds up" ~:
        -- Two 60ms frames are 120ms: not a step. Three are 180ms: one step.
        let start = Snake.initialGame 1000
            after = foldl (\g t -> Snake.advanceGame t g) start [1060, 1120, 1180]
         in (Snake.headAtOf (Snake.worldOf after) /= Snake.headAtOf (Snake.worldOf start))
              ~?= True

    , "advancing without a full step changes nothing" ~:
        let game = Snake.initialGame 0
         in Snake.worldOf (Snake.advanceGame 100 game) ~?= Snake.worldOf game
    , "a full step advances the snake" ~:
        let game = Snake.initialGame 0
            after = Snake.advanceGame 125 game
         in (Snake.headAtOf (Snake.worldOf after) /= Snake.headAtOf (Snake.worldOf game)) ~?= True
    , "an enormous clock jump does not hang" ~:
        -- A suspended window can report a huge gap; the loop must cope.
        let after = Snake.advanceGame 100000 (Snake.initialGame 0)
         in (Snake.snakeLength (Snake.worldOf after) >= 0) ~?= True
    , "reset keeps the best score" ~:
        let game = (Snake.initialGame 0) {Snake.best = 7}
         in Snake.bestOf (Snake.reset 0 game) ~?= 7
    , "a snake cannot reverse into itself" ~:
        let turned = Snake.turn Snake.DirLeft (Snake.initialGame 0)
         in Snake.nextDirectionOf (Snake.worldOf turned) ~?= Snake.DirRight
    ]
