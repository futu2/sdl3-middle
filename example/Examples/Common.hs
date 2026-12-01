-- | Shared scaffolding for the ported SDL3 examples.
--
-- Each module in this tree mirrors one program from SDL's own @examples/@
-- directory. Those use the @SDL_AppInit@ / @SDL_AppEvent@ / @SDL_AppIterate@ /
-- @SDL_AppQuit@ callback protocol, which "SDL3.Middle.App" already expresses as
-- a value. This module adds only what is specific to mirroring the C
-- originals: an 'Example' that can be listed and run by name, plus the small
-- helpers the C examples share.
--
-- The examples keep the C original's structure — a state value threaded
-- through an event handler and a frame callback — so that a reader can compare
-- the two side by side.
module Examples.Common
  ( -- * Examples
    Example (..)

    -- * Building an example
  , mkExample
  , mkExampleWith
  , mkExampleIn
  , mkExampleM
  , mkExampleMIn

    -- * Re-exported from the library
  , AppEnv (..)
  , Env
  , isQuitEvent

    -- * Helpers the C examples share
  , assetPath
  , loadExampleTexture
  , sampleTexture
  , rgbF
  , oscillatingScale
  , randInt
  , randFloat
  ) where

import Data.Int (Int32)
import Foreign.C.Types (CFloat (..))
import Data.List (nub)
import Data.Text (Text)
import Data.Word (Word64)
import Control.Exception (bracket)
import Paths_sdl3_middle (getDataFileName)

import SDL3.Middle
import SDL3.Middle.App.Types (putState)

-- | The C originals call their per-example context whatever they like; the
-- examples here use one name for it, so the modules read uniformly.
type Env = AppEnv

-- | An example that can be listed and run by name.
--
-- The per-frame state is hidden inside 'run', so examples with different
-- state types live in one list.
data Example = Example
  { title :: Text
  , size :: Size
  , -- | The SDL subsystems this example needs.
    subsystems :: [Subsystem]
  , run :: IO ()
  , runForFrames :: Int -> IO ()
  }

-- | Build an 'Example' from the same three callbacks the C originals use.
--
-- Neither callback changes the state: the clock drives the animation, as it
-- does in most of the C originals.
mkExample
  :: Text
  -- ^ window title, matching SDL's @examples/...@ path
  -> Size
  -> (AppEnv -> IO state)
  -- ^ @SDL_AppInit@
  -> (AppEnv -> state -> Event -> IO ())
  -- ^ @SDL_AppEvent@
  -> (AppEnv -> state -> IO ())
  -- ^ @SDL_AppIterate@
  -> Example
mkExample exampleTitle logicalSize onInit onEvent onFrame =
  build
    [Video, Events]
    exampleTitle
    logicalSize
    onInit
    (\env state event -> onEvent env state event >> pure state)
    (\env state -> onFrame env state >> pure state)

-- | Like 'mkExample', but the frame callback may also advance the state.
--
-- The C originals mutate file-scope statics from @SDL_AppIterate@; examples
-- that move their objects by a per-frame delta need the same thing, so the
-- state is held in a reference the loop threads through both callbacks.
mkExampleWith
  :: Text
  -> Size
  -> (AppEnv -> IO state)
  -> (AppEnv -> state -> Event -> IO state)
  -> (AppEnv -> state -> IO state)
  -> Example
mkExampleWith = build [Video, Events]

-- | Like 'mkExample', but request additional SDL subsystems.
--
-- Input examples need 'Gamepad' or 'Joystick' before SDL will report devices.
mkExampleIn
  :: [Subsystem]
  -> Text
  -> Size
  -> (AppEnv -> IO state)
  -> (AppEnv -> state -> Event -> IO state)
  -> (AppEnv -> state -> IO state)
  -> Example
mkExampleIn extraSubsystems title_ size_ onInit_ onEvent_ onFrame_ =
  build extraSubsystems title_ size_ onInit_ onEvent_ onFrame_

-- | The shared implementation: hand the callbacks straight to 'runApp'.
build
  :: [Subsystem]
  -> Text
  -> Size
  -> (AppEnv -> IO state)
  -> (AppEnv -> state -> Event -> IO state)
  -> (AppEnv -> state -> IO state)
  -> Example
build requested exampleTitle logicalSize onInit onEvent onFrame =
  fromApp App
    { appTitle = exampleTitle
    , appSize = logicalSize
    , appResizable = True
    , appInit = onInit
    , appEvent = onEvent
    , appFrame = onFrame
    , appSubsystems = requested
    , appFrameRate = atMost 60
    , appDuration = Nothing
    }

fromApp :: App state -> Example
fromApp app = Example
  { title = app.appTitle
  , size = app.appSize
  , subsystems = nub ([Video, Events] <> app.appSubsystems)
  , run = runApp app
  , runForFrames = \count -> runAppForFrames count app
  }

-- | A float colour from 0-255 components.
rgbF :: Int -> Int -> Int -> FColor
rgbF r g b = toFColor (rgb (fromIntegral r) (fromIntegral g) (fromIntegral b))

-- | The scale factor the C examples compute for a "grow and shrink over a few
-- seconds" animation.
--
-- Returns a value in @[-1, 1]@ that ramps up over one second and back down
-- over the next, repeating every two seconds.
oscillatingScale :: Word64 -> Float
oscillatingScale ms =
  (fromIntegral ((fromIntegral (ms `mod` 1000) :: Int) - 500) / 500) * direction
 where
  direction = if ms `mod` 2000 >= 1000 then 1 else -1

-- | Locate an asset both in a source checkout and when installed by Cabal.
assetPath :: FilePath -> IO FilePath
assetPath name = getDataFileName ("example/assets/" <> name)

loadExampleTexture :: Renderer -> FilePath -> IO Texture
loadExampleTexture renderer name =
  bracket (assetPath name >>= loadPng) destroySurface
    (createTextureFromSurface renderer . surfaceHandle)

sampleTexture :: Renderer -> IO Texture
sampleTexture renderer = loadExampleTexture renderer "sample.png"

-- | Build an example whose callbacks run in 'AppM'.
--
-- This is the preferred form for anything with more than a token of state: the
-- callbacks read the environment and the state as effects instead of taking
-- them as arguments.
mkExampleM
  :: Text
  -> Size
  -> AppM state state
  -- ^ Produce the initial state.
  -> (Event -> AppM state ())
  -- ^ Handle one event.
  -> AppM state ()
  -- ^ Draw one frame.
  -> Example
mkExampleM = mkExampleMIn []

-- | 'mkExampleM' for an example that needs subsystems beyond video and events.
mkExampleMIn
  :: [Subsystem]
  -> Text
  -> Size
  -> AppM state state
  -> (Event -> AppM state ())
  -> AppM state ()
  -> Example
mkExampleMIn extraSubsystems exampleTitle logicalSize onInit onEvent onFrame =
  fromApp (withAppMCallbacks description (putState =<< onInit) onEvent onFrame)
 where
  description = (defaultConfig (error "mkExampleM: state not yet initialised"))
    { appTitle = exampleTitle
    , appSize = logicalSize
    , appSubsystems = extraSubsystems
    }

-- Use SDL's RNG for the examples whose C versions use it.
foreign import ccall unsafe "SDL_rand" randInt :: Int32 -> IO Int32
foreign import ccall unsafe "SDL_randf" sdlRandFloat :: IO CFloat

randFloat :: IO Float
randFloat = realToFrac <$> sdlRandFloat
