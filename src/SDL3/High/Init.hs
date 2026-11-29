-- | Library initialisation and app metadata.
--
-- SDL subsystems are reference counted. 'withSdl' brackets a whole session:
-- it initialises the requested subsystems and always calls 'quit' on the way
-- out, even when the body throws. Prefer it to manual 'initSubsystems'.
module SDL3.High.Init
  ( -- * Sessions
    withSdl
  , withSubsystem

    -- * Subsystems
  , Subsystem (..)
  , initSubsystems
  , quit
  , wasInit

    -- * Metadata
  , AppMetadata (..)
  , setAppMetadata
  , setMainReady

    -- * Version
  , getVersion
  , Version (..)
  , versionText
  ) where

import Control.Exception (bracket, bracket_, finally)
import Data.Bits ((.|.))
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Version (Version (..))
import Prelude hiding (init, quit)

import SDL3.High.Internal (check, check_, constPtr, withText3)
import SDL3.Sys.Init qualified as SDL
import SDL3.Sys.Main qualified as SDL.Main
import SDL3.Sys.Version qualified as SDL

-- | Subsystems that can be brought up by 'withSdl'.
data Subsystem
  = Audio
  | Video
  | Joystick
  | Haptic
  | Gamepad
  | Events
  | Sensor
  | Camera
  deriving stock (Eq, Ord, Show, Enum, Bounded)

-- | The bit SDL uses for a subsystem.
subsystemBits :: Subsystem -> SDL.SDL_InitFlags
subsystemBits nothing = case nothing of
  Audio -> SDL.SDL_INIT_AUDIO
  Video -> SDL.SDL_INIT_VIDEO
  Joystick -> SDL.SDL_INIT_JOYSTICK
  Haptic -> SDL.SDL_INIT_HAPTIC
  Gamepad -> SDL.SDL_INIT_GAMEPAD
  Events -> SDL.SDL_INIT_EVENTS
  Sensor -> SDL.SDL_INIT_SENSOR
  Camera -> SDL.SDL_INIT_CAMERA

-- | Fold a list of subsystems into one bitmask.
subsystemMask :: [Subsystem] -> SDL.SDL_InitFlags
subsystemMask = foldr ((.|.) . subsystemBits) 0

-- | Bring up the listed subsystems, or throw an 'SDL3.High.Internal.SdlException'.
initSubsystems :: [Subsystem] -> IO ()
initSubsystems subsystems =
  SDL.initSafe (subsystemMask subsystems) >>= check "SDL_Init"

-- | Run an action with the given subsystems initialised, tearing them down
-- afterwards whether or not the action throws.
--
-- > main = withSdl [Video, Events] do
-- >   ...
withSdl :: [Subsystem] -> IO a -> IO a
withSdl subsystems = bracket_ (initSubsystems subsystems) quit

-- | Add one subsystem for the duration of a callback. Its reference count is
-- decremented afterwards, so this nests safely inside 'withSdl'.
withSubsystem :: Subsystem -> IO a -> IO a
withSubsystem subsystem act =
  bracket
    (SDL.initSubSystemSafe (subsystemBits subsystem) >>= check "SDL_InitSubSystem")
    (const (SDL.quitSubSystemSafe (subsystemBits subsystem)))
    (const act)

-- | Shut every subsystem down. Safe to call from an exception handler.
quit :: IO ()
quit = SDL.quitSafe

-- | Ask whether every given subsystem is already running.
wasInit :: [Subsystem] -> IO Bool
wasInit subsystems = (/= 0) <$> SDL.wasInitSafe (subsystemMask subsystems)

-- | Application identity the OS shows (About box, audio mixer label, …).
data AppMetadata = AppMetadata
  { appName :: Text
  , appVersion :: Text
  , appIdentifier :: Text
  }
  deriving stock (Eq, Show)

-- | Register app metadata. Call before 'withSdl' to have an effect.
setAppMetadata :: AppMetadata -> IO ()
setAppMetadata meta =
  withText3 (appName meta) (appVersion meta) (appIdentifier meta) \name version ident ->
    SDL.setAppMetadataSafe (constPtr name) (constPtr version) (constPtr ident)
      >>= check "SDL_SetAppMetadata"

-- | Required on Windows when GHC supplies the entry point rather than
-- @SDL_main@.
setMainReady :: IO ()
setMainReady = SDL.Main.setMainReadySafe

-- | Numeric version of the SDL library actually linked.
getVersion :: IO Version
getVersion = do
  raw <- SDL.getVersion
  let (major, rest) = fromIntegral raw `divMod` (1_000_000 :: Int)
      (minor, patch) = rest `divMod` 1_000
  pure (Version [major, minor, patch] [])

-- | Render a version the way SDL reports it, e.g. @3.4.20@.
versionText :: Version -> Text
versionText = Text.pack . show
