-- | Raw joysticks: buttons, axes and hats by number.
--
-- This is the layer under "SDL3.Middle.Gamepad". A joystick is whatever the OS
-- reports: /n/ buttons, /m/ axes and some number of hats, with no promise that
-- button 2 means the same thing on two devices. That is a nuisance for a
-- typical game — which is what the gamepad layer is for — but it is exactly
-- what you want when the device is not a gamepad:
--
-- * a flight stick with twenty buttons and four axes,
-- * a racing wheel, a throttle quadrant, a drum kit,
-- * a custom controller,
-- * the button-binding screen of a game, which has to name whatever the user
--   actually pressed rather than pretend it is a "south face button".
--
-- Nothing here assumes a layout, so every reading is addressed by index and
-- the device tells you how many indices exist:
--
-- > withJoystick ident \stick -> do
-- >   axes <- joystickAxes stick
-- >   buttons <- joystickButtons stick
-- >   value <- getAxisAt stick 0
-- >   held <- getButtonAt stick 3
--
-- A joystick and a gamepad are two views of the same open device: if SDL has a
-- mapping for it, 'SDL3.Middle.Gamepad' can address the same controller by role.
module SDL3.Middle.Joystick
  ( -- * Types
    Joystick
  , JoystickId (..)

    -- * Discovery
  , joysticks
  , hasJoystick

    -- * Opening and closing
  , withJoystick
  , openJoystick
  , closeJoystick

    -- * Identity
  , joystickName
  , joystickType
  , JoystickType (..)
  , joystickVendor
  , joystickProduct
  , connectionState
  , ConnectionState (..)

    -- * Shape
  , joystickAxes
  , joystickButtons
  , joystickHats

    -- * Reading state
  , updateJoysticks
  , getAxisAt
  , getButtonAt
  , getHatAt

    -- * Hats
  , Hat (..)
  , hatUp
  , hatDown
  , hatLeft
  , hatRight
  , hatDirection
  , hatFromMask

    -- * Escape hatch
  , JoystickHandle
  , joystickHandle
  ) where

import Control.Exception (bracket)
import Data.Text (Text)
import Data.Word (Word8)
import Foreign.Marshal.Alloc (alloca)
import Foreign.Marshal.Array (peekArray)
import Foreign.Ptr (Ptr, nullPtr)
import Foreign.Storable (peek)

import SDL3.Middle.Internal (checkPtr, peekTextConst)
import SDL3.Sys.Joystick qualified as SDL

-- | The raw SDL joystick type, for calls this module does not wrap.
type JoystickHandle = Ptr SDL.SDL_Joystick

-- | A joystick that SDL has open.
newtype Joystick = Joystick JoystickHandle

-- | The raw SDL joystick pointer, for calls this module does not wrap.
joystickHandle :: Joystick -> JoystickHandle
joystickHandle (Joystick ptr) = ptr

instance Show Joystick where
  show (Joystick ptr) = "Joystick " <> show ptr

-- | A joystick's identity, stable while it stays connected.
newtype JoystickId = JoystickId SDL.SDL_JoystickID
  deriving stock (Eq, Ord, Show)

-- | Every connected joystick, by identity.
--
-- This includes gamepads: SDL presents each gamepad as a joystick too, because
-- the gamepad layer is a mapping on top.
joysticks :: IO [JoystickId]
joysticks =
  alloca \countPtr -> do
    ptr <- SDL.getJoysticksSafe countPtr
    if ptr == nullPtr
      then pure []
      else do
        count <- peek countPtr
        map JoystickId <$> peekArray (max 0 (fromIntegral count)) ptr

-- | Is any joystick connected?
hasJoystick :: IO Bool
hasJoystick = SDL.hasJoystickSafe

-- | Open a joystick and close it when the callback returns.
withJoystick :: JoystickId -> (Joystick -> IO a) -> IO a
withJoystick ident = bracket (openJoystick ident) closeJoystick

-- | Open a joystick.
--
-- Prefer 'withJoystick': an open joystick holds an OS handle.
openJoystick :: JoystickId -> IO Joystick
openJoystick (JoystickId ident) =
  Joystick <$> (SDL.openJoystickSafe ident >>= checkPtr "SDL_OpenJoystick")

-- | Close a joystick.
closeJoystick :: Joystick -> IO ()
closeJoystick (Joystick ptr) = SDL.closeJoystick ptr

-- | The device's name as the OS reports it.
joystickName :: Joystick -> IO Text
joystickName (Joystick ptr) = peekTextConst =<< SDL.getJoystickNameSafe ptr

-- | What kind of device SDL thinks this is.
data JoystickType
  = JoystickUnknown
  | JoystickGamepad
  | JoystickWheel
  | JoystickArcadeStick
  | JoystickFlightStick
  | JoystickDancePad
  | JoystickGuitar
  | JoystickDrumKit
  | JoystickArcadePad
  | JoystickThrottle
  deriving stock (Eq, Ord, Show, Enum, Bounded)

-- | How SDL classifies the device.
joystickType :: Joystick -> IO JoystickType
joystickType (Joystick ptr) = toType <$> SDL.getJoystickTypeSafe ptr
 where
  toType raw
    | raw == SDL.SDL_JOYSTICK_TYPE_GAMEPAD = JoystickGamepad
    | raw == SDL.SDL_JOYSTICK_TYPE_WHEEL = JoystickWheel
    | raw == SDL.SDL_JOYSTICK_TYPE_ARCADE_STICK = JoystickArcadeStick
    | raw == SDL.SDL_JOYSTICK_TYPE_FLIGHT_STICK = JoystickFlightStick
    | raw == SDL.SDL_JOYSTICK_TYPE_DANCE_PAD = JoystickDancePad
    | raw == SDL.SDL_JOYSTICK_TYPE_GUITAR = JoystickGuitar
    | raw == SDL.SDL_JOYSTICK_TYPE_DRUM_KIT = JoystickDrumKit
    | raw == SDL.SDL_JOYSTICK_TYPE_ARCADE_PAD = JoystickArcadePad
    | raw == SDL.SDL_JOYSTICK_TYPE_THROTTLE = JoystickThrottle
    | otherwise = JoystickUnknown

-- | The USB vendor id, or zero when unknown.
joystickVendor :: Joystick -> IO Int
joystickVendor (Joystick ptr) = fromIntegral <$> SDL.getJoystickVendorSafe ptr

-- | The USB product id, or zero when unknown.
joystickProduct :: Joystick -> IO Int
joystickProduct (Joystick ptr) = fromIntegral <$> SDL.getJoystickProductSafe ptr

-- | Whether the device is plugged in or wireless.
data ConnectionState
  = ConnectionUnknown
  | ConnectionWired
  | ConnectionWireless
  deriving stock (Eq, Ord, Show, Enum, Bounded)

-- | How the device is attached.
connectionState :: Joystick -> IO ConnectionState
connectionState (Joystick ptr) = toState <$> SDL.getJoystickConnectionStateSafe ptr
 where
  toState raw
    | raw == SDL.SDL_JOYSTICK_CONNECTION_WIRED = ConnectionWired
    | raw == SDL.SDL_JOYSTICK_CONNECTION_WIRELESS = ConnectionWireless
    | otherwise = ConnectionUnknown

-- | How many axes the device has, so indices @0 .. n-1@ are valid.
joystickAxes :: Joystick -> IO Int
joystickAxes (Joystick ptr) = fromIntegral <$> SDL.getNumJoystickAxesSafe ptr

-- | How many buttons the device has.
joystickButtons :: Joystick -> IO Int
joystickButtons (Joystick ptr) = fromIntegral <$> SDL.getNumJoystickButtonsSafe ptr

-- | How many hats the device has.
joystickHats :: Joystick -> IO Int
joystickHats (Joystick ptr) = fromIntegral <$> SDL.getNumJoystickHatsSafe ptr

-- | Snapshot every open device's state.
--
-- SDL refreshes this once per frame; call it before reading axes or buttons.
updateJoysticks :: IO ()
updateJoysticks = SDL.updateJoysticksSafe

-- | An axis reading, normalised to @[-1, 1]@.
--
-- Out-of-range indices read as centred rather than throwing, because a device
-- can be unplugged between the size query and the read.
getAxisAt :: Joystick -> Int -> IO Float
getAxisAt (Joystick ptr) index = do
  raw <- SDL.getJoystickAxisSafe ptr (fromIntegral index)
  pure (fromIntegral raw / 32767)

-- | Is the button at this index held?
--
-- Out-of-range indices read as released.
getButtonAt :: Joystick -> Int -> IO Bool
getButtonAt (Joystick ptr) index =
  SDL.getJoystickButtonSafe ptr (fromIntegral index)

-- | The hat at this index, if the device has one.
getHatAt :: Joystick -> Int -> IO Hat
getHatAt (Joystick ptr) index =
  hatFromMask <$> SDL.getJoystickHatSafe ptr (fromIntegral index)

-- | Which way a hat is pushed.
--
-- A hat reports eight directions plus centred, encoded as four independent
-- bits. This type makes the diagonals real values instead of bit patterns, and
-- records "this hat does not exist" separately from "centred".
data Hat
  = -- | The hat is centred.
    HatCentred
  | -- | Pushed straight up.
    HatNorth
  | -- | Pushed straight down.
    HatSouth
  | -- | Pushed straight left.
    HatWest
  | -- | Pushed straight right.
    HatEast
  | -- | Pushed up and right.
    HatNorthEast
  | -- | Pushed up and left.
    HatNorthWest
  | -- | Pushed down and right.
    HatSouthEast
  | -- | Pushed down and left.
    HatSouthWest
  | -- | The device reported a combination no hat can produce.
    HatInvalid
  deriving stock (Eq, Ord, Show, Enum, Bounded)

-- | SDL's bit for "up".
hatUp :: Word8
hatUp = 1

-- | SDL's bit for "right".
hatRight :: Word8
hatRight = 2

-- | SDL's bit for "down".
hatDown :: Word8
hatDown = 4

-- | SDL's bit for "left".
hatLeft :: Word8
hatLeft = 8

-- | The hat as a vector: x grows right, y grows down, each in 84351 .. 1@.
hatDirection :: Hat -> (Int, Int)
hatDirection hat = case hat of
  HatCentred -> (0, 0)
  HatNorth -> (0, -1)
  HatSouth -> (0, 1)
  HatWest -> (-1, 0)
  HatEast -> (1, 0)
  HatNorthEast -> (1, -1)
  HatNorthWest -> (-1, -1)
  HatSouthEast -> (1, 1)
  HatSouthWest -> (-1, 1)
  HatInvalid -> (0, 0)

-- | Decode SDL's hat bitmask.
hatFromMask :: Word8 -> Hat
hatFromMask mask
  | mask == 0 = HatCentred
  | mask == hatUp = HatNorth
  | mask == hatDown = HatSouth
  | mask == hatLeft = HatWest
  | mask == hatRight = HatEast
  | mask == hatUp + hatRight = HatNorthEast
  | mask == hatUp + hatLeft = HatNorthWest
  | mask == hatDown + hatRight = HatSouthEast
  | mask == hatDown + hatLeft = HatSouthWest
  | otherwise = HatInvalid
