-- | Controllers, addressed by role rather than by number.
--
-- SDL has two layers here. A /joystick/ is "an arbitrary pile of buttons,
-- axes and hat switches", numbered from zero, so the same physical button can
-- be 2 on one device and 11 on another. A /gamepad/ has a configuration that
-- says where things are: south/east/west/north face buttons, two sticks, two
-- triggers, a d-pad. That is what makes it possible to write @"jump"@ once and
-- have it work on an Xbox pad and a DualShock alike.
--
-- This module exposes the gamepad layer, because that is the one an
-- application can meaningfully bind keys to. If you need the raw joystick —
-- a flight stick, a custom controller, a config screen — use
-- "SDL3.High.Joystick" instead.
--
-- Devices come and go while a program runs, so this library never hands out a
-- long-lived handle. An application keeps the 'GamepadId' of the pad it cares
-- about and reopens it when SDL announces it back:
--
-- > events <- pollEvents
-- > for_ events \case
-- >   GamepadAdded ident -> openGamepad ident >>= remember
-- >   GamepadRemoved ident -> forget ident
-- >   _ -> pure ()
--
-- Reading state is a poll, not an event: SDL snapshots every pad each frame,
-- and the program asks for that snapshot:
--
-- > updateGamepads
-- > withGamepad ident \pad -> do
-- >   stick <- getAxis pad AxisLeftX
-- >   jump  <- getButton pad ButtonSouth
module SDL3.High.Gamepad
  ( -- * Types
    Gamepad
  , GamepadId (..)

    -- * Discovery
  , gamepads
  , hasGamepad
  , isGamepad

    -- * Opening and closing
  , withGamepad
  , openGamepad
  , closeGamepad

    -- * Identity
  , gamepadName
  , gamepadMapping
  , axisName
  , buttonName
  , gamepadType
  , GamepadType (..)
  , gamepadVendor
  , gamepadProduct
  , gamepadPlayerIndex
  , setGamepadPlayerIndex

    -- * Polling state
  , updateGamepads
  , getAxis
  , Axis (..)
  , getButton
  , Button (..)

    -- * Rumble
  , rumble
  , setLed

    -- * Escape hatch
  , GamepadHandle
  , gamepadHandle
  ) where

import Control.Exception (bracket)
import Data.Text (Text)
import Data.Text (Text)
import Data.Word (Word16, Word32)
import Foreign.Marshal.Alloc (alloca)
import Foreign.Marshal.Array (peekArray)
import Foreign.Ptr (Ptr, nullPtr)
import Foreign.Storable (peek)

import SDL3.High.Internal (check, checkPtr, peekText, peekTextConst)
import SDL3.Sys.Gamepad qualified as SDL
import SDL3.Sys.Joystick qualified as SDL.Joystick

-- | The raw SDL gamepad type, for calls this module does not wrap.
type GamepadHandle = Ptr SDL.SDL_Gamepad

-- | A controller that SDL has open.
newtype Gamepad = Gamepad GamepadHandle

-- | The raw SDL gamepad pointer, for calls this module does not wrap.
gamepadHandle :: Gamepad -> GamepadHandle
gamepadHandle (Gamepad ptr) = ptr

instance Show Gamepad where
  show (Gamepad ptr) = "Gamepad " <> show ptr

-- | A controller's identity, stable for as long as it stays connected.
--
-- This is what an application stores when a pad arrives, and what it uses to
-- reopen the pad after a reconnection.
newtype GamepadId = GamepadId SDL.Joystick.SDL_JoystickID
  deriving stock (Eq, Ord, Show)

-- | Every connected controller, by identity.
gamepads :: IO [GamepadId]
gamepads =
  alloca \countPtr -> do
    ptr <- SDL.getGamepadsSafe countPtr
    if ptr == Foreign.Ptr.nullPtr
      then pure []
      else do
        count <- peek countPtr
        map GamepadId <$> peekArray (max 0 (fromIntegral count)) ptr

-- | Is any controller connected?
hasGamepad :: IO Bool
hasGamepad = SDL.hasGamepadSafe

-- | Is this identity a controller SDL can map, as opposed to a raw joystick?
isGamepad :: GamepadId -> IO Bool
isGamepad (GamepadId ident) = SDL.isGamepadSafe ident

-- | Open a controller and close it when the callback returns.
withGamepad :: GamepadId -> (Gamepad -> IO a) -> IO a
withGamepad ident = bracket (openGamepad ident) closeGamepad

-- | Open a controller.
--
-- Prefer 'withGamepad' where possible: an open gamepad holds an OS handle that
-- must be released.
openGamepad :: GamepadId -> IO Gamepad
openGamepad (GamepadId ident) = Gamepad <$> (SDL.openGamepadSafe ident >>= checkPtr "SDL_OpenGamepad")

-- | Close a controller.
closeGamepad :: Gamepad -> IO ()
closeGamepad (Gamepad ptr) = SDL.closeGamepad ptr

-- | The mapping string SDL uses to interpret this controller.
--
-- Useful for diagnostics ("why is my pad's d-pad inverted?"), and what a user
-- would paste into a custom mapping file.
gamepadMapping :: Gamepad -> IO (Maybe Text)
gamepadMapping (Gamepad ptr) = do
  raw <- SDL.getGamepadMappingSafe ptr
  if raw == nullPtr
    then pure Nothing
    else Just <$> peekText raw

-- | SDL's name for an axis, e.g. @"leftx"@.
axisName :: Axis -> IO Text
axisName axis = peekTextConst =<< SDL.getGamepadStringForAxisSafe (axisValue axis)

-- | SDL's name for a button, e.g. @"south"@.
buttonName :: Button -> IO Text
buttonName button = peekTextConst =<< SDL.getGamepadStringForButtonSafe (buttonValue button)

-- | The controller's human-readable name, e.g. @\"Xbox Wireless Controller\"@.
gamepadName :: Gamepad -> IO Text
gamepadName (Gamepad ptr) = peekTextConst =<< SDL.getGamepadNameSafe ptr

-- | How SDL classifies the controller's layout.
data GamepadType
  = GamepadUnknown
  | GamepadStandard
  | GamepadXbox360
  | GamepadXboxOne
  | GamepadPS3
  | GamepadPS4
  | GamepadPS5
  | GamepadSwitchPro
  | GamepadSwitchJoyconLeft
  | GamepadSwitchJoyconRight
  | GamepadSwitchJoyconPair
  | GamepadOther
  deriving stock (Eq, Ord, Show, Enum, Bounded)

gamepadTypeValue :: GamepadType -> SDL.SDL_GamepadType
gamepadTypeValue ty = case ty of
  GamepadUnknown -> SDL.SDL_GAMEPAD_TYPE_UNKNOWN
  GamepadStandard -> SDL.SDL_GAMEPAD_TYPE_STANDARD
  GamepadXbox360 -> SDL.SDL_GAMEPAD_TYPE_XBOX360
  GamepadXboxOne -> SDL.SDL_GAMEPAD_TYPE_XBOXONE
  GamepadPS3 -> SDL.SDL_GAMEPAD_TYPE_PS3
  GamepadPS4 -> SDL.SDL_GAMEPAD_TYPE_PS4
  GamepadPS5 -> SDL.SDL_GAMEPAD_TYPE_PS5
  GamepadSwitchPro -> SDL.SDL_GAMEPAD_TYPE_NINTENDO_SWITCH_PRO
  GamepadSwitchJoyconLeft -> SDL.SDL_GAMEPAD_TYPE_NINTENDO_SWITCH_JOYCON_LEFT
  GamepadSwitchJoyconRight -> SDL.SDL_GAMEPAD_TYPE_NINTENDO_SWITCH_JOYCON_RIGHT
  GamepadSwitchJoyconPair -> SDL.SDL_GAMEPAD_TYPE_NINTENDO_SWITCH_JOYCON_PAIR
  GamepadOther -> SDL.SDL_GAMEPAD_TYPE_UNKNOWN

-- | How SDL classifies this controller.
gamepadType :: Gamepad -> IO GamepadType
gamepadType (Gamepad ptr) = toGamepadType <$> SDL.getGamepadTypeSafe ptr

toGamepadType :: SDL.SDL_GamepadType -> GamepadType
toGamepadType ty
  | ty == SDL.SDL_GAMEPAD_TYPE_UNKNOWN = GamepadUnknown
  | ty == SDL.SDL_GAMEPAD_TYPE_STANDARD = GamepadStandard
  | ty == SDL.SDL_GAMEPAD_TYPE_XBOX360 = GamepadXbox360
  | ty == SDL.SDL_GAMEPAD_TYPE_XBOXONE = GamepadXboxOne
  | ty == SDL.SDL_GAMEPAD_TYPE_PS3 = GamepadPS3
  | ty == SDL.SDL_GAMEPAD_TYPE_PS4 = GamepadPS4
  | ty == SDL.SDL_GAMEPAD_TYPE_PS5 = GamepadPS5
  | ty == SDL.SDL_GAMEPAD_TYPE_NINTENDO_SWITCH_PRO = GamepadSwitchPro
  | ty == SDL.SDL_GAMEPAD_TYPE_NINTENDO_SWITCH_JOYCON_LEFT = GamepadSwitchJoyconLeft
  | ty == SDL.SDL_GAMEPAD_TYPE_NINTENDO_SWITCH_JOYCON_RIGHT = GamepadSwitchJoyconRight
  | ty == SDL.SDL_GAMEPAD_TYPE_NINTENDO_SWITCH_JOYCON_PAIR = GamepadSwitchJoyconPair
  | otherwise = GamepadOther

-- | The USB vendor id, or zero when unknown.
gamepadVendor :: Gamepad -> IO Int
gamepadVendor (Gamepad ptr) = fromIntegral <$> SDL.getGamepadVendorSafe ptr

-- | The USB product id, or zero when unknown.
gamepadProduct :: Gamepad -> IO Int
gamepadProduct (Gamepad ptr) = fromIntegral <$> SDL.getGamepadProductSafe ptr

-- | Which player slot SDL assigned, starting at zero.
gamepadPlayerIndex :: Gamepad -> IO Int
gamepadPlayerIndex (Gamepad ptr) = fromIntegral <$> SDL.getGamepadPlayerIndexSafe ptr

-- | Ask SDL to treat this pad as the given player, which reorders the LEDs.
setGamepadPlayerIndex :: Gamepad -> Int -> IO ()
setGamepadPlayerIndex (Gamepad ptr) index =
  SDL.setGamepadPlayerIndexSafe ptr (fromIntegral index) >>= check "SDL_SetGamepadPlayerIndex"

-- | Snapshot every open controller's state.
--
-- SDL updates this once per frame; calling it before reading axes and buttons
-- is what makes the readings current.
updateGamepads :: IO ()
updateGamepads = SDL.updateGamepadsSafe

-- | A control stick or trigger.
data Axis
  = -- | Left stick, horizontal. @-1@ is left, @1@ is right.
    AxisLeftX
  | -- | Left stick, vertical. @-1@ is up, @1@ is down.
    AxisLeftY
  | -- | Right stick, horizontal.
    AxisRightX
  | -- | Right stick, vertical.
    AxisRightY
  | -- | Left trigger, @0@ released to @1@ fully pressed.
    AxisLeftTrigger
  | -- | Right trigger, @0@ released to @1@ fully pressed.
    AxisRightTrigger
  deriving stock (Eq, Ord, Show, Enum, Bounded)

axisValue :: Axis -> SDL.SDL_GamepadAxis
axisValue axis = case axis of
  AxisLeftX -> SDL.SDL_GAMEPAD_AXIS_LEFTX
  AxisLeftY -> SDL.SDL_GAMEPAD_AXIS_LEFTY
  AxisRightX -> SDL.SDL_GAMEPAD_AXIS_RIGHTX
  AxisRightY -> SDL.SDL_GAMEPAD_AXIS_RIGHTY
  AxisLeftTrigger -> SDL.SDL_GAMEPAD_AXIS_LEFT_TRIGGER
  AxisRightTrigger -> SDL.SDL_GAMEPAD_AXIS_RIGHT_TRIGGER

-- | An axis reading, normalised to @[-1, 1]@ for sticks and @[0, 1]@ for
-- triggers.
--
-- These are floats even though SDL reports integers, because a deadzone and a
-- curve are almost always applied before use.
getAxis :: Gamepad -> Axis -> IO Float
getAxis (Gamepad ptr) axis = do
  raw <- SDL.getGamepadAxisSafe ptr (axisValue axis)
  pure (fromIntegral raw / 32767)

-- | A button, named by position rather than by number.
data Button
  = -- | Bottom of the four face buttons: A on Xbox, cross on PlayStation.
    ButtonSouth
  | -- | Right face button: B on Xbox, circle on PlayStation.
    ButtonEast
  | -- | Left face button: X on Xbox, square on PlayStation.
    ButtonWest
  | -- | Top face button: Y on Xbox, triangle on PlayStation.
    ButtonNorth
  | ButtonDPadUp
  | ButtonDPadDown
  | ButtonDPadLeft
  | ButtonDPadRight
  | ButtonLeftShoulder
  | ButtonRightShoulder
  | ButtonLeftStick
  | ButtonRightStick
  | ButtonBack
  | ButtonStart
  | ButtonGuide
  | ButtonMisc1
  | ButtonTouchpad
  | ButtonLeftPaddle1
  | ButtonLeftPaddle2
  | ButtonRightPaddle1
  | ButtonRightPaddle2
  deriving stock (Eq, Ord, Show, Enum, Bounded)

buttonValue :: Button -> SDL.SDL_GamepadButton
buttonValue button = case button of
  ButtonSouth -> SDL.SDL_GAMEPAD_BUTTON_SOUTH
  ButtonEast -> SDL.SDL_GAMEPAD_BUTTON_EAST
  ButtonWest -> SDL.SDL_GAMEPAD_BUTTON_WEST
  ButtonNorth -> SDL.SDL_GAMEPAD_BUTTON_NORTH
  ButtonDPadUp -> SDL.SDL_GAMEPAD_BUTTON_DPAD_UP
  ButtonDPadDown -> SDL.SDL_GAMEPAD_BUTTON_DPAD_DOWN
  ButtonDPadLeft -> SDL.SDL_GAMEPAD_BUTTON_DPAD_LEFT
  ButtonDPadRight -> SDL.SDL_GAMEPAD_BUTTON_DPAD_RIGHT
  ButtonLeftShoulder -> SDL.SDL_GAMEPAD_BUTTON_LEFT_SHOULDER
  ButtonRightShoulder -> SDL.SDL_GAMEPAD_BUTTON_RIGHT_SHOULDER
  ButtonLeftStick -> SDL.SDL_GAMEPAD_BUTTON_LEFT_STICK
  ButtonRightStick -> SDL.SDL_GAMEPAD_BUTTON_RIGHT_STICK
  ButtonBack -> SDL.SDL_GAMEPAD_BUTTON_BACK
  ButtonStart -> SDL.SDL_GAMEPAD_BUTTON_START
  ButtonGuide -> SDL.SDL_GAMEPAD_BUTTON_GUIDE
  ButtonMisc1 -> SDL.SDL_GAMEPAD_BUTTON_MISC1
  ButtonTouchpad -> SDL.SDL_GAMEPAD_BUTTON_TOUCHPAD
  ButtonLeftPaddle1 -> SDL.SDL_GAMEPAD_BUTTON_LEFT_PADDLE1
  ButtonLeftPaddle2 -> SDL.SDL_GAMEPAD_BUTTON_LEFT_PADDLE2
  ButtonRightPaddle1 -> SDL.SDL_GAMEPAD_BUTTON_RIGHT_PADDLE1
  ButtonRightPaddle2 -> SDL.SDL_GAMEPAD_BUTTON_RIGHT_PADDLE2

-- | Is the button held down?
getButton :: Gamepad -> Button -> IO Bool
getButton (Gamepad ptr) button =
  SDL.getGamepadButtonSafe ptr (buttonValue button)

-- | Rumble for a duration.
--
-- The strengths are @0@ to @65535@; many pads ignore the low frequencies
-- entirely, so passing the same value for both motors is a reasonable default.
rumble :: Gamepad -> Word16 -> Word16 -> Int -> IO ()
rumble (Gamepad ptr) lowFrequency highFrequency milliseconds =
  SDL.rumbleGamepadSafe ptr lowFrequency highFrequency (fromIntegral milliseconds)
    >>= check "SDL_RumbleGamepad"

-- | Set the controller's LED colour, on pads that have one.
setLed :: Gamepad -> Word32 -> Word32 -> Word32 -> IO ()
setLed (Gamepad ptr) red green blue =
  SDL.setGamepadLEDSafe ptr (fromIntegral red) (fromIntegral green) (fromIntegral blue)
    >>= check "SDL_SetGamepadLED"

-- Silence an unused-import warning on platforms where gamepadTypeValue is not
-- referenced; it documents the reverse mapping.
_unusedTypeValue :: GamepadType -> SDL.SDL_GamepadType
_unusedTypeValue = gamepadTypeValue
