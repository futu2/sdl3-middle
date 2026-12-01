-- | Stylus and tablet input.
--
-- A pen is not a mouse. It reports pressure, tilt, rotation and barrel buttons,
-- and it knows whether it is hovering (in proximity) or touching the surface.
-- SDL delivers all of that as its own event family rather than folding it into
-- mouse events, so an application that cares about drawing quality can use the
-- extra information, while one that does not can ignore it.
--
-- The event model mirrors the other input families:
--
-- > case event of
-- >   PenDown pen    -> startStroke (pen.pos) (pen.pressure)
-- >   PenMoved pen   -> extendStroke (pen.pos) (pen.pressure)
-- >   PenUp pen      -> endStroke
-- >   _ -> pure ()
module SDL3.Middle.Pen
  ( -- * Types
    Pen (..)
  , PenId (..)

    -- * Device
  , DeviceType (..)
  , deviceType

    -- * Buttons and state
  , PenButton (..)
  , PenState (..)
  , isDown
  , isEraser
  , penStateFromFlags

    -- * Axes
  , PenAxis (..)
  ) where

import Data.Word (Word32)

import SDL3.Middle.Geometry (FPoint (..))
import SDL3.Sys.Pen qualified as SDL

-- | A pen device's identity.
newtype PenId = PenId SDL.SDL_PenID
  deriving stock (Eq, Ord, Show)

-- | The position and state of a pen at one instant.
data Pen = Pen
  { -- | Which device this is.
    device :: !PenId
  , -- | Position in window coordinates.
    pos :: !FPoint
  , -- | Pressure in @[0, 1]@, where 1 is full force.
    pressure :: !Float
  , -- | Tilt along the x axis, in degrees.
    tiltX :: !Float
  , -- | Tilt along the y axis, in degrees.
    tiltY :: !Float
  , -- | Rotation around the pen's own axis, in degrees.
    rotation :: !Float
  , -- | Distance from the tablet surface.
    distance :: !Float
  , -- | Which buttons and tips are active.
    state :: !PenState
  }
  deriving stock (Eq, Show)

-- | What a pen is doing, as a set of independent flags.
--
-- SDL packs the tip, the barrel buttons, the eraser end and proximity into one
-- bitmask. A pen can have several active at once, so this is a record of flags
-- rather than a single constructor.
data PenState = PenState
  { -- | The pen is touching the surface.
    tipDown :: !Bool
  , -- | Button 1, usually the primary barrel button.
    button1 :: !Bool
  , -- | Button 2.
    button2 :: !Bool
  , -- | Button 3.
    button3 :: !Bool
  , -- | Button 4.
    button4 :: !Bool
  , -- | Button 5.
    button5 :: !Bool
  , -- | The pen is held within range of the tablet.
    inProximity :: !Bool
  , -- | The pen is being used with its eraser end.
    eraserTip :: !Bool
  }
  deriving stock (Eq, Show)

-- | No buttons, no pressure, not touching.
idleState :: PenState
idleState =
  PenState
    { tipDown = False
    , button1 = False
    , button2 = False
    , button3 = False
    , button4 = False
    , button5 = False
    , inProximity = False
    , eraserTip = False
    }

-- | Decode SDL's pen input bitmask.
penStateFromFlags :: Word32 -> PenState
penStateFromFlags flags =
  idleState
    { tipDown = testBit' 0
    , button1 = testBit' 1
    , button2 = testBit' 2
    , button3 = testBit' 3
    , button4 = testBit' 4
    , button5 = testBit' 5
    , eraserTip = testBit' 6
    , inProximity = testBit' 7
    }
 where
  testBit' :: Int -> Bool
  testBit' n = (flags `div` (2 ^ n)) `mod` 2 == 1

-- | Is the pen touching the surface?
isDown :: Pen -> Bool
isDown pen = pen.state.tipDown

-- | Is the pen inverted, using its eraser?
isEraser :: Pen -> Bool
isEraser pen = pen.state.eraserTip

-- | Which family of device this is.
data DeviceType
  = -- | A stylus or tablet pen.
    PenDirect
  | -- | A device that reports absolute position but is not a stylus.
    PenIndirect
  | -- | SDL does not know.
    PenUnknown
  deriving stock (Eq, Ord, Show, Enum, Bounded)

-- | Ask SDL what kind of device this is.
deviceType :: PenId -> IO DeviceType
deviceType (PenId ident) = toType <$> SDL.getPenDeviceTypeSafe ident
 where
  toType raw
    | raw == SDL.SDL_PEN_DEVICE_TYPE_DIRECT = PenDirect
    | raw == SDL.SDL_PEN_DEVICE_TYPE_INDIRECT = PenIndirect
    | otherwise = PenUnknown

-- | The axes a pen can report.
data PenAxis
  = -- | Force along the pen's axis, in @[0, 1]@.
    AxisPressure
  | -- | Tilt along x, in degrees.
    AxisXTilt
  | -- | Tilt along y, in degrees.
    AxisYTilt
  | -- | Distance from the surface.
    AxisDistance
  | -- | Rotation around the pen's axis, in degrees.
    AxisRotation
  | -- | Pressure on a secondary slider.
    AxisSlider
  | -- | Tangential pressure, for airbrush-style effects.
    AxisTangentialPressure
  deriving stock (Eq, Ord, Show, Enum, Bounded)

-- | A button on the pen, by role.
data PenButton
  = PenButton1
  | PenButton2
  | PenButton3
  | PenButton4
  | PenButton5
  deriving stock (Eq, Ord, Show, Enum, Bounded)
