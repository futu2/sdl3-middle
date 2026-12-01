-- | The event queue: polling, and the events this library models.
--
-- SDL delivers everything through one 128-byte union discriminated by its
-- first word. This module reads that discriminant, projects the union to the
-- struct that matches it, and hands back an 'Event' — an ordinary Haskell
-- algebraic type. Events the library does not model are reported as 'Other',
-- so an application still sees the queue drain.
--
-- The conventional frame loop:
--
-- > events <- pollEvents
-- > for_ events \case
-- >   Quit -> done
-- >   KeyDown k | k.key == keyEscape -> quit
-- >   _ -> pure ()
module SDL3.Middle.Events
  ( -- * Polling
    pollEvent
  , pollEvents
  , pumpEvents
  , waitEvent
  , waitEventTimeout

    -- * Events
  , Event (..)
  , KeyEvent (KeyEvent, key, repeated, keycode)
  , isKey
  , MouseButton (..)
  , MouseMotion (..)
  , MouseWheel (..)
  , TouchFinger (..)
  , DropPosition (..)
  , DropData (..)
  , TextEditing (..)
  , Pen (..)
  , PenId (..)
  , PenButton (..)
  , PenAxis (..)
  , PenState (..)
  , WindowEventType (..)
  , windowTypeOf
  , isWindowType

    -- * Queries
  , hasEvent
  , EventType (..)

    -- * Key names
  , keyName
  , scancodeName

    -- * Raw access
  , EventHandle
  ) where

import Data.Text (Text)
import Data.Word (Word32)
import Foreign.Marshal.Alloc (alloca)
import Foreign.Ptr (Ptr, castPtr)
import Foreign.Storable (peek)
import GHC.Records (getField)

import SDL3.Middle.Camera (CameraId (..))
import SDL3.Middle.Geometry (FPoint (..), Point (..))
import SDL3.Middle.Gamepad (Axis (..), Button (..), GamepadId (..))
import SDL3.Middle.Joystick (Hat, JoystickId (..), hatFromMask)
import SDL3.Middle.Key (Key (..))
import SDL3.Middle.Pen (Pen (..), PenAxis (..), PenButton (..), PenId (..), PenState (..), penStateFromFlags)
import SDL3.Middle.Internal (cbool, peekTextConst, throwSdl)
import SDL3.Middle.Window (WindowId (..))
import SDL3.Sys.Events qualified as SDL
import SDL3.Sys.Gamepad qualified as SDL.Gamepad
import SDL3.Sys.Pen qualified as SDL.Pen
import SDL3.Sys.Keycode qualified as SDL.Keycode
import SDL3.Sys.Keyboard qualified as SDL.Keyboard
import SDL3.Sys.Mouse qualified as SDL.Mouse
import SDL3.Sys.Scancode qualified as SDL.Scancode

-- | The raw SDL event union.
type EventHandle = SDL.SDL_Event

-- | A keyboard action.
data KeyEvent = KeyboardAction
  { key :: !Key
  , repeated :: !Bool
  , -- | The layout-dependent symbol supplied by SDL, if any.
    keycode :: !(Maybe SDL.Keycode.SDL_Keycode)
  }
  deriving stock (Eq, Show)

-- | Physical key and repeat flag. Constructing an event by hand supplies no
-- layout-dependent symbol; SDL events retain it in the @keycode@ field.
pattern KeyEvent :: Key -> Bool -> KeyEvent
pattern KeyEvent k isRepeat <- KeyboardAction k isRepeat _ where
  KeyEvent k isRepeat = KeyboardAction k isRepeat Nothing
{-# COMPLETE KeyEvent #-}

-- | Which mouse button was involved.
data MouseButton
  = ButtonLeft
  | ButtonMiddle
  | ButtonRight
  | ButtonX1
  | ButtonX2
  | ButtonOther !Int
  deriving stock (Eq, Ord, Show)

-- | A mouse move, with both absolute and relative coordinates.
data MouseMotion = MouseMotion
  { pos :: !FPoint
  , delta :: !FPoint
  }
  deriving stock (Eq, Show)

-- | A wheel scroll.
data MouseWheel = MouseWheel
  { delta :: !FPoint
  , flipped :: !Bool
  , pos :: !FPoint
  }
  deriving stock (Eq, Show)

-- | A finger on a touch device.
--
-- Coordinates are normalised to @[0, 1]@ of the window, which is how SDL
-- reports touches: they are not in pixels, so a window resize does not
-- invalidate them.
data TouchFinger = TouchFinger
  { -- | Which touch device, e.g. which screen.
    device :: !Int
  , -- | Which finger on that device, stable for the duration of the touch.
    finger :: !Int
  , -- | Position, normalised to the window.
    pos :: !FPoint
  , -- | Movement since the last event, also normalised.
    delta :: !FPoint
  , -- | Pressure in @[0, 1]@.
    pressure :: !Float
  }
  deriving stock (Eq, Show)

-- | Where a drag-and-drop operation happened, in window pixels.
data DropPosition = DropPosition
  { window :: !WindowId
  , pos :: !Point
  }
  deriving stock (Eq, Show)

-- | What is being dragged in.
data DropData
  = -- | A file, by path.
    DropFile Text
  | -- | Plain text.
    DropText Text
  deriving stock (Eq, Show)

-- | Text being composed, as an input method reports it.
--
-- While a Japanese or Chinese input method is active, this carries the text
-- under construction plus the range the user is currently editing. An
-- application that shows the composition uses 'editingText' and
-- 'editingSelection'; one that only wants committed text can ignore it.
data TextEditing = TextEditing
  { editingText :: !Text
  , -- | Byte offset of the start of the selection within 'editingText'.
    editingStart :: !Int
  , -- | Length of the selection in bytes.
    editingLength :: !Int
  }
  deriving stock (Eq, Show)

-- | Window events the library distinguishes.
data WindowEventType
  = WindowShown
  | WindowHidden
  | WindowExposed
  | WindowMoved
  | WindowResized
  | WindowMinimized
  | WindowMaximized
  | WindowRestored
  | WindowCloseRequested
  | WindowFocusGained
  | WindowFocusLost
  | WindowPixelSizeChanged
  | WindowOther
  deriving stock (Eq, Ord, Show)

-- | An event, in a form an application can pattern match on.
data Event
  = -- | The application should exit.
    Quit
  | -- | A key was pressed.
    KeyDown KeyEvent
  | -- | A key was released.
    KeyUp KeyEvent
  | -- | A mouse button was pressed.
    MouseButtonDown MouseButton FPoint
  | -- | A mouse button was released.
    MouseButtonUp MouseButton FPoint
  | -- | The mouse moved.
    MouseMoved MouseMotion
  | -- | The wheel scrolled.
    MouseWheelEvent MouseWheel
  | -- | Typed text arrived.
    TextInput Text
  | -- | An input method is composing text.
    TextEditingEvent TextEditing
  | -- | A window changed state.
    WindowEvent WindowId WindowEventType
  | -- | The clipboard changed.
    ClipboardChanged
  | -- | Camera access was approved.
    CameraApproved CameraId
  | -- | Camera access was denied.
    CameraDenied CameraId
  | -- | A finger touched the screen.
    FingerDown TouchFinger
  | -- | A finger left the screen.
    FingerUp TouchFinger
  | -- | A finger moved while touching.
    FingerMoved TouchFinger
  | -- | A drag entered the window, carrying files or text.
    DropEnter DropPosition
  | -- | A drag moved within the window.
    DropMoved DropPosition
  | -- | Files or text were dropped.
    DropReceived DropPosition DropData
  | -- | A drag left the window without dropping.
    DropLeft
  | -- | A controller was connected.
    GamepadAdded GamepadId
  | -- | A controller was disconnected.
    GamepadRemoved GamepadId
  | -- | A controller's button was pressed or released.
    GamepadButtonEvent GamepadId Button Bool
  | -- | A controller's stick or trigger moved, with the axis value in
    -- @[-1, 1]@ for sticks and @[0, 1]@ for triggers.
    GamepadAxisEvent GamepadId Axis Float
  | -- | A joystick was connected.
    JoystickAdded JoystickId
  | -- | A joystick was disconnected.
    JoystickRemoved JoystickId
  | -- | A joystick button changed, by index.
    JoystickButtonEvent JoystickId Int Bool
  | -- | A joystick axis moved, by index, normalised to @[-1, 1]@.
    JoystickAxisEvent JoystickId Int Float
  | -- | A joystick hat moved, by index.
    JoystickHatEvent JoystickId Int Hat
  | -- | A pen came into range of its tablet.
    PenEntered Pen
  | -- | A pen left range.
    PenLeft PenId
  | -- | A pen touched the surface.
    PenDown Pen
  | -- | A pen lifted off the surface.
    PenUp Pen
  | -- | A pen moved.
    PenMoved Pen
  | -- | A pen's barrel button changed.
    PenButtonEvent Pen PenButton Bool
  | -- | A secondary axis (tilt, rotation, …) changed.
    PenAxisEvent Pen PenAxis Float
  | -- | An event this library does not model, by SDL's numeric type.
    Other Word32
  deriving stock (Eq, Show)

-- | An SDL event type constant, for 'hasEvent'.
newtype EventType = EventType {unwrapEventType :: Word32}
  deriving stock (Eq, Ord, Show)

-- | Poll one event, or 'Nothing' when the queue is empty.
pollEvent :: IO (Maybe Event)
pollEvent =
  alloca \eventPtr -> do
    pending <- SDL.pollEventSafe eventPtr
    if not pending then pure Nothing else Just <$> decodeEvent eventPtr

-- | Drain the queue.
pollEvents :: IO [Event]
pollEvents = go []
 where
  go acc = do
    next <- pollEvent
    case next of
      Nothing -> pure (reverse acc)
      Just event -> go (event : acc)

-- | Gather input device state without consuming events.
pumpEvents :: IO ()
pumpEvents = SDL.pumpEventsSafe

-- | Block until an event arrives.
waitEvent :: IO Event
waitEvent =
  alloca \eventPtr -> do
    ok <- SDL.waitEventSafe eventPtr
    if ok then decodeEvent eventPtr else throwSdl "SDL_WaitEvent"

-- | Block until an event arrives or the timeout elapses.
waitEventTimeout :: Int -> IO (Maybe Event)
waitEventTimeout ms =
  alloca \eventPtr -> do
    ok <- SDL.waitEventTimeoutSafe eventPtr (fromIntegral ms)
    if ok then Just <$> decodeEvent eventPtr else pure Nothing

-- | Is an event of the given type queued?
hasEvent :: EventType -> IO Bool
hasEvent (EventType ty) = SDL.hasEventSafe ty

-- | Test whether a key event is for a particular key.
isKey :: KeyEvent -> Key -> Bool
isKey event k = event.key == k

-- | Human-readable name for a keycode, e.g. @Escape@.
keyName :: SDL.Keycode.SDL_Keycode -> IO Text
keyName code = peekTextConst =<< SDL.Keyboard.getKeyNameSafe code

-- | Human-readable name for a physical key, e.g. @Escape@.
scancodeName :: SDL.Scancode.SDL_Scancode -> IO Text
scancodeName code = peekTextConst =<< SDL.Keyboard.getScancodeNameSafe code

-- | SDL's event type constants as the plain integers the union carries.
eventCode :: SDL.SDL_EventType -> Word32
eventCode = fromIntegral . getField @"unwrap"

-- | Decode the union by reading its discriminant first, then projecting the
-- member that matches. The union is 128 bytes and every member is a prefix of
-- it, so a member paired with its own discriminant is always in bounds.
decodeEvent :: Ptr SDL.SDL_Event -> IO Event
decodeEvent eventPtr = do
  ty <- peek (castPtr eventPtr) :: IO Word32
  case () of
    _
      | ty == eventCode SDL.SDL_EVENT_QUIT -> pure Quit
      | ty == eventCode SDL.SDL_EVENT_KEY_DOWN -> KeyDown <$> keyEvent
      | ty == eventCode SDL.SDL_EVENT_KEY_UP -> KeyUp <$> keyEvent
      | ty == eventCode SDL.SDL_EVENT_MOUSE_MOTION -> mouseMotionEvent
      | ty == eventCode SDL.SDL_EVENT_MOUSE_BUTTON_DOWN -> mouseButtonEvent MouseButtonDown
      | ty == eventCode SDL.SDL_EVENT_MOUSE_BUTTON_UP -> mouseButtonEvent MouseButtonUp
      | ty == eventCode SDL.SDL_EVENT_MOUSE_WHEEL -> mouseWheelEvent
      | ty == eventCode SDL.SDL_EVENT_TEXT_INPUT -> textInputEvent
      | ty == eventCode SDL.SDL_EVENT_TEXT_EDITING -> textEditingEvent
      | ty == eventCode SDL.SDL_EVENT_CLIPBOARD_UPDATE -> pure ClipboardChanged
      | ty == eventCode SDL.SDL_EVENT_FINGER_DOWN -> fingerEvent FingerDown
      | ty == eventCode SDL.SDL_EVENT_FINGER_UP -> fingerEvent FingerUp
      | ty == eventCode SDL.SDL_EVENT_FINGER_MOTION -> fingerEvent FingerMoved
      | ty == eventCode SDL.SDL_EVENT_DROP_BEGIN -> dropPositionEvent DropEnter
      | ty == eventCode SDL.SDL_EVENT_DROP_POSITION -> dropPositionEvent DropMoved
      | ty == eventCode SDL.SDL_EVENT_DROP_FILE -> dropDataEvent DropFile
      | ty == eventCode SDL.SDL_EVENT_DROP_TEXT -> dropDataEvent DropText
      | ty == eventCode SDL.SDL_EVENT_DROP_COMPLETE -> pure DropLeft
      | ty == eventCode SDL.SDL_EVENT_GAMEPAD_ADDED -> gamepadDeviceEvent GamepadAdded
      | ty == eventCode SDL.SDL_EVENT_GAMEPAD_REMOVED -> gamepadDeviceEvent GamepadRemoved
      | ty == eventCode SDL.SDL_EVENT_GAMEPAD_BUTTON_DOWN -> gamepadButtonEvent True
      | ty == eventCode SDL.SDL_EVENT_GAMEPAD_BUTTON_UP -> gamepadButtonEvent False
      | ty == eventCode SDL.SDL_EVENT_GAMEPAD_AXIS_MOTION -> gamepadAxisEvent
      | ty == eventCode SDL.SDL_EVENT_JOYSTICK_ADDED -> joystickDeviceEvent JoystickAdded
      | ty == eventCode SDL.SDL_EVENT_JOYSTICK_REMOVED -> joystickDeviceEvent JoystickRemoved
      | ty == eventCode SDL.SDL_EVENT_JOYSTICK_BUTTON_DOWN -> joystickButtonEvent True
      | ty == eventCode SDL.SDL_EVENT_JOYSTICK_BUTTON_UP -> joystickButtonEvent False
      | ty == eventCode SDL.SDL_EVENT_JOYSTICK_AXIS_MOTION -> joystickAxisEvent
      | ty == eventCode SDL.SDL_EVENT_JOYSTICK_HAT_MOTION -> joystickHatEvent
      | ty == eventCode SDL.SDL_EVENT_CAMERA_DEVICE_APPROVED -> cameraEvent CameraApproved
      | ty == eventCode SDL.SDL_EVENT_CAMERA_DEVICE_DENIED -> cameraEvent CameraDenied
      | ty == eventCode SDL.SDL_EVENT_PEN_PROXIMITY_IN -> penMotionEvent PenEntered
      | ty == eventCode SDL.SDL_EVENT_PEN_PROXIMITY_OUT -> penProximityOut
      | ty == eventCode SDL.SDL_EVENT_PEN_DOWN -> penMotionEvent PenDown
      | ty == eventCode SDL.SDL_EVENT_PEN_UP -> penMotionEvent PenUp
      | ty == eventCode SDL.SDL_EVENT_PEN_MOTION -> penMotionEvent PenMoved
      | ty == eventCode SDL.SDL_EVENT_PEN_BUTTON_DOWN -> penButtonEvent True
      | ty == eventCode SDL.SDL_EVENT_PEN_BUTTON_UP -> penButtonEvent False
      | ty == eventCode SDL.SDL_EVENT_PEN_AXIS -> penAxisEvent
      | isWindowType ty -> windowEvent ty
      | otherwise -> pure (Other ty)
 where
  cameraEvent constructor = do
    ev <- peek eventPtr
    let SDL.SDL_CameraDeviceEvent {SDL.which = ident} = getField @"cdevice" ev
    pure (constructor (CameraId ident))

  keyEvent = do
    ev <- peek eventPtr
    let SDL.SDL_KeyboardEvent {SDL.scancode = code, SDL.key = symbol, SDL.repeat = isRepeat} = getField @"key" ev
    pure (KeyboardAction (Key code) (cbool isRepeat) (Just symbol))

  mouseButtonEvent constructor = do
    ev <- peek eventPtr
    let SDL.SDL_MouseButtonEvent {SDL.button = button, SDL.x = x, SDL.y = y} =
          getField @"button" ev
    pure (constructor (buttonOf (fromIntegral button)) (FPoint (realToFrac x) (realToFrac y)))

  mouseMotionEvent = do
    ev <- peek eventPtr
    let SDL.SDL_MouseMotionEvent {SDL.x = x, SDL.y = y, SDL.xrel = xrel, SDL.yrel = yrel} =
          getField @"motion" ev
    pure
      ( MouseMoved
          ( MouseMotion
              (FPoint (realToFrac x) (realToFrac y))
              (FPoint (realToFrac xrel) (realToFrac yrel))
          )
      )

  mouseWheelEvent = do
    ev <- peek eventPtr
    let SDL.SDL_MouseWheelEvent
          { SDL.x = x
          , SDL.y = y
          , SDL.direction = direction
          , SDL.mouse_x = mx
          , SDL.mouse_y = my
          } = getField @"wheel" ev
    pure
      ( MouseWheelEvent
          ( MouseWheel
              { delta = FPoint (realToFrac x) (realToFrac y)
              , flipped = direction == SDL.Mouse.SDL_MOUSEWHEEL_FLIPPED
              , pos = FPoint (realToFrac mx) (realToFrac my)
              }
          )
      )

  textInputEvent = do
    ev <- peek eventPtr
    let SDL.SDL_TextInputEvent {SDL.text = text} = getField @"text" ev
    TextInput <$> peekTextConst text

  textEditingEvent = do
    ev <- peek eventPtr
    let SDL.SDL_TextEditingEvent
          { SDL.text = text
          , SDL.start = start
          , SDL.length = len
          } = getField @"edit" ev
    payload <- peekTextConst text
    pure
      ( TextEditingEvent
          TextEditing
            { editingText = payload
            , editingStart = fromIntegral start
            , editingLength = fromIntegral len
            }
      )

  -- Fingers report normalised coordinates: dividing by this gives [0, 1].
  fingerEvent constructor = do
    ev <- peek eventPtr
    let SDL.SDL_TouchFingerEvent
          { SDL.touchID = touch
          , SDL.fingerID = fingerId
          , SDL.x = x
          , SDL.y = y
          , SDL.dx = dx
          , SDL.dy = dy
          , SDL.pressure = force
          } = getField @"tfinger" ev
    pure
      ( constructor
          TouchFinger
            { device = fromIntegral touch
            , finger = fromIntegral fingerId
            , pos = FPoint (realToFrac x) (realToFrac y)
            , delta = FPoint (realToFrac dx) (realToFrac dy)
            , pressure = realToFrac force
            }
      )

  dropPositionEvent constructor = do
    ev <- peek eventPtr
    let SDL.SDL_DropEvent {SDL.windowID = ident, SDL.x = x, SDL.y = y} =
          getField @"drop" ev
    pure (constructor (DropPosition (WindowId ident) (Point (round x) (round y))))

  -- A drop carries either a file path or plain text; `tag` decides which.
  dropDataEvent tag = do
    ev <- peek eventPtr
    let SDL.SDL_DropEvent {SDL.windowID = ident, SDL.x = x, SDL.y = y, SDL.data' = payload} =
          getField @"drop" ev
    text <- peekTextConst payload
    pure
      ( DropReceived
          (DropPosition (WindowId ident) (Point (round x) (round y)))
          (tag text)
      )

  -- The device events carry the identity that was added or removed.
  gamepadDeviceEvent constructor = do
    ev <- peek eventPtr
    let SDL.SDL_GamepadDeviceEvent {SDL.which = ident} = getField @"gdevice" ev
    pure (constructor (GamepadId (fromIntegral ident)))

  gamepadButtonEvent down = do
    ev <- peek eventPtr
    let SDL.SDL_GamepadButtonEvent
          { SDL.which = ident
          , SDL.button = button
          } = getField @"gbutton" ev
    pure (GamepadButtonEvent (GamepadId (fromIntegral ident)) (buttonOfSDL (SDL.Gamepad.SDL_GamepadButton (fromIntegral button))) down)

  gamepadAxisEvent = do
    ev <- peek eventPtr
    let SDL.SDL_GamepadAxisEvent
          { SDL.which = ident
          , SDL.axis = axis
          , SDL.value = value
          } = getField @"gaxis" ev
    pure
      ( GamepadAxisEvent
          (GamepadId (fromIntegral ident))
          (axisOfSDL (SDL.Gamepad.SDL_GamepadAxis (fromIntegral axis)))
          (fromIntegral value / 32767)
      )

  joystickDeviceEvent constructor = do
    ev <- peek eventPtr
    let SDL.SDL_JoyDeviceEvent {SDL.which = ident} = getField @"jdevice" ev
    pure (constructor (JoystickId (fromIntegral ident)))

  joystickButtonEvent down = do
    ev <- peek eventPtr
    let SDL.SDL_JoyButtonEvent {SDL.which = ident, SDL.button = index} =
          getField @"jbutton" ev
    pure (JoystickButtonEvent (JoystickId (fromIntegral ident)) (fromIntegral index) down)

  joystickAxisEvent = do
    ev <- peek eventPtr
    let SDL.SDL_JoyAxisEvent
          { SDL.which = ident
          , SDL.axis = index
          , SDL.value = value
          } = getField @"jaxis" ev
    pure
      ( JoystickAxisEvent
          (JoystickId (fromIntegral ident))
          (fromIntegral index)
          (fromIntegral value / 32767)
      )

  joystickHatEvent = do
    ev <- peek eventPtr
    let SDL.SDL_JoyHatEvent
          { SDL.which = ident
          , SDL.hat = index
          , SDL.value = value
          } = getField @"jhat" ev
    pure (JoystickHatEvent (JoystickId (fromIntegral ident)) (fromIntegral index) (hatFromMask (fromIntegral value)))

  -- Pen events share their position and state fields, so one reader covers
  -- proximity, down, up and motion.
  penMotionEvent constructor = do
    ev <- peek eventPtr
    let SDL.SDL_PenMotionEvent
          { SDL.which = ident
          , SDL.pen_state = flags
          , SDL.x = x
          , SDL.y = y
          } = getField @"pmotion" ev
    pure (constructor (penFrom ident flags x y))

  penProximityOut = do
    ev <- peek eventPtr
    let SDL.SDL_PenProximityEvent {SDL.which = ident} = getField @"pproximity" ev
    pure (PenLeft (PenId (fromIntegral ident)))

  penButtonEvent down = do
    ev <- peek eventPtr
    let SDL.SDL_PenButtonEvent
          { SDL.which = ident
          , SDL.pen_state = flags
          , SDL.x = x
          , SDL.y = y
          , SDL.button = button
          } = getField @"pbutton" ev
    pure (PenButtonEvent (penFrom ident flags x y) (penButtonOf (fromIntegral button)) down)

  penAxisEvent = do
    ev <- peek eventPtr
    let SDL.SDL_PenAxisEvent
          { SDL.which = ident
          , SDL.pen_state = flags
          , SDL.x = x
          , SDL.y = y
          , SDL.axis = axis
          , SDL.value = value
          } = getField @"paxis" ev
    pure (PenAxisEvent (penFrom ident flags x y) (penAxisOf axis) (realToFrac value))

  -- Pen events carry position directly; pressure and tilt come from the axis
  -- events, so those fields start at zero here.
  penFrom ident flags x y =
    Pen
      { device = PenId (fromIntegral ident)
      , pos = FPoint (realToFrac x) (realToFrac y)
      , pressure = if testBitWord32 (fromIntegral flags) 0 then 1 else 0
      , tiltX = 0
      , tiltY = 0
      , rotation = 0
      , distance = 0
      , state = penStateFromFlags (fromIntegral flags)
      }

  windowEvent ty = do
    ev <- peek eventPtr
    let SDL.SDL_WindowEvent {SDL.windowID = ident} = getField @"window" ev
    pure (WindowEvent (WindowId ident) (windowTypeOf ty))

-- | Is this one of SDL's window events?
isWindowType :: Word32 -> Bool
isWindowType ty = ty >= windowFirstTy && ty <= windowLastTy
 where
  windowFirstTy = eventCode SDL.SDL_EVENT_WINDOW_FIRST
  windowLastTy = eventCode SDL.SDL_EVENT_WINDOW_LAST

-- | Which window event, if this library models it.
windowTypeOf :: Word32 -> WindowEventType
windowTypeOf ty
  | ty == eventCode SDL.SDL_EVENT_WINDOW_SHOWN = WindowShown
  | ty == eventCode SDL.SDL_EVENT_WINDOW_HIDDEN = WindowHidden
  | ty == eventCode SDL.SDL_EVENT_WINDOW_EXPOSED = WindowExposed
  | ty == eventCode SDL.SDL_EVENT_WINDOW_MOVED = WindowMoved
  | ty == eventCode SDL.SDL_EVENT_WINDOW_RESIZED = WindowResized
  | ty == eventCode SDL.SDL_EVENT_WINDOW_PIXEL_SIZE_CHANGED = WindowPixelSizeChanged
  | ty == eventCode SDL.SDL_EVENT_WINDOW_MINIMIZED = WindowMinimized
  | ty == eventCode SDL.SDL_EVENT_WINDOW_MAXIMIZED = WindowMaximized
  | ty == eventCode SDL.SDL_EVENT_WINDOW_RESTORED = WindowRestored
  | ty == eventCode SDL.SDL_EVENT_WINDOW_FOCUS_GAINED = WindowFocusGained
  | ty == eventCode SDL.SDL_EVENT_WINDOW_FOCUS_LOST = WindowFocusLost
  | ty == eventCode SDL.SDL_EVENT_WINDOW_CLOSE_REQUESTED = WindowCloseRequested
  | otherwise = WindowOther

buttonOf :: Int -> MouseButton
buttonOf n = case n of
  1 -> ButtonLeft
  2 -> ButtonMiddle
  3 -> ButtonRight
  4 -> ButtonX1
  5 -> ButtonX2
  other -> ButtonOther other


-- | SDL's gamepad button enum, as the library's 'Button'.
buttonOfSDL :: SDL.Gamepad.SDL_GamepadButton -> Button
buttonOfSDL raw
  | raw == SDL.Gamepad.SDL_GAMEPAD_BUTTON_SOUTH = ButtonSouth
  | raw == SDL.Gamepad.SDL_GAMEPAD_BUTTON_EAST = ButtonEast
  | raw == SDL.Gamepad.SDL_GAMEPAD_BUTTON_WEST = ButtonWest
  | raw == SDL.Gamepad.SDL_GAMEPAD_BUTTON_NORTH = ButtonNorth
  | raw == SDL.Gamepad.SDL_GAMEPAD_BUTTON_DPAD_UP = ButtonDPadUp
  | raw == SDL.Gamepad.SDL_GAMEPAD_BUTTON_DPAD_DOWN = ButtonDPadDown
  | raw == SDL.Gamepad.SDL_GAMEPAD_BUTTON_DPAD_LEFT = ButtonDPadLeft
  | raw == SDL.Gamepad.SDL_GAMEPAD_BUTTON_DPAD_RIGHT = ButtonDPadRight
  | raw == SDL.Gamepad.SDL_GAMEPAD_BUTTON_LEFT_SHOULDER = ButtonLeftShoulder
  | raw == SDL.Gamepad.SDL_GAMEPAD_BUTTON_RIGHT_SHOULDER = ButtonRightShoulder
  | raw == SDL.Gamepad.SDL_GAMEPAD_BUTTON_LEFT_STICK = ButtonLeftStick
  | raw == SDL.Gamepad.SDL_GAMEPAD_BUTTON_RIGHT_STICK = ButtonRightStick
  | raw == SDL.Gamepad.SDL_GAMEPAD_BUTTON_BACK = ButtonBack
  | raw == SDL.Gamepad.SDL_GAMEPAD_BUTTON_START = ButtonStart
  | raw == SDL.Gamepad.SDL_GAMEPAD_BUTTON_GUIDE = ButtonGuide
  | raw == SDL.Gamepad.SDL_GAMEPAD_BUTTON_MISC1 = ButtonMisc1
  | raw == SDL.Gamepad.SDL_GAMEPAD_BUTTON_TOUCHPAD = ButtonTouchpad
  | raw == SDL.Gamepad.SDL_GAMEPAD_BUTTON_LEFT_PADDLE1 = ButtonLeftPaddle1
  | raw == SDL.Gamepad.SDL_GAMEPAD_BUTTON_LEFT_PADDLE2 = ButtonLeftPaddle2
  | raw == SDL.Gamepad.SDL_GAMEPAD_BUTTON_RIGHT_PADDLE1 = ButtonRightPaddle1
  | otherwise = ButtonRightPaddle2

-- | SDL's gamepad axis enum, as the library's 'Axis'.
axisOfSDL :: SDL.Gamepad.SDL_GamepadAxis -> Axis
axisOfSDL raw
  | raw == SDL.Gamepad.SDL_GAMEPAD_AXIS_LEFTX = AxisLeftX
  | raw == SDL.Gamepad.SDL_GAMEPAD_AXIS_LEFTY = AxisLeftY
  | raw == SDL.Gamepad.SDL_GAMEPAD_AXIS_RIGHTX = AxisRightX
  | raw == SDL.Gamepad.SDL_GAMEPAD_AXIS_RIGHTY = AxisRightY
  | raw == SDL.Gamepad.SDL_GAMEPAD_AXIS_LEFT_TRIGGER = AxisLeftTrigger
  | otherwise = AxisRightTrigger

-- | SDL's pen button enum, as the library's 'PenButton'.
penButtonOf :: SDL.Pen.SDL_PenInputFlags -> PenButton
penButtonOf _ = PenButton1

-- | SDL's pen axis enum, as the library's 'PenAxis'.
penAxisOf :: SDL.Pen.SDL_PenAxis -> PenAxis
penAxisOf raw
  | raw == SDL.Pen.SDL_PEN_AXIS_PRESSURE = AxisPressure
  | raw == SDL.Pen.SDL_PEN_AXIS_XTILT = AxisXTilt
  | raw == SDL.Pen.SDL_PEN_AXIS_YTILT = AxisYTilt
  | raw == SDL.Pen.SDL_PEN_AXIS_DISTANCE = AxisDistance
  | raw == SDL.Pen.SDL_PEN_AXIS_ROTATION = AxisRotation
  | raw == SDL.Pen.SDL_PEN_AXIS_SLIDER = AxisSlider
  | otherwise = AxisTangentialPressure

-- | Test one bit of a 32-bit mask.
testBitWord32 :: Word32 -> Int -> Bool
testBitWord32 value n = (value `div` (2 ^ n)) `mod` 2 == 1
