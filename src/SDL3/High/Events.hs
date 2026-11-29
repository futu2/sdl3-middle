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
-- >   KeyDown (KeyEvent code _) -> handle code
-- >   _ -> pure ()
module SDL3.High.Events
  ( -- * Polling
    pollEvent
  , pollEvents
  , pumpEvents
  , waitEvent
  , waitEventTimeout

    -- * Events
  , Event (..)
  , KeyEvent (..)
  , Key (..)
  , isKey
  , MouseButton (..)
  , MouseMotion (..)
  , MouseWheel (..)
  , WindowEventType (..)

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

import SDL3.High.Geometry (FPoint (..))
import SDL3.High.Internal (cbool, peekTextConst, throwSdl)
import SDL3.High.Window (WindowId (..))
import SDL3.Sys.Events qualified as SDL
import SDL3.Sys.Keycode qualified as SDL.Keycode
import SDL3.Sys.Keyboard qualified as SDL.Keyboard
import SDL3.Sys.Scancode qualified as SDL.Scancode

-- | The raw SDL event union.
type EventHandle = SDL.SDL_Event

-- | A keyboard action.
data KeyEvent = KeyEvent
  { keyScancode :: !SDL.Scancode.SDL_Scancode
  , keyRepeated :: !Bool
  }
  deriving stock (Eq, Show)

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
  { motionPosition :: !FPoint
  , motionDelta :: !FPoint
  }
  deriving stock (Eq, Show)

-- | A wheel scroll.
data MouseWheel = MouseWheel
  { wheelDelta :: !FPoint
  , wheelFlipped :: !Bool
  , wheelPosition :: !FPoint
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
  | -- | A window changed state.
    WindowEvent WindowId WindowEventType
  | -- | The clipboard changed.
    ClipboardChanged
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

-- | Human-readable name for a keycode, e.g. @Escape@.
keyName :: SDL.Keycode.SDL_Keycode -> IO Text
keyName code = peekTextConst =<< SDL.Keyboard.getKeyNameSafe code

-- | Human-readable name for a physical key, e.g. @Escape@.
scancodeName :: SDL.Scancode.SDL_Scancode -> IO Text
scancodeName code = peekTextConst =<< SDL.Keyboard.getScancodeNameSafe code

-- | Decode the union by reading its discriminant first, then projecting the
-- member that matches. The union is 128 bytes and every member is a prefix of
-- it, so a member paired with its own discriminant is always in bounds.
decodeEvent :: Ptr SDL.SDL_Event -> IO Event
decodeEvent eventPtr = do
  ty <- peek (castPtr eventPtr) :: IO Word32
  case ty of
    256 -> pure Quit
    768 -> KeyDown <$> keyEvent
    769 -> KeyUp <$> keyEvent
    1024 -> mouseMotionEvent
    1025 -> mouseButtonEvent MouseButtonDown
    1026 -> mouseButtonEvent MouseButtonUp
    1027 -> mouseWheelEvent
    771 -> textInputEvent
    513 -> windowEvent ty
    other
      | isWindowType other -> windowEvent other
      | otherwise -> pure (Other other)
 where
  keyEvent = do
    ev <- peek eventPtr
    let SDL.SDL_KeyboardEvent {SDL.scancode = code, SDL.repeat = repeated} = getField @"key" ev
    pure (KeyEvent code (cbool repeated))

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
          , SDL.mouse_x = mx
          , SDL.mouse_y = my
          } = getField @"wheel" ev
    pure
      ( MouseWheelEvent
          ( MouseWheel
              (FPoint (realToFrac x) (realToFrac y))
              False
              (FPoint (realToFrac mx) (realToFrac my))
          )
      )

  textInputEvent = do
    ev <- peek eventPtr
    let SDL.SDL_TextInputEvent {SDL.text = text} = getField @"text" ev
    TextInput <$> peekTextConst text

  windowEvent ty = do
    ev <- peek eventPtr
    let SDL.SDL_WindowEvent {SDL.windowID = ident} = getField @"window" ev
    pure (WindowEvent (WindowId ident) (windowTypeOf ty))

-- | SDL's window event range.
isWindowType :: Word32 -> Bool
isWindowType ty = ty >= 512 && ty <= 560

windowTypeOf :: Word32 -> WindowEventType
windowTypeOf ty = case ty of
  512 -> WindowShown
  513 -> WindowHidden
  514 -> WindowExposed
  515 -> WindowMoved
  516 -> WindowResized
  517 -> WindowMinimized
  518 -> WindowMaximized
  519 -> WindowRestored
  520 -> WindowCloseRequested
  _ -> case ty of
    524 -> WindowFocusGained
    525 -> WindowFocusLost
    526 -> WindowPixelSizeChanged
    561 -> WindowOther
    _ -> WindowOther

buttonOf :: Int -> MouseButton
buttonOf n = case n of
  1 -> ButtonLeft
  2 -> ButtonMiddle
  3 -> ButtonRight
  4 -> ButtonX1
  5 -> ButtonX2
  other -> ButtonOther other

-- | The handful of physical keys a UI typically binds. The full set is
-- available from "SDL3.Sys.Scancode" if a program needs more.
data Key
  = ScancodeEscape
  | ScancodeReturn
  | ScancodeSpace
  | ScancodeTab
  | ScancodeBackspace
  | ScancodeUp
  | ScancodeDown
  | ScancodeLeft
  | ScancodeRight
  | ScancodeA
  | ScancodeB
  | ScancodeC
  | ScancodeD
  | ScancodeE
  | ScancodeF
  | ScancodeG
  | ScancodeH
  | ScancodeI
  | ScancodeJ
  | ScancodeK
  | ScancodeL
  | ScancodeM
  | ScancodeN
  | ScancodeO
  | ScancodeP
  | ScancodeQ
  | ScancodeR
  | ScancodeS
  | ScancodeT
  | ScancodeU
  | ScancodeV
  | ScancodeW
  | ScancodeX
  | ScancodeY
  | ScancodeZ
  | ScancodeNum0
  | ScancodeNum1
  | ScancodeNum2
  | ScancodeNum3
  | ScancodeNum4
  | ScancodeNum5
  | ScancodeNum6
  | ScancodeNum7
  | ScancodeNum8
  | ScancodeNum9
  deriving stock (Eq, Ord, Show, Enum, Bounded)

-- | The SDL scancode for a named key.
keyScancodeOf :: Key -> SDL.Scancode.SDL_Scancode
keyScancodeOf = \case
  ScancodeEscape -> SDL.Scancode.SDL_SCANCODE_ESCAPE
  ScancodeReturn -> SDL.Scancode.SDL_SCANCODE_RETURN
  ScancodeSpace -> SDL.Scancode.SDL_SCANCODE_SPACE
  ScancodeTab -> SDL.Scancode.SDL_SCANCODE_TAB
  ScancodeBackspace -> SDL.Scancode.SDL_SCANCODE_BACKSPACE
  ScancodeUp -> SDL.Scancode.SDL_SCANCODE_UP
  ScancodeDown -> SDL.Scancode.SDL_SCANCODE_DOWN
  ScancodeLeft -> SDL.Scancode.SDL_SCANCODE_LEFT
  ScancodeRight -> SDL.Scancode.SDL_SCANCODE_RIGHT
  ScancodeA -> SDL.Scancode.SDL_SCANCODE_A
  ScancodeB -> SDL.Scancode.SDL_SCANCODE_B
  ScancodeC -> SDL.Scancode.SDL_SCANCODE_C
  ScancodeD -> SDL.Scancode.SDL_SCANCODE_D
  ScancodeE -> SDL.Scancode.SDL_SCANCODE_E
  ScancodeF -> SDL.Scancode.SDL_SCANCODE_F
  ScancodeG -> SDL.Scancode.SDL_SCANCODE_G
  ScancodeH -> SDL.Scancode.SDL_SCANCODE_H
  ScancodeI -> SDL.Scancode.SDL_SCANCODE_I
  ScancodeJ -> SDL.Scancode.SDL_SCANCODE_J
  ScancodeK -> SDL.Scancode.SDL_SCANCODE_K
  ScancodeL -> SDL.Scancode.SDL_SCANCODE_L
  ScancodeM -> SDL.Scancode.SDL_SCANCODE_M
  ScancodeN -> SDL.Scancode.SDL_SCANCODE_N
  ScancodeO -> SDL.Scancode.SDL_SCANCODE_O
  ScancodeP -> SDL.Scancode.SDL_SCANCODE_P
  ScancodeQ -> SDL.Scancode.SDL_SCANCODE_Q
  ScancodeR -> SDL.Scancode.SDL_SCANCODE_R
  ScancodeS -> SDL.Scancode.SDL_SCANCODE_S
  ScancodeT -> SDL.Scancode.SDL_SCANCODE_T
  ScancodeU -> SDL.Scancode.SDL_SCANCODE_U
  ScancodeV -> SDL.Scancode.SDL_SCANCODE_V
  ScancodeW -> SDL.Scancode.SDL_SCANCODE_W
  ScancodeX -> SDL.Scancode.SDL_SCANCODE_X
  ScancodeY -> SDL.Scancode.SDL_SCANCODE_Y
  ScancodeZ -> SDL.Scancode.SDL_SCANCODE_Z
  ScancodeNum0 -> SDL.Scancode.SDL_SCANCODE_0
  ScancodeNum1 -> SDL.Scancode.SDL_SCANCODE_1
  ScancodeNum2 -> SDL.Scancode.SDL_SCANCODE_2
  ScancodeNum3 -> SDL.Scancode.SDL_SCANCODE_3
  ScancodeNum4 -> SDL.Scancode.SDL_SCANCODE_4
  ScancodeNum5 -> SDL.Scancode.SDL_SCANCODE_5
  ScancodeNum6 -> SDL.Scancode.SDL_SCANCODE_6
  ScancodeNum7 -> SDL.Scancode.SDL_SCANCODE_7
  ScancodeNum8 -> SDL.Scancode.SDL_SCANCODE_8
  ScancodeNum9 -> SDL.Scancode.SDL_SCANCODE_9

-- | Test whether a key event is for a particular key.
isKey :: KeyEvent -> Key -> Bool
isKey event key = keyScancode event == keyScancodeOf key
