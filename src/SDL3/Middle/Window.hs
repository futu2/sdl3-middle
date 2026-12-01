-- | Windows: creation, configuration and lifecycle.
--
-- A 'Window' owns an SDL window. 'withWindow' brackets its lifetime, and the
-- record-based 'WindowConfig' keeps the many optional settings readable:
--
-- > withWindow defaultWindowConfig {title = "demo", size = Size 640 480} \win -> do
-- >   ...
--
-- SDL's window calls are main-thread only. This module turns their status
-- results into 'SDL3.Middle.Internal.SdlException' and hides the raw pointers,
-- except for the escape hatch 'windowHandle'.
module SDL3.Middle.Window
  ( -- * Types
    Window
  , WindowConfig (..)
  , defaultWindowConfig
  , WindowFlag (..)

    -- * Flags
  , flagResizable
  , flagBorderless
  , flagHidden
  , flagHighPixelDensity
  , flagTransparent
  , flagAlwaysOnTop
  , flagUtility

    -- * Creation
  , withWindow
  , createWindow
  , destroyWindow

    -- * Identity
  , WindowId (..)
  , getWindowId
  , windowFromId
  , getWindowTitle
  , setWindowTitle

    -- * Geometry
  , getWindowSize
  , resizeWindow
  , getWindowPosition
  , moveWindow
  , getWindowFlags
  , hasFlag

    -- * Visibility and state
  , showWindow
  , hideWindow
  , maximizeWindow
  , minimizeWindow
  , restoreWindow
  , setFullscreen
  , isFullscreen

    -- * Reconfiguration
  , applyWindowConfig

    -- * Escape hatch
  , WindowHandle
  , windowHandle
  ) where

import Control.Exception (bracket)
import Data.Bits ((.&.))
import Data.Int (Int32)
import Data.Text (Text)
import Foreign.Marshal.Alloc (alloca)
import Foreign.C.Types (CInt)
import Foreign.Ptr (Ptr, nullPtr)
import Foreign.Storable (peek)

import SDL3.Middle.Geometry (Point (..), Size (..))
import SDL3.Middle.Internal
  ( check
  , checkPtr
  , constPtr
  , peekTextConst
  , toCInt32
  , withText
  )
import SDL3.Sys.Video qualified as SDL

-- | The raw SDL window type, for the rare call this module does not wrap.
type WindowHandle = Ptr SDL.SDL_Window

-- | A window created by SDL.
newtype Window = Window WindowHandle

-- | The raw SDL window pointer, for calls this library does not wrap.
windowHandle :: Window -> WindowHandle
windowHandle (Window ptr) = ptr

instance Show Window where
  show (Window ptr) = "Window " <> show ptr

-- | Window creation flags. Combine with 'Semigroup' '(<>)'.
newtype WindowFlag = WindowFlag {unwrapWindowFlag :: SDL.SDL_WindowFlags}
  deriving stock (Eq, Ord, Show)

instance Semigroup WindowFlag where
  WindowFlag a <> WindowFlag b = WindowFlag (a `plusFlag` b)
   where
    plusFlag x y = x + y

instance Monoid WindowFlag where
  mempty = WindowFlag 0

flagResizable, flagBorderless, flagHidden, flagHighPixelDensity, flagTransparent, flagAlwaysOnTop, flagUtility :: WindowFlag
flagResizable = WindowFlag SDL.SDL_WINDOW_RESIZABLE
flagBorderless = WindowFlag SDL.SDL_WINDOW_BORDERLESS
flagHidden = WindowFlag SDL.SDL_WINDOW_HIDDEN
flagHighPixelDensity = WindowFlag SDL.SDL_WINDOW_HIGH_PIXEL_DENSITY
flagTransparent = WindowFlag SDL.SDL_WINDOW_TRANSPARENT
flagAlwaysOnTop = WindowFlag SDL.SDL_WINDOW_ALWAYS_ON_TOP
flagUtility = WindowFlag SDL.SDL_WINDOW_UTILITY

-- | Everything needed to create a window.
data WindowConfig = WindowConfig
  { title :: !Text
  , size :: !Size
  , flags :: !WindowFlag
  , position :: !(Maybe Point)
  }
  deriving stock (Eq, Show)

-- | 640×480, titled @sdl3@, with no special flags.
defaultWindowConfig :: WindowConfig
defaultWindowConfig =
  WindowConfig
    { title = "sdl3"
    , size = Size 640 480
    , flags = mempty
    , position = Nothing
    }

-- | Create a window, run an action with it, and destroy it afterwards.
withWindow :: WindowConfig -> (Window -> IO a) -> IO a
withWindow config = bracket (createWindow config) destroyWindow

-- | Create a window from a 'WindowConfig'.
createWindow :: WindowConfig -> IO Window
createWindow config =
  withText config.title \title -> do
    ptr <-
      SDL.createWindowSafe
        (constPtr title)
        config.size.w
        config.size.h
        let WindowFlag f = config.flags in f
    Window <$> checkPtr "SDL_CreateWindow" ptr

-- | Destroy a window.
destroyWindow :: Window -> IO ()
destroyWindow (Window ptr) = SDL.destroyWindow ptr

-- | The title the window currently has.
getWindowTitle :: Window -> IO Text
getWindowTitle (Window ptr) = peekTextConst =<< SDL.getWindowTitle ptr

-- | Rename a window.
setWindowTitle :: Window -> Text -> IO ()
setWindowTitle (Window ptr) title =
  withText title \cstr ->
    SDL.setWindowTitle ptr (constPtr cstr)
      >>= check "SDL_SetWindowTitle"

-- | The window's client area.
getWindowSize :: Window -> IO Size
getWindowSize (Window ptr) =
  alloca \w -> alloca \h -> do
    ok <- SDL.getWindowSize ptr w h
    check "SDL_GetWindowSize" ok
    Size <$> peekCInt w <*> peekCInt h

-- | Request a new client-area size.
resizeWindow :: Window -> Size -> IO ()
resizeWindow (Window ptr) (Size w h) =
  SDL.setWindowSize ptr (toCInt32 (fromIntegral w)) (toCInt32 (fromIntegral h))
    >>= check "SDL_SetWindowSize"

-- | The window's position in virtual-desktop coordinates.
getWindowPosition :: Window -> IO Point
getWindowPosition (Window ptr) =
  alloca \x -> alloca \y -> do
    ok <- SDL.getWindowPosition ptr x y
    check "SDL_GetWindowPosition" ok
    Point <$> peekCInt x <*> peekCInt y

-- | Move the window.
moveWindow :: Window -> Point -> IO ()
moveWindow (Window ptr) (Point x y) =
  SDL.setWindowPosition ptr x y >>= check "SDL_SetWindowPosition"

-- | The window's current flags.
getWindowFlags :: Window -> IO WindowFlag
getWindowFlags (Window ptr) = WindowFlag <$> SDL.getWindowFlags ptr

-- | Test one flag against the window's current state.
hasFlag :: Window -> WindowFlag -> IO Bool
hasFlag win (WindowFlag flag) = do
  WindowFlag current <- getWindowFlags win
  pure (current .&. flag == flag)

-- | Map the window.
showWindow :: Window -> IO ()
showWindow (Window ptr) = SDL.showWindow ptr >>= check "SDL_ShowWindow"

-- | Unmap the window.
hideWindow :: Window -> IO ()
hideWindow (Window ptr) = SDL.hideWindow ptr >>= check "SDL_HideWindow"

-- | Maximise the window.
maximizeWindow :: Window -> IO ()
maximizeWindow (Window ptr) = SDL.maximizeWindow ptr >>= check "SDL_MaximizeWindow"

-- | Minimise the window.
minimizeWindow :: Window -> IO ()
minimizeWindow (Window ptr) = SDL.minimizeWindow ptr >>= check "SDL_MinimizeWindow"

-- | Restore the window from maximised or minimised state.
restoreWindow :: Window -> IO ()
restoreWindow (Window ptr) = SDL.restoreWindow ptr >>= check "SDL_RestoreWindow"

-- | Toggle fullscreen.
setFullscreen :: Window -> Bool -> IO ()
setFullscreen (Window ptr) enabled =
  SDL.setWindowFullscreen ptr enabled >>= check "SDL_SetWindowFullscreen"

-- | Is the window fullscreen?
isFullscreen :: Window -> IO Bool
isFullscreen win = hasFlag win (WindowFlag SDL.SDL_WINDOW_FULLSCREEN)

-- | A window's numeric identifier, which is what events carry.
newtype WindowId = WindowId {unwrapWindowId :: SDL.SDL_WindowID}
  deriving stock (Eq, Ord, Show)

-- | The window's identifier.
getWindowId :: Window -> IO WindowId
getWindowId (Window ptr) = WindowId <$> SDL.getWindowID ptr

-- | Look a window back up from an identifier, as carried by events.
windowFromId :: WindowId -> IO (Maybe Window)
windowFromId (WindowId ident) = do
  ptr <- SDL.getWindowFromID ident
  pure (if ptr == nullPtr then Nothing else Just (Window ptr))

-- | Apply a configuration to an existing window: resize, retitle, and — when
-- the config names one — move it.
applyWindowConfig :: WindowConfig -> Window -> IO ()
applyWindowConfig config win = do
  resizeWindow win (config.size)
  setWindowTitle win (config.title)
  case config.position of
    Nothing -> pure ()
    Just pos -> moveWindow win pos

-- | Peek a C int and widen it to 'Int32'.
peekCInt :: Ptr CInt -> IO Int32
peekCInt = fmap fromIntegral . peek
