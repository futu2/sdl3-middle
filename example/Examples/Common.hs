-- | Shared scaffolding for the ported SDL3 examples.
--
-- Each module in this tree mirrors one program from SDL's own @examples/@
-- directory. Those use the @SDL_AppInit@ / @SDL_AppEvent@ / @SDL_AppIterate@ /
-- @SDL_AppQuit@ callback protocol; this module turns it into a plain loop, so
-- an example body can stay close to the C original instead of repeating the
-- window, event and teardown plumbing.
module Examples.Common
  ( Env (..)
  , Example (..)
  , mkExample
  , isQuitEvent
  , isEscape
  , checkerPixels
  , checkerTexture
  , rgbF
  ) where

import Data.IORef (IORef, newIORef, readIORef)
import Data.Text (Text)
import Data.Word (Word32)
import Foreign.Marshal.Alloc (mallocBytes)
import Foreign.Ptr (Ptr, castPtr)
import Foreign.Storable (pokeElemOff)
import Prelude hiding (init, quit)

import SDL3.High
import SDL3.High.Time qualified as Time

-- | What every example receives once its window and renderer exist.
data Env = Env
  { envWindow :: Window
  , envRenderer :: Renderer
  , envVersion :: Version
  , envQuit :: IORef Bool
  }

-- | An example whose per-frame state is hidden behind a closure.
--
-- The C originals keep their state in file-scope statics. Hiding it behind a
-- closure lets every example be stored in one list, whatever its state type.
data Example = Example
  { exampleTitle :: Text
  , exampleSize :: Size
  , exampleRun :: IO ()
  }

-- | Build an 'Example' from the callback protocol.
mkExample
  :: Text
  -- ^ window title, matching SDL's @examples/...@ path
  -> Size
  -> (Env -> IO state)
  -> (Env -> state -> Event -> IO ())
  -> (Env -> state -> IO ())
  -> Example
mkExample exampleTitle exampleSize appInit appEvent appFrame =
  Example
    { exampleTitle
    , exampleSize
    , exampleRun = withSdl [Video, Events] do
        setAppMetadata
          AppMetadata
            { appName = exampleTitle
            , appVersion = "1.0"
            , appIdentifier = "com.example." <> exampleTitle
            }
        withWindow
          defaultWindowConfig
            { cfgTitle = exampleTitle
            , cfgSize = exampleSize
            , cfgFlags = flagResizable
            }
          \window ->
            withRenderer window \renderer -> do
              setLogicalSize renderer exampleSize
              quitRef <- newIORef False
              version <- getVersion
              let env = Env {envWindow = window, envRenderer = renderer, envVersion = version, envQuit = quitRef}
              state <- appInit env
              loop env state appEvent appFrame
    }
 where
  loop env state onEvent onFrame = do
    frameStart <- Time.now
    events <- pollEvents
    mapM_ (onEvent env state) events
    stop <- readIORef (envQuit env)
    if stop || any isQuitEvent events
      then pure ()
      else do
        onFrame env state
        present (envRenderer env)
        elapsed <- Time.nanosSince frameStart
        Time.limitFrameRate 60 elapsed
        loop env state onEvent onFrame

-- | Should the example stop? Both the window close button and @Esc@ count.
isQuitEvent :: Event -> Bool
isQuitEvent Quit = True
isQuitEvent event = isEscape event

-- | Is this the Escape key going down?
isEscape :: Event -> Bool
isEscape (KeyDown k) = isKey k ScancodeEscape
isEscape _ = False

-- | A float colour from 0-255 components.
rgbF :: Int -> Int -> Int -> FColor
rgbF r g b = toFColor (rgb (fromIntegral r) (fromIntegral g) (fromIntegral b))

-- | A pixel buffer holding a checkerboard, in @RGBA8888@.
--
-- This stands in for the @sample.png@ the C examples load: the bindings do
-- not include SDL_image, so examples that need an image generate one.
checkerPixels :: Int -> Int -> Int -> IO (Ptr Word32)
checkerPixels width height cell = do
  let bytes = max 1 (width * height * 4)
  buf <- mallocBytes bytes
  mapM_ (write buf) [0 .. width * height - 1]
  pure (castPtr buf)
 where
  write buf i = do
    let x = i `mod` width
        y = i `div` width
        on = ((x `div` cell) + (y `div` cell)) `mod` 2 == 0
        c = if on then 0xFFFFFFFF else 0xFF3F6FA8
    pokeElemOff (buf :: Ptr Word32) i c

-- | Build a texture holding a checkerboard.
checkerTexture :: Renderer -> Int -> Int -> IO Texture
checkerTexture renderer width height = do
  pixels <- checkerPixels width height 32
  tex <- createTexture renderer rgba8888 TextureStatic (Size (fromIntegral width) (fromIntegral height))
  updateTexture tex (Rect 0 0 (fromIntegral width) (fromIntegral height)) pixels (width * 4)
  pure tex
