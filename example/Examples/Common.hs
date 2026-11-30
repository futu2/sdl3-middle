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
  , mkExampleWith
  , isQuitEvent
  , isEscape
  , checkerPixels
  , checkerTexture
  , rgbF
  , oscillatingScale
  ) where

import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Text (Text)
import Data.Word (Word32, Word64)
import Foreign.Marshal.Alloc (mallocBytes)
import Foreign.Ptr (Ptr, castPtr)
import Foreign.Storable (pokeElemOff)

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
mkExample title size onInit onEvent onFrame =
  mkExampleWith
    title
    size
    onInit
    (\env state event -> onEvent env state event >> pure state)
    (\env state -> onFrame env state >> pure state)

-- | Like 'mkExample', but both callbacks may return a new state.
mkExampleWith
  :: Text
  -> Size
  -> (Env -> IO state)
  -> (Env -> state -> Event -> IO state)
  -> (Env -> state -> IO state)
  -> Example
mkExampleWith title size onInit onEvent onFrame =
  Example
    { exampleTitle = title
    , exampleSize = size
    , exampleRun = withSdl [Video, Events] do
        setAppMetadata
          AppMetadata
            { appName = title
            , appVersion = "1.0"
            , appIdentifier = "com.example." <> title
            }
        withWindow
          defaultWindowConfig
            { cfgTitle = title
            , cfgSize = size
            , cfgFlags = flagResizable
            }
          \window ->
            withRenderer window \renderer -> do
              setLogicalSize renderer size
              quitRef <- newIORef False
              version <- getVersion
              let env = Env {envWindow = window, envRenderer = renderer, envVersion = version, envQuit = quitRef}
              initial <- onInit env
              stateRef <- newIORef initial
              loop env stateRef
    }
 where
  loop env stateRef = do
    frameStart <- Time.now
    events <- pollEvents
    state <- readIORef stateRef
    state' <- foldEvents env onEvent state events
    writeIORef stateRef state'
    stop <- readIORef (envQuit env)
    if stop || any isQuitEvent events
      then pure ()
      else do
        next <- onFrame env state'
        writeIORef stateRef next
        present (envRenderer env)
        elapsed <- Time.nanosSince frameStart
        Time.limitFrameRate 60 elapsed
        loop env stateRef

  foldEvents _ _ st [] = pure st
  foldEvents env onEvent st (event : rest) = do
    st' <- onEvent env st event
    foldEvents env onEvent st' rest

-- | Should the example stop? Both the window close button and @Esc@ count.
isQuitEvent :: Event -> Bool
isQuitEvent Quit = True
isQuitEvent event = isEscape event

-- | Is this the Escape key going down?
isEscape :: Event -> Bool
isEscape (KeyDown k) = isKey k ScancodeEscape
isEscape _ = False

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

-- | A float colour from 0-255 components.
rgbF :: Int -> Int -> Int -> FColor
rgbF r g b = toFColor (rgb (fromIntegral r) (fromIntegral g) (fromIntegral b))

-- | A pixel buffer holding a checkerboard, in @RGBA8888@.
--
-- This stands in for the @sample.png@ the C examples load: the bindings do
-- not include SDL_image, so examples that need an image generate one.
checkerPixels :: Int -> Int -> Int -> IO (Ptr Word32)
checkerPixels width height cell = do
  buf <- mallocBytes (max 1 (width * height * 4)) :: IO (Ptr Word32)
  mapM_ (write buf) [0 .. width * height - 1]
  pure (castPtr buf)
 where
  write buf i = do
    let x = i `mod` width
        y = i `div` width
        on = ((x `div` cell) + (y `div` cell)) `mod` 2 == 0
        c = if on then 0xFFFFFFFF else 0xFF3F6FA8
    pokeElemOff buf i c

-- | Build a texture holding a checkerboard.
checkerTexture :: Renderer -> Int -> Int -> IO Texture
checkerTexture renderer width height = do
  pixels <- checkerPixels width height 32
  tex <- createTexture renderer rgba8888 TextureStatic (Size (fromIntegral width) (fromIntegral height))
  updateTexture tex (Rect 0 0 (fromIntegral width) (fromIntegral height)) pixels (width * 4)
  pure tex
