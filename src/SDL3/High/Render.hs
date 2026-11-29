-- | The 2D renderer: clearing, drawing primitives, and presenting frames.
--
-- A 'Renderer' is created against a 'Window' (or a surface, for headless
-- work) and owns a GPU or software backbuffer. Nothing becomes visible until
-- 'present' is called, which is the natural frame boundary:
--
-- > withRenderer window \r -> do
-- >   clear r black
-- >   fillRect r (frectAt (fpoint 10 10) (Size 100 50)) red
-- >   present r
--
-- Every drawing call returns @()@ and throws on failure: a caller cannot
-- recover from a broken renderer, so the raw status is not worth surfacing.
module SDL3.High.Render
  ( -- * Types
    Renderer

    -- * Creation
  , withRenderer
  , createRenderer
  , createSoftwareRenderer
  , destroyRenderer

    -- * Raw handle
  , RendererHandle
  , rendererHandle

    -- * Surfaces

    -- * Frames
  , clear
  , setDrawColor
  , present

    -- * Drawing
  , drawPoint
  , drawPoints
  , drawLine
  , drawLines
  , drawRect
  , fillRect
  , drawRects
  , fillRects

    -- * Clipping and blending
  , setClipRect
  , getClipRect
  , disableClip
  , BlendMode (..)
  , setBlendMode

    -- * Logical presentation
  , setLogicalSize
  , disableLogicalSize

    -- * Queries
  , getOutputSize
  , setVSync
  , getVSync

    -- * Reading pixels back
  , readPixels
  , readPixel

    -- * Escape hatch
  , withSDLFRect
  , withSDLRect
  ) where

import Control.Exception (bracket)
import Data.Int (Int32)
import Foreign.Marshal.Alloc (alloca)
import Foreign.Marshal.Array (allocaArray, pokeArray)
import Foreign.Ptr (Ptr, nullPtr)
import Foreign.Storable (peek, poke, pokeElemOff)

import SDL3.High.Color (Color (..))
import SDL3.High.Geometry
  ( FRect
  , Rect
  , Size (..)
  , fromSDLRect
  , toSDLRect
  , toSDLFRect
  )
import SDL3.High.Internal (check, checkPtr, constPtr, PtrConst, peekWidth)
import SDL3.High.Window (Window, windowHandle)
import SDL3.Sys.Blendmode qualified as SDL.Blendmode
import SDL3.Sys.Rect qualified as SDL.Rect
import SDL3.Sys.Render qualified as SDL
import SDL3.Sys.Surface qualified as SDL.Surface

-- | The raw SDL renderer type, for the rare call this module does not wrap.
type RendererHandle = Ptr SDL.SDL_Renderer

-- | A 2D rendering context.
newtype Renderer = Renderer {rendererHandle :: RendererHandle}

instance Show Renderer where
  show (Renderer ptr) = "Renderer " <> show ptr

-- | Create the best renderer SDL can find for a window.
createRenderer :: Window -> IO Renderer
createRenderer window = do
  ptr <- SDL.createRendererSafe (windowHandle window) (constPtr nullPtr)
  Renderer <$> checkPtr "SDL_CreateRenderer" ptr

-- | Create a renderer for a window, run an action, and destroy it afterwards.
withRenderer :: Window -> (Renderer -> IO a) -> IO a
withRenderer window = bracket (createRenderer window) destroyRenderer

-- | Create a software renderer drawing into a surface, for headless work.
createSoftwareRenderer :: Ptr SDL.Surface.SDL_Surface -> IO Renderer
createSoftwareRenderer surface = do
  ptr <- SDL.createSoftwareRendererSafe surface
  Renderer <$> checkPtr "SDL_CreateSoftwareRenderer" ptr

-- | Destroy a renderer.
destroyRenderer :: Renderer -> IO ()
destroyRenderer (Renderer ptr) = SDL.destroyRenderer ptr

-- | Clear the whole target to a colour.
clear :: Renderer -> Color -> IO ()
clear (Renderer ptr) colour = do
  let Color r g b a = colour
  SDL.setRenderDrawColor ptr r g b a >>= check "SDL_SetRenderDrawColor"
  SDL.renderClear ptr >>= check "SDL_RenderClear"

-- | Set the colour that subsequent primitives use.
setDrawColor :: Renderer -> Color -> IO ()
setDrawColor (Renderer ptr) (Color r g b a) =
  SDL.setRenderDrawColor ptr r g b a >>= check "SDL_SetRenderDrawColor"

-- | Show the composed backbuffer and begin the next frame.
present :: Renderer -> IO ()
present (Renderer ptr) = SDL.renderPresent ptr >>= check "SDL_RenderPresent"

-- | Draw a single point in the current colour.
drawPoint :: Renderer -> Float -> Float -> IO ()
drawPoint (Renderer ptr) x y = SDL.renderPoint ptr x y >>= check "SDL_RenderPoint"

-- | Draw a batch of points in the current colour.
drawPoints :: Renderer -> [(Float, Float)] -> IO ()
drawPoints (Renderer ptr) points =
  withFPoints points \array count ->
    SDL.renderPoints ptr (constPtr array) count
      >>= check "SDL_RenderPoints"

-- | Draw a line in the current colour.
drawLine :: Renderer -> Float -> Float -> Float -> Float -> IO ()
drawLine (Renderer ptr) x1 y1 x2 y2 =
  SDL.renderLine ptr x1 y1 x2 y2 >>= check "SDL_RenderLine"

-- | Draw several connected line segments.
drawLines :: Renderer -> [(Float, Float)] -> IO ()
drawLines (Renderer ptr) points =
  withFPoints points \array count ->
    SDL.renderLines ptr (constPtr array) count
      >>= check "SDL_RenderLines"

-- | Outline a rectangle in the current colour.
drawRect :: Renderer -> FRect -> IO ()
drawRect (Renderer ptr) r =
  withSDLFRect r \crect -> SDL.renderRect ptr crect >>= check "SDL_RenderRect"

-- | Fill a rectangle with the current colour.
fillRect :: Renderer -> FRect -> IO ()
fillRect (Renderer ptr) r =
  withSDLFRect r \crect -> SDL.renderFillRect ptr crect >>= check "SDL_RenderFillRect"

-- | Outline several rectangles.
drawRects :: Renderer -> [FRect] -> IO ()
drawRects (Renderer ptr) rects =
  withSDLFRects rects \array count ->
    SDL.renderRects ptr array count
      >>= check "SDL_RenderRects"

-- | Fill several rectangles.
fillRects :: Renderer -> [FRect] -> IO ()
fillRects (Renderer ptr) rects =
  withSDLFRects rects \array count ->
    SDL.renderFillRects ptr array count
      >>= check "SDL_RenderFillRects"

-- | How source pixels combine with the target.
data BlendMode
  = -- | Overwrite the target.
    BlendNone
  | -- | Standard source-over alpha blending.
    BlendAlpha
  | -- | Additive blending.
    BlendAdd
  | -- | Multiplicative blending.
    BlendMultiply
  deriving stock (Eq, Ord, Show, Enum, Bounded)

blendModeValue :: BlendMode -> SDL.Blendmode.SDL_BlendMode
blendModeValue mode = case mode of
  BlendNone -> SDL.Blendmode.SDL_BLENDMODE_NONE
  BlendAlpha -> SDL.Blendmode.SDL_BLENDMODE_BLEND
  BlendAdd -> SDL.Blendmode.SDL_BLENDMODE_ADD
  BlendMultiply -> SDL.Blendmode.SDL_BLENDMODE_MUL

-- | Set the blend mode for subsequent drawing.
setBlendMode :: Renderer -> BlendMode -> IO ()
setBlendMode (Renderer ptr) mode =
  SDL.setRenderDrawBlendMode ptr (blendModeValue mode)
    >>= check "SDL_SetRenderDrawBlendMode"

-- | Restrict drawing to a rectangle in output pixels.
setClipRect :: Renderer -> Rect -> IO ()
setClipRect (Renderer ptr) r =
  withSDLRect r \crect -> SDL.setRenderClipRect ptr crect >>= check "SDL_SetRenderClipRect"

-- | Remove the clip rectangle.
disableClip :: Renderer -> IO ()
disableClip (Renderer ptr) =
  SDL.setRenderClipRect ptr (constPtr nullPtr)
    >>= check "SDL_SetRenderClipRect"

-- | The current clip rectangle, if clipping is enabled.
getClipRect :: Renderer -> IO (Maybe Rect)
getClipRect (Renderer ptr) = do
  enabled <- SDL.renderClipEnabled ptr
  if not enabled
    then pure Nothing
    else
      alloca \out -> do
        ok <- SDL.getRenderClipRect ptr out
        check "SDL_GetRenderClipRect" ok
        Just . fromSDLRect <$> peek (out :: Ptr SDL.Rect.SDL_Rect)

-- | Access the renderer's current target as a pixel buffer.
--
-- This is a slow operation — SDL synchronises with the GPU — so it is for
-- screenshots and tests, not for a frame loop.
readPixels :: Renderer -> IO (Ptr SDL.Surface.SDL_Surface)
readPixels (Renderer ptr) = do
  surface <- SDL.renderReadPixelsSafe ptr (constPtr nullPtr)
  checkPtr "SDL_RenderReadPixels" surface

-- | Read one pixel from the renderer's current target.
readPixel :: Renderer -> Int -> Int -> IO Color
readPixel renderer x y = do
  surface <- readPixels renderer
  alloca \r -> alloca \g -> alloca \b -> alloca \a -> do
    ok <- SDL.Surface.readSurfacePixelSafe surface (fromIntegral x) (fromIntegral y) r g b a
    check "SDL_ReadSurfacePixel" ok
    Color
      <$> (fromIntegral <$> peek r)
      <*> (fromIntegral <$> peek g)
      <*> (fromIntegral <$> peek b)
      <*> (fromIntegral <$> peek a)


-- | Run a callback with a stack-allocated SDL rectangle.
withSDLRect :: Rect -> (PtrConst SDL.Rect.SDL_Rect -> IO a) -> IO a
withSDLRect r act = alloca \ptr -> poke ptr (toSDLRect r) >> act (constPtr ptr)

-- | Run a callback with a stack-allocated SDL float rectangle.
withSDLFRect :: FRect -> (PtrConst SDL.Rect.SDL_FRect -> IO a) -> IO a
withSDLFRect r act = alloca \ptr -> poke ptr (toSDLFRect r) >> act (constPtr ptr)

withSDLFRects :: [FRect] -> (PtrConst SDL.Rect.SDL_FRect -> Int32 -> IO a) -> IO a
withSDLFRects rects act =
  allocaArray (max 1 (length rects)) \ptr -> do
    pokeArray ptr (toSDLFRect <$> rects)
    act (constPtr ptr) (fromIntegral (length rects))

withFPoints :: [(Float, Float)] -> (Ptr SDL.Rect.SDL_FPoint -> Int32 -> IO a) -> IO a
withFPoints points act =
  allocaArray (max 1 (length points)) \ptr -> do
    mapM_ (\(i, (x, y)) -> pokeElemOff ptr i (SDL.Rect.SDL_FPoint (realToFrac x) (realToFrac y))) (zip [0 ..] points)
    act ptr (fromIntegral (length points))

-- | Present a fixed logical resolution that SDL scales to the real output.
setLogicalSize :: Renderer -> Size -> IO ()
setLogicalSize (Renderer ptr) (Size w h) =
  SDL.setRenderLogicalPresentation ptr w h SDL.SDL_LOGICAL_PRESENTATION_LETTERBOX
    >>= check "SDL_SetRenderLogicalPresentation"

-- | Draw in output pixels again.
disableLogicalSize :: Renderer -> IO ()
disableLogicalSize (Renderer ptr) =
  SDL.setRenderLogicalPresentation ptr 0 0 SDL.SDL_LOGICAL_PRESENTATION_DISABLED
    >>= check "SDL_SetRenderLogicalPresentation"

-- | The renderer's output size in pixels.
getOutputSize :: Renderer -> IO Size
getOutputSize (Renderer ptr) =
  alloca \w -> alloca \h -> do
    ok <- SDL.getRenderOutputSize ptr w h
    check "SDL_GetRenderOutputSize" ok
    Size <$> peekWidth w <*> peekWidth h

-- | Request vertical sync.
setVSync :: Renderer -> Bool -> IO ()
setVSync (Renderer ptr) enabled =
  SDL.setRenderVSync ptr (if enabled then 1 else 0) >>= check "SDL_SetRenderVSync"

-- | The current VSync interval: 0 when disabled, 1 when enabled.
getVSync :: Renderer -> IO Int
getVSync (Renderer ptr) =
  alloca \out -> do
    ok <- SDL.getRenderVSync ptr out
    check "SDL_GetRenderVSync" ok
    fromIntegral <$> peekWidth out
