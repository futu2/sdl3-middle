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
module SDL3.Middle.Render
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
  , rendererName

    -- * Frames
  , clear
  , clearWithCurrent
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

    -- * Scale
  , setRenderScale

    -- * Logical presentation
  , setLogicalSize
  , setIntegerLogicalSize
  , windowToRenderPoint
  , setRenderTarget
  , disableLogicalSize

    -- * Queries
  , getOutputSize
  , setVSync
  , getVSync

    -- * Textures
  , Texture
  , TextureHandle
  , textureHandle
  , setTextureNearest
  , createTexture
  , createTextureFromSurface
  , updateTexture
  , destroyTexture
  , getTextureSize
  , drawTexture
  , drawTextureAt
  , drawTextureEx
  , drawTextureRotated
  , drawTextureAffine
  , FlipMode (..)
  , Vertex (..)
  , drawGeometry
  , TextureAccess (..)
  , setTextureBlendMode
  , setTextureColorMod
  , setTextureAlphaMod

    -- * Float draw colours
  , setDrawColorFloat

    -- * Viewport
  , setViewport
  , getViewport
  , disableViewport

    -- * Debug text
  , drawDebugText

    -- * Reading pixels back
  , withReadPixels
  , readPixel

    -- * Escape hatch
  , withSDLFRect
  , withSDLRect
  ) where

import Control.Exception (bracket)
import Data.Int (Int32)
import Foreign.C.Types (CFloat)
import Foreign.Marshal.Alloc (alloca)
import Foreign.Marshal.Array (allocaArray, pokeArray)
import Foreign.Ptr (Ptr, castPtr, nullPtr)
import Foreign.Storable (peek, poke, pokeElemOff)

import Data.Text (Text)
import SDL3.Middle.Color (Color (..), FColor, PixelFormat (..), toSDLFColor)
import SDL3.Middle.Geometry
  ( FPoint (..)
  , FRect
  , Rect
  , Size (..)
  , fromSDLRect
  , toSDLRect
  , toSDLFRect
  )
import SDL3.Middle.Internal (check, checkPtr, constPtr, PtrConst, peekTextConst, peekWidth, withText)
import SDL3.Middle.Window (Window, windowHandle)
import SDL3.Sys.Blendmode qualified as SDL.Blendmode
import SDL3.Sys.Rect qualified as SDL.Rect
import SDL3.Sys.Render qualified as SDL
import SDL3.Sys.Surface qualified as SDL.Surface

-- | The raw SDL renderer type, for the rare call this module does not wrap.
type RendererHandle = Ptr SDL.SDL_Renderer

-- | A 2D rendering context.
newtype Renderer = Renderer RendererHandle

-- | The raw SDL renderer pointer, for calls this library does not wrap.
rendererHandle :: Renderer -> RendererHandle
rendererHandle (Renderer ptr) = ptr

-- | Name of the renderer backend.
rendererName :: Renderer -> IO Text
rendererName (Renderer ptr) = SDL.getRendererNameSafe ptr >>= peekTextConst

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
-- | Clear the whole target using the colour already set by 'setDrawColor' or
-- 'setDrawColorFloat' — the equivalent of C's @SDL_RenderClear@.
clearWithCurrent :: Renderer -> IO ()
clearWithCurrent (Renderer ptr) = SDL.renderClear ptr >>= check "SDL_RenderClear"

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

-- * Textures

-- | The raw SDL texture type.
type TextureHandle = Ptr SDL.SDL_Texture

-- | Pixel data uploaded to the renderer's backend.
newtype Texture = Texture TextureHandle

-- | The raw SDL texture pointer, for calls this library does not wrap.
textureHandle :: Texture -> TextureHandle
textureHandle (Texture ptr) = ptr

-- | Sample the texture without interpolation.
setTextureNearest :: Texture -> IO ()
setTextureNearest (Texture ptr) =
  SDL.setTextureScaleModeSafe ptr SDL.Surface.SDL_SCALEMODE_NEAREST >>= check "SDL_SetTextureScaleMode"

instance Show Texture where
  show (Texture ptr) = "Texture " <> show ptr

-- | How a texture's pixel data may be used.
data TextureAccess
  = -- | Uploaded once, drawn often.
    TextureStatic
  | -- | Lockable, for direct pixel writes.
    TextureStreaming
  | -- | Renderable as a target.
    TextureTarget
  deriving stock (Eq, Ord, Show, Enum, Bounded)

textureAccessValue :: TextureAccess -> SDL.SDL_TextureAccess
textureAccessValue access = case access of
  TextureStatic -> SDL.SDL_TEXTUREACCESS_STATIC
  TextureStreaming -> SDL.SDL_TEXTUREACCESS_STREAMING
  TextureTarget -> SDL.SDL_TEXTUREACCESS_TARGET

-- | Allocate an empty texture in the given pixel format.
createTexture :: Renderer -> PixelFormat -> TextureAccess -> Size -> IO Texture
createTexture (Renderer ptr) (PixelFormat fmt) access (Size w h) = do
  tex <- SDL.createTextureSafe ptr fmt (textureAccessValue access) w h
  Texture <$> checkPtr "SDL_CreateTexture" tex

-- | Create a texture from a surface's pixels.
createTextureFromSurface :: Renderer -> Ptr SDL.Surface.SDL_Surface -> IO Texture
createTextureFromSurface (Renderer ptr) surface = do
  tex <- SDL.createTextureFromSurfaceSafe ptr surface
  Texture <$> checkPtr "SDL_CreateTextureFromSurface" tex

-- | Replace part of a texture's pixels.
--
-- The pointer must reference @height@ rows of @pitch@ bytes each, in the
-- texture's pixel format. It is only read during the call.
updateTexture :: Texture -> Rect -> Ptr a -> Int -> IO ()
updateTexture (Texture ptr) r pixels pitch =
  withSDLRect r \crect ->
    SDL.updateTextureSafe ptr crect (constPtr (castPtr pixels)) (fromIntegral pitch)
      >>= check "SDL_UpdateTexture"

-- | Free a texture.
destroyTexture :: Texture -> IO ()
destroyTexture (Texture ptr) = SDL.destroyTexture ptr

-- | The texture's dimensions in pixels.
getTextureSize :: Texture -> IO Size
getTextureSize (Texture ptr) =
  alloca \w -> alloca \h -> do
    ok <- SDL.getTextureSizeSafe ptr w h
    check "SDL_GetTextureSize" ok
    Size <$> peekFloatSize w <*> peekFloatSize h
 where
  peekFloatSize p = (round :: CFloat -> Int32) <$> peek p

-- | Draw a whole texture into a destination rectangle.
drawTextureEx :: Renderer -> Texture -> Maybe FRect -> Maybe FRect -> IO ()
drawTextureEx (Renderer rptr) (Texture tptr) src dst =
  withMaybeFRect src \csrc ->
    withMaybeFRect dst \cdst ->
      SDL.renderTextureSafe rptr tptr csrc cdst >>= check "SDL_RenderTexture"

-- | Draw a texture at its natural size at the origin.
drawTexture :: Renderer -> Texture -> IO ()
drawTexture renderer tex = drawTextureEx renderer tex Nothing Nothing

-- | Draw a texture at a destination rectangle, scaled to fit it.
drawTextureAt :: Renderer -> Texture -> FRect -> IO ()
drawTextureAt renderer tex dst = drawTextureEx renderer tex Nothing (Just dst)

-- | Set how a texture's pixels combine with the target.
setTextureBlendMode :: Texture -> BlendMode -> IO ()
setTextureBlendMode (Texture ptr) mode =
  SDL.setTextureBlendModeSafe ptr (blendModeValue mode)
    >>= check "SDL_SetTextureBlendMode"

-- | Multiply the texture's colours by a tint.
setTextureColorMod :: Texture -> Float -> Float -> Float -> IO ()
setTextureColorMod (Texture ptr) r g b =
  SDL.setTextureColorModFloatSafe ptr r g b >>= check "SDL_SetTextureColorModFloat"

-- | Multiply the texture's alpha.
setTextureAlphaMod :: Texture -> Float -> IO ()
setTextureAlphaMod (Texture ptr) a =
  SDL.setTextureAlphaModFloatSafe ptr a >>= check "SDL_SetTextureAlphaModFloat"

-- | How to mirror a texture when drawing it rotated.
data FlipMode
  = FlipNone
  | FlipHorizontal
  | FlipVertical
  | FlipBoth
  deriving stock (Eq, Ord, Show, Enum, Bounded)

flipModeValue :: FlipMode -> SDL.Surface.SDL_FlipMode
flipModeValue mode = case mode of
  FlipNone -> SDL.Surface.SDL_FLIP_NONE
  FlipHorizontal -> SDL.Surface.SDL_FLIP_HORIZONTAL
  FlipVertical -> SDL.Surface.SDL_FLIP_VERTICAL
  FlipBoth -> SDL.Surface.SDL_FLIP_HORIZONTAL_AND_VERTICAL

-- | Draw a texture rotated by an angle in degrees around a point.
--
-- 'Nothing' for the centre means the texture's own centre. The rotation point
-- is in the texture's coordinate space, matching C.
drawTextureRotated
  :: Renderer
  -> Texture
  -> Maybe FRect
  -> FRect
  -> Double
  -> Maybe FPoint
  -> FlipMode
  -> IO ()
drawTextureRotated (Renderer rptr) (Texture tptr) src dst degrees centre flipMode =
  withMaybeFRect src \csrc ->
    alloca \cdst -> do
      poke cdst (toSDLFRect dst)
      withMaybeFPoint centre \ccentre ->
        SDL.renderTextureRotatedSafe rptr tptr csrc (constPtr cdst) degrees ccentre (flipModeValue flipMode)
          >>= check "SDL_RenderTextureRotated"

-- | Draw a texture mapped onto three destination corners (an affine warp).
--
-- The three points are where the texture's top-left, top-right and
-- bottom-left corners should land.
drawTextureAffine :: Renderer -> Texture -> Maybe FRect -> FPoint -> FPoint -> FPoint -> IO ()
drawTextureAffine (Renderer rptr) (Texture tptr) src p0 p1 p2 =
  withMaybeFRect src \csrc ->
    withFPoint p0 \c0 ->
      withFPoint p1 \c1 ->
        withFPoint p2 \c2 ->
          SDL.renderTextureAffineSafe rptr tptr csrc c0 c1 c2
            >>= check "SDL_RenderTextureAffine"

-- | A vertex for 'drawGeometry': position, colour and texture coordinate.
data Vertex = Vertex
  { pos :: !FPoint
  , color :: !FColor
  , uv :: !FPoint
  }
  deriving stock (Eq, Show)

-- | Draw a triangle list with per-vertex colours, optionally textured.
--
-- With 'Nothing' for the texture, only the vertex colours are used.
drawGeometry :: Renderer -> Maybe Texture -> [Vertex] -> IO ()
drawGeometry (Renderer rptr) maybeTex vertices =
  allocaArray (max 1 (length vertices)) \buf -> do
    mapM_ (\(i, v) -> pokeElemOff buf i (toSDLVertex v)) (zip [0 ..] vertices)
    SDL.renderGeometrySafe
      rptr
      (maybe nullPtr textureHandle maybeTex)
      (constPtr buf)
      (fromIntegral (length vertices))
      (constPtr nullPtr)
      0
      >>= check "SDL_RenderGeometry"

toSDLVertex :: Vertex -> SDL.SDL_Vertex
toSDLVertex v =
  SDL.SDL_Vertex
    { SDL.position = toSDLFRectPoint v.pos
    , SDL.color = toSDLFColor v.color
    , SDL.tex_coord = toSDLFRectPoint v.uv
    }

toSDLFRectPoint :: FPoint -> SDL.Rect.SDL_FPoint
toSDLFRectPoint (FPoint x y) = SDL.Rect.SDL_FPoint (realToFrac x) (realToFrac y)

withMaybeFPoint :: Maybe FPoint -> (PtrConst SDL.Rect.SDL_FPoint -> IO a) -> IO a
withMaybeFPoint Nothing act = act (constPtr nullPtr)
withMaybeFPoint (Just p) act = withFPoint p act

withFPoint :: FPoint -> (PtrConst SDL.Rect.SDL_FPoint -> IO a) -> IO a
withFPoint p act = alloca \ptr -> poke ptr (toSDLFRectPoint p) >> act (constPtr ptr)


-- * Float draw colour

-- | Set the draw colour from float components in @[0, 1]@, for smooth fades.
setDrawColorFloat :: Renderer -> Float -> Float -> Float -> Float -> IO ()
setDrawColorFloat (Renderer ptr) r g b a =
  SDL.setRenderDrawColorFloat ptr r g b a >>= check "SDL_SetRenderDrawColorFloat"

-- * Viewport

-- | Restrict rendering to a rectangle of the target, in output pixels.
setViewport :: Renderer -> Maybe Rect -> IO ()
setViewport (Renderer ptr) vp =
  withMaybeSDLRect vp \cvp ->
    SDL.setRenderViewportSafe ptr cvp >>= check "SDL_SetRenderViewport"

-- | Remove the viewport restriction.
disableViewport :: Renderer -> IO ()
disableViewport = flip setViewport Nothing

-- | The current viewport, or 'Nothing' when it covers the whole target.
getViewport :: Renderer -> IO (Maybe Rect)
getViewport (Renderer ptr) =
  alloca \out -> do
    ok <- SDL.getRenderViewportSafe ptr out
    check "SDL_GetRenderViewport" ok
    Just . fromSDLRect <$> peek out

-- * Debug text

-- | Draw SDL's built-in 8x8 debug font at a point in logical space.
--
-- This exists for on-screen diagnostics; it is not a text renderer.
drawDebugText :: Renderer -> Float -> Float -> Text -> IO ()
drawDebugText (Renderer ptr) x y text =
  withText text \cstr ->
    SDL.renderDebugTextSafe ptr x y (constPtr cstr)
      >>= check "SDL_RenderDebugText"

-- * Helpers

withMaybeFRect :: Maybe FRect -> (PtrConst SDL.Rect.SDL_FRect -> IO a) -> IO a
withMaybeFRect Nothing act = act (constPtr nullPtr)
withMaybeFRect (Just r) act = withSDLFRect r act

withMaybeSDLRect :: Maybe Rect -> (PtrConst SDL.Rect.SDL_Rect -> IO a) -> IO a
withMaybeSDLRect Nothing act = act (constPtr nullPtr)
withMaybeSDLRect (Just r) act = withSDLRect r act


-- | Borrow the renderer's current target as a pixel buffer.
--
-- The buffer is freed when your callback returns, so it cannot leak. This is a
-- slow operation: SDL synchronises with the GPU and copies the whole target
-- into system memory, so it is for screenshots and tests, not a frame loop.
--
-- The pointer is the raw @SDL_Surface@. "SDL3.Middle.Surface" wraps it in a
-- safer type; prefer that module for pixel work.
withReadPixels :: Renderer -> (Ptr SDL.Surface.SDL_Surface -> IO a) -> IO a
withReadPixels (Renderer ptr) action =
  bracket
    (SDL.renderReadPixelsSafe ptr (constPtr nullPtr) >>= checkPtr "SDL_RenderReadPixels")
    SDL.Surface.destroySurface
    action

-- | Read one pixel from the renderer's current target.
--
-- Reading a single pixel still costs a full GPU readback; use
-- 'withReadPixels' to sample many at once.
readPixel :: Renderer -> Int -> Int -> IO Color
readPixel renderer x y = withReadPixels renderer \surface ->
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

-- | Scale all drawing coordinates. C's @SDL_SetRenderScale@.
setRenderScale :: Renderer -> Float -> Float -> IO ()
setRenderScale (Renderer ptr) sx sy =
  SDL.setRenderScaleSafe ptr sx sy >>= check "SDL_SetRenderScale"

-- | Present a fixed logical resolution that SDL scales to the real output.
setLogicalSize :: Renderer -> Size -> IO ()
setLogicalSize (Renderer ptr) (Size w h) =
  SDL.setRenderLogicalPresentation ptr w h SDL.SDL_LOGICAL_PRESENTATION_LETTERBOX
    >>= check "SDL_SetRenderLogicalPresentation"

-- | Keep logical pixels integer-scaled and centered in the output.
setIntegerLogicalSize :: Renderer -> Size -> IO ()
setIntegerLogicalSize (Renderer ptr) (Size w h) =
  SDL.setRenderLogicalPresentation ptr w h SDL.SDL_LOGICAL_PRESENTATION_INTEGER_SCALE
    >>= check "SDL_SetRenderLogicalPresentation"

-- | Draw in output pixels again.
disableLogicalSize :: Renderer -> IO ()
disableLogicalSize (Renderer ptr) =
  SDL.setRenderLogicalPresentation ptr 0 0 SDL.SDL_LOGICAL_PRESENTATION_DISABLED
    >>= check "SDL_SetRenderLogicalPresentation"

-- | Convert a window-space pointer position to renderer coordinates.
windowToRenderPoint :: Renderer -> FPoint -> IO FPoint
windowToRenderPoint (Renderer ptr) (FPoint x y) =
  alloca \outX -> alloca \outY -> do
    SDL.renderCoordinatesFromWindowSafe ptr x y outX outY >>= check "SDL_RenderCoordinatesFromWindow"
    FPoint <$> (realToFrac <$> peek outX) <*> (realToFrac <$> peek outY)

-- | Draw into a target texture, or switch back to the window with 'Nothing'.
setRenderTarget :: Renderer -> Maybe Texture -> IO ()
setRenderTarget (Renderer ptr) target =
  SDL.setRenderTargetSafe ptr (maybe nullPtr textureHandle target) >>= check "SDL_SetRenderTarget"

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
