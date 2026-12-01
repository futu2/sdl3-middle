-- | Software pixel buffers.
--
-- A 'Surface' is CPU-side pixel memory: the thing you build an image in
-- before uploading it to the GPU, or the thing you get back when you read the
-- renderer's target so you can inspect or save it. Unlike a 'Texture', a
-- surface is not owned by the renderer and can outlive it.
--
-- The type is abstract and always carries its size and format, so asking a
-- surface how big it is cannot fail:
--
-- > withSdl [Video] $ withSurface (Size 320 240) rgba8888 \s -> do
-- >   fillSurface s crimson
-- >   saveBmp "out.bmp" s
--
-- Reading the renderer's target is bracketed, which is why this module exists:
-- 'withScreenPixels' hands you a surface and frees it when your callback
-- returns, so a screenshot loop cannot leak the buffer.
module SDL3.Middle.Surface
  ( -- * Types
    Surface

    -- * Reading the screen
  , withScreenPixels
  , sampleScreenPixel

    -- * Creation
  , withSurface
  , createSurface
  , destroySurface

    -- * Queries
  , surfaceSize
  , surfaceFormat
  , surfacePitch
  , surfacePixels

    -- * Writing pixels
  , fillSurface
  , fillSurfaceRect
  , readSurfacePixel

    -- * Files
  , loadBmp
  , loadSurface
  , loadPng
  , loadPngBytes
  , saveBmp

    -- * Conversion
  , scaleSurface
  , convertSurface

    -- * Escape hatch
  , SurfaceHandle
  , surfaceHandle
  , adoptSurface
  ) where

import Control.Exception (bracket, mask_)
import Control.Monad ((>=>))
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Int (Int32)
import Data.Text qualified as Text
import Foreign.Marshal.Alloc (alloca)
import Foreign.Ptr (Ptr, castPtr)
import Foreign.Storable (peek, poke)

import SDL3.Middle.Color (Color (..), PixelFormat (..), mapColor)
import SDL3.Middle.Geometry (Rect (..), Size (..), toSDLRect)
import SDL3.Middle.Internal (check, checkPtr, constPtr, withText)
import SDL3.Middle.Render (Renderer, withReadPixels)
import SDL3.Sys.Iostream qualified as SDL.IO
import SDL3.Sys.Surface qualified as SDL

-- | The raw SDL surface type, for calls this module does not wrap.
type SurfaceHandle = Ptr SDL.SDL_Surface

-- | CPU-side pixel memory, with known dimensions and format.
--
-- The fields are private: the accessors below are the API, so the raw pointer
-- cannot escape by accident.
data Surface = Surface !SurfaceHandle !Size !PixelFormat !Int

instance Show Surface where
  show s = "Surface " <> show (surfaceSize s) <> " " <> show (surfaceFormat s)

-- | The raw SDL surface pointer, for calls this module does not wrap.
surfaceHandle :: Surface -> SurfaceHandle
surfaceHandle (Surface ptr _ _ _) = ptr

-- | The surface's dimensions in pixels.
surfaceSize :: Surface -> Size
surfaceSize (Surface _ size_ _ _) = size_

-- | The surface's raw pixel buffer, with its stride.
--
-- The buffer is owned by the surface and is only valid while it lives. This is
-- what a texture upload needs.
surfacePixels :: Surface -> IO (Ptr (), Int)
surfacePixels surface = do
  raw <- peek (surfaceHandle surface)
  pure (castPtr raw.pixels, fromIntegral raw.pitch)

-- | The surface's pixel format.
surfaceFormat :: Surface -> PixelFormat
surfaceFormat (Surface _ _ format _) = format

-- | Bytes per row, which may exceed @width × bytes-per-pixel@.
surfacePitch :: Surface -> Int
surfacePitch (Surface _ _ _ pitch) = pitch

-- | Read the renderer's current target into a surface, freeing it afterwards.
--
-- This synchronises with the GPU and copies the whole target into system
-- memory, so it is for screenshots and tests rather than a frame loop.
withScreenPixels :: Renderer -> (Surface -> IO a) -> IO a
withScreenPixels renderer action = withReadPixels renderer (adoptSurface >=> action)

-- | Read one pixel straight out of the renderer's target.
sampleScreenPixel :: Renderer -> Int32 -> Int32 -> IO Color
sampleScreenPixel renderer x y =
  withScreenPixels renderer \surface -> readSurfacePixel surface (x, y)


-- | Create a surface and release it when the callback returns.
withSurface :: Size -> PixelFormat -> (Surface -> IO a) -> IO a
withSurface size_ format = bracket (createSurface size_ format) destroySurface

-- | Allocate a surface with uninitialised pixels.
createSurface :: Size -> PixelFormat -> IO Surface
createSurface (Size w h) (PixelFormat fmt) = do
  ptr <- SDL.createSurfaceSafe w h fmt
  checkPtr "SDL_CreateSurface" ptr >>= adoptSurface

-- | Take ownership of a surface SDL returned, reading its real geometry.
--
-- The caller is responsible for destroying it; prefer 'withSurface' unless you
-- are wrapping a call that already produced a surface.
adoptSurface :: SurfaceHandle -> IO Surface
adoptSurface ptr = do
  raw <- peek ptr
  pure
    ( Surface
        ptr
        (Size (fromIntegral raw.w) (fromIntegral raw.h))
        (PixelFormat raw.format)
        (fromIntegral raw.pitch)
    )

-- | Free a surface.
destroySurface :: Surface -> IO ()
destroySurface surface = SDL.destroySurface (surfaceHandle surface)

-- | Fill the whole surface with a colour.
fillSurface :: Surface -> Color -> IO ()
fillSurface surface colour = do
  let Size w h = surfaceSize surface
  fillSurfaceRect surface (Rect 0 0 w h) colour

-- | Fill part of a surface, clipped to its bounds by SDL.
fillSurfaceRect :: Surface -> Rect -> Color -> IO ()
fillSurfaceRect surface region colour = do
  pixel <- mapColor (surfaceFormat surface) colour
  alloca \rectPtr -> do
    poke rectPtr (toSDLRect region)
    SDL.fillSurfaceRect (surfaceHandle surface) (constPtr rectPtr) pixel
      >>= check "SDL_FillSurfaceRect"

-- | Read one pixel as a 'Color', converting from the surface's format.
readSurfacePixel :: Surface -> (Int32, Int32) -> IO Color
readSurfacePixel surface (x, y) =
  alloca \r -> alloca \g -> alloca \b -> alloca \a -> do
    ok <- SDL.readSurfacePixelSafe (surfaceHandle surface) x y r g b a
    check "SDL_ReadSurfacePixel" ok
    Color
      <$> (fromIntegral <$> peek r)
      <*> (fromIntegral <$> peek g)
      <*> (fromIntegral <$> peek b)
      <*> (fromIntegral <$> peek a)

-- | Load a BMP file.
loadBmp :: FilePath -> IO Surface
loadBmp path =
  withText (Text.pack path) \cpath -> do
    ptr <- SDL.loadBMPSafe (constPtr cpath)
    checkPtr "SDL_LoadBMP" ptr >>= adoptSurface

-- | Load an image in a format supported by SDL's built-in decoder.
loadSurface :: FilePath -> IO Surface
loadSurface path = withText (Text.pack path) \cpath ->
  SDL.loadSurfaceSafe (constPtr cpath) >>= checkPtr "SDL_LoadSurface" >>= adoptSurface

-- | Create a linearly resampled copy. Destroy the result after use.
scaleSurface :: Surface -> Size -> IO Surface
scaleSurface surface (Size w h) =
  SDL.scaleSurfaceSafe (surfaceHandle surface) w h SDL.SDL_SCALEMODE_LINEAR
    >>= checkPtr "SDL_ScaleSurface" >>= adoptSurface

-- | Load a PNG file using SDL's built-in decoder (SDL 3.4 or newer).
loadPng :: FilePath -> IO Surface
loadPng path =
  withText (Text.pack path) \cpath ->
    SDL.loadPNGSafe (constPtr cpath) >>= checkPtr "SDL_LoadPNG" >>= adoptSurface

-- | Decode a PNG already read into memory, for example by an async worker.
loadPngBytes :: ByteString -> IO Surface
loadPngBytes bytes = ByteString.useAsCStringLen bytes \(ptr, len) -> mask_ do
  stream <- SDL.IO.ioFromConstMemSafe (constPtr (castPtr ptr)) (fromIntegral len)
    >>= checkPtr "SDL_IOFromConstMem"
  -- SDL closes the stream on both success and failure.
  SDL.loadPNGIOSafe stream True >>= checkPtr "SDL_LoadPNG_IO" >>= adoptSurface

-- | Save a surface as a BMP file.
saveBmp :: FilePath -> Surface -> IO ()
saveBmp path surface =
  withText (Text.pack path) \cpath ->
    SDL.saveBMPSafe (surfaceHandle surface) (constPtr cpath)
      >>= check "SDL_SaveBMP"

-- | Convert a surface to a different pixel format.
--
-- Returns a new surface; the original is untouched.
convertSurface :: Surface -> PixelFormat -> IO Surface
convertSurface surface (PixelFormat fmt) = do
  ptr <- SDL.convertSurfaceSafe (surfaceHandle surface) fmt
  checkPtr "SDL_ConvertSurface" ptr >>= adoptSurface
