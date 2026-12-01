-- | Colours and pixel formats.
--
-- SDL distinguishes two colour types: 'Color' with 8-bit channels for surface
-- and texture pixel data, and 'FColor' with floats for the renderer's
-- per-vertex colours. Both use the same four short field names, so with
-- record-dot syntax they read the same way:
--
-- > clear renderer (rgb 18 22 34)
-- > tint.witheAlpha 128
-- > myColour.r
--
-- A named palette covers the colours programs actually reach for, and pixel
-- formats are wrapped so a format can be passed around without exposing SDL's
-- numeric encoding.
module SDL3.Middle.Color
  ( -- * Colours
    Color (..)
  , FColor (..)
  , rgb
  , rgba
  , withAlpha
  , withLuminance

    -- * Palette
  , black
  , white
  , transparent
  , crimson
  , lime
  , azure
  , yellow
  , cyan
  , magenta
  , grey

    -- * Colour maths
  , toFColor
  , fromFColor
  , blend
  , luminance
  , darken
  , lighten
  , invert

    -- * Pixel formats
  , PixelFormat (..)
  , rgba8888
  , rgba32
  , argb8888
  , abgr8888
  , bgra8888
  , rgb888
  , rgb565
  , formatName
  , formatDetails
  , mapColor

    -- * FFI boundary
  , toSDLColor
  , fromSDLColor
  , toSDLFColor
  , fromSDLFColor
  ) where

import Data.Text (Text)
import Data.Word (Word8, Word32)
import Foreign.Ptr (nullPtr)
import Foreign.Storable (peek)

import SDL3.Middle.Internal (check, constPtr, peekTextConst, unConstPtr)
import SDL3.Sys.Pixels qualified as SDL

-- | An 8-bit-per-channel colour.
data Color = Color
  { r :: !Word8
  , g :: !Word8
  , b :: !Word8
  , a :: !Word8
  }
  deriving stock (Eq, Ord, Show, Read)

-- | A floating-point colour, as the renderer's per-vertex colours use.
data FColor = FColor
  { r :: !Float
  , g :: !Float
  , b :: !Float
  , a :: !Float
  }
  deriving stock (Eq, Ord, Show, Read)

-- | Build an opaque colour from three channels.
rgb :: Word8 -> Word8 -> Word8 -> Color
rgb red green blue = Color red green blue 255

-- | Build a colour with an explicit alpha.
rgba :: Word8 -> Word8 -> Word8 -> Word8 -> Color
rgba = Color

-- | Replace the alpha channel.
withAlpha :: Word8 -> Color -> Color
withAlpha alpha colour = Color colour.r colour.g colour.b alpha

-- | Replace all channels from a float colour, clamping out-of-range input.
withLuminance :: Float -> Color -> Color
withLuminance level colour =
  let v = fromIntegral (max 0 (min 255 (round (level * 255))) :: Int)
   in Color v v v colour.a

-- | The named colours.
black, white, transparent, crimson, lime, azure, yellow, cyan, magenta, grey :: Color
black = rgb 0 0 0
white = rgb 255 255 255
transparent = rgba 0 0 0 0
crimson = rgb 255 0 0
lime = rgb 0 255 0
azure = rgb 0 0 255
yellow = rgb 255 255 0
cyan = rgb 0 255 255
magenta = rgb 255 0 255
grey = rgb 128 128 128

-- | Widen an 8-bit colour to floats.
toFColor :: Color -> FColor
toFColor c = FColor (f c.r) (f c.g) (f c.b) (f c.a)
 where
  f x = fromIntegral x / 255

-- | Narrow a float colour to 8-bit channels, clamping out-of-range input.
fromFColor :: FColor -> Color
fromFColor c = Color (byte c.r) (byte c.g) (byte c.b) (byte c.a)
 where
  byte x = fromIntegral (max 0 (min 255 (round (x * 255))) :: Int)

-- | Linearly interpolate between two colours. The ratio is clamped to
-- @[0, 1]@, so out-of-range values fade rather than wrap.
blend :: Float -> Color -> Color -> Color
blend ratio c1 c2 = Color (mix c1.r c2.r) (mix c1.g c2.g) (mix c1.b c2.b) (mix c1.a c2.a)
 where
  t = max 0 (min 1 ratio)
  mix lo hi = round (fromIntegral lo + (fromIntegral hi - fromIntegral lo) * t)

-- | Perceptual brightness in @[0, 1]@, by the usual luma weights.
luminance :: Color -> Float
luminance c =
  (0.2126 * fromIntegral c.r + 0.7152 * fromIntegral c.g + 0.0722 * fromIntegral c.b) / 255

-- | Move a colour toward black.
darken :: Float -> Color -> Color
darken amount = blend (max 0 (min 1 amount)) black

-- | Move a colour toward white.
lighten :: Float -> Color -> Color
lighten amount = blend (max 0 (min 1 amount)) white

-- | Reverse a colour's RGB channels, keeping its alpha.
invert :: Color -> Color
invert c = Color (255 - c.r) (255 - c.g) (255 - c.b) c.a

-- | A pixel format.
newtype PixelFormat = PixelFormat {unwrapPixelFormat :: SDL.SDL_PixelFormat}
  deriving stock (Eq, Ord, Show)

-- | The formats a 2D application realistically chooses between.
rgba8888, argb8888, abgr8888, bgra8888, rgb888, rgb565 :: PixelFormat
rgba8888 = PixelFormat SDL.SDL_PIXELFORMAT_RGBA8888
argb8888 = PixelFormat SDL.SDL_PIXELFORMAT_ARGB8888
abgr8888 = PixelFormat SDL.SDL_PIXELFORMAT_ABGR8888
bgra8888 = PixelFormat SDL.SDL_PIXELFORMAT_BGRA8888
rgb888 = PixelFormat SDL.SDL_PIXELFORMAT_XRGB8888
rgb565 = PixelFormat SDL.SDL_PIXELFORMAT_RGB565

-- | An RGBA byte array (R, G, B, A in memory), not a packed word.
rgba32 :: PixelFormat
rgba32 = PixelFormat SDL.SDL_PIXELFORMAT_RGBA32

-- | Human-readable name, e.g. @SDL_PIXELFORMAT_RGBA8888@.
formatName :: PixelFormat -> IO Text
formatName (PixelFormat fmt) = peekTextConst =<< SDL.getPixelFormatNameSafe fmt

-- | SDL's description of the format's memory layout, or 'Nothing' when the
-- format is not recognised.
formatDetails :: PixelFormat -> IO (Maybe SDL.SDL_PixelFormatDetails)
formatDetails (PixelFormat fmt) = do
  details <- SDL.getPixelFormatDetailsSafe fmt
  if unConstPtr details == nullPtr
    then pure Nothing
    else Just <$> peek (unConstPtr details)

-- | Pack a colour into a raw pixel value for the given format.
mapColor :: PixelFormat -> Color -> IO Word32
mapColor (PixelFormat fmt) colour = do
  details <- SDL.getPixelFormatDetailsSafe fmt
  check
    "SDL_GetPixelFormatDetails"
    (unConstPtr details /= nullPtr)
  SDL.mapRGBSafe details (constPtr nullPtr) colour.r colour.g colour.b

-- | Convert to SDL's C colour struct.
toSDLColor :: Color -> SDL.SDL_Color
toSDLColor c =
  SDL.SDL_Color (fromIntegral c.r) (fromIntegral c.g) (fromIntegral c.b) (fromIntegral c.a)

-- | Convert from SDL's C colour struct.
fromSDLColor :: SDL.SDL_Color -> Color
fromSDLColor (SDL.SDL_Color cr cg cb ca) =
  Color (fromIntegral cr) (fromIntegral cg) (fromIntegral cb) (fromIntegral ca)

-- | Convert to SDL's C float colour struct.
toSDLFColor :: FColor -> SDL.SDL_FColor
toSDLFColor c =
  SDL.SDL_FColor (realToFrac c.r) (realToFrac c.g) (realToFrac c.b) (realToFrac c.a)

-- | Convert from SDL's C float colour struct.
fromSDLFColor :: SDL.SDL_FColor -> FColor
fromSDLFColor (SDL.SDL_FColor cr cg cb ca) =
  FColor (realToFrac cr) (realToFrac cg) (realToFrac cb) (realToFrac ca)
