-- | Colours and pixel formats.
--
-- SDL distinguishes two colour types: 'Color' with 8-bit channels for surface
-- and texture pixel data, and 'FColor' with floats for the renderer's
-- per-vertex colours. Both are exposed here in a Haskell-friendly shape,
-- together with a small palette of named colours and the pixel formats that
-- matter to a 2D program.
module SDL3.High.Color
  ( -- * Colours
    Color (..)
  , FColor (..)
  , rgb
  , rgba
  , toFColor
  , fromFColor
  , withAlpha
  , blend
  , luminance

    -- * Named colours
  , black
  , white
  , transparent
  , red
  , green
  , blue
  , yellow
  , cyan
  , magenta
  , grey

    -- * Pixel formats
  , PixelFormat (..)
  , rgba8888
  , argb8888
  , abgr8888
  , bgra8888
  , rgb888
  , rgb565
  , formatName
  , formatDetails
  , mapColor

    -- * Conversions
  , toSDLColor
  , fromSDLColor
  , toSDLFColor
  , fromSDLFColor
  ) where

import Data.Text (Text)
import Data.Word (Word8, Word32)
import Foreign.Ptr (nullPtr)
import Foreign.Storable (peek)

import SDL3.High.Internal (check, constPtr, peekTextConst, unConstPtr)
import SDL3.Sys.Pixels qualified as SDL

-- | An 8-bit-per-channel colour.
data Color = Color
  { red8 :: !Word8
  , green8 :: !Word8
  , blue8 :: !Word8
  , alpha8 :: !Word8
  }
  deriving stock (Eq, Ord, Show, Read)

-- | A floating-point colour, as the renderer's per-vertex colours use.
data FColor = FColor
  { redC :: !Float
  , greenC :: !Float
  , blueC :: !Float
  , alphaC :: !Float
  }
  deriving stock (Eq, Ord, Show, Read)

-- | Build an opaque colour.
rgb :: Word8 -> Word8 -> Word8 -> Color
rgb r g b = Color r g b 255

-- | Build a colour with an explicit alpha.
rgba :: Word8 -> Word8 -> Word8 -> Word8 -> Color
rgba = Color

black, white, transparent, red, green, blue, yellow, cyan, magenta, grey :: Color
black = rgb 0 0 0
white = rgb 255 255 255
transparent = rgba 0 0 0 0
red = rgb 255 0 0
green = rgb 0 255 0
blue = rgb 0 0 255
yellow = rgb 255 255 0
cyan = rgb 0 255 255
magenta = rgb 255 0 255
grey = rgb 128 128 128

-- | Replace the alpha channel.
withAlpha :: Word8 -> Color -> Color
withAlpha a c = c {alpha8 = a}

-- | Widen an 8-bit colour to floats.
toFColor :: Color -> FColor
toFColor (Color r g b a) = FColor (f r) (f g) (f b) (f a)
 where
  f x = fromIntegral x / 255

-- | Narrow a float colour to 8-bit channels, clamping out-of-range input.
fromFColor :: FColor -> Color
fromFColor (FColor r g b a) = Color (byte r) (byte g) (byte b) (byte a)
 where
  byte x = fromIntegral (max 0 (min 255 (round (x * 255))) :: Int)

-- | Linearly interpolate between two colours. The ratio is clamped to
-- @[0, 1]@, so out-of-range values fade rather than wrap.
blend :: Float -> Color -> Color -> Color
blend ratio a b = Color (mix red8) (mix green8) (mix blue8) (mix alpha8)
 where
  t = max 0 (min 1 ratio)
  mix channel =
    round (fromIntegral (channel a) + (fromIntegral (channel b) - fromIntegral (channel a)) * t)

-- | Perceptual brightness in @[0, 1]@, by the usual luma weights.
luminance :: Color -> Float
luminance (Color r g b _) =
  (0.2126 * fromIntegral r + 0.7152 * fromIntegral g + 0.0722 * fromIntegral b) / 255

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
mapColor (PixelFormat fmt) (Color r g b _) = do
  details <- SDL.getPixelFormatDetailsSafe fmt
  check
    "SDL_GetPixelFormatDetails"
    (unConstPtr details /= nullPtr)
  SDL.mapRGBSafe details (constPtr nullPtr) r g b

-- | Convert to SDL's C colour struct.
toSDLColor :: Color -> SDL.SDL_Color
toSDLColor (Color r g b a) =
  SDL.SDL_Color (fromIntegral r) (fromIntegral g) (fromIntegral b) (fromIntegral a)

-- | Convert from SDL's C colour struct.
fromSDLColor :: SDL.SDL_Color -> Color
fromSDLColor (SDL.SDL_Color r g b a) =
  Color (fromIntegral r) (fromIntegral g) (fromIntegral b) (fromIntegral a)

-- | Convert to SDL's C float colour struct.
toSDLFColor :: FColor -> SDL.SDL_FColor
toSDLFColor (FColor r g b a) =
  SDL.SDL_FColor (realToFrac r) (realToFrac g) (realToFrac b) (realToFrac a)

-- | Convert from SDL's C float colour struct.
fromSDLFColor :: SDL.SDL_FColor -> FColor
fromSDLFColor (SDL.SDL_FColor r g b a) =
  FColor (realToFrac r) (realToFrac g) (realToFrac b) (realToFrac a)
