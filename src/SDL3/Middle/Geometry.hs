-- | Points, sizes and rectangles, in the two coordinate spaces SDL uses.
--
-- SDL's 2D API works in integers ('Rect') for pixels and in floats ('FRect')
-- for the renderer's logical space. The types here are the library's own, and
-- they are shaped the way Haskell code expects:
--
-- * Construction uses record syntax, which reads as the geometry it describes:
--
--     @
--     Rect {x = 10, y = 20, w = 30, h = 40}
--     @
--
-- * Field access uses record dot syntax, so the short names do not collide
--   between types:
--
--     @
--     win.w > 0 && pos.x < bounds.x + bounds.w
--     @
--
-- * Positions, sizes and offsets compose: 'Point', 'FPoint' and 'Size' are
--   'Semigroup's, so 'mconcat' sums a list and @\<>\@ adds two.
--
-- * Conversions between the two spaces are named after the direction
--   ('toFPoint', 'fromFPoint', …), and hide the rounding.
--
-- The C-shaped conversion functions at the bottom exist only for the FFI
-- boundary; a program using this library never needs them.
module SDL3.Middle.Geometry
  ( -- * Points
    Point (..)
  , FPoint (..)
  , origin
  , point

    -- * Sizes
  , Size (..)
  , size
  , area

    -- * Rectangles
  , Rect (..)
  , FRect (..)
  , rect
  , frect
  , rectPosition
  , frectPosition
  , rectSize
  , frectSize

    -- * Queries
  , rectContains
  , pointInFRect
  , rectIntersection
  , rectUnion
  , rectIsEmpty
  , frectIsEmpty
  , rectCentre
  , frectCentre

    -- * Moving and scaling
  , moveRect
  , moveFRect
  , scaleRect
  , scaleFRect
  , translate

    -- * Conversions
  , toFPoint
  , fromFPoint
  , toFRect
  , fromFRect
  , toRect
  , fromRect

    -- * Displays
  , Display (..)
  , displayId
  , displayBounds
  , displayUsableBounds
  , primaryDisplay
  , displays

    -- * FFI boundary
  , toSDLPoint
  , fromSDLPoint
  , toSDLRect
  , fromSDLRect
  , toSDLFRect
  , fromSDLFRect
  ) where

import Control.DeepSeq (NFData)
import Data.Int (Int32)
import Foreign.Marshal.Alloc (alloca)
import Foreign.Marshal.Array (peekArray)
import Foreign.Ptr qualified
import Foreign.Storable (peek)
import GHC.Generics (Generic)

import SDL3.Middle.Internal (check, fromCInt, throwSdl)
import SDL3.Sys.Rect qualified as SDL.Rect
import SDL3.Sys.Video qualified as SDL.Video

-- | An integer point, in pixels.
data Point = Point
  { x :: !Int32
  , y :: !Int32
  }
  deriving stock (Eq, Ord, Show, Read, Generic)
  deriving anyclass (NFData)

-- | A fractional point, in the renderer's logical coordinate space.
data FPoint = FPoint
  { x :: !Float
  , y :: !Float
  }
  deriving stock (Eq, Ord, Show, Read, Generic)
  deriving anyclass (NFData)

-- | A width and height, in pixels.
data Size = Size
  { w :: !Int32
  , h :: !Int32
  }
  deriving stock (Eq, Ord, Show, Read, Generic)
  deriving anyclass (NFData)

-- | An integer rectangle, used for surface and texture regions.
data Rect = Rect
  { x :: !Int32
  , y :: !Int32
  , w :: !Int32
  , h :: !Int32
  }
  deriving stock (Eq, Ord, Show, Read, Generic)
  deriving anyclass (NFData)

-- | A fractional rectangle, used for renderer destination rectangles.
data FRect = FRect
  { x :: !Float
  , y :: !Float
  , w :: !Float
  , h :: !Float
  }
  deriving stock (Eq, Ord, Show, Read, Generic)
  deriving anyclass (NFData)

-- | Points compose by addition, so offsets can be accumulated with
-- 'mconcat' or @\<>\@.
instance Semigroup Point where
  Point x1 y1 <> Point x2 y2 = Point (x1 + x2) (y1 + y2)

instance Monoid Point where
  mempty = Point 0 0

-- | Fractional points compose the same way.
instance Semigroup FPoint where
  FPoint x1 y1 <> FPoint x2 y2 = FPoint (x1 + x2) (y1 + y2)

instance Monoid FPoint where
  mempty = FPoint 0 0

-- | Sizes add componentwise.
instance Semigroup Size where
  Size w1 h1 <> Size w2 h2 = Size (w1 + w2) (h1 + h2)

instance Monoid Size where
  mempty = Size 0 0

-- | @(0, 0)@.
origin :: Point
origin = Point 0 0

-- | Build an integer point.
point :: Int32 -> Int32 -> Point
point = Point

-- | Build a size.
size :: Int32 -> Int32 -> Size
size = Size

-- | The number of pixels a size covers.
area :: Size -> Int32
area s = s.w * s.h

-- | A rectangle at the origin with the given size.
rect :: Size -> Rect
rect s = Rect 0 0 s.w s.h

-- | A fractional rectangle at the origin with the given size.
frect :: Size -> FRect
frect s = FRect 0 0 (fromIntegral s.w) (fromIntegral s.h)

-- | The rectangle's top-left corner.
rectPosition :: Rect -> Point
rectPosition r = Point r.x r.y

-- | The fractional rectangle's top-left corner.
frectPosition :: FRect -> FPoint
frectPosition r = FPoint r.x r.y

-- | The rectangle's dimensions.
rectSize :: Rect -> Size
rectSize r = Size r.w r.h

-- | The fractional rectangle's dimensions.
frectSize :: FRect -> Size
frectSize r = Size (round r.w) (round r.h)

-- | Does the rectangle contain the point? The far edges are exclusive, which
-- is how SDL's own hit-testing behaves.
rectContains :: Rect -> Point -> Bool
rectContains r p = p.x >= r.x && p.x < r.x + r.w && p.y >= r.y && p.y < r.y + r.h

-- | Fractional version of 'rectContains'.
pointInFRect :: FRect -> FPoint -> Bool
pointInFRect r p = p.x >= r.x && p.x < r.x + r.w && p.y >= r.y && p.y < r.y + r.h

-- | The overlap of two rectangles, or 'Nothing' when they are disjoint.
rectIntersection :: Rect -> Rect -> Maybe Rect
rectIntersection a b
  | left < right && top < bottom = Just (Rect left top (right - left) (bottom - top))
  | otherwise = Nothing
 where
  left = max a.x b.x
  top = max a.y b.y
  right = min (a.x + a.w) (b.x + b.w)
  bottom = min (a.y + a.h) (b.y + b.h)

-- | The smallest rectangle containing both arguments.
rectUnion :: Rect -> Rect -> Rect
rectUnion a b = Rect left top (right - left) (bottom - top)
 where
  left = min a.x b.x
  top = min a.y b.y
  right = max (a.x + a.w) (b.x + b.w)
  bottom = max (a.y + a.h) (b.y + b.h)

-- | A rectangle with no area.
rectIsEmpty :: Rect -> Bool
rectIsEmpty r = r.w <= 0 || r.h <= 0

-- | A fractional rectangle with no area.
frectIsEmpty :: FRect -> Bool
frectIsEmpty r = r.w <= 0 || r.h <= 0

-- | The rectangle's centre point.
rectCentre :: Rect -> Point
rectCentre r = Point (r.x + r.w `div` 2) (r.y + r.h `div` 2)

-- | The fractional rectangle's centre point.
frectCentre :: FRect -> FPoint
frectCentre r = FPoint (r.x + r.w / 2) (r.y + r.h / 2)

-- | Move a rectangle so its top-left corner sits at the given point.
moveRect :: Point -> Rect -> Rect
moveRect p r = Rect p.x p.y r.w r.h

-- | Move a fractional rectangle so its top-left corner sits at the given point.
moveFRect :: FPoint -> FRect -> FRect
moveFRect p r = FRect p.x p.y r.w r.h

-- | Scale a rectangle about its origin.
scaleRect :: Int32 -> Rect -> Rect
scaleRect factor r = Rect (r.x * factor) (r.y * factor) (r.w * factor) (r.h * factor)

-- | Scale a fractional rectangle about its origin.
scaleFRect :: Float -> FRect -> FRect
scaleFRect factor r = FRect (r.x * factor) (r.y * factor) (r.w * factor) (r.h * factor)

-- | Offset a point by a size.
translate :: Point -> Size -> Point
translate p s = Point (p.x + s.w) (p.y + s.h)

-- | Widen an integer point.
toFPoint :: Point -> FPoint
toFPoint p = FPoint (fromIntegral p.x) (fromIntegral p.y)

-- | Narrow a fractional point, rounding to the nearest pixel.
fromFPoint :: FPoint -> Point
fromFPoint p = Point (round p.x) (round p.y)

-- | Widen an integer rectangle.
toFRect :: Rect -> FRect
toFRect r = FRect (f r.x) (f r.y) (f r.w) (f r.h)
 where
  f = fromIntegral

-- | Narrow a fractional rectangle, rounding to the nearest pixel.
fromFRect :: FRect -> Rect
fromFRect r = Rect (round r.x) (round r.y) (round r.w) (round r.h)

-- | Nothing is narrower than 'Rect'; this is the identity, kept for symmetry.
toRect :: Rect -> Rect
toRect = id

-- | Nothing is narrower than 'Rect'; this is the identity, kept for symmetry.
fromRect :: Rect -> Rect
fromRect = id

-- * FFI boundary

-- | Convert to SDL's C point struct.
toSDLPoint :: Point -> SDL.Rect.SDL_Point
toSDLPoint p = SDL.Rect.SDL_Point (fromIntegral p.x) (fromIntegral p.y)

-- | Convert from SDL's C point struct.
fromSDLPoint :: SDL.Rect.SDL_Point -> Point
fromSDLPoint (SDL.Rect.SDL_Point px py) = Point (fromIntegral px) (fromIntegral py)

-- | Convert to SDL's C rectangle struct.
toSDLRect :: Rect -> SDL.Rect.SDL_Rect
toSDLRect r =
  SDL.Rect.SDL_Rect (fromIntegral r.x) (fromIntegral r.y) (fromIntegral r.w) (fromIntegral r.h)

-- | Convert from SDL's C rectangle struct.
fromSDLRect :: SDL.Rect.SDL_Rect -> Rect
fromSDLRect (SDL.Rect.SDL_Rect px py pw ph) = Rect (fromIntegral px) (fromIntegral py) (fromIntegral pw) (fromIntegral ph)

-- | Convert to SDL's C float rectangle struct.
toSDLFRect :: FRect -> SDL.Rect.SDL_FRect
toSDLFRect r = SDL.Rect.SDL_FRect (realToFrac r.x) (realToFrac r.y) (realToFrac r.w) (realToFrac r.h)

-- | Convert from SDL's C float rectangle struct.
fromSDLFRect :: SDL.Rect.SDL_FRect -> FRect
fromSDLFRect (SDL.Rect.SDL_FRect px py pw ph) = FRect (realToFrac px) (realToFrac py) (realToFrac pw) (realToFrac ph)

-- * Displays

-- | A connected display.
newtype Display = Display {displayIdRaw :: SDL.Video.SDL_DisplayID}
  deriving stock (Eq, Ord, Show)

-- | SDL's identifier for the display, as carried by events.
displayId :: Display -> SDL.Video.SDL_DisplayID
displayId (Display ident) = ident

-- | Every connected display, in SDL's order.
displays :: IO [Display]
displays = alloca \countPtr -> do
  -- SDL returns a 0-terminated, heap-allocated array of display IDs.
  ptrs <- SDL.Video.getDisplaysSafe countPtr
  if ptrs == Foreign.Ptr.nullPtr
    then pure []
    else do
      count <- peek countPtr
      map Display <$> peekArray (max 0 (fromCInt count)) ptrs

-- | The primary display.
primaryDisplay :: IO Display
primaryDisplay = do
  ident <- SDL.Video.getPrimaryDisplaySafe
  if ident == 0
    then throwSdl "SDL_GetPrimaryDisplay"
    else pure (Display ident)

-- | The desktop area of a display, in virtual-desktop coordinates.
displayBounds :: Display -> IO Rect
displayBounds (Display ident) =
  alloca \rectPtr -> do
    ok <- SDL.Video.getDisplayBoundsSafe ident rectPtr
    check "SDL_GetDisplayBounds" ok
    fromSDLRect <$> peek rectPtr

-- | The area of a display not occupied by a taskbar or dock.
displayUsableBounds :: Display -> IO Rect
displayUsableBounds (Display ident) =
  alloca \rectPtr -> do
    ok <- SDL.Video.getDisplayUsableBoundsSafe ident rectPtr
    check "SDL_GetDisplayUsableBounds" ok
    fromSDLRect <$> peek rectPtr
