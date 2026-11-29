-- | Points and rectangles, in the two coordinate spaces SDL uses.
--
-- SDL's 2D API works in integers ('Rect') for pixels and in floats ('FRect')
-- for the renderer's logical space. The types here are the library's own:
-- they carry ordinary fields, derive the instances users expect, and convert
-- to and from SDL's C structs at the boundary.
module SDL3.High.Geometry
  ( -- * Points
    Point (..)
  , FPoint (..)
  , origin
  , fpoint

    -- * Sizes
  , Size (..)
  , translatePoint

    -- * Rectangles
  , Rect (..)
  , FRect (..)
  , rect
  , frect
  , rectAt
  , frectAt
  , rectContains
  , pointInFRect
  , rectIntersection
  , rectUnion
  , rectIsEmpty
  , frectIsEmpty

    -- * Conversions
  , toFRect
  , fromFRect
  , toSDLPoint
  , fromSDLPoint
  , toSDLRect
  , fromSDLRect
  , toSDLFRect
  , fromSDLFRect

    -- * Displays
  , Display (..)
  , displayBounds
  , displayUsableBounds
  , primaryDisplay
  , displays
  ) where

import Control.DeepSeq (NFData)
import Data.Int (Int32)
import GHC.Generics (Generic)
import Foreign.Marshal.Alloc (alloca)
import Foreign.Marshal.Array (allocaArray, peekArray)
import Foreign.Storable (peek)

import SDL3.High.Internal (check, fromCInt, throwSdl)
import Foreign.Ptr qualified
import SDL3.Sys.Rect qualified as SDL.Rect
import SDL3.Sys.Video qualified as SDL.Video

-- | An integer point.
data Point = Point
  { pointX :: !Int32
  , pointY :: !Int32
  }
  deriving stock (Eq, Ord, Show, Read, Generic)
  deriving anyclass (NFData)

-- | A fractional point, used by the renderer's logical coordinate space.
data FPoint = FPoint
  { fpointX :: !Float
  , fpointY :: !Float
  }
  deriving stock (Eq, Ord, Show, Read, Generic)
  deriving anyclass (NFData)

-- | @(0, 0)@.
origin :: Point
origin = Point 0 0

-- | A fractional point.
fpoint :: Float -> Float -> FPoint
fpoint = FPoint

-- | A width and height.
data Size = Size
  { sizeWidth :: !Int32
  , sizeHeight :: !Int32
  }
  deriving stock (Eq, Ord, Show, Read, Generic)
  deriving anyclass (NFData)

-- | Move a point by a size.
translatePoint :: Point -> Size -> Point
translatePoint (Point x y) (Size w h) = Point (x + w) (y + h)

-- | An integer rectangle, used for surface and texture regions.
data Rect = Rect
  { rectX :: !Int32
  , rectY :: !Int32
  , rectWidth :: !Int32
  , rectHeight :: !Int32
  }
  deriving stock (Eq, Ord, Show, Read, Generic)
  deriving anyclass (NFData)

-- | A fractional rectangle, used for renderer destination rectangles.
data FRect = FRect
  { frectX :: !Float
  , frectY :: !Float
  , frectWidth :: !Float
  , frectHeight :: !Float
  }
  deriving stock (Eq, Ord, Show, Read, Generic)
  deriving anyclass (NFData)

-- | Build a rectangle from a corner and a size.
rect :: Point -> Size -> Rect
rect (Point x y) (Size w h) = Rect x y w h

-- | Build a fractional rectangle from a corner and a size.
frect :: FPoint -> Size -> FRect
frect (FPoint x y) (Size w h) = FRect x y (fromIntegral w) (fromIntegral h)

-- | A rectangle anchored at a position.
rectAt :: Point -> Size -> Rect
rectAt = rect

-- | A fractional rectangle anchored at a position.
frectAt :: FPoint -> Size -> FRect
frectAt = frect

-- | Does the rectangle contain the point? The far edges are exclusive, which
-- is how SDL's own hit-testing behaves.
rectContains :: Rect -> Point -> Bool
rectContains (Rect x y w h) (Point px py) =
  px >= x && px < x + w && py >= y && py < y + h

-- | Fractional version of 'rectContains'.
pointInFRect :: FRect -> FPoint -> Bool
pointInFRect (FRect x y w h) (FPoint px py) =
  px >= x && px < x + w && py >= y && py < y + h

-- | The overlap of two rectangles, or 'Nothing' when they are disjoint.
rectIntersection :: Rect -> Rect -> Maybe Rect
rectIntersection a b
  | left < right && top < bottom = Just (Rect left top (right - left) (bottom - top))
  | otherwise = Nothing
 where
  left = max (rectX a) (rectX b)
  top = max (rectY a) (rectY b)
  right = min (rectX a + rectWidth a) (rectX b + rectWidth b)
  bottom = min (rectY a + rectHeight a) (rectY b + rectHeight b)

-- | The smallest rectangle containing both arguments.
rectUnion :: Rect -> Rect -> Rect
rectUnion a b = Rect left top (right - left) (bottom - top)
 where
  left = min (rectX a) (rectX b)
  top = min (rectY a) (rectY b)
  right = max (rectX a + rectWidth a) (rectX b + rectWidth b)
  bottom = max (rectY a + rectHeight a) (rectY b + rectHeight b)

-- | A rectangle with no area.
rectIsEmpty :: Rect -> Bool
rectIsEmpty r = rectWidth r <= 0 || rectHeight r <= 0

-- | A fractional rectangle with no area.
frectIsEmpty :: FRect -> Bool
frectIsEmpty r = frectWidth r <= 0 || frectHeight r <= 0

-- | Widen an integer rectangle to a fractional one.
toFRect :: Rect -> FRect
toFRect (Rect x y w h) = FRect (widen x) (widen y) (widen w) (widen h)
 where
  widen = fromIntegral

-- | Narrow a fractional rectangle, truncating toward zero.
fromFRect :: FRect -> Rect
fromFRect (FRect x y w h) = Rect (narrow x) (narrow y) (narrow w) (narrow h)
 where
  narrow = truncate

-- | Convert to SDL's C point struct.
toSDLPoint :: Point -> SDL.Rect.SDL_Point
toSDLPoint (Point x y) = SDL.Rect.SDL_Point (fromIntegral x) (fromIntegral y)

-- | Convert from SDL's C point struct.
fromSDLPoint :: SDL.Rect.SDL_Point -> Point
fromSDLPoint (SDL.Rect.SDL_Point x y) = Point (fromIntegral x) (fromIntegral y)

-- | Convert to SDL's C rectangle struct.
toSDLRect :: Rect -> SDL.Rect.SDL_Rect
toSDLRect (Rect x y w h) =
  SDL.Rect.SDL_Rect (fromIntegral x) (fromIntegral y) (fromIntegral w) (fromIntegral h)

-- | Convert from SDL's C rectangle struct.
fromSDLRect :: SDL.Rect.SDL_Rect -> Rect
fromSDLRect (SDL.Rect.SDL_Rect x y w h) =
  Rect (fromIntegral x) (fromIntegral y) (fromIntegral w) (fromIntegral h)

-- | Convert to SDL's C float rectangle struct.
toSDLFRect :: FRect -> SDL.Rect.SDL_FRect
toSDLFRect (FRect x y w h) =
  SDL.Rect.SDL_FRect (realToFrac x) (realToFrac y) (realToFrac w) (realToFrac h)

-- | Convert from SDL's C float rectangle struct.
fromSDLFRect :: SDL.Rect.SDL_FRect -> FRect
fromSDLFRect (SDL.Rect.SDL_FRect x y w h) =
  FRect (realToFrac x) (realToFrac y) (realToFrac w) (realToFrac h)

-- | A connected display.
newtype Display = Display {displayId :: SDL.Video.SDL_DisplayID}
  deriving stock (Eq, Ord, Show)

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
