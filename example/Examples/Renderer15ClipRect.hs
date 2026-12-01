-- | Port of @examples/renderer/15-cliprect@ from SDL3.
--
-- A clip rectangle moves around the window; a texture stretched over the whole
-- window only appears inside it. Note that 'clearWithCurrent' is deliberately
-- unaffected by the clip, matching C.
module Examples.Renderer15ClipRect (example) where

import Examples.Common qualified as C
import Examples.Common (sampleTexture)

import SDL3.Middle
import SDL3.Middle.Time qualified as Time

windowWidth, windowHeight :: Float
windowWidth = 640
windowHeight = 480

clipSize, clipSpeed :: Float
clipSize = 250
clipSpeed = 200

-- | Left edge, top edge, and the direction of travel on each axis.
data Clip = Clip
  { x :: !Float
  , y :: !Float
  , dx :: !Float
  , dy :: !Float
  }

example :: C.Example
example =
  C.mkExampleWith
    "examples/renderer/cliprect"
    (Size 640 480)
    (\env -> do
      ms <- Time.ticksMS
      texture <- sampleTexture env.renderer
      pure (texture, (Clip 0 0 1 1, ms)))
    (\_ st _ -> pure st)
    \env (texture, (clip, lastMs)) -> do
      ms <- Time.ticksMS
      let elapsed = fromIntegral (ms - lastMs) / 1000 :: Float
          moved = step elapsed clip
          r = env.renderer
      setClipRect r (Rect (roundAway clip.x) (roundAway clip.y) (round clipSize) (round clipSize))
      setDrawColor r (rgb 33 33 33)
      clearWithCurrent r
      drawTexture r texture
      pure (texture, (moved, ms))

-- | Advance the clip rectangle one frame and reflect it off the window edges.
step :: Float -> Clip -> Clip
step elapsed clip =
  clip
    { x = x'
    , dx = dx'
    , y = y'
    , dy = dy'
    }
 where
  distance = elapsed * clipSpeed
  (x', dx') = reflect (clip.x + distance * clip.dx) (-clipSize) windowWidth (clip.dx)
  (y', dy') = reflect (clip.y + distance * clip.dy) (-clipSize) windowHeight (clip.dy)

-- | Keep a coordinate inside @[lo, hi]@, flipping its velocity at the edges.
reflect :: Float -> Float -> Float -> Float -> (Float, Float)
reflect value lo hi direction
  | value < lo = (lo, abs direction)
  | value >= hi = (hi - 1, negate (abs direction))
  | otherwise = (value, direction)

-- C roundf rounds ties away from zero.
roundAway :: Integral a => Float -> a
roundAway value
  | value < 0 = ceiling (value - 0.5)
  | otherwise = floor (value + 0.5)
