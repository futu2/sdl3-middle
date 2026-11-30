-- | Port of @examples/renderer/15-cliprect@ from SDL3.
--
-- A clip rectangle moves around the window; a texture stretched over the whole
-- window only appears inside it. Note that 'clearWithCurrent' is deliberately
-- unaffected by the clip, matching C.
module Examples.Renderer15ClipRect (example) where

import Examples.Common qualified as C
import Examples.Common (Env (..), checkerTexture)

import SDL3.High
import SDL3.High.Time qualified as Time

windowWidth, windowHeight :: Float
windowWidth = 640
windowHeight = 480

clipSize, clipSpeed :: Float
clipSize = 200
clipSpeed = 300

-- | Left edge, top edge, and the direction of travel on each axis.
data Clip = Clip
  { clipX :: !Float
  , clipY :: !Float
  , clipDX :: !Float
  , clipDY :: !Float
  }

example :: C.Example
example =
  C.mkExampleWith
    "examples/renderer/cliprect"
    (Size 640 480)
    (\env -> (,) <$> checkerTexture (envRenderer env) 160 120 <*> pure (Clip 100 100 1 1, 0))
    (\_ st _ -> pure st)
    \env (texture, (clip, lastMs)) -> do
      ms <- Time.ticksMS
      let elapsed = fromIntegral (ms - lastMs) / 1000 :: Float
          moved = step elapsed clip
          r = envRenderer env
      setClipRect r (Rect (round (clipX moved)) (round (clipY moved)) (round clipSize) (round clipSize))
      setDrawColor r (rgb 33 33 33)
      clearWithCurrent r
      drawTexture r texture
      pure (texture, (moved, ms))

-- | Advance the clip rectangle one frame and reflect it off the window edges.
step :: Float -> Clip -> Clip
step elapsed clip =
  clip
    { clipX = x'
    , clipDX = dx'
    , clipY = y'
    , clipDY = dy'
    }
 where
  distance = elapsed * clipSpeed
  (x', dx') = reflect (clipX clip + distance * clipDX clip) (-clipSize) windowWidth (clipDX clip)
  (y', dy') = reflect (clipY clip + distance * clipDY clip) (-clipSize) windowHeight (clipDY clip)

-- | Keep a coordinate inside @[lo, hi]@, flipping its velocity at the edges.
reflect :: Float -> Float -> Float -> Float -> (Float, Float)
reflect value lo hi direction
  | value < lo = (lo, abs direction)
  | value > hi = (hi, negate (abs direction))
  | otherwise = (value, direction)
