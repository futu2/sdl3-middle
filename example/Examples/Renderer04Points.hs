-- | Port of @examples/renderer/04-points@ from SDL3.
--
-- Points drift diagonally; each one that leaves the screen restarts at an
-- edge with a new speed.
module Examples.Renderer04Points (example) where

import Examples.Common qualified as C
import Examples.Common (Env (..))

import SDL3.High
import SDL3.High.Time qualified as Time

windowWidth, windowHeight :: Float
windowWidth = 640
windowHeight = 480

minSpeed, maxSpeed :: Float
minSpeed = 20
maxSpeed = 500

numPoints :: Int
numPoints = 500

-- | A point, its speed in pixels per second, and its current position.
data Drifter = Drifter !Float !FPoint

example :: C.Example
example =
  C.mkExampleWith
    "examples/renderer/points"
    (Size (round windowWidth) (round windowHeight))
    (\_ -> pure (initial, 0))
    (\_ st _ -> pure st)
    \env (drifters, lastMs) -> do
      ms <- Time.ticksMS
      let elapsed = fromIntegral (ms - lastMs) / 1000 :: Float
          moved = map (advance elapsed) drifters
          r = envRenderer env
      setDrawColor r (rgb 0 0 0)
      clearWithCurrent r
      setDrawColor r (rgb 255 255 255)
      drawPoints r [(fpointX p, fpointY p) | Drifter _ p <- moved]
      pure (moved, ms)

-- | The C original seeds positions and speeds with SDL_randf(); a deterministic
-- spread keeps the demo reproducible.
initial :: [Drifter]
initial =
  [ Drifter (speedFor i) (FPoint x y)
  | i <- [0 .. numPoints - 1]
  , let x = fromIntegral ((i * 97) `mod` floor windowWidth)
        y = fromIntegral ((i * 61) `mod` floor windowHeight)
  ]

speedFor :: Int -> Float
speedFor i =
  minSpeed + fromIntegral ((i * 17) `mod` 100) / 100 * (maxSpeed - minSpeed)

-- | Move a point, wrapping it to the opposite edge when it leaves.
advance :: Float -> Drifter -> Drifter
advance elapsed (Drifter speed (FPoint x y)) =
  Drifter speed (FPoint x' y')
 where
  distance = elapsed * speed
  wrapped v limit = let v' = v + distance in if v' >= limit then v' - limit else v'
  x' = wrapped x windowWidth
  y' = wrapped y windowHeight
