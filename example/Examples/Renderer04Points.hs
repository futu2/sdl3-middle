-- | Port of @examples/renderer/04-points@ from SDL3.
--
-- Points drift diagonally; each one that leaves the screen restarts at an
-- edge with a new speed.
module Examples.Renderer04Points (example) where

import Control.Monad (replicateM)

import Examples.Common qualified as C

import SDL3.Middle
import SDL3.Middle.Time qualified as Time

windowWidth, windowHeight :: Float
windowWidth = 640
windowHeight = 480

minSpeed, maxSpeed :: Float
minSpeed = 30
maxSpeed = 60

numPoints :: Int
numPoints = 500

-- | A point, its speed in pixels per second, and its current position.
data Drifter = Drifter !Float !FPoint

example :: C.Example
example =
  C.mkExampleWith
    "examples/renderer/points"
    (Size (round windowWidth) (round windowHeight))
    (\_ -> (,) <$> replicateM numPoints initial <*> Time.ticksMS)
    (\_ st _ -> pure st)
    \env (drifters, lastMs) -> do
      ms <- Time.ticksMS
      let elapsed = fromIntegral (ms - lastMs) / 1000 :: Float
          r = env.renderer
      moved <- mapM (advance elapsed) drifters
      setDrawColor r (rgb 0 0 0)
      clearWithCurrent r
      setDrawColor r (rgb 255 255 255)
      drawPoints r [(pt.x, pt.y) | Drifter _ pt <- moved]
      pure (moved, ms)

initial :: IO Drifter
initial = do
  x <- (* windowWidth) <$> C.randFloat
  y <- (* windowHeight) <$> C.randFloat
  speed <- randomSpeed
  pure (Drifter speed (FPoint x y))

randomSpeed :: IO Float
randomSpeed = (\r -> minSpeed + r * (maxSpeed - minSpeed)) <$> C.randFloat

-- | Points that leave either edge are regenerated along one of the other edges.
advance :: Float -> Drifter -> IO Drifter
advance elapsed (Drifter speed (FPoint x y))
  | x' >= windowWidth || y' >= windowHeight = do
      horizontal <- (== 1) <$> C.randInt 2
      offset <- C.randFloat
      newSpeed <- randomSpeed
      pure (Drifter newSpeed (if horizontal then FPoint (offset * windowWidth) 0 else FPoint 0 (offset * windowHeight)))
  | otherwise = pure (Drifter speed (FPoint x' y'))
 where
  distance = elapsed * speed
  x' = x + distance
  y' = y + distance
