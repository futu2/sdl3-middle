-- | Port of @examples/pen/01-drawing-lines@ from SDL3.
--
-- Draws a line wherever the pen moves, with the stroke's thickness driven by
-- pressure. Without a tablet the canvas simply stays empty, which is the
-- correct behaviour: pen input is not mouse input.
module Examples.Pen01DrawingLines (example) where

import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Text qualified as Text

import Examples.Common qualified as C
import Examples.Common ()

import SDL3.Middle

-- | A completed or in-progress stroke: a list of points and their pressures.
type Stroke = [(FPoint, Float)]

data State = State
  { lastPoint :: IORef (Maybe FPoint)
  , strokes :: IORef [Stroke]
  , current :: IORef Stroke
  , tilt :: IORef (Float, Float)
  }

example :: C.Example
example =
  C.mkExample
    "examples/pen/drawing-lines"
    (Size 640 480)
    (\_ -> do
      lastPoint <- newIORef Nothing
      strokes <- newIORef []
      current <- newIORef []
      tilt <- newIORef (0, 0)
      pure (State lastPoint strokes current tilt))
    handle
    \env state -> do
      finished <- readIORef state.strokes
      inProgress <- readIORef state.current
      let r = env.renderer
      setDrawColor r (rgb 0 0 0)
      clearWithCurrent r
      -- Paint every finished stroke, then the one being drawn.
      mapM_ (paintStroke r) (finished <> [inProgress])
      (tx, ty) <- readIORef state.tilt
      setDrawColor r (rgb 200 200 200)
      drawDebugText r 8 8 ("Tilt: " <> Text.pack (show (round tx :: Int)) <> " " <> Text.pack (show (round ty :: Int)))

-- | Pen events drive the drawing.
handle :: AppEnv -> State -> Event -> IO ()
handle _ state event = case event of
  PenDown pen -> do
    writeIORef state.current [(pen.pos, pressureOf pen)]
    writeIORef state.lastPoint (Just pen.pos)
  PenMoved pen -> do
    previous <- readIORef state.lastPoint
    case previous of
      Nothing -> pure ()
      Just _ -> do
        writeIORef state.current . (<> [(pen.pos, pressureOf pen)]) =<< readIORef state.current
        writeIORef state.lastPoint (Just pen.pos)
  PenUp _ -> do
    stroke <- readIORef state.current
    if null stroke
      then pure ()
      else do
        writeIORef state.strokes . (<> [stroke]) =<< readIORef state.strokes
        writeIORef state.current []
        writeIORef state.lastPoint Nothing
  PenAxisEvent _ AxisXTilt value ->
    readIORef state.tilt >>= writeIORef state.tilt . (\(_, y) -> (value, y)) >> pure ()
  PenAxisEvent _ AxisYTilt value ->
    readIORef state.tilt >>= writeIORef state.tilt . (\(x, _) -> (x, value)) >> pure ()
  _ -> pure ()

-- | A pen event carries its own state; pressure arrives via axis events, so
-- this falls back to the tip being down meaning "some pressure".
pressureOf :: Pen -> Float
pressureOf pen = pen.pressure

-- | Draw a stroke as connected segments, thicker where pressure is higher.
paintStroke :: Renderer -> Stroke -> IO ()
paintStroke _ [] = pure ()
paintStroke _ [_] = pure ()
paintStroke r points = mapM_ segment (zip points (drop 1 points))
 where
  segment ((p1, pressure1), (p2, _)) = do
    let width = 1 + pressure1 * 6
        dx = p2.x - p1.x
        dy = p2.y - p1.y
        len = sqrt (dx * dx + dy * dy)
        -- A perpendicular offset thickens the line without a full path API.
        nx = if len == 0 then 0 else -dy / len * width / 2
        ny = if len == 0 then 0 else dx / len * width / 2
    setDrawColor r (rgb 255 255 255)
    fillRect r
      ( FRect
          (min p1.x p2.x + nx)
          (min p1.y p2.y + ny)
          (abs dx + abs nx)
          (abs dy + abs ny)
      )
