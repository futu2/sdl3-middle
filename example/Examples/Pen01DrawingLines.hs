-- | Port of SDL's pen example: draw directly into a persistent target, using
-- pressure for opacity and showing the current tilt above the canvas.
module Examples.Pen01DrawingLines (example) where

import Data.Text qualified as Text
import Text.Printf (printf)

import Examples.Common qualified as C
import SDL3.Middle

example :: C.Example
example = C.mkExampleWith "examples/pen/drawing-lines" (Size 640 480)
  (\env -> do
    let renderer = env.renderer
    disableLogicalSize renderer
    dims <- getOutputSize renderer
    target <- createTexture renderer rgba8888 TextureTarget dims
    setRenderTarget renderer (Just target)
    clear renderer (rgb 100 100 100)
    setRenderTarget renderer Nothing
    setBlendMode renderer BlendAlpha
    pure (State target 0 0 0 Nothing))
  handlePen
  \env state -> do
    let renderer = env.renderer
    setRenderTarget renderer Nothing
    clear renderer black
    drawTexture renderer state.canvas
    drawDebugText renderer 0 8 (Text.pack (printf "Tilt: %.6f %.6f" state.canvasTiltX state.canvasTiltY))
    pure state
data State = State
  { canvas :: !Texture
  , penPressure :: !Float
  , canvasTiltX :: !Float
  , canvasTiltY :: !Float
  , previous :: !(Maybe FPoint)
  }

handlePen :: AppEnv -> State -> Event -> IO State
handlePen env state = \case
  PenAxisEvent _ AxisPressure value -> pure state {penPressure = value}
  PenAxisEvent _ AxisXTilt value -> pure state {canvasTiltX = value}
  PenAxisEvent _ AxisYTilt value -> pure state {canvasTiltY = value}
  PenMoved pen
    | state.penPressure > 0 -> do
        let FPoint x y = pen.pos
            renderer = env.renderer
        case state.previous of
          Just (FPoint prevX prevY) -> do
            setRenderTarget renderer (Just state.canvas)
            setDrawColorFloat renderer 0 0 0 state.penPressure
            drawLine renderer prevX prevY x y
          Nothing -> pure ()
        pure state {previous = Just pen.pos}
    | otherwise -> pure state {previous = Nothing}
  _ -> pure state
