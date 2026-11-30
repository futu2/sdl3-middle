-- | Port of @examples/input/03-gamepad-polling@ from SDL3.
--
-- Draws a controller diagram and lights up whatever is pressed or moved. This
-- is the polling style: read the pad's state once per frame rather than
-- reacting to events. That misses inputs when a frame is slow, but it also
-- drops stale input, which is what a game usually wants.
--
-- The C original loads @gamepad_front.png@; the bindings have no image
-- decoder, so this draws the layout with rectangles instead.
module Examples.Input03GamepadPolling (example) where

import Control.Monad (when)
import Data.Text qualified as Text

import Examples.Common qualified as C
import Examples.Common (Env (..))

import SDL3.High

example :: C.Example
example =
  C.mkExampleIn
    [Gamepad]
    "examples/input/gamepad-polling"
    (Size 640 480)
    (\_ -> pure ())
    (\_ _ _ -> pure ())
    \env () -> do
      let r = env.renderer
      setDrawColor r (rgb 255 255 255)
      clearWithCurrent r

      pads <- gamepads
      case pads of
        [] -> do
          setDrawColor r (rgb 0 0 255)
          drawDebugText r 200 236 "Plug in a gamepad, please."
        ident : _ -> withGamepad ident \pad -> do
          updateGamepads
          name <- gamepadName pad
          drawDiagram r
          drawState r pad
          setDrawColor r (rgb 0 0 255)
          drawDebugText r 180 460 name

-- | The controller outline: sticks, d-pad, face buttons and shoulders.
drawDiagram :: Renderer -> IO ()
drawDiagram r = do
  setDrawColor r (rgb 220 220 220)
  -- body
  fillRect r (FRect 60 40 520 400)
  setDrawColor r (rgb 180 180 180)
  -- sticks and d-pad wells
  fillRect r (FRect 91 234 63 63)
  fillRect r (FRect 381 354 63 63)
  fillRect r (FRect 173 316 32 32)
  fillRect r (FRect 207 351 32 32)
  fillRect r (FRect 242 351 32 32)
  fillRect r (FRect 207 384 32 32)

-- | Green over pressed buttons, blue for stick deflection and triggers.
drawState :: Renderer -> Gamepad -> IO ()
drawState r pad = do
  setDrawColor r (rgb 0 255 0)
  mapM_ (lightButton r pad) buttonBoxes
  setDrawColor r (rgb 0 0 255)
  mapM_ (lightStick r pad) [0 :: Float, 1]
  mapM_ (lightTrigger r pad) [AxisLeftTrigger, AxisRightTrigger]

lightButton :: Renderer -> Gamepad -> (Button, FRect) -> IO ()
lightButton r pad (button, box) = do
  down <- getButton pad button
  when down (fillRect r box)

-- | @index 0@ is the left stick, @1@ the right.
lightStick :: Renderer -> Gamepad -> Float -> IO ()
lightStick r pad which = do
  let horizontal = if which == 0 then AxisLeftX else AxisRightX
      vertical = if which == 0 then AxisLeftY else AxisRightY
      (baseX, baseY) = if which == 0 then (107, 252) else (397, 370)
  x <- getAxis pad horizontal
  y <- getAxis pad vertical
  when (abs x > 0.03 || abs y > 0.03) do
    fillRect r (FRect (baseX + x * 30) (baseY + y * 30) 30 30)

lightTrigger :: Renderer -> Gamepad -> Axis -> IO ()
lightTrigger r pad axis = do
  value <- getAxis pad axis
  when (value > 0.03) do
    let (x, _) = if axis == AxisLeftTrigger then (127 :: Float, 0) else (481, 0)
        height = value * 65
    fillRect r (FRect x (1 + (65 - height)) 37 height)

-- | Where each button sits in the diagram, from the C original.
buttonBoxes :: [(Button, FRect)]
buttonBoxes =
  [ (ButtonSouth, FRect 497 266 38 38)
  , (ButtonEast, FRect 550 217 38 38)
  , (ButtonWest, FRect 445 221 38 38)
  , (ButtonNorth, FRect 499 173 38 38)
  , (ButtonBack, FRect 235 228 32 29)
  , (ButtonGuide, FRect 287 195 69 69)
  , (ButtonStart, FRect 377 228 32 29)
  , (ButtonLeftStick, FRect 91 234 63 63)
  , (ButtonRightStick, FRect 381 354 63 63)
  , (ButtonLeftShoulder, FRect 74 73 102 29)
  , (ButtonRightShoulder, FRect 468 73 102 29)
  , (ButtonDPadUp, FRect 207 316 32 32)
  , (ButtonDPadDown, FRect 207 384 32 32)
  , (ButtonDPadLeft, FRect 173 351 32 32)
  , (ButtonDPadRight, FRect 242 351 32 32)
  , (ButtonMisc1, FRect 310 286 23 27)
  ]

_unusedText :: Text.Text -> Text.Text
_unusedText = id
