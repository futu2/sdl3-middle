-- | Port of @examples/input/01-joystick-polling@ from SDL3.
--
-- The raw layer: axes as bars through the middle, buttons as blocks along the
-- top, hats across the bottom. Nothing about the layout is known — only a
-- count of each — which is exactly the point of this example.
module Examples.Input01JoystickPolling (example) where

import Control.Monad (forM_, unless)

import Examples.Common qualified as C
import Examples.Common (Env (..))

import SDL3.High

-- | Marker size, in pixels, from the C original.
markerSize :: Float
markerSize = 30

-- | The palette the C version cycles through.
palette :: [Color]
palette = [crimson, lime, azure, yellow, cyan, magenta]

example :: C.Example
example =
  C.mkExampleIn
    [Joystick, Gamepad]
    "examples/input/joystick-polling"
    (Size 640 480)
    (\_ -> pure ())
    (\_ _ _ -> pure ())
    \env () -> do
      let r = env.renderer
      setDrawColor r (rgb 0 0 0)
      clearWithCurrent r
      sticks <- joysticks
      case sticks of
        [] -> do
          setDrawColor r (rgb 255 255 255)
          drawDebugText r 200 236 "Plug in a joystick, please."
        ident : _ -> withJoystick ident \stick -> do
          updateJoysticks
          name <- joystickName stick
          axes <- joystickAxes stick
          buttons <- joystickButtons stick
          hats <- joystickHats stick
          drawAxes r stick axes
          drawButtons r stick buttons
          drawHats r stick hats
          setDrawColor r (rgb 255 255 255)
          drawDebugText r 8 464 name

-- | One horizontal bar per axis, growing left or right from the centre.
drawAxes :: Renderer -> Joystick -> Int -> IO ()
drawAxes r stick count = do
  let height = fromIntegral (count :: Int) * markerSize
      top = (480 - height) / 2
      centre = 320
  forM_ [0 .. count - 1] \i -> do
    setDrawColor r (palette !! (i `mod` length palette))
    value <- getAxisAt stick i
    let reach = value * centre
        y = top + fromIntegral i * markerSize
    fillRect r (FRect (centre + min 0 reach) y (abs reach) markerSize)

-- | One block per button across the top; filled when held.
drawButtons :: Renderer -> Joystick -> Int -> IO ()
drawButtons r stick count = do
  let width = fromIntegral count * markerSize
      left = (640 - width) / 2
  forM_ [0 .. count - 1] \i -> do
    held <- getButtonAt stick i
    let tint = palette !! (i `mod` length palette)
        box = FRect (left + fromIntegral i * markerSize) 0 markerSize markerSize
    setDrawColor r (if held then tint else rgb 0 0 0)
    fillRect r box
    setDrawColor r (rgb 255 255 255)
    drawRect r box

-- | One cross per hat along the bottom; the pushed arm is lit.
drawHats :: Renderer -> Joystick -> Int -> IO ()
drawHats r stick count = do
  let width = fromIntegral count * (markerSize * 2)
      left = (640 - width) / 2 + markerSize / 2
      y = 480 - markerSize
      third = markerSize / 3
  forM_ [0 .. count - 1] \i -> do
    hat <- getHatAt stick i
    let x = left + fromIntegral i * (markerSize * 2)
        (dx, dy) = hatDirection hat
        tint = palette !! (i `mod` length palette)
    -- the cross itself
    setDrawColor r (rgb 90 90 90)
    fillRects r
      [ FRect x (y + third) markerSize third
      , FRect (x + third) y third markerSize
      ]
    setDrawColor r tint
    unless (dx == 0) do
      let armX = if dx > 0 then x + (markerSize * 2 / 3) else x
      fillRect r (FRect armX (y + third) third third)
    unless (dy == 0) do
      let armY = if dy > 0 then y + (markerSize * 2 / 3) else y
      fillRect r (FRect (x + third) armY third third)
