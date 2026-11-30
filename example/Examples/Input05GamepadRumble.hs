-- | Port of @examples/input/05-gamepad-rumble@ from SDL3.
--
-- Press south to buzz the low-frequency motor, east for the high-frequency
-- one; releasing stops both. The screen reports what each pad is doing.
module Examples.Input05GamepadRumble (example) where

import Data.Text (Text)
import Data.Text qualified as Text

import Examples.Common qualified as C
import Examples.Common (Env (..))

import SDL3.High

data State = State
  { pads :: [(GamepadId, Text)]
  }

example :: C.Example
example =
  C.mkExampleIn
    [Gamepad]
    "examples/input/gamepad-rumble"
    (Size 640 480)
    (\_ -> pure (State []))
    handle
    \env state -> do
      let r = env.renderer
      setDrawColor r (rgb 0 0 0)
      clearWithCurrent r
      setDrawColor r (rgb 255 255 0)
      drawDebugText r 120 120 "Connect gamepads and press buttons to rumble."
      setDrawColor r (rgb 255 255 255)
      mapM_ (\(i, (_, action)) -> drawDebugText r 8 (fromIntegral (160 + i * 16)) action) (zip [0 :: Int ..] state.pads)
      pure state

handle :: Env -> State -> Event -> IO State
handle _ state event = case event of
  GamepadAdded ident ->
    pure state {pads = (ident, "idle") : state.pads}
  GamepadRemoved ident ->
    pure state {pads = filter ((/= ident) . fst) state.pads}
  GamepadButtonEvent ident button True -> withGamepad ident \pad -> do
    case button of
      ButtonSouth -> do
        rumble pad 0xFFFF 0x0000 5000
        pure state {pads = setAction ident "rumble high frequency" state.pads}
      ButtonEast -> do
        rumble pad 0x0000 0xFFFF 5000
        pure state {pads = setAction ident "rumble low frequency" state.pads}
      _ -> pure state
  GamepadButtonEvent ident _ False -> withGamepad ident \pad -> do
    rumble pad 0 0 0
    pure state {pads = setAction ident "idle" state.pads}
  _ -> pure state

setAction :: GamepadId -> Text -> [(GamepadId, Text)] -> [(GamepadId, Text)]
setAction ident action = map \(other, current) -> (other, if other == ident then action else current)
