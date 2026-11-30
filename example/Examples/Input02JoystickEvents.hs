-- | Port of @examples/input/02-joystick-events@ from SDL3.
--
-- The event-driven counterpart: hotplug, buttons, axes and hats arrive as they
-- happen and are written to a rolling log.
module Examples.Input02JoystickEvents (example) where

import Data.Text (Text)
import Data.Text qualified as Text
import Data.Word (Word64)

import Examples.Common qualified as C
import Examples.Common (Env (..))

import SDL3.High
import SDL3.High.Time qualified as Time

historyLength :: Int
historyLength = 8

-- | Axis motion is chatty, so it is rate-limited as in the C original.
motionCooldownMs :: Word64
motionCooldownMs = 100

data State = State
  { history :: [Text]
  , lastMotion :: Word64
  }

example :: C.Example
example =
  C.mkExampleIn
    [Joystick, Gamepad]
    "examples/input/joystick-events"
    (Size 640 480)
    (\_ -> pure (State [] 0))
    handle
    \env state -> do
      let r = env.renderer
      setDrawColor r (rgb 30 30 30)
      clearWithCurrent r
      setDrawColor r (rgb 255 255 255)
      mapM_ (\(i, line) -> drawDebugText r 8 (fromIntegral (16 + i * 16)) line) (zip [0 :: Int ..] state.history)
      pure state

handle :: AppEnv -> State -> Event -> IO State
handle _ state event = case event of
  JoystickAdded ident ->
    withJoystick ident \stick -> do
      name <- joystickName stick
      pure state {history = push state (Text.unwords ["Joystick", tshow ident, "added:", name])}
  JoystickRemoved ident ->
    pure state {history = push state (Text.unwords ["Joystick", tshow ident, "removed"])}
  JoystickButtonEvent ident index down -> do
    let verb = if down then "pressed" else "released"
    pure state {history = push state (Text.unwords ["Joystick", tshow ident, "button", tshow index, verb])}
  JoystickAxisEvent ident index value -> do
    stamp <- Time.ticksMS
    if stamp < state.lastMotion
      then pure state
      else
        pure
          state
            { lastMotion = stamp + motionCooldownMs
            , history = push state (Text.unwords ["Joystick", tshow ident, "axis", tshow index, "->", tshow (round (value * 32767) :: Int)])
            }
  JoystickHatEvent ident index hat ->
    pure state {history = push state (Text.unwords ["Joystick", tshow ident, "hat", tshow index, "->", tshow hat])}
  _ -> pure state

push :: State -> Text -> [Text]
push state line = take historyLength (line : state.history)

tshow :: Show a => a -> Text
tshow = Text.pack . show
