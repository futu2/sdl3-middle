-- | Port of @examples/input/04-gamepad-events@ from SDL3.
--
-- The event-driven counterpart to @gamepad-polling@: hotplug, button presses
-- and axis motion are reported as they happen, so nothing is missed on a slow
-- frame. The tradeoff is that a burst of input queues up rather than being
-- dropped.
--
-- A rolling log of the last few lines is drawn on screen.
module Examples.Input04GamepadEvents (example) where

import Data.Text (Text)
import Data.Word (Word64)
import Data.Text qualified as Text

import Examples.Common qualified as C
import Examples.Common (Env (..))

import SDL3.High
import SDL3.High.Time qualified as Time

-- | How many log lines to keep.
historyLength :: Int
historyLength = 8

-- | Axis motion is very chatty, so it is rate-limited like in the C original.
motionCooldownMs :: Word64
motionCooldownMs = 100

data State = State
  { openPads :: [GamepadId]
  , history :: [Text]
  , lastMotion :: Word64
  }

example :: C.Example
example =
  C.mkExampleIn
    [Gamepad]
    "examples/input/gamepad-events"
    (Size 640 480)
    (\_ -> pure (State [] [] 0))
    handle
    \env state -> do
      let r = env.renderer
      setDrawColor r (rgb 30 30 30)
      clearWithCurrent r
      setDrawColor r (rgb 255 255 255)
      mapM_ (\(i, line) -> drawDebugText r 8 (fromIntegral (16 + i * 16)) line) (zip [0 :: Int ..] state.history)
      pure state

handle :: Env -> State -> Event -> IO State
handle _ state event = case event of
  GamepadAdded ident -> do
    pads <- openIfPossible state ident
    pure pads
  GamepadRemoved ident ->
    pure state {openPads = filter (/= ident) state.openPads, history = push state ("Gamepad removed" :: Text)}
  GamepadButtonEvent ident button down -> do
    name <- buttonName button
    let verb = if down then "pressed" else "released"
    pure state {history = push state (Text.unwords ["Gamepad", tshow ident, name, verb])}
  GamepadAxisEvent ident axis value -> do
    now <- Time.ticksMS
    if now < state.lastMotion
      then pure state
      else do
        name <- axisName axis
        let reading = Text.pack (show (round (value * 32767) :: Int))
        pure
          state
            { lastMotion = now + motionCooldownMs
            , history = push state (Text.unwords ["Gamepad", tshow ident, name, "->", reading])
            }
  _ -> pure state

openIfPossible :: State -> GamepadId -> IO State
openIfPossible state ident =
  withGamepad ident \pad -> do
    name <- gamepadName pad
    pure
      state
        { openPads = ident : state.openPads
        , history = push state (Text.unwords ["Gamepad", tshow ident, "added:", name])
        }

-- | Add a line, dropping the oldest once the window is full.
push :: State -> Text -> [Text]
push state line = take historyLength (line : state.history)

tshow :: Show a => a -> Text
tshow = Text.pack . show
