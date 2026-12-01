-- | Port of SDL's @examples/misc/01-power@. This displays the current SDL
-- reading directly, including any changes in the estimated runtime.
module Examples.Misc01Power (example) where

import Control.Monad (forM_, when)
import Data.Text (Text)
import Data.Text qualified as Text

import Examples.Common qualified as C
import SDL3.Middle
import SDL3.Middle.Internal (getErrorText)

example :: C.Example
example = C.mkExample "examples/misc/power" (Size 640 480)
  (\_ -> pure ())
  (\_ _ _ -> pure ())
  \env () -> do
    info <- powerInfo
    let r = env.renderer
        frame = FRect 100 200 440 80
        center y label = do
          setDrawColor r (rgb 255 255 255)
          drawDebugText r (frame.x + (frame.w - 8 * fromIntegral (Text.length label)) / 2) y label
        (background, bar, message) = appearance info.state
    errorMessage <- if info.state == PowerError then getErrorText else pure message
    clear r background
    forM_ info.level \percent -> do
      setDrawColor r bar
      fillRect r (FRect frame.x frame.y (frame.w * (fromIntegral percent / 100)) frame.h)
      setDrawColor r (rgb 255 255 255)
      drawRect r frame
      center (frame.y + frame.h + 8)
        ("Battery: " <> Text.justifyRight 3 ' ' (number percent)
          <> " percent, " <> maybe "unknown time" duration info.secondsLeft <> " remaining")
    center (frame.y - 16) errorMessage
    when (info.state == PowerError) $
      center (frame.y - 32) "ERROR GETTING POWER STATE"

appearance :: PowerState -> (Color, Color, Text)
appearance = \case
  PowerError -> (rgb 255 0 0, black, "")
  PowerUnknown -> (rgb 50 50 50, black, "Power state is unknown.")
  PowerOnBattery -> (black, rgb 255 0 0, "Running on battery.")
  PowerNoBattery -> (rgb 0 50 0, black, "Plugged in, no battery available.")
  PowerCharging -> (black, rgb 0 255 255, "Charging.")
  PowerCharged -> (black, rgb 0 255 0, "Charged.")

duration :: Int -> Text
duration seconds = Text.intercalate ":" (map (Text.justifyRight 2 '0' . number) [hours, minutes, rest])
 where
  (hours, withinHour) = seconds `divMod` 3600
  (minutes, rest) = withinHour `divMod` 60

number :: Int -> Text
number = Text.pack . show
