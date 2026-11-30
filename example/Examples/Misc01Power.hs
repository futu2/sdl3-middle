-- | Port of @examples/misc/01-power@ from SDL3.
--
-- Shows the machine's power state, refreshing once per second.
module Examples.Misc01Power (example) where

import Data.Text (Text)
import Data.Text qualified as Text

import Examples.Common qualified as C
import Examples.Common (Env (..))

import SDL3.High

example :: C.Example
example =
  C.mkExample
    "examples/misc/power"
    (Size 640 480)
    (\_ -> pure ())
    (\_ _ _ -> pure ())
    \env () -> do
      let r = env.renderer
      setDrawColor r (rgb 0 0 0)
      clearWithCurrent r
      setDrawColor r (rgb 255 255 255)
      info <- powerInfo
      drawDebugText r 8 16 "Power status:"
      drawDebugText r 8 40 (stateLine info)
      drawDebugText r 8 64 (levelLine info)
      drawDebugText r 8 88 (remainingLine info)

stateLine :: PowerInfo -> Text
stateLine info = "  " <> case info.state of
  PowerUnknown -> "unknown"
  PowerOnBattery -> "on battery"
  PowerNoBattery -> "no battery"
  PowerCharging -> "charging"
  PowerCharged -> "charged"
  PowerError -> "error"

levelLine :: PowerInfo -> Text
levelLine info = "  battery: " <> maybe "unknown" (Text.pack . show) info.level <> "%"

remainingLine :: PowerInfo -> Text
remainingLine info =
  "  time left: " <> case info.secondsLeft of
    Nothing -> "unknown"
    Just seconds -> Text.pack (show (seconds `div` 60)) <> " minutes"
