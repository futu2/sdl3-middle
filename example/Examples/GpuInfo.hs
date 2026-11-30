-- | Reports what GPU support this machine has.
module Examples.GpuInfo (example) where

import Data.Text qualified as Text

import Examples.Common qualified as C
import Examples.Common (Env (..))

import SDL3.High

example :: C.Example
example =
  C.mkExample
    "gpu-info"
    (Size 640 480)
    (\_ -> pure ())
    (\_ _ _ -> pure ())
    \env () -> do
      info <- deviceInfo
      let r = env.renderer
      setDrawColor r (rgb 0 0 0)
      clearWithCurrent r
      setDrawColor r (rgb 255 255 255)
      drawDebugText r 16 16 ("Drivers: " <> Text.intercalate ", " info.drivers)
      drawDebugText r 16 40 ("Device created: " <> Text.pack (show info.deviceCreated))
      case info.failure of
        Nothing -> pure ()
        Just why -> drawDebugText r 16 64 ("Failure: " <> Text.take 70 why)
