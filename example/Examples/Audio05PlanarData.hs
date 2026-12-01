-- | Port of SDL's planar data example. Each button plays a short clip on its
-- corresponding channel with a silent plane for the other channel.
module Examples.Audio05PlanarData (example) where

import Data.ByteString qualified as ByteString
import Data.Text qualified as Text

import Examples.Common qualified as C
import SDL3.Middle

leftButton, rightButton :: FRect
leftButton = FRect 100 170 100 100
rightButton = FRect 440 170 100 100

data Side = OnLeft | OnRight deriving stock (Eq)

example :: C.Example
example = C.mkExampleIn [Audio] "examples/audio/planar-data" (Size 640 480)
  (\_ -> do
    left <- C.assetPath "planar-left.pcm" >>= ByteString.readFile
    right <- C.assetPath "planar-right.pcm" >>= ByteString.readFile
    stream <- openPlaybackStream defaultSpec {frequency = 4000, channels = 2, format = U8}
    resumeStream stream
    pure (stream, left, right, Nothing))
  (\env state@(stream, left, right, playing) event -> case event of
    MouseButtonDown _ p | playing == Nothing -> do
      local <- windowToRenderPoint env.renderer p
      chosen <- if pointInFRect leftButton local
        then queuePlanarBytes stream (ByteString.length left) [Just left, Nothing] >> pure (Just OnLeft)
        else if pointInFRect rightButton local
          then queuePlanarBytes stream (ByteString.length right) [Nothing, Just right] >> pure (Just OnRight)
          else pure Nothing
      case chosen of
        Just _ -> flushStream stream
        Nothing -> pure ()
      pure (stream, left, right, chosen)
    _ -> pure state)
  \env (stream, left, right, playing) -> do
    remaining <- queuedSamples stream
    let active = if remaining == 0 then Nothing else playing
        renderer = env.renderer
        button bounds label side = do
          setDrawColor renderer (if active == Just side then rgb 0 255 0 else rgb 0 0 255)
          fillRect renderer bounds
          setDrawColor renderer white
          drawDebugText renderer (bounds.x + (bounds.w - 8 * fromIntegral (Text.length label)) / 2) (bounds.y + (bounds.h - 8) / 2) label
    clear renderer black
    button leftButton "LEFT" OnLeft
    button rightButton "RIGHT" OnRight
    pure (stream, left, right, active)
