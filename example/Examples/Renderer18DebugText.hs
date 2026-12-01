-- | Port of @examples/renderer/18-debug-text@ from SDL3.
--
-- Shows SDL's built-in 8x8 debug font at several positions, sizes and
-- colours, ending with the program's running time.
module Examples.Renderer18DebugText (example) where

import Examples.Common qualified as C
import Data.Text qualified as Data.Text

import SDL3.Middle
import SDL3.Middle.Time qualified as Time

example :: C.Example
example =
  C.mkExample
    "examples/renderer/debug-text"
    (Size 640 480)
    (\_ -> pure ())
    (\_ _ _ -> pure ())
    \env () -> do
      let r = env.renderer
      setDrawColor r (rgb 0 0 0)
      clearWithCurrent r

      setDrawColor r (rgb 255 255 255)
      drawDebugText r 272 100 "Hello world!"
      drawDebugText r 224 150 "This is some debug text."

      setDrawColor r (rgb 51 102 255)
      drawDebugText r 184 200 "You can do it in different colors."

      setDrawColor r (rgb 255 255 255)
      setRenderScale r 4 4
      drawDebugText r 14 65 "It can be scaled."
      setRenderScale r 1 1
      drawDebugText r 64 350 "This only does ASCII chars. So this laughing emoji won't draw: 🤣"

      ms <- Time.ticksMS
      drawDebugText r 136 400 ("(This program has been running for " <> showText (ms `div` 1000) <> " seconds.)")

showText :: Show a => a -> Data.Text.Text
showText = Data.Text.pack . show
