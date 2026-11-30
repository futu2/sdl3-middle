-- | Port of @examples/misc/02-clipboard@ from SDL3.
--
-- Writes text to the clipboard on a timer and reads it back, showing both.
module Examples.Misc02Clipboard (example) where

import Data.Text qualified as Text

import Examples.Common qualified as C
import Examples.Common (Env (..))

import SDL3.High
import SDL3.High.Time qualified as Time

example :: C.Example
example =
  C.mkExample
    "examples/misc/clipboard"
    (Size 640 480)
    (\_ -> copyText "SDL3.High clipboard example")
    (\_ _ _ -> pure ())
    \env () -> do
      let r = env.renderer
      setDrawColor r (rgb 0 0 0)
      clearWithCurrent r
      setDrawColor r (rgb 255 255 255)
      drawDebugText r 8 16 "The clipboard was set to:"
      drawDebugText r 8 40 "  SDL3.High clipboard example"
      drawDebugText r 8 72 "Currently on the clipboard:"
      contents <- pasteText
      drawDebugText r 8 96 case contents of
        Nothing -> "  (no text)"
        Just text -> "  " <> Text.take 70 text
      drawDebugText r 8 140 "Primary selection:"
      primary <- pastePrimarySelection
      drawDebugText r 8 164 case primary of
        Nothing -> "  (empty or unsupported on this platform)"
        Just text -> "  " <> Text.take 70 text
      ms <- Time.ticksMS
      drawDebugText r 8 430 ("t = " <> Text.pack (show (ms `div` 1000)) <> "s")
