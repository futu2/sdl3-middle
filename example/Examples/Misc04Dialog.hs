-- | Port of @examples/misc/04-dialog@ from SDL3.
--
-- Opens a native file picker and reports what was chosen.
--
-- The C original drives several dialogs from a row of buttons; this port opens
-- one dialog on the first frame and draws the result, which keeps the example
-- to a single screen while still exercising the whole API.
module Examples.Misc04Dialog (example) where

import Data.IORef (newIORef, readIORef, writeIORef)
import Data.Text (Text)
import Data.Text qualified as Text

import Examples.Common qualified as C
import Examples.Common ()

import SDL3.Middle

example :: C.Example
example =
  C.mkExampleWith
    "examples/misc/dialog"
    (Size 640 480)
    (\_ -> newIORef Nothing)
    (\_ state _ -> pure state)
    \env state -> do
      previous <- readIORef state
      result <- case previous of
        -- Ask once, on the first frame.
        Nothing -> do
          chosen <- openFile Nothing filters
          writeIORef state (Just chosen)
          pure (Just chosen)
        Just cached -> pure (Just cached)
      let r = env.renderer
      setDrawColor r (rgb 0 0 0)
      clearWithCurrent r
      setDrawColor r (rgb 255 255 255)
      drawDebugText r 8 16 "Native file dialog example"
      drawDebugText r 8 48 (maybe "asking..." describe result)
      pure state
 where
  filters =
    [ extensionFilter "Text files" ["txt", "md"]
    , extensionFilter "All files" []
    ]

-- | Turn the dialog's answer into a line of text.
describe :: DialogResult -> Text
describe result = case result of
  Chosen [] -> "nothing chosen"
  Chosen [path] -> "chosen: " <> Text.pack path
  Chosen paths -> Text.pack (show (length paths)) <> " files chosen"
  Cancelled -> "cancelled"
  DialogFailed message -> "failed: " <> message
