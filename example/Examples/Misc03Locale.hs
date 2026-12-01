-- | Port of SDL's locale example. Display the preference list in SDL's order.
module Examples.Misc03Locale (example) where

import Control.Monad (forM_)
import Data.Text qualified as Text

import Examples.Common qualified as C
import SDL3.Middle

example :: C.Example
example = C.mkExample "examples/misc/locale" (Size 640 480)
  (\_ -> pure ())
  (\_ _ _ -> pure ())
  \env () -> do
    let renderer = env.renderer
        center y label = drawDebugText renderer ((640 - 8 * fromIntegral (Text.length label)) / 2) y label
    clear renderer black
    setDrawColor renderer white
    preferences <- preferredLocales
    case preferences of
      -- The pinned C example uses an uninitialized string in this branch.
      [] -> center 0 "No preferred locales available."
      _ -> do
        center 0 ("Locales, in order of preference (" <> Text.pack (show (length preferences)) <> " total):")
        forM_ (zip [1 :: Int ..] preferences) \(index, locale) ->
          center (16 * fromIntegral index)
            (" - " <> locale.language <> if Text.null locale.country then "" else "_" <> locale.country)
