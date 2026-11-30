-- | Port of @examples/misc/03-locale@ from SDL3.
--
-- Lists the user's preferred languages and which one the program would pick.
module Examples.Misc03Locale (example) where

import Data.Text (Text)
import Data.Text qualified as Text

import Examples.Common qualified as C
import Examples.Common (Env (..))

import SDL3.High

-- | The languages this pretend program ships translations for.
shipped :: [Text]
shipped = ["en", "fr", "de", "ja"]

example :: C.Example
example =
  C.mkExample
    "examples/misc/locale"
    (Size 640 480)
    (\_ -> pure ())
    (\_ _ _ -> pure ())
    \env () -> do
      let r = env.renderer
      setDrawColor r (rgb 0 0 0)
      clearWithCurrent r
      setDrawColor r (rgb 255 255 255)
      prefs <- preferredLocales
      drawDebugText r 8 16 "Preferred languages, most preferred first:"
      mapM_ (\(i, loc) -> drawDebugText r 16 (fromIntegral (44 + i * 20)) ("  " <> localeTag loc)) (zip [0 :: Int ..] prefs)
      let chosen = pick prefs
      drawDebugText r 8 400 ("This program would use: " <> maybe "(none -- falling back to English)" id chosen)

-- | The first preference this program has a translation for.
pick :: [Locale] -> Maybe Text
pick prefs = case [lang | loc <- prefs, lang <- shipped, matchesLanguage loc lang] of
  (lang : _) -> Just lang
  [] -> Nothing
