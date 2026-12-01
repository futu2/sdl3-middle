-- | The user's preferred languages.
--
-- This is not the same as the current locale. SDL reports the user's ordered
-- preference list — @["fr-CA", "fr", "en"]@, say — and leaves it to the
-- application to pick one it supports. That is a better fit for a game than a
-- single C locale string, because a game usually ships a fixed set of
-- translations rather than using the system's formatting rules.
--
-- The list is ordered most-preferred first, so the usual approach is to walk it
-- and use the first language you have:
--
-- > prefs <- preferredLocales
-- > let chosen = listToMaybe (filter (`elem` shipped) (map localeTag prefs))
module SDL3.Middle.Locale
  ( Locale (..)
  , preferredLocales
  , localeTag
  , matchesLanguage
  ) where

import Data.Text (Text)
import Data.Text qualified as Text
import Control.Exception (bracket)
import Foreign.Marshal.Alloc (alloca)
import Foreign.Marshal.Array (peekArray)
import Foreign.Ptr (castPtr, nullPtr)
import Foreign.Storable (peek)

import SDL3.Middle.Internal (peekTextConst, unConstPtr)
import SDL3.Sys.Locale qualified as SDL
import SDL3.Sys.Stdinc qualified as SDL.Stdinc

-- | One entry in the user's preference list.
data Locale = Locale
  { -- | ISO 639 language code, e.g. @\"fr\"@.
    language :: !Text
  , -- | ISO 3166 country code, e.g. @\"CA\"@, or empty when unspecified.
    country :: !Text
  }
  deriving stock (Eq, Ord, Show)

-- | The user's preferred languages, most preferred first.
preferredLocales :: IO [Locale]
preferredLocales = alloca \countPtr -> do
  bracket (SDL.getPreferredLocalesSafe countPtr) (SDL.Stdinc.free . castPtr) \entries ->
    if entries == nullPtr
      then pure []
      else do
        count <- peek countPtr
        raw <- peekArray (max 0 (fromIntegral count)) entries
        mapM (\entry -> peek entry >>= toLocale) raw
 where
  toLocale SDL.SDL_Locale {SDL.language = langPtr, SDL.country = countryPtr}
    | unConstPtr langPtr == nullPtr = pure (Locale "" "")
    | otherwise = do
        lang <- peekTextConst langPtr
        countryText <-
          if unConstPtr countryPtr == nullPtr
            then pure ""
            else peekTextConst countryPtr
        pure (Locale lang countryText)

-- | The tag form of a locale, e.g. @\"fr-CA\"@ or @\"fr\"@.
--
-- This is the form an application usually compares against and shows in a
-- settings menu.
localeTag :: Locale -> Text
localeTag loc
  | Text.null loc.country = loc.language
  | otherwise = loc.language <> "-" <> loc.country

-- | Does this locale use the given language, ignoring the country?
--
-- @matchesLanguage loc "fr"@ is true for both @\"fr\"@ and @\"fr-CA\"@, which
-- lets a program that ships one French translation match every French
-- preference.
matchesLanguage :: Locale -> Text -> Bool
matchesLanguage loc wanted = Text.toLower loc.language == Text.toLower wanted
