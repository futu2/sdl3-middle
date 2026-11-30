-- | The system clipboard, and the X11 primary selection.
--
-- Two independent clipboards exist on Linux and they are not the same thing:
--
-- * The /clipboard/ is what @Ctrl+C@ and @Ctrl+V@ use. It survives until
--   something else replaces it.
-- * The /primary selection/ is what a middle-click pastes. It follows the
--   current text selection, so merely highlighting text updates it.
--
-- On Windows and macOS there is only the clipboard; the primary selection
-- functions are harmless no-ops there. Unless you are writing a Linux-native
-- editing experience, read and write the clipboard and ignore the rest.
--
-- The clipboard can hold data in many formats, not just text. 'clipboardMimeTypes'
-- lists what is available and 'readClipboard' fetches one; 'copyText' and
-- 'pasteText' cover the common case and are what most programs need.
module SDL3.High.Clipboard
  ( -- * Text
    copyText
  , pasteText
  , hasText

    -- * The primary selection
  , copyPrimarySelection
  , pastePrimarySelection
  , hasPrimarySelection

    -- * Arbitrary formats
  , clipboardMimeTypes
  , readClipboard
  , clearClipboard
  ) where

import Data.Text (Text)
import Foreign.Marshal.Alloc (alloca)
import Foreign.Marshal.Array (peekArray)
import Foreign.Ptr (castPtr, nullPtr)
import Foreign.Storable (peek)

import SDL3.High.Internal (check, constPtr, peekText, peekTextConst, unConstPtr, withText)
import SDL3.Sys.Clipboard qualified as SDL

-- | Put text on the clipboard, replacing what was there.
copyText :: Text -> IO ()
copyText text =
  withText text \cstr -> SDL.setClipboardTextSafe (constPtr cstr) >>= check "SDL_SetClipboardText"

-- | Read the clipboard as text.
--
-- Returns 'Nothing' when the clipboard is empty or holds only non-text data:
-- SDL also fails in that case, and a caller almost always wants the "no text"
-- answer rather than an exception.
pasteText :: IO (Maybe Text)
pasteText = do
  present <- hasText
  if not present
    then pure Nothing
    else do
      raw <- SDL.getClipboardTextSafe
      if raw == nullPtr
        then pure Nothing
        else Just <$> peekText raw

-- | Does the clipboard hold text?
hasText :: IO Bool
hasText = SDL.hasClipboardTextSafe

-- | Put text on the primary selection.
copyPrimarySelection :: Text -> IO ()
copyPrimarySelection text =
  withText text \cstr ->
    SDL.setPrimarySelectionTextSafe (constPtr cstr)
      >>= check "SDL_SetPrimarySelectionText"

-- | Read the primary selection as text.
pastePrimarySelection :: IO (Maybe Text)
pastePrimarySelection = do
  present <- hasPrimarySelection
  if not present
    then pure Nothing
    else do
      raw <- SDL.getPrimarySelectionTextSafe
      if raw == nullPtr
        then pure Nothing
        else Just <$> peekText raw

-- | Does the primary selection hold text?
hasPrimarySelection :: IO Bool
hasPrimarySelection = SDL.hasPrimarySelectionTextSafe

-- | The formats the clipboard can supply, e.g. @text\/plain@ or
-- @image\/png@.
clipboardMimeTypes :: IO [Text]
clipboardMimeTypes = alloca \countPtr -> do
  array <- SDL.getClipboardMimeTypesSafe countPtr
  if array == nullPtr
    then pure []
    else do
      count <- peek countPtr
      entries <- peekArray (max 0 (fromIntegral count)) array
      mapM (peekTextConst . constPtr) entries

-- | Fetch the clipboard in a particular format.
readClipboard :: Text -> IO (Maybe Text)
readClipboard mime =
  withText mime \cmime ->
    alloca \sizePtr -> do
      raw <- SDL.getClipboardDataSafe (constPtr cmime) sizePtr
      if raw == nullPtr
        then pure Nothing
        else Just <$> peekText (castPtr raw)

-- | Empty the clipboard.
clearClipboard :: IO ()
clearClipboard = SDL.clearClipboardDataSafe >>= check "SDL_ClearClipboardData"
