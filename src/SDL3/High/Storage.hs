-- | Save data in a platform-appropriate place.
--
-- Hard-coding a path for saved games is a mistake: Windows, macOS, Linux and
-- every console disagree about where user data belongs, and some of them
-- sandbox the application so a hard-coded path simply is not writable. SDL
-- supplies the answer: 'openUserStorage' opens a directory the platform has
-- blessed for this application, and 'prefPath' gives the same location as a
-- plain string when you would rather use ordinary file IO.
--
-- Storage handles are asynchronous and, on some platforms, expensive. SDL's own
-- documentation is emphatic that a user-storage handle should stay open for as
-- short a time as possible: open it, read or write, close it. That is why
-- 'withUserStorage' brackets the handle instead of handing out a long-lived
-- one.
module SDL3.High.Storage
  ( -- * The easy way
    withUserStorage
  , prefPath

    -- * Storage handles
  , Storage
  , openUserStorage
  , openFileStorage
  , closeStorage
  , storageReady
  , waitUntilReady

    -- * Reading and writing
  , fileSize
  , fileExists
  , readStorageFile
  , readStorageText
  , writeStorageFile
  , writeStorageText

    -- * Directories
  , createStorageDirectory
  , removeStoragePath
  , renameStoragePath
  , storageSpaceRemaining

    -- * Escape hatch
  , StorageHandle
  , storageHandle
  ) where

import Control.Concurrent (threadDelay)
import Control.Exception (bracket)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString qualified as ByteString (useAsCStringLen)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text
import Data.Word (Word64)
import Foreign.Marshal.Alloc (alloca, allocaBytes)
import Foreign.Ptr (Ptr, castPtr, nullPtr)
import Foreign.Storable (peek)
import Prelude hiding (readFile, writeFile)

import SDL3.High.Internal (check, checkPtr, constPtr, peekText, withText, withText2)
import SDL3.Sys.Filesystem qualified as SDL.Filesystem
import SDL3.Sys.Storage qualified as SDL

-- | The raw SDL storage type, for calls this module does not wrap.
type StorageHandle = Ptr SDL.SDL_Storage

-- | An open storage container.
newtype Storage = Storage StorageHandle

-- | The raw SDL storage pointer, for calls this module does not wrap.
storageHandle :: Storage -> StorageHandle
storageHandle (Storage ptr) = ptr

instance Show Storage where
  show (Storage ptr) = "Storage " <> show ptr

-- | Open the per-application user data directory and close it afterwards.
--
-- This is the shape to prefer: SDL asks that the handle be held briefly, and
-- 'bracket' guarantees release even if the body throws.
withUserStorage :: Text -> Text -> (Storage -> IO a) -> IO a
withUserStorage organisation application =
  bracket
    (openUserStorage organisation application)
    closeStorage

-- | The path the platform uses for this application's user data.
--
-- Useful when you want ordinary file IO rather than a 'Storage' handle.
prefPath :: Text -> Text -> IO FilePath
prefPath organisation application =
  withText2 organisation application \cOrg cApp -> do
    raw <- SDL.Filesystem.getPrefPathSafe (constPtr cOrg) (constPtr cApp)
    if raw == nullPtr
      then pure ""
      else Text.unpack <$> peekText raw

-- | Open the user data directory.
--
-- The handle may not be usable immediately, because some platforms finish the
-- work asynchronously; check 'storageReady', or use 'waitUntilReady'.
openUserStorage :: Text -> Text -> IO Storage
openUserStorage organisation application =
  withText2 organisation application \cOrg cApp -> do
    ptr <- SDL.openUserStorageSafe (constPtr cOrg) (constPtr cApp) 0
    Storage <$> checkPtr "SDL_OpenUserStorage" ptr

-- | Open a directory by path as a storage container.
openFileStorage :: FilePath -> IO Storage
openFileStorage path =
  withText (Text.pack path) \cpath -> do
    ptr <- SDL.openFileStorageSafe (constPtr cpath)
    Storage <$> checkPtr "SDL_OpenFileStorage" ptr

-- | Close a storage container.
closeStorage :: Storage -> IO ()
closeStorage (Storage ptr) = do
  _ <- SDL.closeStorage ptr
  pure ()

-- | Is the container ready for use?
storageReady :: Storage -> IO Bool
storageReady (Storage ptr) = SDL.storageReadySafe ptr

-- | Wait until the container is ready, giving up after the given seconds.
--
-- Returns whether it became ready. The container is prepared on another thread,
-- so this sleeps between checks rather than spinning.
waitUntilReady :: Storage -> Int -> IO Bool
waitUntilReady storage seconds = go (max 0 seconds * 100)
 where
  go 0 = storageReady storage
  go attempts = do
    ready <- storageReady storage
    if ready
      then pure True
      else do
        threadDelay 10000
        go (attempts - 1)

-- | The size of a file, or 'Nothing' when it does not exist.
fileSize :: Storage -> Text -> IO (Maybe Word64)
fileSize (Storage ptr) name =
  withText name \cname ->
    alloca \sizePtr -> do
      ok <- SDL.getStorageFileSizeSafe ptr (constPtr cname) sizePtr
      if not ok
        then pure Nothing
        else Just . fromIntegral <$> peek sizePtr

-- | Does this file exist in the container?
fileExists :: Storage -> Text -> IO Bool
fileExists storage name = maybe False (const True) <$> fileSize storage name

-- | Read a whole file, or 'Nothing' when it is missing.
readStorageFile :: Storage -> Text -> IO (Maybe ByteString)
readStorageFile storage@(Storage ptr) name = do
  size <- fileSize storage name
  case size of
    Nothing -> pure Nothing
    Just bytes
      | bytes == 0 -> pure (Just ByteString.empty)
      | otherwise ->
          withText name \cname ->
            allocaBytes (fromIntegral bytes) \bufPtr -> do
              ok <- SDL.readStorageFileSafe ptr (constPtr cname) bufPtr bytes
              if not ok
                then pure Nothing
                else Just <$> ByteString.packCStringLen (castPtr bufPtr, fromIntegral bytes)

-- | Read a file as UTF-8 text, or 'Nothing' when it is missing or not valid
-- UTF-8.
readStorageText :: Storage -> Text -> IO (Maybe Text)
readStorageText storage name = do
  raw <- readStorageFile storage name
  pure (raw >>= either (const Nothing) Just . Text.decodeUtf8')

-- | Write a whole file, replacing what was there.
writeStorageFile :: Storage -> Text -> ByteString -> IO ()
writeStorageFile (Storage ptr) name payload =
  withText name \cname ->
    ByteString.useAsCStringLen payload \(payloadPtr, payloadLen) ->
      SDL.writeStorageFileSafe
        ptr
        (constPtr cname)
        (constPtr (castPtr payloadPtr))
        (fromIntegral payloadLen)
        >>= check "SDL_WriteStorageFile"

-- | Write text as UTF-8.
writeStorageText :: Storage -> Text -> Text -> IO ()
writeStorageText storage name payload =
  writeStorageFile storage name (Text.encodeUtf8 payload)

-- | Create a directory inside the container.
createStorageDirectory :: Storage -> Text -> IO ()
createStorageDirectory (Storage ptr) name =
  withText name \cname ->
    SDL.createStorageDirectorySafe ptr (constPtr cname)
      >>= check "SDL_CreateStorageDirectory"

-- | Remove a file or an empty directory.
removeStoragePath :: Storage -> Text -> IO ()
removeStoragePath (Storage ptr) name =
  withText name \cname ->
    SDL.removeStoragePathSafe ptr (constPtr cname)
      >>= check "SDL_RemoveStoragePath"

-- | Rename or move a path inside the container.
renameStoragePath :: Storage -> Text -> Text -> IO ()
renameStoragePath (Storage ptr) from to =
  withText2 from to \cFrom cTo ->
    SDL.renameStoragePathSafe ptr (constPtr cFrom) (constPtr cTo)
      >>= check "SDL_RenameStoragePath"

-- | Bytes still available in the container.
storageSpaceRemaining :: Storage -> IO Word64
storageSpaceRemaining (Storage ptr) = SDL.getStorageSpaceRemainingSafe ptr
