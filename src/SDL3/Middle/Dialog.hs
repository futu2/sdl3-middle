-- | Native file dialogs.
--
-- These are handed to the operating system's own picker, which is the only way
-- to get a dialog that looks and behaves the way the user expects.
--
-- The C API is asynchronous: it takes a callback and returns immediately,
-- because the dialog runs on another thread and the OS may show it long after
-- the call. That is awkward from an event loop, so this module offers both
-- shapes:
--
-- * 'openFile', 'saveFile' and 'openFolder' block until the user answers, which
--   is what most programs want. The frame loop pauses while the dialog is up,
--   which is the behaviour a modal dialog should have.
--
-- * 'openFileAsync' and friends take a continuation, for programs that must
--   keep drawing.
--
-- SDL passes a null pointer on error, an empty list on cancellation, or a
-- list of selected paths. On backends that require pumping SDL events while a
-- dialog is open (such as XDG Portals), use the asynchronous API.
module SDL3.Middle.Dialog
  ( -- * Blocking
    openFile
  , openFiles
  , saveFile
  , openFolder

    -- * Asynchronous
  , openFileAsync
  , openFilesAsyncAt
  , saveFileAsync
  , openFolderAsync

    -- * Describing what to show
  , FileFilter (..)
  , extensionFilter
  , DialogResult (..)
  ) where

import Control.Concurrent (MVar, forkIO, newEmptyMVar, putMVar, takeMVar)
import Control.Exception (mask_, onException)
import Data.ByteString qualified as ByteString
import Data.Int (Int32)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Data.Void (Void)
import Foreign.C.Types (CChar)
import Foreign.Marshal.Alloc (free)
import Foreign.Marshal.Array (newArray, newArray0)
import Foreign.Ptr (FunPtr, Ptr, castFunPtr, castPtr, nullPtr)
import Foreign.StablePtr (castPtrToStablePtr, castStablePtrToPtr, deRefStablePtr, freeStablePtr, newStablePtr)
import Foreign.Storable (peekElemOff)

import SDL3.Middle.Internal (constPtr, getErrorText, peekText, PtrConst)
import SDL3.Middle.Window (Window, windowHandle)
import SDL3.Sys.Dialog qualified as SDL
import SDL3.Sys.Video qualified as SDL.Video

-- | A file-type filter shown in the dialog.
data FileFilter = FileFilter
  { name :: !Text
  , patterns :: ![Text]
  }
  deriving stock (Eq, Show)

-- | A filter by file extension, e.g. @extensionFilter "Images" ["png", "jpg"]@.
extensionFilter :: Text -> [Text] -> FileFilter
extensionFilter = FileFilter

-- | What the user did.
data DialogResult
  = -- | They chose these paths. A multi-select dialog can return several.
    Chosen ![FilePath]
  | -- | They cancelled.
    Cancelled
  | -- | SDL or the OS reported a problem.
    DialogFailed !Text
  deriving stock (Eq, Show)

-- * Blocking

-- | Choose one file to open.
openFile :: Maybe (Ptr ()) -> [FileFilter] -> IO DialogResult
openFile parent filters = blocking (openFileAsync parent filters)

-- | Choose one or more files to open.
openFiles :: Maybe (Ptr ()) -> [FileFilter] -> IO DialogResult
openFiles parent filters = blocking (showOpen True parent filters Nothing)

-- | Choose a file to save to.
saveFile :: Maybe (Ptr ()) -> [FileFilter] -> IO DialogResult
saveFile parent filters = blocking (saveFileAsync parent filters)

-- | Choose a folder.
openFolder :: Maybe (Ptr ()) -> IO DialogResult
openFolder parent = blocking (openFolderAsync parent)

-- * Asynchronous

-- | Choose a file to open, without blocking.
openFileAsync :: Maybe (Ptr ()) -> [FileFilter] -> (DialogResult -> IO ()) -> IO ()
openFileAsync parent filters = showOpen False parent filters Nothing

-- | Choose one or more files, optionally starting at the given path.
-- Call on the main thread and keep the parent window alive while it is open.
openFilesAsyncAt :: Maybe Window -> [FileFilter] -> Maybe FilePath -> (DialogResult -> IO ()) -> IO ()
openFilesAsyncAt parent = showOpen True (castPtr . windowHandle <$> parent)

showOpen :: Bool -> Maybe (Ptr ()) -> [FileFilter] -> Maybe FilePath -> (DialogResult -> IO ()) -> IO ()
showOpen multiple parent filters location continuation =
  asynchronous filters location continuation \sink dataPtr cFilters count cLocation ->
    SDL.showOpenFileDialogSafe sink dataPtr (fromMaybeNull parent) cFilters count cLocation multiple

-- | Choose a file to save to, without blocking.
saveFileAsync :: Maybe (Ptr ()) -> [FileFilter] -> (DialogResult -> IO ()) -> IO ()
saveFileAsync parent filters continuation =
  asynchronous filters Nothing continuation \sink dataPtr cFilters count _ ->
    SDL.showSaveFileDialogSafe sink dataPtr (fromMaybeNull parent) cFilters count (constPtr nullPtr)

-- | Choose a folder, without blocking.
openFolderAsync :: Maybe (Ptr ()) -> (DialogResult -> IO ()) -> IO ()
openFolderAsync parent continuation =
  asynchronous [] Nothing continuation \sink dataPtr _ _ _ ->
    SDL.showOpenFolderDialogSafe sink dataPtr (fromMaybeNull parent) (constPtr nullPtr) False

-- * Machinery

type RawCallback = Ptr () -> Ptr (Ptr CChar) -> Int32 -> IO ()

-- Use one static callback, with an independent mailbox for each dialog.
-- There is no dynamically allocated function pointer to free while SDL is
-- still returning from the callback.
foreign export ccall hs_sdl3_middle_dialog_result :: RawCallback
foreign import ccall "&hs_sdl3_middle_dialog_result"
  dialogCallback :: FunPtr RawCallback

hs_sdl3_middle_dialog_result :: RawCallback
hs_sdl3_middle_dialog_result userdata files _ = do
  box <- deRefStablePtr (castPtrToStablePtr userdata) :: IO (MVar DialogResult)
  interpret files >>= putMVar box

blocking :: ((DialogResult -> IO ()) -> IO ()) -> IO DialogResult
blocking start = do
  box <- newEmptyMVar
  start (putMVar box)
  takeMVar box

-- SDL can keep the filter pointers after the show call returns. Allocate them
-- on the heap and release them only when both the call and its callback ran.
asynchronous
  :: [FileFilter]
  -> Maybe FilePath
  -> (DialogResult -> IO ())
  -> (SDL.SDL_DialogFileCallback -> Ptr Void -> PtrConst SDL.SDL_DialogFileFilter -> Int32 -> PtrConst CChar -> IO ())
  -> IO ()
asynchronous filters location continuation start = mask_ do
  box <- newEmptyMVar
  (entries, releaseEntries) <- allocFilters filters
  loc <- maybe (pure nullPtr) (newText . Text.pack) location `onException` releaseEntries
  let releaseArgs = releaseEntries >> free loc
  userdata <- newStablePtr box `onException` releaseArgs
  let release = freeStablePtr userdata >> releaseArgs
  start (SDL.SDL_DialogFileCallback (castFunPtr dialogCallback)) (castPtr (castStablePtrToPtr userdata))
    (constPtr entries) (fromIntegral (length filters)) (constPtr loc) `onException` release
  _ <- forkIO do
    result <- takeMVar box
    release
    continuation result
  pure ()

interpret :: Ptr (Ptr CChar) -> IO DialogResult
interpret files
  | files == nullPtr = DialogFailed <$> getErrorText
  | otherwise = do
      paths <- readPaths 0
      pure (if null paths then Cancelled else Chosen paths)
 where
  readPaths i = do
    entry <- peekElemOff files i
    if entry == nullPtr
      then pure []
      else (:) <$> (Text.unpack <$> peekText entry) <*> readPaths (i + 1)

allocFilters :: [FileFilter] -> IO (Ptr SDL.SDL_DialogFileFilter, IO ())
allocFilters [] = pure (nullPtr, pure ())
allocFilters filters = allocate filters [] (pure ())
 where
  allocate [] build release = do
    array <- newArray (reverse build) `onException` release
    pure (array, free array >> release)
  allocate (f : rest) build release = do
    cname <- newText f.name `onException` release
    cpattern <- newText (Text.intercalate ";" f.patterns) `onException` (free cname >> release)
    allocate rest (SDL.SDL_DialogFileFilter (constPtr cname) (constPtr cpattern) : build)
      (free cpattern >> free cname >> release)

newText :: Text -> IO (Ptr CChar)
newText = newArray0 0 . map fromIntegral . ByteString.unpack . encodeUtf8

fromMaybeNull :: Maybe (Ptr ()) -> Ptr SDL.Video.SDL_Window
fromMaybeNull = maybe nullPtr castPtr
