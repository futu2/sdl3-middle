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
-- Both are built on a callback that SDL invokes exactly once, with either a
-- list of chosen paths or a null pointer meaning cancellation. The blocking
-- form publishes that answer through an 'MVar'.
module SDL3.High.Dialog
  ( -- * Blocking
    openFile
  , openFiles
  , saveFile
  , openFolder

    -- * Asynchronous
  , openFileAsync
  , saveFileAsync
  , openFolderAsync

    -- * Describing what to show
  , FileFilter (..)
  , extensionFilter
  , DialogResult (..)
  ) where

import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Concurrent (forkIO)
import Control.Exception (bracket)
import Data.Int (Int32)
import Data.Text (Text)
import Data.Text qualified as Text
import Foreign.C.String (CString, peekCString)
import Foreign.Marshal.Alloc (alloca)
import Foreign.Marshal.Array (allocaArray, pokeArray)
import Foreign.Ptr (FunPtr, Ptr, castFunPtr, castPtr, freeHaskellFunPtr, nullPtr)
import Data.Void (Void)
import Foreign.C.Types (CChar)
import Foreign.Storable (poke, peek, peekElemOff)
import Foreign.Storable (peek, pokeElemOff)

import SDL3.High.Internal (constPtr, PtrConst, withText)
import SDL3.Sys.Dialog qualified as SDL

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
openFile parent filters =
  blocking \sink ->
    withFilters filters \cFilters count ->
      SDL.showOpenFileDialogSafe sink (fromMaybeNull parent) nullPtr cFilters count (constPtr nullPtr) False

-- | Choose one or more files to open.
openFiles :: Maybe (Ptr ()) -> [FileFilter] -> IO DialogResult
openFiles parent filters =
  blocking \sink ->
    withFilters filters \cFilters count ->
      SDL.showOpenFileDialogSafe sink (fromMaybeNull parent) nullPtr cFilters count (constPtr nullPtr) True

-- | Choose a file to save to.
saveFile :: Maybe (Ptr ()) -> [FileFilter] -> IO DialogResult
saveFile parent filters =
  blocking \sink ->
    withFilters filters \cFilters count ->
      SDL.showSaveFileDialogSafe sink (fromMaybeNull parent) nullPtr cFilters count (constPtr nullPtr)

-- | Choose a folder.
openFolder :: Maybe (Ptr ()) -> IO DialogResult
openFolder parent =
  blocking \sink ->
    SDL.showOpenFolderDialogSafe sink (fromMaybeNull parent) nullPtr (constPtr nullPtr) False

-- * Asynchronous

-- | Choose a file to open, without blocking.
openFileAsync :: Maybe (Ptr ()) -> [FileFilter] -> (DialogResult -> IO ()) -> IO ()
openFileAsync parent filters continuation =
  asynchronous continuation \sink ->
    withFilters filters \cFilters count ->
      SDL.showOpenFileDialogSafe sink (fromMaybeNull parent) nullPtr cFilters count (constPtr nullPtr) False

-- | Choose a file to save to, without blocking.
saveFileAsync :: Maybe (Ptr ()) -> [FileFilter] -> (DialogResult -> IO ()) -> IO ()
saveFileAsync parent filters continuation =
  asynchronous continuation \sink ->
    withFilters filters \cFilters count ->
      SDL.showSaveFileDialogSafe sink (fromMaybeNull parent) nullPtr cFilters count (constPtr nullPtr)

-- | Choose a folder, without blocking.
openFolderAsync :: Maybe (Ptr ()) -> (DialogResult -> IO ()) -> IO ()
openFolderAsync parent continuation =
  asynchronous continuation \sink ->
    SDL.showOpenFolderDialogSafe sink (fromMaybeNull parent) nullPtr (constPtr nullPtr) False

-- * Machinery

-- | The C signature SDL expects: user data, a null-terminated path array, and
-- a count that SDL leaves at zero for these dialogs.
type RawCallback = Ptr () -> Ptr (Ptr CChar) -> Int32 -> IO ()

-- | Turn a Haskell function into the callback SDL takes.
--
-- Declared here rather than reusing the binding's @ToFunPtr@ instance, because
-- that instance lives in a private sublibrary. 'castFunPtr' is safe: both
-- sides have the same @-> IO ()@ shape.
mkCallback :: RawCallback -> IO (FunPtr RawCallback)
mkCallback = foreignWrapper

foreign import ccall "wrapper"
  foreignWrapper :: RawCallback -> IO (FunPtr RawCallback)

-- | Wrap the raw callback in SDL's newtype.
toSink :: FunPtr RawCallback -> SDL.SDL_DialogFileCallback
toSink = SDL.SDL_DialogFileCallback . castFunPtr

-- | Run a dialog and wait for the answer.
blocking :: (SDL.SDL_DialogFileCallback -> IO ()) -> IO DialogResult
blocking start = do
  box <- newEmptyMVar
  bracket (mkCallback (\_ files _ -> putMVar box =<< interpret files)) freeHaskellFunPtr \raw -> do
    start (toSink raw)
    takeMVar box

-- | Run a dialog and hand the answer to a continuation.
--
-- The callback must outlive this call, so freeing it is deferred until SDL has
-- answered — which is why it is the callback itself that frees the wrapper.
asynchronous :: (DialogResult -> IO ()) -> (SDL.SDL_DialogFileCallback -> IO ()) -> IO ()
asynchronous continuation start = do
  box <- newEmptyMVar
  raw <- mkCallback \_ files _ -> putMVar box =<< interpret files
  start (toSink raw)
  -- Wait off the callstack: SDL may answer on its own thread long after this
  -- function returns, so a dedicated thread collects the answer.
  _ <- forkIO do
    result <- takeMVar box
    freeHaskellFunPtr raw
    continuation result
  pure ()

-- | Read SDL's answer: either a null pointer (cancelled) or a path array.
interpret :: Ptr (Ptr CChar) -> IO DialogResult
interpret files
  | files == nullPtr = pure Cancelled
  | otherwise = Chosen <$> readPaths files

-- | SDL hands back a null-terminated array of C strings.
readPaths :: Ptr (Ptr CChar) -> IO [FilePath]
readPaths files = go 0
 where
  go i = do
    entry <- peekElemOff files i
    if entry == nullPtr
      then pure []
      else do
        path <- peekCString entry
        rest <- go (i + 1)
        pure (path : rest)

-- | Marshal the filter list for the duration of the call.
--
-- SDL wants each filter's patterns as a single semicolon-separated string, so
-- the C strings live inside the nested 'withText' scopes that enclose the
-- dialog call.
withFilters :: [FileFilter] -> (PtrConst SDL.SDL_DialogFileFilter -> Int32 -> IO a) -> IO a
withFilters filters action = go filters []
 where
  go [] build = allocateAndRun (reverse build)
  go (f : rest) build =
    withText f.name \cname ->
      withText (Text.intercalate ";" f.patterns) \cpattern ->
        go rest ((cname, cpattern) : build)

  allocateAndRun marshalled =
    allocaArray (max 1 (length marshalled)) \array -> do
      mapM_ (\(i, pair) -> writeOne array i pair) (zip [0 ..] marshalled)
      action (constPtr array) (fromIntegral (length marshalled))

  -- The filter struct holds pointers; the strings they point at are kept alive
  -- by the enclosing withText scopes.
  writeOne array i (cname, cpattern) =
    pokeElemOff array i (SDL.SDL_DialogFileFilter (constPtr cname) (constPtr cpattern))

fromMaybeNull :: Maybe (Ptr ()) -> Ptr Void
fromMaybeNull = maybe nullPtr (castPtr)
