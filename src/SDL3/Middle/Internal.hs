-- | Internal glue shared by the modules of @sdl3@.
--
-- Nothing here is part of the public API. It exists so the other modules can
-- express “SDL returned a null pointer / a @false@ status” and “turn Haskell
-- values into C arguments” uniformly instead of repeating the same handful
-- of lines everywhere.
module SDL3.Middle.Internal
  ( -- * Errors
    SdlException (..)
  , sdlExceptionMessage
  , getErrorText
  , throwSdl
  , failWith
  , check
  , checkIO
  , check_

    -- * Pointers
  , checkPtr
  , withSdlAllocation

    -- * Read-only pointers
  , PtrConst
  , constPtr
  , unConstPtr

    -- * C strings
  , withText
  , withText2
  , withText3
  , peekText
  , peekTextConst

    -- * Reading SDL output parameters
  , peekWidth

    -- * Scalar conversions
  , cbool
  , toCInt32
  , toCInt
  , fromCInt
  ) where

import Control.Exception (Exception, bracket, throwIO)
import Data.ByteString qualified as ByteString
import Data.Int (Int32)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text
import Data.Text.Encoding.Error qualified as Unicode
import Foreign.C.ConstPtr (ConstPtr (..))
import Foreign.C.String (CString)
import Foreign.C.Types (CChar, CInt)
import Foreign.Ptr (Ptr, castPtr, nullPtr)
import Foreign.Storable (peek)

import SDL3.Sys.Stdinc qualified as Stdinc
import SDL3.Sys.Error qualified as SDL

-- | An error reported by SDL, carrying the message SDL attached to it.
newtype SdlException = SdlException {exceptionMessage :: Text}
  deriving stock (Show)

-- | SDL's message for the failure, with any context this library added.
sdlExceptionMessage :: SdlException -> Text
sdlExceptionMessage (SdlException message) = message

instance Exception SdlException

-- | Read SDL's current error message.
--
-- SDL guarantees a non-null string, but a defensive empty fallback keeps the
-- error path itself from crashing.
getErrorText :: IO Text
getErrorText = do
  ptr <- SDL.getError
  if unConstPtr ptr == nullPtr then pure "" else peekText (unConstPtr ptr)

-- | Attach SDL's current error message to a context string and throw.
throwSdl :: String -> IO a
throwSdl context = do
  message <- getErrorText
  let prefix = Text.pack context
  throwIO
    (SdlException (if Text.null message then prefix else prefix <> ": " <> message))

-- | Throw with a fixed message, without consulting SDL.
failWith :: String -> IO a
failWith = throwIO . SdlException . Text.pack

-- | Turn a @false@ status into an exception, leaving @true@ alone.
check :: String -> Bool -> IO ()
check context ok = if ok then pure () else throwSdl context

-- | Run a status-returning SDL call and check its result.
checkIO :: String -> IO Bool -> IO ()
checkIO context act = act >>= check context

-- | Ignore a status result, for teardown paths where there is nothing useful
-- to do about a failure.
check_ :: String -> IO Bool -> IO ()
check_ context act = checkIO context act >> pure ()

-- | Turn a nullable pointer into an exception.
checkPtr :: String -> Ptr a -> IO (Ptr a)
checkPtr context ptr =
  if ptr == nullPtr then throwSdl context else pure ptr

-- | Bracket a caller-owned SDL allocation, including nullable results
-- (SDL_free accepts NULL). Copy the data before leaving the callback.
withSdlAllocation :: IO (Ptr a) -> (Ptr a -> IO b) -> IO b
withSdlAllocation acquire = bracket acquire (Stdinc.free . castPtr)

-- | SDL's read-only pointer, spelled at the public API boundary.
--
-- @PtrConst@ is just base's 'ConstPtr', but naming it here keeps call sites
-- readable and gives one place to change should that stop being true.
type PtrConst = ConstPtr

-- | Wrap a mutable pointer as read-only, as SDL's @const@ parameters require.
constPtr :: Ptr a -> PtrConst a
constPtr = ConstPtr

-- | Run a callback with a NUL-terminated UTF-8 C string.
withText :: Text -> (CString -> IO a) -> IO a
withText text act =
  ByteString.useAsCStringLen (Text.encodeUtf8 text) \(ptr, _) -> act ptr

-- | Nested 'withText' for two strings.
withText2 :: Text -> Text -> (CString -> CString -> IO a) -> IO a
withText2 first second act = withText first \a -> withText second \b -> act a b

-- | Nested 'withText' for three strings.
withText3 :: Text -> Text -> Text -> (CString -> CString -> CString -> IO a) -> IO a
withText3 first second third act =
  withText first \a -> withText second \b -> withText third \c -> act a b c

-- | Decode a NUL-terminated UTF-8 C string.
--
-- SDL guarantees UTF-8, but decoding leniently means one malformed byte from a
-- misbehaving platform backend degrades a single string rather than throwing.
peekText :: CString -> IO Text
peekText ptr = Text.decodeUtf8With Unicode.lenientDecode <$> ByteString.packCString ptr

-- | Decode a read-only pointer to a C string.
peekTextConst :: PtrConst CChar -> IO Text
peekTextConst = peekText . unConstPtr

-- | Peek a C @int@ produced by an SDL out-parameter, as the library's @Int32@.
peekWidth :: Ptr CInt -> IO Int32
peekWidth = fmap fromIntegral . peek


-- | C99 @bool@ to 'Bool'. The generated bindings use plain numeric types.
cbool :: (Eq a, Num a) => a -> Bool
cbool = (/= 0)

-- | Narrow a Haskell 'Int' to the SDL @int32@ typedef.
toCInt32 :: Int -> Int32
toCInt32 = fromIntegral

-- | Widen a C @int@.
fromCInt :: CInt -> Int
fromCInt = fromIntegral

-- | Narrow any integral to C @int@.
toCInt :: (Integral a) => a -> CInt
toCInt = fromIntegral
