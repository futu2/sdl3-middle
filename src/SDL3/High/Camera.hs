-- | Camera capture.
--
-- A camera is a device that produces frames, not a stream of events: you open
-- it, ask for a frame, hand it to a texture, and release it. That pull model is
-- what makes it practical to draw video without blocking the render loop.
--
-- Not every platform allows camera access without asking the user. SDL reports
-- that with 'permissionState'; on a desktop it is almost always approved, but a
-- sandboxed application or a mobile target has to wait or prompt.
--
-- > withSdl [Video, Camera] $ withCamera Nothing \camera -> do
-- >   frame <- acquireFrame camera
-- >   case frame of
-- >     Nothing -> pure ()   -- nothing ready yet
-- >     Just surface -> do
-- >       uploadToTexture surface
-- >       releaseFrame camera surface
module SDL3.High.Camera
  ( -- * Types
    Camera
  , CameraId (..)

    -- * Discovery
  , cameras
  , cameraName

    -- * Opening and closing
  , withCamera
  , openCamera
  , closeCamera

    -- * Format
  , CameraFormat (..)
  , cameraFormat

    -- * Capturing
  , acquireFrame
  , releaseFrame

    -- * Permission
  , permissionState
  , PermissionState (..)

    -- * Escape hatch
  , CameraHandle
  , cameraHandle
  ) where

import Control.Exception (bracket)
import Data.Text (Text)
import Foreign.Marshal.Alloc (alloca)
import Foreign.Marshal.Array (peekArray)
import Foreign.Ptr (Ptr, nullPtr)
import Foreign.Storable (peek)

import SDL3.High.Color (PixelFormat (..))
import SDL3.High.Geometry (Size (..))
import SDL3.High.Internal (check, checkPtr, constPtr, peekTextConst)
import SDL3.High.Surface (Surface, SurfaceHandle, adoptSurface, surfaceHandle)
import SDL3.Sys.Camera qualified as SDL

-- | The raw SDL camera type.
type CameraHandle = Ptr SDL.SDL_Camera

-- | An open camera.
newtype Camera = Camera CameraHandle

-- | The raw SDL camera pointer, for calls this module does not wrap.
cameraHandle :: Camera -> CameraHandle
cameraHandle (Camera ptr) = ptr

instance Show Camera where
  show (Camera ptr) = "Camera " <> show ptr

-- | A camera's identity.
newtype CameraId = CameraId SDL.SDL_CameraID
  deriving stock (Eq, Ord, Show)

-- | Every camera SDL can see.
cameras :: IO [CameraId]
cameras =
  alloca \countPtr -> do
    ptr <- SDL.getCamerasSafe countPtr
    if ptr == nullPtr
      then pure []
      else do
        count <- peek countPtr
        map CameraId <$> peekArray (max 0 (fromIntegral count)) ptr

-- | The device's name.
cameraName :: Camera -> IO Text
cameraName (Camera ptr) = do
  ident <- SDL.getCameraIDSafe ptr
  peekTextConst =<< SDL.getCameraNameSafe ident

-- | The format a camera is producing.
data CameraFormat = CameraFormat
  { size :: !Size
  , format :: !PixelFormat
  , framesPerSecond :: !Double
  }
  deriving stock (Eq, Show)

-- | Ask the camera what it is actually producing.
--
-- SDL may pick something close to what was requested, so this is how you find
-- out the real dimensions and pixel format.
cameraFormat :: Camera -> IO CameraFormat
cameraFormat (Camera ptr) =
  alloca \specPtr -> do
    ok <- SDL.getCameraFormatSafe ptr specPtr
    check "SDL_GetCameraFormat" ok
    spec <- peek specPtr
    let denominator = max 1 (fromIntegral spec.framerate_denominator)
        numerator = fromIntegral spec.framerate_numerator
    pure
      CameraFormat
        { size = Size (fromIntegral spec.width) (fromIntegral spec.height)
        , format = PixelFormat spec.format
        , framesPerSecond = if denominator == 0 then 0 else numerator / denominator
        }

-- | Open a camera and close it afterwards.
--
-- @Nothing@ for the identity means "the first available camera", which is what
-- a program that just wants "the camera" should use.
withCamera :: Maybe CameraId -> (Camera -> IO a) -> IO a
withCamera ident action = bracket (openCamera ident) closeCamera action

-- | Open a camera.
openCamera :: Maybe CameraId -> IO Camera
openCamera Nothing = do
  available <- cameras
  case available of
    [] -> fail "no camera is connected"
    (first : _) -> openCamera (Just first)
openCamera (Just (CameraId ident)) =
  Camera <$> (SDL.openCameraSafe ident (constPtr nullPtr) >>= checkPtr "SDL_OpenCamera")

-- | Close a camera.
closeCamera :: Camera -> IO ()
closeCamera (Camera ptr) = SDL.closeCamera ptr

-- | Take the most recent frame, if one is ready.
--
-- Returns 'Nothing' when the camera has produced nothing since the last call,
-- which is normal: a camera runs at its own frame rate, not the program's.
acquireFrame :: Camera -> IO (Maybe Surface)
acquireFrame (Camera ptr) = do
  -- Some drivers return a non-null but unusable pointer until the device is
  -- streaming; asking for permission state first keeps this safe.
  permitted <- permissionState (Camera ptr)
  case permitted of
    PermissionDenied -> pure Nothing
    _ ->
      alloca \timestampPtr -> do
        surface <- SDL.acquireCameraFrameSafe ptr timestampPtr
        if surface == nullPtr
          then pure Nothing
          else Just <$> adoptSurface surface

-- | Give a frame back to the camera.
--
-- Every frame from 'acquireFrame' must be released, or the camera stops
-- producing new ones.
releaseFrame :: Camera -> Surface -> IO ()
releaseFrame (Camera ptr) surface =
  SDL.releaseCameraFrameSafe ptr (surfacePtrOf surface)

-- | Whether the platform has granted camera access.
data PermissionState
  = PermissionApproved
  | PermissionDenied
  | PermissionPending
  deriving stock (Eq, Ord, Show, Enum, Bounded)

-- | Is this application allowed to use the camera?
permissionState :: Camera -> IO PermissionState
permissionState (Camera ptr) = toState <$> SDL.getCameraPermissionStateSafe ptr
 where
  toState raw
    | raw == SDL.SDL_CAMERA_PERMISSION_STATE_APPROVED = PermissionApproved
    | raw == SDL.SDL_CAMERA_PERMISSION_STATE_DENIED = PermissionDenied
    | otherwise = PermissionPending

-- The surface's raw pointer, needed to hand it back to SDL.
surfacePtrOf :: Surface -> SurfaceHandle
surfacePtrOf = surfaceHandle
