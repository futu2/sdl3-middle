-- | Port of @examples/camera/01-read-and-draw@. Use the first camera's
-- native format and defer creating the streaming texture until a frame arrives.
module Examples.Camera01ReadAndDraw (example) where

import Control.Exception (bracket)
import Control.Monad (forM_)
import Examples.Common qualified as C
import SDL3.Middle

example :: C.Example
example = C.mkExampleIn [Camera] "examples/camera/read-and-draw" (Size 640 480)
  (\env -> do
    disableLogicalSize env.renderer
    devices <- cameras
    case devices of
      [] -> ioError (userError "Couldn't find any camera devices! Please connect a camera and try again.")
      ident : _ -> do
        camera <- openCamera (Just ident)
        pure (ident, camera, Nothing))
  (\_ state@(ident, _, _) event -> do
    case event of
      CameraApproved selected | selected == ident -> putStrLn "Camera use approved by user!"
      CameraDenied selected | selected == ident -> ioError (userError "Camera use denied by user!")
      _ -> pure ()
    pure state)
  \env (ident, camera, previous) -> do
    let renderer = env.renderer
    latest <- bracket (acquireFrame camera) (mapM_ (releaseFrame camera)) \case
      Nothing -> pure previous
      Just frame -> do
        let dims@(Size w h) = surfaceSize frame
        texture <- case previous of
          Just existing -> pure existing
          Nothing -> do
            resizeWindow env.window dims
            setLogicalSize renderer dims
            createTexture renderer (surfaceFormat frame) TextureStreaming dims
        (pixels, pitch) <- surfacePixels frame
        updateTexture texture (Rect 0 0 w h) pixels pitch
        pure (Just texture)
    clear renderer (rgb 0x99 0x99 0x99)
    forM_ latest (drawTexture renderer)
    pure (ident, camera, latest)
