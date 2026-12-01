-- | Port of SDL's native file dialog example. The callback delivers the result;
-- only the main/render thread uploads the preview.
module Examples.Misc04Dialog (example) where

import Control.Concurrent.MVar (modifyMVar_, newMVar, swapMVar)
import Control.Exception (IOException, bracket, try)
import Control.Monad (forM_, when)
import Data.ByteString qualified as ByteString
import Data.Text.IO qualified as Text
import Foreign.Ptr (castPtr)
import System.Directory (getHomeDirectory)

import Examples.Common qualified as C
import SDL3.Middle

button, preview :: FRect
button = FRect 50 50 220 140
preview = FRect 370 290 220 140

previewSize :: Size
previewSize = Size 220 140

example :: C.Example
example = C.mkExampleWith "examples/misc/dialog" (Size 640 480)
  (\env -> do
    home <- either (const Nothing) Just <$> try @IOException getHomeDirectory
    pending <- newMVar []
    texture <- createTexture env.renderer rgba8888 TextureStatic previewSize
    ByteString.useAsCString (ByteString.replicate (220 * 140 * 4) 0) \pixels ->
      updateTexture texture (Rect 0 0 220 140) (castPtr pixels) (220 * 4)
    pure (home, pending, texture))
  (\env state@(home, pending, _) event -> do
    case event of
      MouseButtonUp _ p -> do
        local <- windowToRenderPoint env.renderer p
        when (pointInFRect button local) $
          openFilesAsyncAt (Just env.window) filters home \result -> modifyMVar_ pending (pure . (result :))
      _ -> pure ()
    pure state)
  \env state@(_, pending, texture) -> do
    results <- swapMVar pending []
    forM_ (reverse results) \case
      Chosen paths@(first : _) -> do
        loaded <- try @SdlException (uploadPreview texture first)
        either (Text.putStrLn . sdlExceptionMessage) pure loaded
        mapM_ print paths
      DialogFailed message -> Text.putStrLn ("Error: " <> message)
      _ -> pure ()
    let renderer = env.renderer
    clear renderer black
    setDrawColor renderer (rgb 255 0 0)
    fillRect renderer button
    setDrawColor renderer black
    drawDebugText renderer 55 120 "Open File..."
    drawTextureAt renderer texture preview
    pure state
 where
  filters = [extensionFilter "JPG images" ["jpg", "jpeg"], extensionFilter "PNG images" ["png"]]

uploadPreview :: Texture -> FilePath -> IO ()
uploadPreview texture path = bracket (loadSurface path) destroySurface \original ->
  bracket (scaleSurface original previewSize) destroySurface \scaled ->
    bracket (convertSurface scaled rgba8888) destroySurface \converted -> do
      (pixels, pitch) <- surfacePixels converted
      updateTexture texture (Rect 0 0 220 140) pixels pitch
