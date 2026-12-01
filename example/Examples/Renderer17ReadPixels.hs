-- | Port of SDL's readback demo. Rotate the sample image, read the entire
-- render target once, and draw a thresholded preview in the upper-left corner.
module Examples.Renderer17ReadPixels (example) where

import Control.Exception (bracket)
import Control.Monad (forM_, when)
import Data.Word (Word8)
import Foreign.Ptr (Ptr, castPtr, plusPtr)
import Foreign.Storable (peekElemOff, pokeElemOff)

import Examples.Common qualified as C
import SDL3.Middle

example :: C.Example
example = C.mkExampleWith "examples/renderer/read-pixels" (Size 640 480)
  (\env -> do
    picture <- C.sampleTexture env.renderer
    dims <- getTextureSize picture
    pure (picture, dims, Nothing))
  (\_ state _ -> pure state)
  \env (picture, Size w h, oldPreview) -> do
    ms <- ticksMS
    let r = env.renderer
        x = fromIntegral w
        y = fromIntegral h
        rotation = fromIntegral (ms `mod` 2000) / 2000 * 360
        dest = FRect ((640 - x) / 2) ((480 - y) / 2) x y
    clear r black
    drawTextureRotated r picture Nothing dest rotation (Just (FPoint (x / 2) (y / 2))) FlipNone
    newPreview <- withScreenPixels r \screen ->
      bracket (convertSurface screen rgba32) destroySurface \surface -> do
        let dims@(Size width height) = surfaceSize surface
        preview <- case oldPreview of
          Just (texture, previous) | previous == dims -> pure texture
          _ -> do
            forM_ oldPreview (destroyTexture . fst)
            createTexture r rgba32 TextureStreaming dims
        (pixels, pitch) <- surfacePixels surface
        threshold pixels pitch (fromIntegral width) (fromIntegral height)
        updateTexture preview (Rect 0 0 width height) pixels pitch
        pure (preview, dims)
    drawTextureAt r (fst newPreview) (FRect 0 0 160 120)
    pure (picture, Size w h, Just newPreview)

threshold :: Ptr () -> Int -> Int -> Int -> IO ()
threshold pixels pitch width height =
  forM_ [0 .. height - 1] \y -> do
    let row = castPtr (pixels `plusPtr` (y * pitch)) :: Ptr Word8
    forM_ [0, 4 .. width * 4 - 4] \i -> do
      r <- fromIntegral <$> peekElemOff row i :: IO Int
      g <- fromIntegral <$> peekElemOff row (i + 1)
      b <- fromIntegral <$> peekElemOff row (i + 2)
      let average = (r + g + b) `div` 3
          gray = if average > 50 then 255 else 0
      pokeElemOff row i (if average == 0 then 255 else gray)
      pokeElemOff row (i + 1) gray
      pokeElemOff row (i + 2) gray
      when (average == 0) (pokeElemOff row (i + 3) 255)
