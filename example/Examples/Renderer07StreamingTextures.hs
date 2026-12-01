-- | Port of @examples/renderer/07-streaming-textures@ from SDL3.
--
-- A streaming texture is rewritten every frame: black, with a green strip
-- whose height tracks a value that oscillates over two seconds.
--
-- The C original uses @SDL_LockTextureToSurface@ and surface fills; this
-- writes the pixels directly with 'updateTexture', which is the same
-- write-only contract.
module Examples.Renderer07StreamingTextures (example) where

import Data.Word (Word32)
import Foreign.ForeignPtr (mallocForeignPtrBytes, withForeignPtr)
import Foreign.Ptr (Ptr)
import Foreign.Storable (pokeElemOff)

import Examples.Common qualified as C

import SDL3.Middle
import SDL3.Middle.Time qualified as Time

textureSize :: Int
textureSize = 150

example :: C.Example
example =
  C.mkExample
    "examples/renderer/streaming-textures"
    (Size 640 480)
    (\env -> do
      tex <- createTexture (env.renderer) rgba8888 TextureStreaming (Size (fromIntegral textureSize) (fromIntegral textureSize))
      pixels <- mallocForeignPtrBytes (textureSize * textureSize * 4)
      pure (tex, pixels))
    (\_ _ _ -> pure ())
    \env (texture, pixels) -> do
      ms <- Time.ticksMS
      let scale = C.oscillatingScale ms
          stripHeight = textureSize `div` 10
          stripTop = truncate (fromIntegral (textureSize - stripHeight) * ((scale + 1) / 2))
          r = env.renderer
      withForeignPtr pixels \buffer -> do
        fillStripe buffer stripTop stripHeight
        updateTexture texture (Rect 0 0 (fromIntegral textureSize) (fromIntegral textureSize)) buffer (textureSize * 4)

      setDrawColor r (rgb 66 66 66)
      clearWithCurrent r
      let side = fromIntegral textureSize
      drawTextureAt r texture (FRect ((640 - side) / 2) ((480 - side) / 2) side side)

-- | Paint a black field with one green horizontal strip.
fillStripe :: Ptr Word32 -> Int -> Int -> IO ()
fillStripe pixels stripTop stripHeight =
  mapM_ write [0 .. textureSize * textureSize - 1]
 where
  write i = do
    let y = i `div` textureSize
        inStrip = y >= stripTop && y < stripTop + stripHeight
    pokeElemOff pixels i (if inStrip then pixelGreen else pixelBlack)
  pixelBlack = 0x000000FF :: Word32
  pixelGreen = 0x00FF00FF :: Word32
