-- | Port of @examples/asyncio/01-load-bitmaps@ from SDL3.
--
-- Loads several images on background threads and draws each one as it arrives.
--
-- The C original drives this with SDL's @SDL_AsyncIOQueue@ and a progress
-- callback. This port uses Haskell's @async@ instead: 'submit' hands work to a
-- worker and 'pollEach' collects whatever has finished. The same intent, with
-- no callback to marshal and no shared counter to guard.
--
-- The images are generated rather than read from disk. The bindings ship no
-- assets, and the subject here is the scheduling, not the decoder.
module Examples.Asyncio01LoadBitmaps (example) where

import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Text qualified as Text

import Examples.Common qualified as C
import Examples.Common ()

import SDL3.Middle
import SDL3.Middle.Async qualified as Async

-- | How many images to load.
imageCount :: Int
imageCount = 4

-- | Where each image goes, from the C original.
slots :: [FRect]
slots =
  [ FRect 116 156 408 167
  , FRect 20 200 96 60
  , FRect 525 180 96 96
  , FRect 288 375 64 64
  ]

-- | What a worker produces: the pixels of one image.
data Loaded = Loaded
  { slot :: !Int
  , width :: !Int
  , height :: !Int

  }

data State = State
  { loader :: !Async.Loader
  , pending :: IORef [Async.Job Loaded]
  , textures :: IORef [(Int, Texture)]
  }

example :: C.Example
example =
  C.mkExample
    "examples/asyncio/load-bitmaps"
    (Size 640 480)
    (\_ -> do
      loader <- Async.newLoader
      textures <- newIORef []
      -- One job per image; none of these calls blocks.
      jobs <- Async.submitMany loader (map generate [0 .. imageCount - 1])
      pending <- newIORef jobs
      pure (State loader pending textures))
    (\_ _ _ -> pure ())
    \env state -> do
      -- Collect whatever arrived since the last frame.
      jobs <- readIORef state.pending
      results <- Async.pollEach state.loader jobs
      case results of
        [] -> pure ()
        arrived -> do
          newTextures <- mapM (upload env.renderer) [load | Right load <- arrived]
          existing <- readIORef state.textures
          writeIORef state.textures (existing <> newTextures)
      -- Draw whatever has arrived.
      images <- readIORef state.textures
      let r = env.renderer
      setDrawColor r (rgb 18 22 34)
      clearWithCurrent r
      mapM_ (\(i, tex) -> drawTextureAt r tex (slots !! i)) images
      setDrawColor r (rgb 255 255 255)
      drawDebugText r 8 8 ("Loaded " <> Text.pack (show (length images)) <> " of " <> Text.pack (show imageCount))

-- | Pretend to decode an image on a worker thread.
generate :: Int -> IO Loaded
generate index = do
  let box = slots !! index
      w = round box.w
      h = round box.h
  pure (Loaded index w h)

-- | Turn a worker's result into a texture. This has to happen on the main
-- thread, because a renderer is not thread safe.
upload :: Renderer -> Loaded -> IO (Int, Texture)
upload renderer image = do
  tex <- createTexture renderer rgba8888 TextureStatic (Size (fromIntegral image.width) (fromIntegral image.height))
  pure (image.slot, tex)
