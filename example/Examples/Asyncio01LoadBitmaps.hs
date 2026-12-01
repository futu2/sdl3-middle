-- | Generate bitmap pixels on worker threads; only upload on the render thread.
-- The checkout has no image assets, so each worker builds a different checker.
module Examples.Asyncio01LoadBitmaps (example) where

import Control.Exception (bracketOnError, evaluate, throwIO)
import Data.ByteString qualified as ByteString
import Data.Text qualified as Text
import Data.Word (Word8)

import Examples.Common qualified as C
import SDL3.Middle
import SDL3.Middle.Async qualified as Async

images :: [(FRect, (Word8, Word8, Word8))]
images =
  [ (FRect 116 156 408 167, (55, 155, 225))
  , (FRect 20 200 96 60, (225, 115, 55))
  , (FRect 525 180 96 96, (85, 215, 135))
  , (FRect 288 375 64 64, (195, 95, 215))
  ]

data Loaded = Loaded !FRect !ByteString.ByteString

data State = State
  { pending :: [Async.Job Loaded]
  , textures :: [(FRect, Texture)]
  }

example :: C.Example
example = C.Example
  { C.title = title
  , C.size = canvasSize
  , C.subsystems = [Video, Events]
  , C.run = Async.withLoader \loader -> (demo loader).run
  , C.runForFrames = \count -> Async.withLoader \loader -> (demo loader).runForFrames count
  }
 where
  title = "examples/asyncio/load-bitmaps"
  canvasSize = Size 640 480
  demo loader = C.mkExampleWith title canvasSize
    (\_ -> do
      jobs <- Async.submitMany loader (map generate images)
      pure (State jobs []))
    (\_ state _ -> pure state)
    \env state -> do
      (results, pending') <- Async.pollPending state.pending
      let r = env.renderer
      arrived <- traverse (either throwIO (upload r)) results
      let textures' = state.textures <> arrived
      clear r (rgb 18 22 34)
      mapM_ (\(box, tex) -> drawTextureAt r tex box) textures'
      setDrawColor r (rgb 255 255 255)
      drawDebugText r 8 8 ("Loaded " <> Text.pack (show (length textures')) <> " of " <> Text.pack (show (length images)))
      pure (State pending' textures')

generate :: (FRect, (Word8, Word8, Word8)) -> IO Loaded
generate (box, (r, g, b)) = evaluate (Loaded box pixels)
 where
  pixels = ByteString.pack
    [ channel
    | y <- [0 .. round box.h - 1 :: Int]
    , x <- [0 .. round box.w - 1 :: Int]
    , channel <- if even (x `div` 12 + y `div` 12) then [r, g, b, 255] else [28, 42, 64, 255]
    ]

upload :: Renderer -> Loaded -> IO (FRect, Texture)
upload renderer (Loaded box pixels) =
  bracketOnError (createTexture renderer rgba32 TextureStatic (Size w h)) destroyTexture \tex -> do
    ByteString.useAsCString pixels \ptr -> updateTexture tex (Rect 0 0 w h) ptr (fromIntegral w * 4)
    pure (box, tex)
 where
  w = round box.w
  h = round box.h
