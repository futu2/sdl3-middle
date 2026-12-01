-- | Load the upstream PNG files on workers; create textures on the render thread.
module Examples.Asyncio01LoadBitmaps (example) where

import Control.Exception (bracket, throwIO)
import Data.ByteString qualified as ByteString
import Data.List (sortOn)

import Examples.Common qualified as C
import SDL3.Middle
import SDL3.Middle.Async qualified as Async

images :: [(FilePath, FRect)]
images =
  [ ("sample.png", FRect 116 156 408 167)
  , ("gamepad_front.png", FRect 20 200 96 60)
  , ("speaker.png", FRect 525 180 96 96)
  , ("icon2x.png", FRect 288 375 64 64)
  ]

data Loaded = Loaded !Int !FRect !ByteString.ByteString

data State = State
  { pending :: [Async.Job Loaded]
  , textures :: [(Int, FRect, Texture)]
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
      jobs <- Async.submitMany loader
        [ Loaded i box <$> (C.assetPath file >>= ByteString.readFile)
        | (i, (file, box)) <- zip [0 ..] images
        ]
      pure (State jobs []))
    (\_ state _ -> pure state)
    \env state -> do
      (results, pending') <- Async.pollPending state.pending
      let r = env.renderer
      arrived <- traverse (either throwIO (upload r)) results
      let textures' = sortOn (\(i, _, _) -> i) (state.textures <> arrived)
      clear r black
      mapM_ (\(_, box, tex) -> drawTextureAt r tex box) textures'
      pure (State pending' textures')

upload :: Renderer -> Loaded -> IO (Int, FRect, Texture)
upload renderer (Loaded i box pixels) =
  bracket (loadPngBytes pixels) destroySurface \surface -> do
    texture <- createTextureFromSurface renderer (surfaceHandle surface)
    pure (i, box, texture)
