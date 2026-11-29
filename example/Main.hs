-- | A small animated demo: a bouncing square on a grid.
--
-- Run it windowed, or headless with:
--
-- > SDL_VIDEODRIVER=offscreen ./demo --frames 60
--
-- @--frames@ makes the demo exit after a fixed number of frames, which is how
-- the test suite exercises rendering without a display.
module Main (main) where

import Data.Int (Int32)
import Data.IORef
import Options.Applicative
import Prelude hiding (init, quit)

import SDL3.High

-- | Command line options.
data Options = Options
  { optionFrames :: Maybe Int
  , optionSize :: Size
  , optionVsync :: Bool
  }

-- | The bouncing square's state.
data Sim = Sim
  { simPos :: !FPoint
  , simVel :: !FPoint
  , simBounds :: !Size
  , simSize :: !Float
  }

main :: IO ()
main = do
  Options {optionFrames, optionSize, optionVsync} <- execParser opts
  withSdl [Video, Events] do
    let
      config =
        defaultWindowConfig
          { cfgTitle = "sdl3 demo"
          , cfgSize = optionSize
          , cfgFlags = flagResizable
          }
    withWindow config \window ->
      withRenderer window \renderer -> do
        setVSync renderer optionVsync
        output <- getOutputSize renderer
        sim <- newIORef (initialSim output)
        _ <- frameLoop renderer sim optionFrames
        pure ()
 where
  opts =
    info
      ( Options
          <$> optional (option auto (long "frames" <> metavar "N" <> help "exit after N frames"))
          <*> ( Size
                  <$> option auto (long "width" <> value 800 <> showDefault <> help "window width")
                  <*> option auto (long "height" <> value 600 <> showDefault <> help "window height")
              )
          <*> switch (long "vsync" <> help "enable vertical sync")
      )
      (fullDesc <> progDesc "sdl3 demo: a bouncing square")

initialSim :: Size -> Sim
initialSim size@(Size w h) =
  Sim
    { simPos = FPoint (fromIntegral w / 2) (fromIntegral h / 3)
    , simVel = FPoint 180 (-260)
    , simBounds = size
    , simSize = 64
    }

-- | Drain events, step the simulation, draw one frame, present it.
frameLoop :: Renderer -> IORef Sim -> Maybe Int -> IO ()
frameLoop renderer simRef limit = go 0
 where
  go n
    | Just maxFrames <- limit, n >= maxFrames = pure ()
    | otherwise = do
        events <- pollEvents
        if any isQuit events
          then pure ()
          else do
            sim <- atomicModifyIORef' simRef \s -> (advance 1 s, advance 1 s)
            renderFrame renderer sim
            go (n + 1)

  isQuit Quit = True
  isQuit (KeyDown k) = isKey k ScancodeEscape
  isQuit _ = False

-- | Integrate the position and reflect it off the walls.
advance :: Float -> Sim -> Sim
advance dt sim@Sim {simPos = FPoint x y, simVel = FPoint vx vy, simBounds = Size w h, simSize = side} =
  sim
    { simPos = FPoint x' y'
    , simVel = FPoint vx' vy'
    }
 where
  (x', vx') = bounce x vx (fromIntegral w)
  (y', vy') = bounce y vy (fromIntegral h)
  bounce pos vel limit
    | pos <= 0 = (0, abs vel)
    | pos + side >= limit = (max 0 (limit - side), negate (abs vel))
    | otherwise = (pos + vel * dt, vel)

-- | Draw the background grid and the square.
renderFrame :: Renderer -> Sim -> IO ()
renderFrame renderer Sim {simPos = FPoint x y, simBounds = Size w h, simSize = side} = do
  clear renderer (rgb 18 22 34)
  setDrawColor renderer (rgb 40 60 100)
  fillRects renderer [frectAt (fpoint (fromIntegral gx * fromIntegral cell) 0) (Size 1 cellH) | gx <- [0 .. w `div` cell]]
  fillRects renderer [frectAt (fpoint 0 (fromIntegral gy * fromIntegral cell)) (Size cellW 1) | gy <- [0 .. h `div` cell]]
  setDrawColor renderer (rgb 240 180 60)
  fillRect renderer (frectAt (fpoint x y) (Size (round side) (round side)))
  setDrawColor renderer (rgb 255 255 255)
  drawRect renderer (frectAt (fpoint x y) (Size (round side) (round side)))
  present renderer
 where
  cell = 40
  cellW = fromIntegral w
  cellH = fromIntegral h
