-- | A small animated demo: a bouncing square on a grid.
--
-- Run it windowed, or headless with:
--
-- > SDL_VIDEODRIVER=offscreen ./sdl3 --frames 60
--
-- @--frames@ makes the demo exit after a fixed number of frames, which is how
-- the tests exercise rendering without a display.
--
-- The loop is frame-rate limited and integrates real elapsed time, so the
-- motion speed does not depend on how fast the machine renders. Press @Esc@
-- or close the window to quit.
module Main (main) where

import Data.IORef
import Data.Text qualified as Text
import Data.Time.Clock (NominalDiffTime)
import Options.Applicative

import SDL3.High
import SDL3.High.Time qualified as Time

-- | Command line options.
data Options = Options
  { optionFrames :: Maybe Int
  , optionSize :: Size
  , optionVsync :: Bool
  , optionFPS :: Double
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
  Options {optionFrames, optionSize, optionVsync, optionFPS} <- execParser opts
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
        frameLoop window renderer sim optionFPS optionFrames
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
          <*> option
            auto
            ( long "fps"
                <> value 60
                <> showDefault
                <> metavar "N"
                <> help "cap the frame rate (0 for unlimited)"
            )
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

-- | Drain events, advance by the elapsed time, draw, present, then sleep off
-- whatever is left of the frame budget.
frameLoop :: Window -> Renderer -> IORef Sim -> Double -> Maybe Int -> IO ()
frameLoop window renderer simRef fps limit = go 0 (Time.fromSeconds 0)
 where
  go n previousElapsed
    | Just maxFrames <- limit, n >= maxFrames = pure ()
    | otherwise = do
        frameStart <- Time.now
        events <- pollEvents
        if any isQuit events
          then pure ()
          else do
            -- Advance by the previous frame's duration: the first frame uses
            -- zero, which is harmless, and every later frame moves by however
            -- long the machine actually took.
            sim <- atomicModifyIORef' simRef \s ->
              let next = advance (Time.toSeconds previousElapsed) s
              in (next, next)
            renderFrame renderer sim
            present renderer
            elapsed <- Time.nanosSince frameStart
            updateTitle window n elapsed
            -- `limitFrameRate` sleeps only when the frame finished early.
            Time.limitFrameRate fps elapsed
            go (n + 1) elapsed

  isQuit Quit = True
  isQuit (KeyDown k) = isKey k ScancodeEscape
  isQuit _ = False

-- | Show the frame count and the current rate in the window title.
updateTitle :: Window -> Int -> NominalDiffTime -> IO ()
updateTitle window n elapsed = do
  let seconds = Time.toSeconds elapsed
      rate = if seconds > 0 then (round (1 / seconds) :: Int) else 0
  setWindowTitle window (Text.pack (show n <> " frames — " <> show rate <> " fps"))

-- | Integrate the position over @dt@ seconds and reflect it off the walls.
advance :: Double -> Sim -> Sim
advance dt sim@Sim {simPos = FPoint x y, simVel = FPoint vx vy, simBounds = Size w h, simSize = side} =
  sim
    { simPos = FPoint x' y'
    , simVel = FPoint vx' vy'
    }
 where
  step = realToFrac dt :: Float
  (x', vx') = bounce x vx (fromIntegral w)
  (y', vy') = bounce y vy (fromIntegral h)
  bounce pos vel limit
    | pos <= 0 = (0, abs vel)
    | pos + side >= limit = (max 0 (limit - side), negate (abs vel))
    | otherwise = (pos + vel * step, vel)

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
 where
  cell = 40
  cellW = fromIntegral w
  cellH = fromIntegral h
