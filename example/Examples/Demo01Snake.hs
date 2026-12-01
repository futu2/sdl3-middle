-- | Port of @examples/demo/01-snake@ from SDL3.
--
-- A complete small game, and a test of the 2D API: grid state, keyboard input,
-- a fixed simulation step independent of the frame rate, and a game-over
-- restart.
--
-- The rules live in "Examples.Demo01Snake.Logic" as data and pure functions.
-- What is left here is the part that actually needs SDL: reading the clock,
-- turning keys into moves, and painting cells. The game itself is a value, so
-- the whole thing can be stepped from a test without opening a window.
module Examples.Demo01Snake (example) where

import Data.Map.Strict qualified as Map
import Data.Text qualified as Text

import Examples.Common qualified as C
import SDL3.Demo.Snake
import SDL3.Middle
import SDL3.Middle.App.Types (getState, liftApp, modifyState, rendererOf)
import SDL3.Middle.Time qualified as Time

-- | Pixels per cell.
blockSize :: Float
blockSize = 24

example :: C.Example
example =
  C.mkExampleMIn
    [Gamepad]
    "examples/demo/snake"
    (Size (round (blockSize * fromIntegral boardWidth)) (round (blockSize * fromIntegral boardHeight)))
    (liftApp Time.ticksMS >>= pure . initialGame)
    react
    frame

-- | Turn keys into moves. The loop handles Escape and window close itself.
react :: Event -> AppM Game ()
react event = case event of
  KeyDown k
    | k.key == KeyCursorUp || k.key == KeyW -> modifyState (turn DirUp)
    | k.key == KeyCursorDown || k.key == KeyS -> modifyState (turn DirDown)
    | k.key == KeyLeft || k.key == KeyA -> modifyState (turn DirLeft)
    | k.key == KeyRight || k.key == KeyD -> modifyState (turn DirRight)
    | k.key == KeyR -> do
        clock <- liftApp Time.ticksMS
        modifyState (reset clock)
    | otherwise -> pure ()
  _ -> pure ()

-- | Wind the clock forward and paint the board.
frame :: AppM Game ()
frame = do
  clock <- liftApp Time.ticksMS
  modifyState (advanceGame clock)
  game <- getState
  renderer <- rendererOf
  liftApp (draw renderer game)

-- | Draw the board, the snake and the score.
draw :: Renderer -> Game -> IO ()
draw renderer game = do
  setDrawColor renderer (rgb 16 20 28)
  clearWithCurrent renderer
  mapM_ paint (Map.toList game.world.cells)
  setDrawColor renderer (rgb 255 255 255)
  drawDebugText renderer 8 8
    ( "Length " <> Text.pack (show (snakeLength game.world))
        <> "   Best " <> Text.pack (show game.best)
    )
 where
  paint ((x, y), cell) = do
    setDrawColor renderer (colourOf cell)
    fillRect renderer
      ( FRect
          (fromIntegral x * blockSize)
          (fromIntegral y * blockSize)
          (blockSize - 1)
          (blockSize - 1)
      )
  colourOf cell = case cell of
    FoodCell -> rgb 220 60 60
    SnakeCell _ -> rgb 80 220 120
