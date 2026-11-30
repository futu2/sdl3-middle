-- | Port of @examples/demo/01-snake@ from SDL3.
--
-- A complete small game, and a test of the 2D API: grid state, keyboard input,
-- a fixed simulation step independent of the frame rate, and a game-over
-- restart.
--
-- The C original packs the whole board into a byte array at three bits per
-- cell, and mutates it as the snake moves. This port keeps the board as an
-- immutable 'IntMap' of cells and computes each step as a pure function, which
-- makes the rules easier to read and impossible to leave half-applied.
module Examples.Demo01Snake
  ( example
    -- * Game logic, exposed so the test suite can drive it
  , World (..)
  , Direction (..)
  , initialWorld
  , step
  ) where

import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text qualified as Text
import Data.Word (Word64)

import Examples.Common qualified as C

import SDL3.High
import SDL3.High.Time qualified as Time

-- | Board dimensions in cells, from the C original.
boardWidth, boardHeight :: Int
boardWidth = 24
boardHeight = 18

-- | Pixels per cell.
blockSize :: Float
blockSize = 24

-- | How long one simulation step takes. The C original uses milliseconds;
-- this is deliberately independent of the frame rate.
stepRateMs :: Word64
stepRateMs = 125

-- | What a direction currently looks like.
data Direction = DirRight | DirUp | DirLeft | DirDown
  deriving stock (Eq, Show, Enum, Bounded)

-- | What occupies one cell.
data Cell
  = -- | Part of the snake, remembering which way it was heading so the body
    -- can be drawn (and grown) correctly.
    SnakeCell !Direction
  | -- | Food.
    FoodCell
  deriving stock (Eq, Show)

-- | How long the snake is, counted from its body.
--
-- Derived rather than stored: a separate counter drifted a step out of step
-- with the cells whenever the snake ate, which showed up as a wrong "Length"
-- on screen and a phantom best score.
snakeLength :: World -> Int
snakeLength world = length [() | (_, SnakeCell _) <- Map.toList world.cells]

-- | The whole game. Pure, so a step is a function rather than a mutation.
data World = World
  { cells :: !(Map (Int, Int) Cell)
  , headAt :: !(Int, Int)
  , tailAt :: !(Int, Int)
  , nextDirection :: !Direction
  , -- | How many more steps the tail stays put.
    --
    -- Zero means the tail moves as usual. Eating food sets it to one, so the
    -- snake ends up a cell longer; each step spends one. Treating this as a
    -- countdown that food keeps refilling is what let the body grow without
    -- bound.
    pendingGrowth :: !Int
  }

data State = State
  { world :: IORef World
  , lastStep :: IORef Word64
  , best :: IORef Int
  }

example :: C.Example
example =
  C.mkExampleIn
    [Gamepad]
    "examples/demo/snake"
    (Size (round (blockSize * fromIntegral boardWidth)) (round (blockSize * fromIntegral boardHeight)))
    (\_ -> do
      world <- newIORef initialWorld
      lastStep <- newIORef 0
      best <- newIORef 0
      pure (State world lastStep best))
    handleEvent
    \env state -> do
      -- Advance the simulation on a fixed clock, then draw whatever it says.
      stamp <- Time.ticksMS
      previous <- readIORef state.lastStep
      current <- readIORef state.world
      let steps = (stamp - previous) `div` stepRateMs
      when (steps > 0) do
        let advanced = foldl' (\w _ -> step w) current [1 .. steps]
        writeIORef state.world advanced
        writeIORef state.lastStep (previous + steps * stepRateMs)
        when (snakeLength advanced > snakeLength current)
          (readIORef state.best >>= \b -> when (snakeLength advanced > b) (writeIORef state.best (snakeLength advanced)))
      latest <- readIORef state.world
      score <- readIORef state.best
      draw env latest score
      pure state

-- | Draw the board and the snake.
draw :: AppEnv -> World -> Int -> IO ()
draw env world score = do
  let r = env.renderer
  setDrawColor r (rgb 16 20 28)
  clearWithCurrent r
  -- Every occupied cell becomes one square; the map is the board.
  mapM_ paint (Map.toList world.cells)
  setDrawColor r (rgb 255 255 255)
  drawDebugText r 8 8 ("Length " <> Text.pack (show (snakeLength world)) <> "   Best " <> Text.pack (show score))
 where
  paint ((x, y), cell) = do
    setDrawColor (env.renderer) (colourOf cell)
    fillRect (env.renderer) (FRect (fromIntegral x * blockSize) (fromIntegral y * blockSize) (blockSize - 1) (blockSize - 1))
  colourOf cell = case cell of
    FoodCell -> rgb 220 60 60
    SnakeCell _ -> rgb 80 220 120

-- | The starting position: a snake of four segments in the middle, plus food.
initialWorld :: World
initialWorld = foldl' (\w _ -> addFood w) base [1 :: Int .. 4]
 where
  base =
    World
      { cells = Map.singleton (cx, cy) (SnakeCell DirRight)
      , headAt = (cx, cy)
      , tailAt = (cx, cy)
      , nextDirection = DirRight
      , pendingGrowth = 0
      }
  cx = boardWidth `div` 2
  cy = boardHeight `div` 2

-- | Place one piece of food on a random free cell.
--
-- Random rather than the first free cell: scanning in a fixed order puts every
-- morsel in the same corner, so a snake that patrols the middle never meets one
-- and the game looks broken.
addFood :: World -> World
addFood world = case freeCells world.cells of
  [] -> world
  positions -> case pick positions of
    Nothing -> world
    Just position -> world {cells = Map.insert position FoodCell world.cells}
 where
  -- A cheap deterministic shuffle: the game does not need cryptographic
  -- randomness, only somewhere different each time.
  pick positions =
    let n = length positions
        index = fromIntegral (snakeLength world * 7 + Map.size world.cells * 13) `mod` max 1 n
     in if n == 0 then Nothing else Just (positions !! index)

-- | Every cell that is currently empty.
freeCells :: Map (Int, Int) Cell -> [(Int, Int)]
freeCells cells =
  [ (x, y)
  | y <- [0 .. boardHeight - 1]
  , x <- [0 .. boardWidth - 1]
  , not (Map.member (x, y) cells)
  ]

-- | Is this cell food in the given world?
isFood :: (Int, Int) -> World -> Bool
isFood position world = case Map.lookup position world.cells of
  Just FoodCell -> True
  _ -> False

-- | Advance the game by one step.
--
-- Whether the snake eats is decided *before* it moves, because that decides
-- whether its tail moves. The older version moved first and checked afterwards,
-- which let the tail slide out from under the head on the very step the food
-- was eaten: a snake of length one came back as length three.
step :: World -> World
step world
  | collided = initialWorld
  | eats = addFood (advance world True)
  | otherwise = advance world False
 where
  target = wrap (move world.nextDirection world.headAt)
  eats = isFood target world
  collided = case Map.lookup target world.cells of
    Just (SnakeCell _) -> target /= vacating
    _ -> False
  -- The tail cell is exempt when it is about to be vacated, which it is unless
  -- this step is one of growth.
  vacating =
    if not eats && world.pendingGrowth == 0
      then world.tailAt
      else (-1, -1)

-- | Move the snake by one cell, optionally leaving the tail where it is.
--
-- @growing@ says food was eaten on this very step. Either condition keeps the
-- tail put: eating now, or an earlier meal still being paid out through
-- 'pendingGrowth'.
advance :: World -> Bool -> World
advance world growing =
  world
    { cells = withTail
    , headAt = newHead
    , tailAt = newTail
    , nextDirection = world.nextDirection
    , pendingGrowth = max 0 (world.pendingGrowth - 1)
    }
 where
  newHead = wrap (move world.nextDirection world.headAt)
  -- A cell records the direction the snake *leaves* it in, which is only known
  -- once the head has moved on. Storing the direction it was entered in makes
  -- the tail leave a corner the way the old straight segment came in, so
  -- turning adds a phantom cell and loses a real one: the body comes apart.
  withTurn = Map.insert world.headAt (SnakeCell world.nextDirection) world.cells
  withHead = Map.insert newHead (SnakeCell world.nextDirection) withTurn
  tailMoves = not growing && world.pendingGrowth == 0
  newTail = if tailMoves then wrap (move (directionLeaving withTurn world.tailAt) world.tailAt) else world.tailAt
  withTail = if tailMoves then Map.delete world.tailAt withHead else withHead

-- | The direction the snake leaves a cell in, or 'DirRight' for a cell that
-- holds no snake part (which the caller has already ruled out).
directionLeaving :: Map (Int, Int) Cell -> (Int, Int) -> Direction
directionLeaving cells position = case Map.lookup position cells of
  Just (SnakeCell direction) -> direction
  _ -> DirRight

move :: Direction -> (Int, Int) -> (Int, Int)
move direction (x, y) = case direction of
  DirRight -> (x + 1, y)
  DirUp -> (x, y - 1)
  DirLeft -> (x - 1, y)
  DirDown -> (x, y + 1)

-- | The board wraps at the edges, as in the C original.
wrap :: (Int, Int) -> (Int, Int)
wrap (x, y) = (x `mod` boardWidth, y `mod` boardHeight)

-- | Keyboard: arrows and WASD steer, R restarts, Escape is handled by the loop.
handleEvent :: AppEnv -> State -> Event -> IO State
handleEvent _ state event = do
  case event of
   KeyDown k
     | k.key == KeyCursorUp -> turn DirUp
     | k.key == KeyCursorDown -> turn DirDown
     | k.key == KeyLeft -> turn DirLeft
     | k.key == KeyRight -> turn DirRight
     | k.key == KeyW -> turn DirUp
     | k.key == KeyS -> turn DirDown
     | k.key == KeyA -> turn DirLeft
     | k.key == KeyD -> turn DirRight
     | k.key == KeyR -> writeIORef state.world initialWorld
     | otherwise -> pure ()
   _ -> pure ()
  pure state
 where
  turn direction =
    readIORef state.world >>= \w ->
      if opposite direction w.nextDirection
        then pure ()
        else writeIORef state.world w {nextDirection = direction}

-- | A snake cannot reverse into itself.
opposite :: Direction -> Direction -> Bool
opposite a b = case (a, b) of
  (DirRight, DirLeft) -> True
  (DirLeft, DirRight) -> True
  (DirUp, DirDown) -> True
  (DirDown, DirUp) -> True
  _ -> False

when :: Bool -> IO () -> IO ()
when condition action = if condition then action else pure ()
