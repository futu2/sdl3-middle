-- | The game, as data and pure functions, with no SDL in sight.
--
-- Keeping the rules here means they can be driven from a test or a plain
-- @ghci@ session: no window, no clock, no IO. The example module below adds
-- only the handful of lines that read the clock and paint the board.
module SDL3.Demo.Snake
  ( -- * Types
    World (..)
  , Direction (..)
  , Cell (..)
  , Game (..)

    -- * Geometry
  , boardWidth
  , boardHeight
  , wrap

    -- * Starting and advancing
  , initialGame
  , initialWorld
  , advanceGame
  , step
  , turn
  , reset

    -- * Queries
  , nextDirectionOf
  , headAtOf
  , tailAtOf
  , bestOf
  , worldOf
  , elapsedMsOf
  , snakeLength
  , foodCells
  , cellAt
  ) where

import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Word (Word64)

-- | Board dimensions in cells, from the C original.
boardWidth, boardHeight :: Int
boardWidth = 24
boardHeight = 18

-- | How long one simulation step takes.
stepRateMs :: Word64
stepRateMs = 125

-- | Which way a segment points.
data Direction = DirRight | DirUp | DirLeft | DirDown
  deriving stock (Eq, Show, Enum, Bounded)

-- | What occupies one cell.
data Cell
  = -- | Part of the snake, remembering the direction it is left in so the body
    -- can be followed from the tail.
    SnakeCell !Direction
  | -- | Food.
    FoodCell
  deriving stock (Eq, Show)

-- | The snake and the board.
data World = World
  { cells :: !(Map (Int, Int) Cell)
  , headAt :: !(Int, Int)
  , tailAt :: !(Int, Int)
  , nextDirection :: !Direction
  , -- | How many more steps the tail stays put. Zero means it moves as usual.
    pendingGrowth :: !Int
  }
  deriving stock (Eq, Show)

-- | The whole game: the board, the clock and the best score so far.
data Game = Game
  { world :: !World
  , -- | How far the clock has been wound forward, in milliseconds. Keeping it
    -- here rather than in an 'IORef' means the whole game is a value.
    elapsedMs :: !Word64
  , best :: !Int
  }
  deriving stock (Eq, Show)

-- | The snake's length, counted from its body.
snakeLength :: World -> Int
snakeLength world = Map.size (Map.filter isSnake world.cells)
 where
  isSnake = \case
    SnakeCell _ -> True
    FoodCell -> False

-- | Where the food is.
foodCells :: World -> [(Int, Int)]
foodCells world = [position | (position, FoodCell) <- Map.toList world.cells]

-- | What is at a cell, if anything.
cellAt :: (Int, Int) -> World -> Maybe Cell
cellAt position world = Map.lookup position world.cells

-- | Wrap a position around the board edges, as the C original does.
wrap :: (Int, Int) -> (Int, Int)
wrap (x, y) = (x `mod` boardWidth, y `mod` boardHeight)

-- | The starting game: a one-cell snake in the middle, four pieces of food, and
-- a clock anchored at the given time.
--
-- The anchor matters. Starting from zero means the first frame sees a clock
-- reading tens of thousands of milliseconds and tries to step the snake that
-- many times, which looks like the game freezing and then losing instantly.
initialGame :: Word64 -> Game
initialGame startMs =
  Game
    { world = initialWorld
    , elapsedMs = startMs
    , best = 0
    }

initialWorld :: World
initialWorld = foldl (\w _ -> addFood w) base [1 :: Int .. 4]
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

-- | Start over, keeping the best score.
reset :: Word64 -> Game -> Game
reset startMs game = (initialGame startMs) {best = game.best}

-- | Point the snake somewhere else, ignoring a request to reverse into itself.
turn :: Direction -> Game -> Game
turn direction game =
  game
    { world =
        game.world
          { nextDirection =
              if opposite direction game.world.nextDirection
                then game.world.nextDirection
                else direction
          }
    }

-- | A snake cannot reverse into itself.
opposite :: Direction -> Direction -> Bool
opposite a b = case (a, b) of
  (DirRight, DirLeft) -> True
  (DirLeft, DirRight) -> True
  (DirUp, DirDown) -> True
  (DirDown, DirUp) -> True
  _ -> False

-- | Wind the clock forward to @nowMs@, stepping the simulation however many
-- times that covers, and record a new best score if the snake has grown.
--
-- This is a pure function of the game and the clock, so a test can run a
-- thousand steps without a display.
advanceGame :: Word64 -> Game -> Game
advanceGame nowMs game
  | steps == 0 = game
  | otherwise =
      let stepped = foldl (\w _ -> step w) game.world [1 .. steps]
          grown = snakeLength stepped > snakeLength game.world
          bestSoFar = max game.best (snakeLength stepped)
       in game
            { world = stepped
            , -- Advance by whole steps and nothing else. The remainder stays in
              -- the difference between the clock and this mark, so it carries
              -- into the next frame instead of being thrown away.
              elapsedMs = game.elapsedMs + steps * stepRateMs
            , best = if grown then bestSoFar else game.best
            }
 where
  -- Guard against a clock that runs backwards without also swallowing real
  -- elapsed time: clamp the reading up to the mark, never the mark up to the
  -- reading.
  reading = max nowMs game.elapsedMs
  steps = (reading - game.elapsedMs) `div` stepRateMs

-- | Advance the snake by one cell, applying the rules.
--
-- Whether the snake eats is decided before it moves, because that decides
-- whether the tail moves. Moving first and checking afterwards lets the tail
-- slide out from under the head on the step food is taken.
step :: World -> World
step world
  | collided = initialWorld
  | eats = addFood (advance world True)
  | otherwise = advance world False
 where
  target = wrap (move world.nextDirection world.headAt)
  eats = isFood target world
  collided = case cellAt target world of
    Just (SnakeCell _) -> target /= vacating
    _ -> False
  -- The tail cell is exempt when it is about to be vacated, which it is unless
  -- this step is one of growth.
  vacating =
    if not eats && world.pendingGrowth == 0
      then world.tailAt
      else (-1, -1)

-- | Move the snake by one cell, optionally leaving the tail where it is.
advance :: World -> Bool -> World
advance world growing =
  world
    { cells = withTail
    , headAt = newHead
    , tailAt = newTail
    , pendingGrowth = max 0 (world.pendingGrowth - 1)
    }
 where
  newHead = wrap (move world.nextDirection world.headAt)
  -- A cell records the direction the snake leaves it in, which is only known
  -- once the head has moved on. Recording the direction it was entered in makes
  -- the tail leave a corner the way the old straight segment came in, so
  -- turning adds a phantom cell and loses a real one.
  withTurn = Map.insert world.headAt (SnakeCell world.nextDirection) world.cells
  withHead = Map.insert newHead (SnakeCell world.nextDirection) withTurn
  tailMoves = not growing && world.pendingGrowth == 0
  newTail =
    if tailMoves
      then wrap (move (directionLeaving withTurn world.tailAt) world.tailAt)
      else world.tailAt
  withTail = if tailMoves then Map.delete world.tailAt withHead else withHead

-- | The direction the snake leaves a cell in.
directionLeaving :: Map (Int, Int) Cell -> (Int, Int) -> Direction
directionLeaving cells position = case Map.lookup position cells of
  Just (SnakeCell direction) -> direction
  _ -> DirRight

-- | One cell along a direction.
move :: Direction -> (Int, Int) -> (Int, Int)
move direction (x, y) = case direction of
  DirRight -> (x + 1, y)
  DirUp -> (x, y - 1)
  DirLeft -> (x - 1, y)
  DirDown -> (x, y + 1)

-- | Is this cell food?
isFood :: (Int, Int) -> World -> Bool
isFood position world = cellAt position world == Just FoodCell

-- | Drop one piece of food on a free cell.
--
-- A different cell each time rather than the first free one: a fixed scan piles
-- every morsel in the same corner, where a snake patrolling the middle never
-- meets one.
addFood :: World -> World
addFood world = case freeCells world of
  [] -> world
  positions ->
    let n = length positions
        -- Cheap but varied: derived from the board so successive pieces differ
        -- without needing a generator threaded through the game.
        index = fromIntegral (snakeLength world * 7 + Map.size world.cells * 13) `mod` max 1 n
     in world {cells = Map.insert (positions !! index) FoodCell world.cells}

-- | Every cell that is empty.
freeCells :: World -> [(Int, Int)]
freeCells world =
  [ (x, y)
  | y <- [0 .. boardHeight - 1]
  , x <- [0 .. boardWidth - 1]
  , not (Map.member (x, y) world.cells)
  ]

-- | The direction the snake will move in next.
--
-- An accessor rather than a record selector: 'NoFieldSelectors' is on for this
-- package, so the field is not a top-level function on its own.
nextDirectionOf :: World -> Direction
nextDirectionOf world = world.nextDirection

-- | Where the head is.
--
-- 'NoFieldSelectors' is on for this package, so each field needs an explicit
-- accessor to be usable from another module.
headAtOf :: World -> (Int, Int)
headAtOf world = world.headAt

-- | Where the tail is.
tailAtOf :: World -> (Int, Int)
tailAtOf world = world.tailAt

-- | The best score so far.
bestOf :: Game -> Int
bestOf game = game.best

-- | The board inside a game.
worldOf :: Game -> World
worldOf game = game.world

-- | The clock mark, for diagnostics.
elapsedMsOf :: Game -> Word64
elapsedMsOf game = game.elapsedMs
