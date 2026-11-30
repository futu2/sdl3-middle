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
module Examples.Demo01Snake (example) where

import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.List (foldl')
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text qualified as Text
import Data.Word (Word64)

import Examples.Common qualified as C
import Examples.Common (AppEnv (..))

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

-- | The whole game. Pure, so a step is a function rather than a mutation.
data World = World
  { cells :: !(Map (Int, Int) Cell)
  , headAt :: !(Int, Int)
  , tailAt :: !(Int, Int)
  , nextDirection :: !Direction
  , -- | Steps to wait before the tail moves; grows when food is eaten.
    tailHold :: !Int
  , occupied :: !Int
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
        when (advanced.occupied > current.occupied)
          (readIORef state.best >>= \b -> when (advanced.occupied > b) (writeIORef state.best advanced.occupied))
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
  drawDebugText r 8 8 ("Length " <> Text.pack (show world.occupied) <> "   Best " <> Text.pack (show score))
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
      , tailHold = 4
      , occupied = 1
      }
  cx = boardWidth `div` 2
  cy = boardHeight `div` 2

-- | Place one piece of food somewhere free.
addFood :: World -> World
addFood world = case firstFree world.cells of
  Nothing -> world
  Just position -> world {cells = Map.insert position FoodCell world.cells, occupied = world.occupied + 1}

-- | The first free cell, scanning in a fixed order so a restart is
-- reproducible.
firstFree :: Map (Int, Int) Cell -> Maybe (Int, Int)
firstFree cells = go [(x, y) | y <- [0 .. boardHeight - 1], x <- [0 .. boardWidth - 1]]
 where
  go [] = Nothing
  go (p : rest) = if Map.member p cells then go rest else Just p

-- | Advance the game by one step.
step :: World -> World
step world
  | collided = initialWorld
  | ateFood = grow moved
  | otherwise = moved
 where
  moved = advance world
  collided = case Map.lookup moved.headAt moved.cells of
    Just (SnakeCell _) -> True
    _ -> False
  ateFood = moved.occupied > world.occupied
  grow w = addFood w {tailHold = w.tailHold + 1}

-- | Move both ends of the snake by one cell.
advance :: World -> World
advance world =
  world
    { cells = withHead
    , headAt = newHead
    , tailAt = newTail
    , nextDirection = world.nextDirection
    , tailHold = max 1 (world.tailHold - 1)
    , occupied = world.occupied
    }
 where
  newHead = wrap (move world.nextDirection world.headAt)
  withHead = Map.insert world.headAt (SnakeCell world.nextDirection) (Map.insert newHead (SnakeCell world.nextDirection) world.cells)
  -- The tail only moves once its hold expires.
  newTail = if world.tailHold <= 1 then wrap (move (tailDirection world) world.tailAt) else world.tailAt

tailDirection :: World -> Direction
tailDirection world = case Map.lookup world.tailAt world.cells of
  Just (SnakeCell d) -> d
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
