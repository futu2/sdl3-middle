-- | Port of @examples/demo/02-woodeneye-008@ from SDL3.
--
-- A first-person wireframe shooter at 16x the map scale. Everything is lines:
-- a box to walk around in, a horizon, and a crosshair.
--
-- The C original supports four players in a split screen, each with its own
-- keyboard and mouse. This port keeps one player, because the interesting part
-- is the 3D projection rather than the input plumbing: a yaw/pitch pair, a
-- 3x3 rotation matrix, a perspective divide, and a near-plane clip.
--
-- The C original also uses integer angles in binary radians; this port uses
-- ordinary radians and 'Double'. The arithmetic is the same, and the intent is
-- easier to read.
module Examples.Demo02Woodeneye (example) where

import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Text qualified as Text
import Data.Word (Word64)

import Examples.Common qualified as C
import Examples.Common (Env (..))

import SDL3.High
import SDL3.High.Time qualified as Time

-- | The play area is a box scaled by this much.
mapScale :: Double
mapScale = 16

-- | How fast the player accelerates and how quickly it slows.
acceleration, damping :: Double
acceleration = 24
damping = 0.86

-- | One line in 3D space.
data Edge = Edge
  { from :: !(Double, Double, Double)
  , to :: !(Double, Double, Double)
  , colour :: !Color
  }

-- | The world the player walks around in.
worldEdges :: [Edge]
worldEdges = box <> cross
 where
  s = mapScale
  corner x y z = (x * s, y * s, z * s)
  -- The twelve edges of a cube.
  box =
    [ Edge (corner x1 y1 z1) (corner x2 y2 z2) (rgb 80 200 255)
    | (x1, y1, z1, x2, y2, z2) <-
        [ (-1, -1, -1, 1, -1, -1)
        , (1, -1, -1, 1, -1, 1)
        , (1, -1, 1, -1, -1, 1)
        , (-1, -1, 1, -1, -1, -1)
        , (-1, 1, -1, 1, 1, -1)
        , (1, 1, -1, 1, 1, 1)
        , (1, 1, 1, -1, 1, 1)
        , (-1, 1, 1, -1, 1, -1)
        , (-1, -1, -1, -1, 1, -1)
        , (1, -1, -1, 1, 1, -1)
        , (1, -1, 1, 1, 1, 1)
        , (-1, -1, 1, -1, 1, 1)
        ]
    ]
  -- A cross on the floor, so movement is visible.
  cross =
    [ Edge (corner (-1) (-1) 0) (corner 1 (-1) 0) (rgb 60 120 80)
    , Edge (corner 1 (-1) 0) (corner 1 1 0) (rgb 60 120 80)
    , Edge (corner 1 1 0) (corner (-1) 1 0) (rgb 60 120 80)
    , Edge (corner (-1) 1 0) (corner (-1) (-1) 0) (rgb 60 120 80)
    ]

-- | The player: where they are, how fast, and which way they look.
data Player = Player
  { position :: !(Double, Double, Double)
  , velocity :: !(Double, Double, Double)
  , yaw :: !Double
  , pitch :: !Double
  , keys :: !Int
  }

data State = State
  { player :: IORef Player
  , lastFrame :: IORef Word64NS
  }

-- | Nanoseconds since the clock started.
type Word64NS = Word64

example :: C.Example
example =
  C.mkExample
    "examples/demo/woodeneye-008"
    (Size 640 480)
    (\_ -> do
      player <- newIORef (Player (0, -mapScale * 0.5, 0) (0, 0, 0) 0 0 0)
      lastFrame <- newIORef 0
      pure (State player lastFrame))
    handleEvent
    \env state -> do
      now <- Time.ticksNS
      previous <- readIORef state.lastFrame
      let dt = fromIntegral (now - previous) / 1e9 :: Double
      writeIORef state.lastFrame now
      -- Advance physics, then draw.
      current <- readIORef state.player
      let moved = integrate (min 0.05 dt) current
      writeIORef state.player moved
      size <- getOutputSize env.renderer
      drawWorld env.renderer size moved
-- | Move the player from one frame to the next.
integrate :: Double -> Player -> Player
integrate dt p =
  p
    { position = (px + vx * dt, py + vy * dt, pz + vz * dt)
    , velocity = (vx * damping, vy * damping, vz * damping)
    }
 where
  (px, py, pz) = p.position
  (vx0, vy0, vz0) = p.velocity
  -- Forward is -y in this coordinate system; strafing is x.
  forward = if p.keys `hasBit` 0 then acceleration else 0
  left = if p.keys `hasBit` 1 then acceleration else 0
  back = if p.keys `hasBit` 2 then acceleration else 0
  right = if p.keys `hasBit` 3 then acceleration else 0
  (sinYaw, cosYaw) = (sin p.yaw, cos p.yaw)
  thrust = forward - back
  strafe = right - left
  vx = vx0 + (cosYaw * strafe + sinYaw * thrust) * dt * acceleration
  vy = vy0 + (sinYaw * strafe - cosYaw * thrust) * dt * acceleration
  vz = vz0

hasBit :: Int -> Int -> Bool
hasBit value bit = (value `div` (2 ^ bit)) `mod` 2 == 1

setBit :: Int -> Int -> Bool -> Int
setBit value bit on =
  if on
    then value + (1 - (value `div` (2 ^ bit)) `mod` 2) * 2 ^ bit
    else value - ((value `div` (2 ^ bit)) `mod` 2) * 2 ^ bit

-- | Project the world for one player and draw it.
drawWorld :: Renderer -> Size -> Player -> IO ()
drawWorld r (Size w h) p = do
  setDrawColor r (rgb 0 0 0)
  clearWithCurrent r
  let wf = fromIntegral w :: Double
      hf = fromIntegral h :: Double
      halfW = wf / 2
      halfH = hf / 2
      -- A focal length based on the smaller dimension keeps the field of view
      -- consistent as the window changes shape.
      focal = min wf hf * 0.35
      (sinYaw, cosYaw) = (sin p.yaw, cos p.yaw)
      (sinPitch, cosPitch) = (sin p.pitch, cos p.pitch)
      -- Yaw about z, then pitch about x.
      rotate (x, y, z) =
        let x' = x * cosYaw + y * sinYaw
            y' = y * cosYaw - x * sinYaw
            z' = z
            y'' = y' * cosPitch - z' * sinPitch
            z'' = z' * cosPitch + y' * sinPitch
         in (x', y'', z'')
      project (x, y, z) =
        let (rx, ry, rz) = rotate (x - px, y - py, z - pz)
            depth = -rz
         in if depth <= 0.05
              then Nothing
              else Just (halfW + rx * focal / depth, halfH - ry * focal / depth)
      (px, py, pz) = p.position
  mapM_
    ( \(Edge a b tint) ->
        case (project a, project b) of
          (Just (x1, y1), Just (x2, y2)) -> do
            setDrawColor r tint
            drawLine r (realToFrac x1) (realToFrac y1) (realToFrac x2) (realToFrac y2)
          _ -> pure ()
    )
    worldEdges
  -- A fixed crosshair, since there is nothing to shoot at yet.
  setDrawColor r (rgb 255 255 255)
  drawLine r (realToFrac halfW - 8) (realToFrac halfH) (realToFrac halfW + 8) (realToFrac halfH)
  drawLine r (realToFrac halfW) (realToFrac halfH - 8) (realToFrac halfW) (realToFrac halfH + 8)
  drawDebugText r 8 8 "WASD to move, mouse to look"

-- | Keyboard and mouse.
handleEvent :: AppEnv -> State -> Event -> IO ()
handleEvent _ state event = case event of
  KeyDown k -> setKey k.key True
  KeyUp k -> setKey k.key False
  MouseMoved motion ->
    readIORef state.player >>= \p ->
      writeIORef state.player
        ( p
            { yaw = p.yaw + realToFrac (fpointXOf motion) * 0.002
            , pitch = max (-1.2) (min 1.2 (p.pitch + realToFrac (fpointYOf motion) * 0.002))
            }
        )
  _ -> pure ()
 where
  setKey k down =
    readIORef state.player >>= \p ->
      let bit
            | k == KeyW = Just 0
            | k == KeyA = Just 1
            | k == KeyS = Just 2
            | k == KeyD = Just 3
            | otherwise = Nothing
       in case bit of
            Nothing -> pure ()
            Just b -> writeIORef state.player p {keys = setBit p.keys b down}

-- The mouse delta fields, named here so the event stays readable.
fpointXOf :: MouseMotion -> Float
fpointXOf motion = motion.delta.x

fpointYOf :: MouseMotion -> Float
fpointYOf motion = motion.delta.y
