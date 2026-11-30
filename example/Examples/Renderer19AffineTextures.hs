-- | Port of @examples/renderer/19-affine-textures@ from SDL3.
--
-- Rotates a cube in 3D and projects each visible face onto the screen with an
-- affine texture mapping. 'drawTextureAffine' only needs to know where three
-- corners land, which is exactly what the projection produces.
module Examples.Renderer19AffineTextures (example) where

import Data.Bits (complement, testBit, xor, (.&.), (.|.))

import Examples.Common qualified as C
import Examples.Common (Env (..), checkerTexture)

import SDL3.High
import SDL3.High.Time qualified as Time

windowWidth, windowHeight :: Float
windowWidth = 640
windowHeight = 480

example :: C.Example
example =
  C.mkExample
    "examples/renderer/affine-textures"
    (Size 640 480)
    (\env -> checkerTexture (envRenderer env) 128 128)
    (\_ _ _ -> pure ())
    \env texture -> do
      ms <- Time.ticksMS
      let radians = fromIntegral (ms `mod` 2000) / 2000 * 2 * pi :: Float
          r = envRenderer env
          mat = rotationMatrix radians
          projected = project mat
      setDrawColor r (rgb 0x42 0x87 0xf5)
      clearWithCurrent r
      mapM_ (drawFace r texture mat projected) [1 .. 6]

-- | The nine entries of the cube's rotation matrix, row-major.
rotationMatrix :: Float -> [Float]
rotationMatrix radians =
  [ m0, m1, m2
  , m3, m4, m5
  , m6, m7, m8
  ]
 where
  cosR = cos radians
  sinR = sin radians
  (k0, k1, k2) = (3 / sqrt 50, 4 / sqrt 50, 5 / sqrt 50)
  c1 = 1 - cosR
  m0 = cosR + c1 * k0 * k0
  m1 = -sinR * k2 + c1 * k0 * k1
  m2 = sinR * k1 + c1 * k0 * k2
  m3 = sinR * k2 + c1 * k0 * k1
  m4 = cosR + c1 * k1 * k1
  m5 = -sinR * k0 + c1 * k1 * k2
  m6 = -sinR * k1 + c1 * k0 * k2
  m7 = sinR * k0 + c1 * k1 * k2
  m8 = cosR + c1 * k2 * k2

-- | Project the cube's eight corners into screen space.
project :: [Float] -> [FPoint]
project mat = [FPoint (x0 + px * cx i) (y0 + px * cy i) | i <- [0 .. 7]]
 where
  x0 = 0.5 * windowWidth
  y0 = 0.5 * windowHeight
  px = min windowWidth windowHeight / sqrt 3
  (m0, m1, m2, m3, m4, m5) = case mat of
    (a : b : c : d : e : f : _) -> (a, b, c, d, e, f)
    _ -> (1, 0, 0, 0, 1, 0)
  corners =
    [ ( if testBit i 0 then -0.5 else 0.5
      , if testBit i 1 then -0.5 else 0.5
      , if testBit i 2 then -0.5 else 0.5
      )
    | i <- [0 .. 7 :: Int]
    ]
  cx i = let (x, y, z) = corners !! i in m0 * x + m1 * y + m2 * z
  cy i = let (x, y, z) = corners !! i in m3 * x + m4 * y + m5 * z

-- | Draw one cube face unless it faces away from the camera.
drawFace :: Renderer -> Texture -> [Float] -> [FPoint] -> Int -> IO ()
drawFace r texture mat projected i =
  case faceCorners i of
    Nothing -> pure ()
    Just (o, right, down) ->
      drawTextureAffine r texture Nothing (projected !! o) (projected !! right) (projected !! down)
 where
  -- The C original derives a face's three corners from its index with bit
  -- arithmetic, and culls back faces by the sign of one matrix entry.
  faceCorners n =
    let dir = 3 .&. (if n .&. 4 /= 0 then complement n else n)
        oddFace = n .&. 1 /= 0
        originBit = 1 `shiftL` ((dir - 1) `mod` 3)
        rightBit = (1 `shiftL` ((dir + if oddFace then 1 else 0) `mod` 3)) .|. originBit
        downBit = (1 `shiftL` ((dir + if oddFace then 0 else 1) `mod` 3)) .|. originBit
        sign = if oddFace then 1 else -1
     in if sign * (mat !! (5 + dir)) > 0
          then Nothing
          else
            let fix k = if oddFace then k else k `xor` 7
             in Just (fix originBit, fix rightBit, fix downBit)
  shiftL x n = x `div` (2 ^ n)

