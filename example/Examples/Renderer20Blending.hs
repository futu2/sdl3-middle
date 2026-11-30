-- | Port of @examples/renderer/20-blending@ from SDL3.
--
-- Six panels draw the same three overlapping rectangles, each with a
-- different blend mode. Press Up and Down to raise or lower their alpha.
module Examples.Renderer20Blending (example) where


import Data.Text qualified as Data.Text
import Data.Word (Word8, Word32)
import Foreign.Marshal.Alloc (mallocBytes)
import Foreign.Ptr (Ptr)
import Foreign.Storable (pokeElemOff)

import Examples.Common qualified as C
import Examples.Common (Env (..))

import SDL3.High

rows, cols :: Int
rows = 2
cols = 3

gridSize, panelSize, rectSize :: Float
gridSize = (640 - 1) / 18
panelSize = gridSize * 4
rectSize = 50

rowOffset, colOffset :: Float
rowOffset = (480 - fromIntegral rows * panelSize) / 4
colOffset = gridSize * fromIntegral cols

redOffset, greenOffset, blueOffset :: Float
redOffset = gridSize
greenOffset = rectSize / 3 + gridSize
blueOffset = rectSize * 2 / 3 + gridSize

-- | The blend modes the panels cycle through, and their labels.
blendModes :: [(BlendMode, String)]
blendModes =
  [ (BlendNone, "NONE")
  , (BlendAlpha, "BLEND")
  , (BlendAdd, "ADD")
  , (BlendMultiply, "MUL")
  , (BlendAlpha, "SCREEN")
  , (BlendAlpha, "CUSTOM")
  ]

data State = State
  { stateRed :: !Texture
  , stateGreen :: !Texture
  , stateBlue :: !Texture
  , stateAlpha :: !Word8
  }

example :: C.Example
example =
  C.mkExampleWith
    "examples/renderer/blending"
    (Size 640 480)
    (\env -> do
      r <- solidTexture (envRenderer env) 0xFF0000
      g <- solidTexture (envRenderer env) 0x00FF00
      b <- solidTexture (envRenderer env) 0x0000FF
      pure (State r g b 255))
    (\_ st event -> press st event)
    \env st -> do
      let r = envRenderer env
          alpha = stateAlpha st
      setDrawColor r (rgb 0 0 0)
      clearWithCurrent r
      -- Checkered backing for each panel, then its label.
      mapM_ (drawBackdrop r) panels
      mapM_ (labelPanel r) (zip [0 ..] (map snd blendModes))
      setDrawColor r (rgb 255 255 255)
      drawDebugText r 232 450 "UP/DOWN: CHANGE ALPHA"
      drawDebugText r 280 460 (textOf ("ALPHA: " <> show alpha))

      setTextureAlphaMod (stateRed st) (fromIntegral alpha / 255)
      setTextureAlphaMod (stateGreen st) (fromIntegral alpha / 255)
      setTextureAlphaMod (stateBlue st) (fromIntegral alpha / 255)

      mapM_ (drawPanel r st) (zip blendModes panels)
      pure st
 where
  -- The C version stores alpha in a static and mutates it in the event
  -- callback; the runner hands the event here before the frame is drawn.
  press st event = case event of
    KeyDown k
      | isKey k ScancodeUp -> pure (bump 8 st)
      | isKey k ScancodeDown -> pure (bump (-8) st)
    _ -> pure st
  bump delta st =
    let current = fromIntegral (stateAlpha st) :: Int
        next = max 0 (min 255 (current + delta))
     in st {stateAlpha = fromIntegral next}

-- | A solid-colour texture the size of the rectangles.
solidTexture :: Renderer -> Word32 -> IO Texture
solidTexture renderer argb = do
  let side = round rectSize
  tex <- createTexture renderer rgba8888 TextureStatic (Size (fromIntegral side) (fromIntegral side))
  pixels <- mallocBytes (side * side * 4)
  mapM_ (\i -> pokeElemOff (pixels :: Ptr Word32) i (argb * 256 + 0xFF)) [0 .. side * side - 1 :: Int]
  updateTexture tex (Rect 0 0 (fromIntegral side) (fromIntegral side)) pixels (side * 4)
  pure tex

-- | The panel rectangles, left to right, top to bottom.
panels :: [FRect]
panels =
  [ FRect (colOffset + fromIntegral c * panelSize) (rowOffset + fromIntegral rw * panelSize) panelSize panelSize
  | rw <- [0 .. rows - 1]
  , c <- [0 .. cols - 1]
  ]

panelX :: FRect -> Float
panelX (FRect x _ _ _) = x

panelY :: FRect -> Float
panelY (FRect _ y _ _) = y

-- | Draw a blend mode's name above its panel.
labelPanel :: Renderer -> (Int, String) -> IO ()
labelPanel r (i, name) = do
  let panel = panels !! i
  setDrawColor r (rgb 255 255 255)
  drawDebugText r (panelX panel) (panelY panel - 15) (textOf name)

-- | Draw the two-tone grid a panel sits on.
drawBackdrop :: Renderer -> FRect -> IO ()
drawBackdrop r (FRect px py _ _) =
  mapM_ tile [(x, y) | x <- [0 .. 3 :: Int], y <- [0 .. 3]]
 where
  tile (cx, cy) = do
    let dark = (cx + cy) `mod` 2 == 0
    setDrawColor r (if dark then rgb 70 70 70 else rgb 110 110 110)
    fillRect r (FRect (px + fromIntegral cx * gridSize) (py + fromIntegral cy * gridSize) gridSize gridSize)

-- | Draw the three translucent rectangles for one panel.
drawPanel :: Renderer -> State -> ((BlendMode, String), FRect) -> IO ()
drawPanel r st ((mode, _), FRect px py _ _) = do
  setTextureBlendMode (stateRed st) mode
  setTextureBlendMode (stateGreen st) mode
  setTextureBlendMode (stateBlue st) mode
  drawTextureAt r (stateRed st) (FRect (px + redOffset) (py + redOffset) rectSize rectSize)
  drawTextureAt r (stateGreen st) (FRect (px + greenOffset) (py + greenOffset) rectSize rectSize)
  drawTextureAt r (stateBlue st) (FRect (px + blueOffset) (py + blueOffset) rectSize rectSize)

textOf :: String -> Data.Text.Text
textOf = Data.Text.pack
