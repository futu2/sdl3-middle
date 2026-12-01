-- | Port of SDL's blending example, including the custom screen blend and
-- the renderer's unsupported-mode warning. Up/Down changes texture alpha.
module Examples.Renderer20Blending (example) where

import Control.Monad (forM_, unless)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Word (Word8)

import Examples.Common qualified as C
import SDL3.Middle
import SDL3.Sys.Blendmode qualified as SDL
import SDL3.Sys.Render qualified as SDL.Render

squareSize, gridSize, panelSize, rowOffset, colOffset :: Float
squareSize = 50
gridSize = 639 / 18
panelSize = gridSize * 4
rowOffset = (480 - 2 * panelSize) / 4
colOffset = gridSize * 3

panels :: [FRect]
panels =
  [ FRect (col * panelSize + col * colOffset) (row * panelSize + (row + 1) * rowOffset) panelSize panelSize
  | row <- [0, 1], col <- [0, 1, 2]
  ]

blendModes :: SDL.SDL_BlendMode -> [(SDL.SDL_BlendMode, Text)]
blendModes screen =
  [ (SDL.SDL_BLENDMODE_NONE, "NONE"), (SDL.SDL_BLENDMODE_BLEND, "BLEND")
  , (SDL.SDL_BLENDMODE_ADD, "ADD"), (SDL.SDL_BLENDMODE_MOD, "MOD")
  , (SDL.SDL_BLENDMODE_MUL, "MUL"), (screen, "SCREEN \"CUSTOM\"")
  ]

example :: C.Example
example = C.mkExampleWith "examples/renderer/blending" (Size 640 480)
  (\env -> do
    screen <- SDL.composeCustomBlendModeSafe
      SDL.SDL_BLENDFACTOR_ONE_MINUS_DST_COLOR SDL.SDL_BLENDFACTOR_ONE SDL.SDL_BLENDOPERATION_ADD
      SDL.SDL_BLENDFACTOR_ZERO SDL.SDL_BLENDFACTOR_ONE SDL.SDL_BLENDOPERATION_ADD
    textures <- withSurface (Size 50 50) rgba8888 \surface ->
      traverse (\color -> fillSurface surface color >> createTextureFromSurface env.renderer (surfaceHandle surface))
        [rgb 255 0 0, rgb 0 255 0, rgb 0 0 255]
    pure (textures, blendModes screen, 255 :: Word8))
  (\_ state@(textures, modes, alpha) event -> pure case event of
    KeyDown k | isKey k KeyCursorUp && alpha <= 247 -> (textures, modes, alpha + 8)
    KeyDown k | isKey k KeyCursorDown && alpha >= 8 -> (textures, modes, alpha - 8)
    _ -> state)
  \env state@(textures, modes, alpha) -> do
    let renderer = env.renderer
    clear renderer black
    forM_ (zip panels modes) \(panel, (_, name)) -> do
      backdrop renderer panel
      setDrawColor renderer white
      drawDebugText renderer panel.x (panel.y - 15) name
    mapM_ (drawRect renderer) panels
    drawDebugText renderer 232 450 "UP/DOWN: CHANGE ALPHA"
    drawDebugText renderer 280 460 ("ALPHA: " <> Text.pack (show alpha))
    forM_ textures \texture -> setTextureAlphaMod texture (fromIntegral alpha / 255)
    forM_ (zip panels modes) \(panel, (mode, _)) -> do
      supported <- traverse (\texture -> SDL.Render.setTextureBlendModeSafe (textureHandle texture) mode) textures
      forM_ (zip textures [gridSize, squareSize / 3 + gridSize, squareSize * 2 / 3 + gridSize]) \(texture, offset) ->
        drawTextureAt renderer texture (FRect (panel.x + offset) (panel.y + offset) squareSize squareSize)
      -- SDL can choose the nearest supported mode even when this call fails.
      unless (case supported of { first : _ -> first; [] -> False }) do
        let warning = FRect (panel.x + (panel.w - 104) / 2) (panel.y + panel.h - 8) 104 8
        setDrawColor renderer black
        fillRect renderer warning
        setDrawColor renderer white
        drawDebugText renderer warning.x warning.y "[UNSUPPORTED]"
    pure state

backdrop :: Renderer -> FRect -> IO ()
backdrop renderer panel =
  forM_ (takeWhile (< panel.y + panelSize) (iterate (+ gridSize) panel.y)) \y ->
    forM_ (takeWhile (< panel.x + panelSize) (iterate (+ gridSize) panel.x)) \x -> do
      let shade = if odd (truncate (x / gridSize + y / gridSize) :: Int) then 70 else 110
      setDrawColor renderer (rgb shade shade shade)
      fillRect renderer (FRect x y gridSize gridSize)
