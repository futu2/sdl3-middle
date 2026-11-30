-- | The ported SDL3 examples, selectable from the command line.
--
-- Each module under @Examples.@ mirrors one program from SDL's own
-- @examples/@ directory. Run the @sdl3-examples@ executable with no argument
-- to list them, or pass the path SDL uses:
--
-- > sdl3-examples renderer/clear
module Examples
  ( Example (..)
  , examples
  , findExample
  ) where

import Data.List (find)
import Data.Text (Text)

import Examples.Common (Example (..))
import Examples.Asyncio01LoadBitmaps qualified as AsyncioLoadBitmaps
import Examples.CamInfo qualified as CamInfo
import Examples.Camera01ReadAndDraw qualified as CameraReadAndDraw
import Examples.Demo02Woodeneye qualified as DemoWoodeneye
import Examples.Demo03InfiniteMonkeys qualified as DemoMonkeys
import Examples.Demo04Bytepusher qualified as DemoBytepusher
import Examples.GpuInfo qualified as GpuInfo
import Examples.GpuTriangle qualified as GpuTriangle
import Examples.GpuTexture qualified as GpuTextureEx
import Examples.GpuCompute qualified as GpuComputeEx
import Examples.GpuUniform qualified as GpuUniformEx
import Examples.GpuDepth qualified as GpuDepthEx
import Examples.GpuOrbit qualified as GpuOrbitEx
import Examples.Demo01Snake qualified as DemoSnake
import Examples.Audio01SimplePlayback qualified as AudioSimplePlayback
import Examples.Audio02SimplePlaybackCallback qualified as AudioCallback
import Examples.Pen01DrawingLines qualified as PenDrawingLines
import Examples.Audio03LoadWav qualified as AudioLoadWav
import Examples.Audio04MultipleStreams qualified as AudioMultipleStreams
import Examples.Audio05PlanarData qualified as AudioPlanar
import Examples.Input01JoystickPolling qualified as JoystickPolling
import Examples.Input02JoystickEvents qualified as JoystickEvents
import Examples.Input03GamepadPolling qualified as GamepadPolling
import Examples.Input04GamepadEvents qualified as GamepadEvents
import Examples.Input05GamepadRumble qualified as GamepadRumble
import Examples.Misc01Power qualified as Power
import Examples.Misc02Clipboard qualified as Clipboard
import Examples.Misc03Locale qualified as Locale
import Examples.Misc04Dialog qualified as DialogExample
import Examples.Storage01User qualified as StorageUser
import Examples.Renderer01Clear qualified as Clear
import Examples.Renderer02Primitives qualified as Primitives
import Examples.Renderer03Lines qualified as Lines
import Examples.Renderer04Points qualified as Points
import Examples.Renderer05Rectangles qualified as Rectangles
import Examples.Renderer06Textures qualified as Textures
import Examples.Renderer07StreamingTextures qualified as Streaming
import Examples.Renderer08RotatingTextures qualified as Rotating
import Examples.Renderer09ScalingTextures qualified as Scaling
import Examples.Renderer10Geometry qualified as Geometry
import Examples.Renderer11ColorMods qualified as ColorMods
import Examples.Renderer14Viewport qualified as Viewport
import Examples.Renderer15ClipRect qualified as ClipRect
import Examples.Renderer17ReadPixels qualified as ReadPixels
import Examples.Renderer18DebugText qualified as DebugText
import Examples.Renderer19AffineTextures qualified as Affine
import Examples.Renderer20Blending qualified as Blending

-- | Every ported example, keyed by the path SDL uses for it.
examples :: [(Text, Example)]
examples =
  [ ("cam-info", CamInfo.example)
  , ("camera/read-and-draw", CameraReadAndDraw.example)
  , ("gpu-info", GpuInfo.example)
  , ("gpu-triangle", GpuTriangle.example)
  , ("gpu-texture", GpuTextureEx.example)
  , ("gpu-compute", GpuComputeEx.example)
  , ("gpu-uniform", GpuUniformEx.example)
  , ("gpu-depth", GpuDepthEx.example)
  , ("gpu/orbital-simulation", GpuOrbitEx.example)
  , ("demo/woodeneye-008", DemoWoodeneye.example)
  , ("demo/infinite-monkeys", DemoMonkeys.example)
  , ("demo/bytepusher", DemoBytepusher.example)
  , ("demo/snake", DemoSnake.example)
  , ("asyncio/load-bitmaps", AsyncioLoadBitmaps.example)
  , ("pen/drawing-lines", PenDrawingLines.example)
  , ("audio/simple-playback", AudioSimplePlayback.example)
  , ("audio/simple-playback-callback", AudioCallback.example)
  , ("audio/load-wav", AudioLoadWav.example)
  , ("audio/multiple-streams", AudioMultipleStreams.example)
  , ("audio/planar-data", AudioPlanar.example)
  , ("storage/user", StorageUser.example)
  , ("misc/power", Power.example)
  , ("misc/clipboard", Clipboard.example)
  , ("misc/locale", Locale.example)
  , ("misc/dialog", DialogExample.example)
  , ("input/joystick-polling", JoystickPolling.example)
  , ("input/joystick-events", JoystickEvents.example)
  , ("input/gamepad-polling", GamepadPolling.example)
  , ("input/gamepad-events", GamepadEvents.example)
  , ("input/gamepad-rumble", GamepadRumble.example)
  , ("renderer/clear", Clear.example)
  , ("renderer/primitives", Primitives.example)
  , ("renderer/lines", Lines.example)
  , ("renderer/points", Points.example)
  , ("renderer/rectangles", Rectangles.example)
  , ("renderer/textures", Textures.example)
  , ("renderer/streaming-textures", Streaming.example)
  , ("renderer/rotating-textures", Rotating.example)
  , ("renderer/scaling-textures", Scaling.example)
  , ("renderer/geometry", Geometry.example)
  , ("renderer/color-mods", ColorMods.example)
  , ("renderer/viewport", Viewport.example)
  , ("renderer/cliprect", ClipRect.example)
  , ("renderer/read-pixels", ReadPixels.example)
  , ("renderer/debug-text", DebugText.example)
  , ("renderer/affine-textures", Affine.example)
  , ("renderer/blending", Blending.example)
  ]

-- | Look an example up by name.
findExample :: Text -> Maybe Example
findExample name = snd <$> find ((== name) . fst) examples
