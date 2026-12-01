# Changelog

All notable changes to this project are documented here. The format follows
[Keep a Changelog](https://keepachangelog.com/en/1.1.0/), and the project
adheres to the [Haskell Package Versioning Policy](https://pvp.haskell.org).

## Unreleased

### Changed

- `readClipboard mime` now returns `Maybe ByteString`, preserving binary MIME
  data. Use `pasteText` for text or decode the bytes explicitly.

### Added

- Individual release functions for GPU buffers, shaders, pipelines, samplers,
  render textures and depth textures.

- Run any example with `--frames N` to stop after a fixed number of frames.
- BytePusher accepts dropped ROMs or a command-line path, and provides an
  optional local animation with `--builtin`.

### Fixed

- Reject out-of-bounds GPU texture transfers and storage-buffer reads before
  narrowing sizes or recording GPU commands. Readback staging resources are
  now released on failure, and BGRA8 screenshots preserve channel order.
- Reject mismatched or out-of-range GPU buffer and texture upload sizes.
- Free caller-owned SDL clipboard results and preference paths after copying.
- Correct the view basis of `lookAt4` for rotated cameras.
- `wasInit` now checks every requested subsystem; `wasInit []` returns `True`.

- BytePusher now runs on mutable RAM and displays the palette correctly.
- Restore upstream PNG, WAV and planar PCM assets. Async workers load the
  PNG files, and the renderer uploads each decoded texture once.
- Queue the official audio example data and mix both WAV streams on the same
  logical device. Reject invalid planar buffer sizes.
- Fixed degenerate affine faces, the orbital texture's row stride, and
  `gpu-info`'s missing swapchain setup.
- Fixed the orbital demo's compute bindings so asteroids move; their speed
  follows elapsed time and can be adjusted with Left/Right.
- Fixed swapped battery percentage and runtime readings. `misc/power` now
  uses SDL's upstream battery bar, colors, and unsmoothed runtime estimate.
- Fix dialog parent argument order, filter lifetime and error decoding.
- Free SDL-owned camera and locale enumeration data.
- Restore the upstream camera flow, pen render target and renderer demo logic.
- Bounded app runs now preserve state and honor quit requests just like the
  regular application loop.

- Eating the first piece of food made the snake jump from length one to three.
  The step moved the snake and *then* asked whether it had eaten, so on the step
  the food was taken the tail slid out from under the head and the new head
  landed behind where the tail used to be — the body counted two cells more than
  it should have. Whether the snake eats is now decided before it moves, and
  that answer is passed to the move, which keeps the tail put when the answer
  is yes.
- Turning the snake used to break its length. Each cell stored the direction it
  had been *entered* from, so when the tail left a corner it walked out the way
  the old straight segment came in: the body gained a phantom cell in one place
  and lost a real one in another. A cell now records the direction the snake
  *leaves* in, which the head sets when it moves on.
- The snake's length is now counted from its body instead of kept in a separate
  `occupied` field. The counter was incremented on eating but the extra cell
  only appeared on the following step, so the on-screen "Length" and the best
  score ran one ahead of the snake.
- The snake demo did not actually play. The body was never trimmed, so the
  snake only grew; the collision check ran against the world *after* the move,
  so the freshly inserted head was always found and the game reset every step;
  and the "time to wait before the tail moves" counter was refilled by eating,
  so a snake that ate anything grew without bound. The counter is now a
  `pendingGrowth` countdown that food sets to one and each step spends, the
  tail cell is deleted when nothing is queued, and collision is decided against
  the pre-move world with the vacating tail exempt.
- `createShader` hard-coded `num_storage_buffers` to zero, so a vertex shader
  that read a storage buffer drew nothing at all, with no error from SDL. The
  counts are now explicit in `ShaderBindings`.
- `drawPrimitives` passed its arguments in the wrong order: SDL takes
  `(num_vertices, num_instances, first_vertex, first_instance)`, so the old
  `(first, count)` form asked for zero vertices and, again, drew nothing
  silently.
- Event decoding now uses SDL's own `SDL_EVENT_*` constants instead of
  hand-copied integers. This fixes five bugs:
  - every window event was off by two, so `WindowShown`, `WindowHidden`,
    `WindowExposed`, `WindowMoved`, `WindowResized`, `WindowMinimized`,
    `WindowMaximized`, `WindowRestored`, `WindowFocusGained`,
    `WindowFocusLost`, `WindowCloseRequested` and `WindowPixelSizeChanged`
    never matched the event that carried them;
  - `SDL_EVENT_CLIPBOARD_UPDATE` was never decoded, so `ClipboardChanged`
    could not be observed;
  - mouse wheel events always reported `flipped = False`, because the
    direction field was ignored.
- `Events.MouseWheel`'s first field is now `delta`, matching the other
  records in the library.
- `windowTypeOf` and `isWindowType` are exported so the classification can be
  tested without a display.

### Tests

- The suite covers geometry, colours, events, rendering, surfaces, the app
  loop, `Key`, `Locale`, `Power`, `Clipboard`, storage, joysticks, gamepads,
  audio and the GPU matrix maths: 130 tests over 16 groups. Regression checks
  confirm the tests bite: breaking `localeTag` or a hat direction fails the
  suite, the storage tests write and read real files under a scratch directory
  they clean up, and the GPU tests pin the `lookAt4` sign and the `[0, 1]`
  depth convention that silently clipped an entire scene.

### Added

- All 39 portable programs from SDL's `examples/` directory are now ported and
  verified by running them: 17 renderer, 5 input, 5 audio, 4 misc, 4 demo, and
  one each from storage, pen, asyncio and camera. New modules behind them:
  `SDL3.Middle.Pen`, `SDL3.Middle.Camera`, `SDL3.Middle.Async`, `SDL3.Middle.Gpu`.
- `SDL3.Middle.Gpu` now wraps SDL3's GPU API rather than only probing it:
  devices, window claim, swap chains, SPIR-V shader modules, graphics and
  compute pipelines, vertex and storage buffers, textures, samplers, pushed
  uniforms, depth buffers, and offscreen readback. Five examples
  (`gpu-triangle`, `gpu-texture`, `gpu-uniform`, `gpu-compute`, `gpu-depth`)
  verify the pieces by reading pixels or buffer contents back.
- `SDL3.Middle.Gpu.Shaders` holds the SPIR-V modules, with the GLSL that
  produced them above each array so they can be regenerated.
- `Camera.acquireFrame` now works against a real device. The cause was not
  hardware: a UVC camera defaults to `MJPG`, and SDL's V4L2 backend hands those
  frames through compressed, so a caller that uploads the surface sees nothing.
  `openCameraWithFormat` lets a caller ask for `RGB888` and get raw pixels.
- `SDL3.Middle.Async` is built on the `async` package rather than wrapping SDL's
  async IO queue: no callback to marshal, no shared counter, and cancellation
  is ordinary `cancel`.

- New `SDL3.Middle.Audio` module: `Spec` describes a stream's format,
  `withPlaybackStream`/`openPlaybackStream` open one against the default
  device, `queueSamples` appends float samples without blocking, and
  `pauseStream`/`resumeStream`/`setStreamGain`/`queuedSamples` cover playback
  control. `loadWav` decodes a WAV file into float samples.
- Ported `examples/audio/01-simple-playback`.

- New `SDL3.Middle.Storage` module: `withUserStorage` brackets the platform's
  per-application data directory, `prefPath` gives the same location as a
  plain path, and `readStorageFile`/`writeStorageFile`/`fileSize`/
  `fileExists`/`createStorageDirectory`/`removeStoragePath`/`renameStoragePath`
  work on it. `waitUntilReady` covers SDL's asynchronous open.
- Ported `examples/storage/01-user`, using `forkIO` and `IORef` where the C
  original uses SDL threads, a semaphore and an atomic int.

- New `SDL3.Middle.Dialog` module: native open/save/folder pickers, in both a
  blocking form (`openFile`, `saveFile`, `openFolder`) and an asynchronous one
  taking a continuation. File filters are described with `FileFilter`, and the
  three outcomes are `Chosen`, `Cancelled` and `DialogFailed`.
- Ported `examples/misc/04-dialog`, completing all four `examples/misc/`
  programs.

- New `SDL3.Middle.Power` module: `powerInfo` reports battery state, percentage
  and remaining time, with `onBattery`/`isCharging`/`hasBattery` for the
  common questions. Unknown values are `Nothing` rather than sentinel
  numbers.
- New `SDL3.Middle.Clipboard` module: `copyText`/`pasteText`/`hasText`, the X11
  primary selection, and `clipboardMimeTypes`/`readClipboard` for other
  formats.
- New `SDL3.Middle.Locale` module: `preferredLocales` returns the user's ordered
  language preferences, with `localeTag` and `matchesLanguage` for picking one.
- Ported `examples/misc/01-power`, `02-clipboard` and `03-locale`.

- New `SDL3.Middle.Joystick` module: raw devices addressed by index, for
  hardware that is not a gamepad. `JoystickId`, `withJoystick`,
  `joystickAxes`/`joystickButtons`/`joystickHats` for the device's shape,
  `getAxisAt`/`getButtonAt`/`getHatAt` for readings, and a `Hat` type so
  diagonals are values instead of bitmasks.
- `Events` gained `JoystickAdded`, `JoystickRemoved`, `JoystickButtonEvent`,
  `JoystickAxisEvent` and `JoystickHatEvent`.
- Ported `examples/input/01-joystick-polling` and `02-joystick-events`,
  completing all five `examples/input/` programs.

- `App` gained `appSubsystems`, so an application can request audio, gamepad
  or joystick support; previously the loop always brought up only video and
  events, which made `runApp` unusable for anything that reads a controller.
- `Gamepad` gained `gamepadMapping`, `axisName` and `buttonName`.
- Ported `examples/input/gamepad-polling`, `gamepad-events` and
  `gamepad-rumble`.

- New `SDL3.Middle.Gamepad` module: controllers addressed by role rather than by
  index. `GamepadId` identifies a pad across reconnections, `withGamepad`
  opens and closes one, `getAxis`/`getButton` read sticks and buttons with
  normalised values, and `rumble`/`setLed` drive the hardware. Enumerations
  cover six axes and 21 buttons, and `gamepadType` reports how SDL classifies
  the layout.
- `Events` gained `GamepadAdded`, `GamepadRemoved`, `GamepadButtonEvent` and
  `GamepadAxisEvent`, so hotplug and input events no longer arrive as `Other`.
- The `Gamepad` subsystem can now be requested from `withSdl`.

- `SDL3.Middle.Events` now models the rest of the common event types:
  `TextEditingEvent` (input-method composition, with its selection),
  `FingerDown`/`FingerUp`/`FingerMoved` with normalised coordinates and
  pressure, and the drag-and-drop family `DropEnter`/`DropMoved`/
  `DropReceived`/`DropLeft` carrying `DropFile` or `DropText`. Previously these
  all arrived as `Other` with a raw numeric type.

- The ported examples now build on `SDL3.Middle.App` instead of their own copy
  of the loop: `Examples.Common` is a thin wrapper that turns an example's
  three callbacks into an `App`, so window setup, event dispatch, frame pacing
  and teardown live in one place.
- New `SDL3.Middle.App` module: `runApp` supplies the whole application loop —
  subsystem and window setup, event dispatch into a threaded state value,
  frame pacing (`atMost`/`unlimited`), cooperative shutdown with `requestQuit`
  and Escape handling through `isQuitEvent`, and teardown that is safe when a
  callback throws. `runFrames` runs a fixed number of frames headlessly, for
  tests and the example runner.

- New `SDL3.Middle.Key` module: `Key` is a newtype over SDL's scancode with a
  pattern synonym for all 249 keys SDL names (`KeyEscape`, `KeySpace`,
  `KeyA`, `KeyF1`, `KeyKpEnter`, …). `KeyEvent` now carries a `Key` instead
  of a raw `SDL_Scancode`, and `isKey` compares keys directly:
  `KeyDown k | k.key == KeyEscape -> quit`. SDL's `SCANCODE_UP`/`DOWN`
  patterns are exported as `KeyCursorUp`/`KeyCursorDown` to avoid clashing
  with the `KeyUp`/`KeyDown` event constructors.
- New `SDL3.Middle.Surface` module: CPU pixel buffers with `withSurface`,
  `createSurface`, `surfaceSize`, `surfaceFormat`, `surfacePitch`,
  `fillSurface`, `fillSurfaceRect`, `readSurfacePixel`, `loadBmp`, `saveBmp`,
  `convertSurface`, plus `withScreenPixels` and `sampleScreenPixel` for
  reading the renderer's target back safely.
- `Renderer.readPixels` is replaced by `withReadPixels`, which frees the
  surface it allocates. The old version returned a bare pointer the caller had
  to remember to delete, and leaked it in every existing use.

### Changed

- The public records now use short field names with `NoFieldSelectors` and
  `OverloadedRecordDot`: `Color`/`FColor` expose `r`, `g`, `b`, `a`;
  `Point`/`FPoint`/`Rect`/`FRect` expose `x`, `y` (plus `w`, `h` on the
  rectangles); `Size` exposes `w`, `h`; `WindowConfig` exposes `title`,
  `size`, `flags`, `position`; `AppMetadata` exposes `name`, `version`,
  `identifier`. Read them as `colour.r`, `rect.w`, `config.size`. Construction
  keeps record syntax (`FRect {x = 1, y = 2, w = 3, h = 4}`).
- `Point`, `FPoint` and `Size` are now `Semigroup`s and `Monoid`s, so offsets
  compose with `<>` and `mconcat`.
- Geometry gained `point`, `size`, `area`, `rectPosition`, `rectSize`,
  `rectCentre`, `moveRect`, `moveFRect`, `scaleRect`, `scaleFRect`,
  `translate`, `toFPoint`, `fromFPoint`, and `Display`'s `displayId`.
- Colours gained `withLuminance`, `darken`, `lighten` and `invert`.
- The palette's red, green and blue entries are now `crimson`, `lime` and
  `azure`; the short field names `r`, `g` and `b` ruled out the originals.
- `Renderer`, `Texture` and `Window` expose their raw handles through
  `rendererHandle`, `textureHandle` and `windowHandle` functions rather than
  record selectors.

## [0.1.0.0] — 2026-11-29

Initial release.

### Added

- `SDL3.Middle.Init`: `withSdl` session bracketing, a `Subsystem` enumeration,
  app metadata registration, and linked-version reporting.
- `SDL3.Middle.Window`: a `Window` handle with bracketed lifetime, a record-based
  `WindowConfig`, typed window flags, and size, position, title, visibility,
  fullscreen and window-ID operations.
- `SDL3.Middle.Render`: a `Renderer` with bracketed lifetime, colour-clearing,
  points, lines, rectangles and batched rectangle drawing, clipping,
  blend-mode selection, logical presentation, VSync control, output-size
  queries, and pixel readback for screenshots and tests.
- `SDL3.Middle.Events`: `pollEvent` / `pollEvents`, `waitEvent`, and a typed
  `Event` decoded from SDL's union, covering quit, key, mouse, wheel, text and
  window events. Unmodelled events surface as `Other` so the queue always
  drains.
- `SDL3.Middle.Color`: `Color` and `FColor`, a named palette, colour blending and
  luminance, and named pixel formats.
- `SDL3.Middle.Time`: a monotonic clock (`now`, `nanosSince`), frame pacing
  (`limitFrameRate`, `frameDelay`), sleeping, and second/millisecond
  conversions.
- `SDL3.Middle.Geometry`: `Point`, `FPoint`, `Size`, `Rect` and `FRect` with
  containment, intersection and union, conversions to and from SDL's structs,
  and display enumeration with bounds.
- Errors are reported as `SdlException`, carrying SDL's message text, instead
  of status `Bool`s.
- All 17 of SDL's `examples/renderer/` programs ported to `example/Examples/`,
  runnable through one `sdl3` executable. Supporting additions to
  `SDL3.Middle.Render`: textures (`createTexture`, `createTextureFromSurface`,
  `updateTexture`, `destroyTexture`, `getTextureSize`, `drawTexture`,
  `drawTextureEx`, `drawTextureRotated`, `drawTextureAffine`), texture blend
  and colour modulation, `setDrawColorFloat`, `clearWithCurrent`, viewports,
  `setRenderScale`, `drawGeometry` with per-vertex colours, and `drawDebugText`.

- An `sdl3` demo executable: a bouncing square with an event loop, window
  resizing, frame-rate limiting, elapsed-time motion, and a headless `--frames`
  mode.
- A test suite that runs under SDL's `offscreen` driver and checks live
  rendering by reading pixels back. It selects that driver automatically when
  `SDL_VIDEODRIVER` is unset, so it also passes inside `nix build`.
- Nix builds of the library, executable and test suite work end to end: the
  flake pins `sdl3-bindgen-sys` 0.0.1.0 from Hackage and substitutes a
  link-only SDL3 wrapper for the `sdl3` argument, which keeps SDL3's ~470-entry
  closure out of a single `gcc` command line.
