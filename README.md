# sdl3-middle

Middle-level, idiomatic Haskell bindings to [SDL3](https://libsdl.org), built
on [`sdl3-bindgen-sys`](https://hackage.haskell.org/package/sdl3-bindgen-sys).

`sdl3-bindgen-sys` is a complete, machine-generated binding: every SDL3
function, struct and constant, with SDL's own documentation attached. It is
faithful to C — raw pointers, status `Bool`s, `ConstPtr` arguments and
128-byte unions.

This package is the layer above it — "middle" because it sits between the C
and your program: it owns the SDL shapes but not yours. It keeps the coverage
but changes the shape:

* **Opaque handles for ordinary use.** You get `Window` and `Renderer` values,
  and `withWindow` / `withRenderer` bracket their lifetimes. Raw accessors are
  available for calls the wrapper doesn't cover.
* **Failures throw.** SDL reports errors with a `false` return and a
  thread-local message string. Here that becomes an `SdlException` carrying
  the message, so a broken call cannot be silently ignored.
* **Typed flags and settings.** `Subsystem`, `WindowFlag` and `BlendMode` are
  enumerations, and `WindowConfig` is a record with defaults, so a window
  creation call reads like a config rather than a nine-argument function.
* **`Text` strings, `Int32` geometry, `Float` colours.**
* **A decoded event type.** The 128-byte union becomes `Event`, an algebraic
  type you can pattern match.

## Getting started

```haskell
{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE OverloadedStrings #-}

import SDL3.Middle
import qualified SDL3.Middle.Time as Time
import qualified SDL3.Middle.Window as Window

main :: IO ()
main = withSdl [Video, Events] do
  withWindow defaultWindowConfig {Window.title = "hello", Window.size = Size 640 480} \win ->
    withRenderer win \renderer -> frameLoop renderer
 where
  frameLoop renderer = do
    frameStart <- Time.now
    events <- pollEvents
    if any isQuit events
      then pure ()
      else do
        let box = FRect 288 208 64 64   -- centred for a 640×480 window
        clear renderer (rgb 18 22 34)
        setDrawColor renderer (rgb 240 180 60)
        fillRect renderer box
        present renderer
        elapsed <- Time.nanosSince frameStart
        Time.limitFrameRate 60 elapsed
        frameLoop renderer

  isQuit Quit = True
  isQuit (KeyDown k) = isKey k KeyEscape
  isQuit _ = False
```

`withSdl` initialises the requested subsystems and always calls `SDL_Quit`, even
when the body throws. `withWindow` and `withRenderer` do the same for their
resources.

The `Window` qualifier disambiguates config fields such as `size` when using
the umbrella import.

## Modules

| Module | Contents |
| --- | --- |
| `SDL3.Middle` | Everything below, re-exported |
| `SDL3.Middle.Init` | `withSdl`, `Subsystem`, app metadata, linked version |
| `SDL3.Middle.Window` | `Window`, `WindowConfig`, flags, size/position, fullscreen |
| `SDL3.Middle.Render` | `Renderer`, drawing primitives, clipping, VSync, pixel readback |
| `SDL3.Middle.Events` | `Event`, polling, touch, drag-and-drop, text editing |
| `SDL3.Middle.Joystick` | raw devices: axes, buttons and hats by index |
| `SDL3.Middle.Key` | `Key`, pattern synonyms for all 249 named keys |
| `SDL3.Middle.App` | `runApp`, `runFrames`, frame pacing, cooperative quit |
| `SDL3.Middle.Audio` | playback streams, queued samples, WAV loading |
| `SDL3.Middle.Clipboard` | clipboard and primary selection, text and MIME types |
| `SDL3.Middle.Dialog` | native open/save/folder pickers, blocking or async |
| `SDL3.Middle.Power` | battery state and charge level |
| `SDL3.Middle.Locale` | the user's preferred languages |
| `SDL3.Middle.Color` | `Color`, `FColor`, a named palette, pixel formats |
| `SDL3.Middle.Gamepad` | `Gamepad`, identity by role, axes, buttons, rumble |
| `SDL3.Middle.Geometry` | `Point`, `Size`, `Rect`, `FRect`, display bounds |
| `SDL3.Middle.Storage` | save data in the platform's user directory |
| `SDL3.Middle.Surface` | CPU pixel buffers, filling, BMP I/O, reading the screen back |
| `SDL3.Middle.Time` | `now`, `nanosSince`, `limitFrameRate`, sleeping, unit conversions |
| `SDL3.Middle.Pen` | pen devices: position, pressure, tilt, rotation, buttons |
| `SDL3.Middle.Camera` | camera devices, formats, frame acquisition |
| `SDL3.Middle.Async` | background file loading on the `async` package |
| `SDL3.Middle.Gpu` | GPU devices, shaders, pipelines, textures, compute, depth |
| `SDL3.Middle.Gpu.Shaders` | the SPIR-V modules the GPU examples use |


## Events

`pollEvents` drains SDL's queue into a list of ordinary algebraic values, so an
event loop is a fold rather than a union-discrimination dance:

```haskell
-- Inside runApp's appEvent, which already receives one event:
appEvent = \app state event -> do
  case event of
    KeyDown k | k.key == KeyEscape -> requestQuit app
    FingerDown f -> recordTap f.pos          -- normalised to the window
    DropReceived _ (DropFile path) -> loadImage path
    TextEditingEvent e -> trackComposition e
    _ -> pure ()
  pure state
```

The model covers:

| Group | Constructors |
| --- | --- |
| Lifecycle | `Quit`, `ClipboardChanged` |
| Keyboard | `KeyDown`, `KeyUp`, `TextInput`, `TextEditingEvent` |
| Mouse | `MouseButtonDown`, `MouseButtonUp`, `MouseMoved`, `MouseWheelEvent` |
| Touch | `FingerDown`, `FingerUp`, `FingerMoved` |
| Drag and drop | `DropEnter`, `DropMoved`, `DropReceived`, `DropLeft` |
| Window | `WindowEvent` with a `WindowEventType` |

Touch coordinates are normalised to `[0, 1]` of the window, as SDL reports
them — they are not pixels, so a resize does not invalidate them. Drop
positions are in window pixels. Text editing is what an input method reports
while composing; `TextInput` is the committed text.

Anything this library does not model arrives as `Other` with SDL's numeric
type, so a loop still drains the queue and a program can opt into raw decoding
later.


## Gamepads

SDL separates a /joystick/ — an arbitrary pile of numbered buttons — from a
/gamepad/, which knows where those buttons are: south/east/west/north face
buttons, two sticks, triggers, a d-pad. Only the second lets you write
`ButtonSouth` once and have it work on an Xbox pad and a DualShock alike, so
that is what this library exposes.

Controllers come and go while a program runs, so the library never hands out a
long-lived handle. Store the identity, reopen on arrival:

```haskell
appEvent = \app pads event ->
  case event of
    GamepadAdded ident -> pure (ident : pads)
    GamepadRemoved ident -> pure (filter (/= ident) pads)
    GamepadButtonEvent ident ButtonSouth True ->
      withGamepad ident \pad -> do
        name <- gamepadName pad
        putStrLn (show name)
      >> pure pads
    _ -> pure pads
```

Reading state is a poll rather than an event, because SDL snapshots every pad
once a frame:

```haskell
updateGamepads
withGamepad ident \pad -> do
  stick <- getAxis pad AxisLeftX          -- [-1, 1]
  jump  <- getButton pad ButtonSouth
  when jump (rumble pad 0x8000 0x8000 100)
```

`getAxis` returns `Float` rather than SDL's integer, because a deadzone and a
response curve almost always follow it.


## Joysticks

`SDL3.Middle.Joystick` is the layer under `SDL3.Middle.Gamepad`, and they are
different views of the same open device — not competing APIs.

Use the gamepad layer when the device is a gamepad: it can tell you
`ButtonSouth` and `AxisLeftX`, and the same code works on an Xbox pad and a
DualShock. Use the joystick layer when the device is *not* one — a flight
stick, a wheel, a drum kit, a custom controller — or when you need to name
whatever the user actually pressed, as a key-binding screen does.

Nothing in the joystick layer assumes a layout, so everything is addressed by
index and the device reports how many indices exist:

```haskell
withJoystick ident \stick -> do
  count <- joystickAxes stick        -- how many axes this device has
  value <- getAxisAt stick 0         -- [-1, 1]
  held  <- getButtonAt stick 3
  hat   <- getHatAt stick 0
```

Hats get a real type rather than SDL's bitmask, so the diagonals are values
and "centred" is distinct from "no hat":

```haskell
data Hat = HatCentred | HatNorth | HatNorthEast | ... | HatInvalid
hatDirection HatNorthWest   -- (-1, -1)
```

Out-of-range indices read as centred or released instead of throwing, because
a device can be unplugged between asking its size and reading it.


## Native dialogs

`SDL3.Middle.Dialog` wraps the operating system's own file picker. SDL's C API is
asynchronous — it takes a callback and returns immediately, because the dialog
runs on another thread — so this module offers both shapes:

```haskell
-- Blocks until the user answers. The frame loop pauses, as it should for a
-- modal dialog.
result <- openFile Nothing [extensionFilter "Images" ["png", "jpg"]]
case result of
  Chosen (path : _) -> load path
  Chosen []    -> pure ()
  Cancelled    -> pure ()
  DialogFailed reason -> report reason

-- Or keep drawing and take a continuation.
openFileAsync Nothing [] \result -> handle result
```

SDL passes a null pointer on error and an empty list on cancellation. The
wrapper copies results and keeps filters alive until SDL answers. Use the
asynchronous API when the backend requires polling SDL events (for example,
XDG portals on Linux), and keep the parent window alive until it answers.


## Audio

`SDL3.Middle.Audio` is built around streams: you describe audio in whatever
format is convenient, and SDL converts it to whatever the hardware wants.

```haskell
withPlaybackStream defaultSpec {frequency = 8000} \stream -> do
  resumeStream stream          -- devices start paused
  queueSamples stream (sineWave 440 8000 512)
  -- top the buffer up again whenever it drains
```

Samples are `Float` in `[-1, 1]` regardless of the device format, because that
is what makes mixing arithmetic simple. 'queueSamples' appends to SDL's buffer
and returns immediately, so the usual pattern is to top the buffer up once per
frame rather than from an audio callback — far easier to get right, and enough
for most games.

Leaving `withPlaybackStream` closes the device. Use `framesToQueue` to refill
only to a target buffer depth instead of appending a fixed chunk per display
frame. `queuePlanarSamples` accepts a separate list per channel of equal length;
`withPlaybackStreamCallback` is available for callback-driven playback.


## Rendering

The renderer works in two coordinate spaces: floats (`FRect`) for the logical
space, integers (`Rect`) for output pixels. Nothing appears until `present`:

```haskell
withRenderer window \renderer -> do
  clear renderer black
  setDrawColor renderer (rgb 200 60 60)
  fillRect renderer (frectAt (fpoint 10 10) (Size 100 50))
  setDrawColor renderer white
  drawRect renderer (frectAt (fpoint 10 10) (Size 100 50))
  present renderer
```

`readPixel` reads the current target back — useful for screenshots and tests,
though it synchronises with the GPU, so keep it out of the frame loop.



## GPU compute and rendering

`SDL3.Middle.Gpu` wraps SDL3's GPU API: devices, shader modules, graphics and
compute pipelines, storage buffers, textures, samplers, pushed uniforms, depth
buffers and offscreen readback. It is a separate layer from the 2D renderer and
is not an extension of it.

The overall shape of a frame is fixed:

```haskell
withDevice \device -> do
  claimWindow device window
  command <- acquireCommandBuffer device
  image <- acquireSwapchain command window
  case image of
    Nothing -> submitCommandBuffer command         -- window minimised
    Just swapchain -> do
      pass <- beginRenderPass command
        ColorTarget { target = swapchain.texture
                    , clear = Just (0.1, 0.1, 0.15, 1)
                    , keepContents = False }
      bindPipeline pass pipeline
      bindVertexBuffer pass mesh
      drawPrimitives pass 3
      endRenderPass pass
      submitCommandBuffer command
```

Nothing happens on the GPU until `submitCommandBuffer`. A command buffer is the
unit of work, and the draw calls in it are only recorded, not executed.

Buffer constructors initialize the whole buffer: pass the exact byte length of
its contents. `writeTexture` likewise expects four bytes per pixel. Both reject
mismatches before allocating a transfer buffer.

GPU resources can be released without closing their device. Pair each creation
with its release on the same device, for example:

```haskell
bracket (createBuffer device VertexBuffer (ByteString.length vertices) vertices)
        (releaseBuffer device) $ \mesh -> drawScene mesh
```

### Shaders are authored to SDL's set layout

SPIR-V shaders must follow a fixed binding convention, and getting it wrong does
not produce an error — it produces a draw that silently outputs nothing. For
vertex shaders, set 0 holds samplers, storage textures and storage buffers in
that order, and set 1 holds uniform data. Fragment shaders use set 2 and set 3.
The first resource in a set is binding 0, and there are no gaps.

The counts you pass to `createShader` are not bookkeeping: SDL allocates
exactly that many descriptors:

```haskell
vertex <- createShader device VertexStage spirv
  ShaderBindings { samplers = 0, storageTextures = 0
                 , storageBuffers = 1, uniformBuffers = 1 }
```

Declaring `storageBuffers = 0` while the shader reads a storage buffer makes
every draw using that shader come out empty, with no error from SDL. This was a
real bug in this library, and it is the single easiest way to lose an afternoon.

### Uniforms are pushed, not bound

There is no uniform buffer to bind. Values are pushed onto the command buffer
and apply to the draws that follow:

```haskell
pushVertexUniforms command 0 (mat4Bytes (projective `mulMat4` view))
```

There are four uniform slots per stage. The payload must follow std140 layout,
so `vec3` and `vec4` fields are 16-byte aligned. `Mat4`, `identity4`,
`perspective4`, `lookAt4` and `mulMat4` are there for the usual camera maths;
`Mat4` is column-major, which is what GLSL's `mat4` is.

### Compute buffer bindings

Declare the shader's read-only, read-write, and uniform buffer counts in
`ComputeBindings`. Bind read-write storage when beginning the pass. Use
`bindComputeStorageBuffers` separately only for read-only buffers. For
example, a shader with one read-write buffer and no uniforms uses:

```haskell
pipeline <- createComputePipelineWith device spirv 64 (ComputeBindings 0 1 0)
pass <- beginComputePass command buffer
bindComputePipeline pass pipeline
dispatchCompute pass ((count + 63) `div` 64)
endComputePass pass
```

SDL keeps compute pipelines separate from graphics ones: there is no
`SDL_GPU_SHADERSTAGE_COMPUTE`, and `SDL_GPUComputePipelineCreateInfo` carries
the dispatch dimensions instead of a stage.

### Depth testing changes what you see

`DepthTesting` on a `PipelineSpec` decides whether a pipeline tests against the
depth texture passed to `beginRenderPassWithDepth`. The pipeline and the pass
have to agree: enabling depth on the pipeline but passing no depth target means
the setting is ignored.

### Reading results back

`readTexture` and `readStorageBuffer` are how you check what the GPU actually
produced rather than assuming:

```haskell
pixels <- readTexture device target width height
saveTexturePpm device target width height "out.ppm"
```

`readTexture` and `writeTexture` operate on a top-left rectangle in the texture’s
native RGBA8 or BGRA8 byte order. Rows are tightly packed, even for a partial
rectangle. `readStorageBuffer` takes a count of floats from the start of the
buffer; zero returns `[]`. Out-of-bounds transfers raise `SdlException`.

Both readback functions synchronise with the GPU for nonempty reads, so they belong in tests and screenshots, not in a
frame loop. PPM is used for diagnostics because it has no channel-order
ambiguity — the header says `P6` and the body is three bytes per pixel, red
first. BMP round-trips through an SDL surface involve both a format conversion
and a channel reorder, which is one variable too many when the question is
"did the draw happen?".

### Two numeric traps

**`Float` is not enough for world-scale coordinates.** A `Float` has 24 bits of
mantissa; at `4e8` its precision is about 32 units. A depth range spanning
`1e6` to `1e10` then quantises every vertex to the same depth and the geometry
is clipped away entirely, again with no error. Keeping scene coordinates within
a few thousand units, or computing positions in `Double` and passing coordinates
relative to the camera, avoids it.

**Vertex counts come first.** SDL's signature is
`(num_vertices, num_instances, first_vertex, first_instance)`. Passing a
`(first, count)` pair the other way round asks the GPU for zero vertices and
draws nothing, silently. `drawPrimitives` takes just the vertex count for this
reason, and `drawPrimitivesInstances` / `drawPrimitivesInstanced` spell out the
full argument list where instancing is actually wanted.

### Seeing it work

The GPU examples verify themselves by reading pixels back and printing them, so
`nix run .#sdl3-middle -- gpu-depth` prints the overlapping centre with and without
depth testing rather than only opening a window:

```
GPU: overlap centre without depth = (25,51,255); with depth = (255,51,25)
```

## Idiomatic API design

This library sits above `sdl3-bindgen-sys`, which is a faithful transcription of
C. Everything here is shaped so that Haskell code reads like Haskell rather
than like translated C:

**Records use short field names and record-dot syntax.** SDL's C structs have
`x`, `y`, `w`, `h` and `r`, `g`, `b`, `a`, but a Haskell record cannot reuse
those names across types unless selectors are disabled. They are, so the names
stay short and access is unambiguous through the type:

```haskell
{-# LANGUAGE OverloadedStrings #-}

import SDL3.Middle
import qualified SDL3.Middle.Window as Window

main :: IO ()
main = withSdl [Video] $
  withWindow defaultWindowConfig {Window.title = "hi", Window.size = Size 640 480} $ \win -> do
    Size w h <- getWindowSize win
    print (Point (w `div` 2) (h `div` 2))
```

Use record dot for reads such as `colour.r` and `rect.w`. Qualify field names
in updates when several imported types use the same names.

**Geometry composes.** `Point`, `FPoint` and `Size` are `Semigroup`s, so
offsets accumulate with `<>` or `mconcat`, and moving a rectangle is a
function rather than a mutation:

```haskell
moveRect (Point 10 20) r
translate pos (Size 4 8)
rectCentre bounds
```

**Two coordinate spaces, named by direction.** SDL mixes integer pixels and
float logical coordinates. The conversions say which way they go:

```haskell
toFPoint, fromFPoint      -- pixels <-> logical
toFRect, fromFRect
```

**Colours carry their own maths.** No callers need to compute channel
arithmetic by hand:

```haskell
blend 0.5 crimson azure
lighten 0.2 (rgb 40 60 100)
invert black
luminance colour
```

**Errors are exceptions with SDL's message attached.** SDL returns `false` and
sets a thread-local string; here that becomes a typed exception:

```haskell
Control.Exception.try (createWindow cfg) :: IO (Either SdlException Window)
sdlExceptionMessage exception
```

**Resources are bracketed and pixels have an owner.** Prefer `with…` functions
where available. They release the resource whether the callback returns or throws:

```haskell
withSdl [Video] $ withWindow cfg \win ->     -- SDL_Quit, SDL_DestroyWindow
  withRenderer win \renderer ->              -- SDL_DestroyRenderer
    withSurface (Size 320 240) rgba8888 \s -> -- SDL_DestroySurface
      withScreenPixels renderer \shot ->      -- readback, freed on return
        saveBmp "screenshot.bmp" shot
```

Use the handle only inside its callback. The type does not prevent you from
returning it, but the resource will already have been released when you do.

**Timing is a first-class module.** Frame loops need elapsed time and a cap;
`SDL3.Middle.Time` supplies both, so examples do not hand-roll clocks:

```haskell
start <- now
-- ... draw ...
elapsed <- nanosSince start
limitFrameRate 60 elapsed
```


## Writing an application

`SDL3.Middle.App` turns the standard SDL loop into a value. You describe the
application; the library supplies setup, event dispatch, frame pacing, and
teardown in the right order. Keep the model update pure and use `IO` to draw it:

```haskell
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

import SDL3.Middle

main :: IO ()
main = runApp app

app :: App Float
app =
  (defaultConfig 288)
    { appTitle = "move a box with the arrow keys"
    , appEvent = \_ x event -> pure (moveBox event x)
    , appFrame = \env x -> drawBox env.renderer x >> pure x
    }

moveBox :: Event -> Float -> Float
moveBox (KeyDown key) x
  | isKey key KeyLeft = max 0 (x - 12)
  | isKey key KeyRight = min 576 (x + 12)
moveBox _ x = x

drawBox :: Renderer -> Float -> IO ()
drawBox renderer x = do
  clear renderer (rgb 18 22 34)
  setDrawColor renderer crimson
  fillRect renderer (FRect x 208 64 64)
```

What the loop gives you, without the boilerplate:

* `withSdl`, `withWindow` and `withRenderer` are bracketed, so a throwing
  callback still tears everything down.
* `Quit`, window close, and Escape stop the loop; to stop for another reason,
  call `requestQuit`.
* `appFrameRate` paces frames (`atMost 60`, or `unlimited`).
* `appDuration` bounds a run by wall-clock time, for a demo that should
  exit on its own.
* `runFrames n app` draws up to `n` frames without pacing (and stops on quit),
  which is how the tests cover the loop.

Use `withSdl` and the individual operations directly when you need a different
loop. See [Haskell API design notes](docs/haskell-api-design.md) for a proposed
separation of the thin bindings from the optional app runner.

## Ported SDL3 examples

This executable has 40 counterparts to a pinned SDL source tree and seven
local diagnostics. Not all counterparts are exact ports. See the
[example audit](docs/example-audit.md) for side-by-side test results, known
behavioral differences, and hardware/backend limits. All 47 share one executable:

```sh
nix run .#sdl3-middle                # list what is available
nix run .#sdl3-middle -- renderer/clear   # run one
```

The ported set:

| Example | Shows |
| --- | --- |
| **renderer** | |
| `renderer/clear` | clearing to a colour that fades over time |
| `renderer/primitives` | points, lines, rectangles, filled rectangles |
| `renderer/lines` | individual lines and connected polylines |
| `renderer/points` | batched point drawing with motion |
| `renderer/rectangles` | outlined and filled rectangles, singly and batched |
| `renderer/textures` | stamping a texture repeatedly |
| `renderer/streaming-textures` | a texture rewritten every frame |
| `renderer/rotating-textures` | rotation around a pivot point |
| `renderer/scaling-textures` | stretching around the centre |
| `renderer/geometry` | per-vertex colour and textured triangles |
| `renderer/color-mods` | tinting a texture per draw |
| `renderer/viewport` | restricting and relocating the draw area |
| `renderer/cliprect` | clipping to a moving rectangle |
| `renderer/read-pixels` | reading the target back from the GPU |
| `renderer/debug-text` | SDL's built-in 8x8 debug font |
| `renderer/affine-textures` | a rotating 3D cube via affine texture mapping |
| `renderer/blending` | the blend modes side by side |
| **input** | |
| `input/joystick-polling` | raw axes, buttons and hats by index |
| `input/joystick-events` | the same, event-driven, with hotplug |
| `input/gamepad-polling` | polling pad state onto a diagram |
| `input/gamepad-events` | the event-driven style, with hotplug |
| `input/gamepad-rumble` | button-driven rumble |
| **misc** | |
| `misc/power` | battery state and charge |
| `misc/clipboard` | reading and writing the clipboard |
| `misc/locale` | displaying the user's preferred locales |
| `misc/dialog` | a native file picker |
| **audio** | |
| `audio/simple-playback` | generating and queueing a sine wave |
| `audio/simple-playback-callback` | the same, fed from a callback |
| `audio/load-wav` | decoding a WAV file and playing it |
| `audio/multiple-streams` | several streams mixing at once |
| `audio/planar-data` | channel-by-channel sample layout |
| **demo** | |
| `demo/snake` | grid logic, steered by the keyboard |
| `demo/woodeneye-008` | a first-person wireframe view with projection |
| `demo/infinite-monkeys` | text generated on a fixed frame budget |
| `demo/bytepusher` | a 16 MiB virtual machine with one instruction |
| **gpu** | |
| `gpu/orbital-simulation` | asteroid orbits computed on the GPU; Left/Right adjusts the time scale |
| `gpu-triangle` | SPIR-V shaders, a pipeline, a vertex buffer and a draw |
| `gpu-texture` | uploading a texture and sampling it in a fragment shader |
| `gpu-uniform` | pushing a camera matrix from the CPU |
| `gpu-compute` | a compute pipeline doubling a storage buffer |
| `gpu-depth` | depth testing, contrasted against no depth buffer |
| **storage, pen, camera, asyncio** | |
| `storage/user` | saving to the user data directory off the main thread |
| `pen/drawing-lines` | pressure- and tilt-driven strokes |
| `camera/read-and-draw` | the first camera's frames, drawn each tick |
| `asyncio/load-bitmaps` | loading the upstream PNG files off the render thread, then uploading them |
| **diagnostics** (not from SDL) | |
| `gpu-info` | which GPU drivers this machine offers |
| `cam-info` | camera count, permission and formats |


### Coverage

The headless suite exercises the library and checks selected outputs. The
[paired audit](docs/example-audit.md) separately runs the Haskell examples
against SDL's C originals and distinguishes matched behavior from smoke tests.
The examples load upstream PNG, WAV and PCM assets packaged with this project.

## Running the examples

```sh
nix run .#sdl3-middle                     # list what is available
nix run .#sdl3-middle -- renderer/clear   # run one
```

By default, examples run until you close their window or press `Esc`. To run
one for a fixed frame budget, use `--frames N`. For example:

```sh
SDL_VIDEODRIVER=offscreen SDL_AUDIODRIVER=dummy \
  cabal run exe:sdl3-middle -- --frames 30 renderer/affine-textures
cabal run exe:sdl3-middle -- demo/bytepusher
cabal run exe:sdl3-middle -- demo/bytepusher path/to/game.bp
cabal run exe:sdl3-middle -- demo/bytepusher --builtin
```

BytePusher starts with the official help screen. Drop a ROM onto the window
or pass its path on the command line. Use `--builtin` for the optional local
animation. Examples that require a camera,
controller, or GPU display still need a suitable device or backend; in
particular, `gpu-info` needs a video backend capable of presenting a GPU
swapchain. A bounded run is a smoke test, not proof that the example produced
the expected output. The library tests use SDL's offscreen video and dummy
audio drivers by default.

To also run the orbital shader regression test on a Vulkan-capable machine,
run `SDL3_MIDDLE_TEST_GPU=1 cabal test`.

Two extra flakes outputs are exposed for inspection:

```sh
nix build .#bindings   # the pinned, linkable sdl3-bindgen-sys
nix build .#sdl3Link   # the link-only SDL3 wrapper the bindings build against
```


## Development

The project uses [hix](https://git.tryp.io/tek/hix) for its Nix setup, and GHC
9.12 or newer is required.

```sh
nix develop          # GHC 9.12, cabal, SDL3 and its pkg-config closure
cabal build all
cabal test

nix run .#gen-cabal  # regenerate sdl3-middle.cabal from flake.nix (hpack)
nix build .#sdl3-middle     # build library + executable + tests through Nix
```

The cabal file is **generated**: package metadata, modules, dependencies and
extensions all live in `flake.nix`. Edit there and re-run `nix run .#gen-cabal`.

### New files must be committed before Nix can see them

A flake copies its source tree into the Nix store using git, and **git only
includes files it is tracking**. An untracked file is invisible to `nix build`,
which fails with a misleading error rather than a "file not found":

```
error: Could not find module 'SDL3.Middle.Whatever'
```

The file is right there on disk; it just was not added. This is the single most
common way to waste time on this project, so:

```sh
git add src/SDL3/Middle/NewModule.hs   # before nix build, not after
git status --short                    # should not list ?? paths you expect to compile
```

`cabal build` inside `nix develop` does see untracked files, because it reads
the working tree directly. That difference is what makes the failure
surprising: the module compiles locally and then vanishes in `nix build`.

To confirm a checkout is complete before trusting a Nix result:

```sh
comm -23 <(find . -path ./dist-newstyle -prune -o -type f -print | sed 's|^\./||' | sort) \
         <(git ls-files | sort)
```

An empty result means every file on disk is tracked.

### Why `flake.nix` builds the bindings itself

`packages.sdl3.overrides.sdl3-bindgen-sys` does not take the package nixpkgs
ships, for two reasons:

1. **It does not compile with GHC 9.12.** The nixpkgs version (0.0.0.2) has an
   `SDL3.Sys.Bindgen.Runtime.CEnum` facade that re-exports names the vendored
   runtime does not define. The Hackage release 0.0.1.0 does compile.
2. **Even 0.0.1.0 cannot be linked when SDL3 is a normal Haskell dependency.**
   nixpkgs turns every transitive input into an `--extra-lib-dirs` flag;
   SDL3's closure is ~470 of them, which overflows the kernel's argument limit
   for a single `gcc` call.

The flake therefore

* pins the source to `sdl3-bindgen-sys-0.0.1.0.tar.gz` from Hackage,
* builds `sdl3Link`, a wrapper holding only `libSDL3.so`, the headers, and a
  minimal `sdl3.pc` with no `Requires.private`, and
* passes it as the `sdl3` argument of `callCabal2nix` — substituting the
  argument, rather than overriding `buildInputs`, is what keeps the closure out
  of the flag expansion.

It also disables the `abi-assertions` and `optimize` Cabal flags: the baked
layout checks were generated against SDL 3.4.18 while nixpkgs ships 3.4.20, and
the unoptimised build iterates far faster.

`cabal.project` carries the same two flags so that `cabal build` inside the dev
shell behaves identically.

### Dev shell details

- `envs.dev.localDeps = false` keeps local package dependencies out of the GHC
  package db, because the dev shell is for editing, not for building the
  generated bindings through Nix.
- `PKG_CONFIG_PATH` is set explicitly in `envs.dev.env`, in both its plain and
  nixpkgs' target-suffixed form, because hix shells do not run the
  `pkg-config` setup hook that would normally populate it.
- Haskell Language Server is disabled in the shell; use `nix run .#hls`.

### Headless testing

SDL's `offscreen` video driver renders without a display. The test suite falls
back to it automatically when `SDL_VIDEODRIVER` is unset, so it runs both
locally and inside a Nix build:

```sh
cabal test                              # picks offscreen automatically
SDL_VIDEODRIVER=dummy cabal test        # or force another driver
```

## Requirements

* SDL >= 3.4 with development headers (`pkg-config` must find `sdl3`)
* GHC >= 9.12 (for example, install GHC 9.12.3 with `ghcup install ghc 9.12.3`)
* 64-bit Linux, macOS or Windows

On Debian/Ubuntu: `apt install libsdl3-dev`. On Arch: `pacman -S sdl3`.

## License

BSD-3-Clause.
