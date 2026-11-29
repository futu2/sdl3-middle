# sdl3

High-level, idiomatic Haskell bindings to [SDL3](https://libsdl.org), built on
[`sdl3-bindgen-sys`](https://hackage.haskell.org/package/sdl3-bindgen-sys).

`sdl3-bindgen-sys` is a complete, machine-generated binding: every SDL3
function, struct and constant, with SDL's own documentation attached. It is
faithful to C — raw pointers, status `Bool`s, `ConstPtr` arguments and
128-byte unions.

This package is the layer above it. It keeps the coverage but changes the
shape:

* **No raw pointers in the public API.** You get `Window`, `Renderer` and
  `Event` values, and `withWindow` / `withRenderer` bracket their lifetimes.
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

import SDL3.High
import Prelude hiding (init, quit)

main :: IO ()
main = withSdl [Video, Events] do
  withWindow defaultWindowConfig {cfgTitle = "hello", cfgSize = Size 640 480} \window ->
    withRenderer window \renderer -> do
      frameLoop renderer
 where
  frameLoop renderer = do
    events <- pollEvents
    if any isQuit events
      then pure ()
      else do
        clear renderer (rgb 18 22 34)
        setDrawColor renderer (rgb 240 180 60)
        fillRect renderer (frectAt (fpoint 32 32) (Size 64 64))
        present renderer
        frameLoop renderer

  isQuit Quit = True
  isQuit (KeyDown k) = isKey k ScancodeEscape
  isQuit _ = False
```

`withSdl` initialises the requested subsystems and always calls `SDL_Quit`, even
when the body throws. `withWindow` and `withRenderer` do the same for their
resources.

## Modules

| Module | Contents |
| --- | --- |
| `SDL3.High` | Everything below, re-exported |
| `SDL3.High.Init` | `withSdl`, `Subsystem`, app metadata, linked version |
| `SDL3.High.Window` | `Window`, `WindowConfig`, flags, size/position, fullscreen |
| `SDL3.High.Render` | `Renderer`, drawing primitives, clipping, VSync, pixel readback |
| `SDL3.High.Events` | `Event`, polling, `Key`, window event types |
| `SDL3.High.Color` | `Color`, `FColor`, a named palette, pixel formats |
| `SDL3.High.Geometry` | `Point`, `Size`, `Rect`, `FRect`, display bounds |

## Events

`pollEvents` drains the queue and decodes each event by its discriminant:

```haskell
events <- pollEvents
for_ events \case
  Quit -> shutdown
  KeyDown k | isKey k ScancodeSpace -> jump
  MouseMoved (MouseMotion position delta) -> moveCamera delta
  WindowEvent _ WindowResized -> reconfigure
  TextInput text -> appendToBuffer text
  _ -> pure ()
```

Events this library does not model surface as `Other`, so the queue always
drains and an application can never deadlock on an unhandled event.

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

## Running the demo

```sh
nix run .#sdl3 -- --frames 120     # windowed
SDL_VIDEODRIVER=offscreen nix run .#sdl3 -- --frames 3   # headless
```

The `sdl3` flake app delegates to `cabal run` inside `nix develop`, because
the Nix build of the generated bindings cannot link in this environment (SDL3's
propagated closure produces 474 `--extra-lib-dirs` flags, overflowing gcc's
argument limit). `nix build .#sdl3` hits the same limit; use `cabal build`.

## Development

The project uses [hix](https://git.tryp.io/tek/hix) for its Nix setup, and GHC
9.12 or newer is required.

```sh
nix develop          # GHC 9.12, cabal, SDL3 and its pkg-config closure
cabal build all
cabal test

nix run .#gen-cabal  # regenerate sdl3.cabal from flake.nix (hpack)
```

The cabal file is **generated**: package metadata, modules, dependencies and
extensions all live in `flake.nix`. Edit there and re-run `nix run .#gen-cabal`.

Two shell details are worth knowing:

- The dev shell sets `envs.dev.localDeps = false`, so local package
  dependencies are not put into the GHC package db. hix would otherwise build
  `sdl3-bindgen-sys` through Nix, and the version nixpkgs ships does not
  compile with GHC 9.12. `cabal build` inside the shell takes
  `sdl3-bindgen-sys` 0.0.1.0 from Hackage, which does.
- `PKG_CONFIG_PATH` is set explicitly in `envs.dev.env`, in both its plain and
  nixpkgs' target-suffixed form, because hix shells do not run the
  `pkg-config` setup hook that would normally populate it.

### Headless testing

SDL's `offscreen` video driver renders without a display, which is how the test
suite runs:

```sh
SDL_VIDEODRIVER=offscreen cabal test
```

The suite exercises the live window and renderer, draws a frame, and reads the
pixels back to check that drawing actually happened.

### A note on the bindings version

nixpkgs ships `sdl3-bindgen-sys` 0.0.0.2, which does not compile with GHC 9.12:
its `SDL3.Sys.Bindgen.Runtime.CEnum` facade re-exports names the vendored
runtime does not define. 0.0.1.0 on Hackage does compile, and that is what
`cabal` resolves to inside the dev shell.

That release is ~292 generated modules, and two of its Cabal flags need
adjusting, so `cabal.project` carries:

```cabal
package sdl3-bindgen-sys
  flags: -optimize -abi-assertions
```

* `-abi-assertions` — the generated ABI assertions were produced against SDL
  3.4.18, while nixpkgs ships 3.4.20, where SDL added fields to a few event
  structs. The assertions are a compile-time tripwire, not a requirement; this
  library only reads fields present since SDL 3.2.
* `-optimize` — the release build is slow, and the unoptimised one iterates far
  faster. Drop this flag when shipping.

`flake.nix` additionally jailbreaks `fin` and `vec`, whose test-only bounds the
GHC 9.12 package set does not satisfy.

## Requirements

* SDL >= 3.2 with development headers (`pkg-config` must find `sdl3`)
* GHC >= 9.12
* 64-bit Linux, macOS or Windows

On Debian/Ubuntu: `apt install libsdl3-dev`. On Arch: `pacman -S sdl3`.

## License

BSD-3-Clause.
