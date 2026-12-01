# SDL example audit

**Reference:** SDL commit [`28e0acbbdfbd669fbfe34cf44d945196698b48d0`](https://github.com/libsdl-org/SDL/tree/28e0acbbdfbd669fbfe34cf44d945196698b48d0/examples), which contains the 40 upstream counterparts in this executable. The linked SDL runtime in this audit was **3.4.20 on Linux**, built with **GHCup-managed GHC 9.12.3**. The other seven entries are local diagnostics, not ports.

## Reproduce the comparison

With SDL development headers/library and the SDL test library available to the C compiler, point the audit runner at a checkout or unpacked source tree for the revision above:

```sh
ghcup run --ghc 9.12.3 -- cabal build all --enable-tests
bin=$(ghcup run --ghc 9.12.3 -- cabal list-bin exe:sdl3-middle)
python3 tools/example-audit/run.py "$bin" /path/to/pinned/SDL /tmp/sdl3-example-audit
SDL_VIDEODRIVER=offscreen SDL_AUDIODRIVER=dummy SDL3_MIDDLE_TEST_GPU=1 \
  ghcup run --ghc 9.12.3 -- cabal test all --test-options='+RTS -N2 -RTS'
```

The runner compiles the C counterparts against the same SDL installation, with a **build-only PNG loader compatibility shim** for `SDL_LoadTexture[_IO]` on SDL 3.4. It runs both programs for up to 30 iterations with offscreen software rendering and dummy audio. Its Linux `LD_PRELOAD` probe fixes the render clock and RNG seed, captures RGBA hashes at frames 1, 10, and 30, and injects selected events. It writes separate build logs, run logs, and first-frame BMPs; storage writes go into isolated XDG directories under the output directory. `--live-clock` allows real timing for audio and other asynchronous paths. Fixed ticks do not synchronize the two processes' real audio threads. A 3/3 match means the sampled scene matched under these conditions, not that all controls, timings, or backends are equivalent.

## Summary

All 47 Haskell entries ran in the sweep; 46 completed and the camera demo
reported the same no-device error as C. Of the 40 C counterparts, 38 completed,
one reported no camera, and the WGSL orbital example could not build against
SDL 3.4.20. All 17 renderer demos and 10 other entries matched all three
sampled frames. The async image loading demo matched after all uploads, not on
the first frame. Actual speakers, controllers, a pen tablet, a camera, and the
native picker were not exercised by this headless sweep.

## Results by executable entry

| Entry | Evidence and classification |
| --- | --- |
| `renderer/clear` | Matching sampled frames under the fixed clock. |
| `renderer/primitives` | Fixed **port**: restored the 500 randomly positioned points; matched with the same SDL RNG seed. |
| `renderer/lines` | Fixed **port**: use SDL random colors each frame, not a tick-based color formula; matching sampled frames with GCC and the fixed seed. |
| `renderer/points` | Fixed **port**: restored upstream speed range and random regeneration at edges instead of wrapping; matching sampled frames. |
| `renderer/rectangles` | Matching sampled frames. |
| `renderer/textures` | Fixed **port**: load and draw upstream `sample.png` at native dimensions; matching sampled frames. |
| `renderer/streaming-textures` | Fixed **port**: restore the 150×150 texture and truncate the stripe offset; matching sampled frames. The port updates a write-only CPU buffer rather than locking the SDL texture to a surface. |
| `renderer/rotating-textures` | Fixed **port**: restore upstream PNG; matching sampled frames. |
| `renderer/scaling-textures` | Fixed **port**: restore upstream PNG; matching sampled frames. |
| `renderer/geometry` | Fixed **port**: restore upstream PNG; matching sampled frames. |
| `renderer/color-mods` | Fixed **port**: restore upstream PNG; matching sampled frames. |
| `renderer/viewport` | Fixed **port**: draw native-size art into each viewport instead of stretching to fill; matching sampled full-window frames. |
| `renderer/cliprect` | Fixed **port**: restore the clip size, initial position, speed and frame order; matching sampled frames. |
| `renderer/read-pixels` | Fixed **port**: restore full-target readback, threshold, and image preview instead of displaying two sample swatches; matching sampled frames. |
| `renderer/debug-text` | Fixed **port**: restore upstream labels and positions; matching sampled frames. |
| `renderer/affine-textures` | Fixed **port**: restore upstream PNG; matching sampled frames. |
| `renderer/blending` | Fixed **port + wrapper coverage gap**: restore the official panel layout, MOD/MUL, custom screen blend, and unsupported-mode warning. Matching sampled frames. Custom composition uses the raw binding; backend support may differ. |
| `audio/simple-playback` | Fixed **port**: restore upstream 512-sample writes and the half-second refill threshold. Both submitted audio and presented the same blank screen. |
| `audio/simple-playback-callback` | Fixed **port**: restore batches of up to 128 samples. Both callbacks submitted data; totals depend on real device time. |
| `audio/load-wav` | Fixed **port**: queue the official WAV bytes. Both submitted 963,424 bytes in two writes in the fixed-clock run. |
| `audio/multiple-streams` | Fixed **port + wrapper coverage gap**: queue both official WAVs on one logical device. Both submitted 1,146,052 bytes in four writes to one device. |
| `audio/planar-data` | Fixed **port + wrapper coverage gap**: restore click-to-play, upstream PCM clips, and a silent channel. An injected left click hit the planar API once in each program and the sampled UI matched. |
| `misc/power` | Fixed a **wrapper bug**: SDL takes seconds first, percent second. The port now follows SDL's per-frame display, not a smoothing policy. Injected inputs exercised known and unknown durations. Real runtime estimates also fluctuated in SDL's C API; that is not a Haskell timing bug. |
| `misc/clipboard` | Remaining **port** difference: the current text clipboard demo is not the upstream clipboard format/interaction example. Tested startup only; offscreen rendering does not verify transfer between desktop apps. |
| `misc/locale` | Fixed **port + wrapper leak**: render SDL's ordered preferences and free SDL's returned array; matching sampled frames with fixed preferences. Uses a safe message if SDL returns no locales; the pinned C example uses an uninitialized buffer on that path. |
| `misc/dialog` | Fixed **wrapper bugs**: parent was sent as userdata, filter memory expired early, and error/cancel results were misdecoded. Fixed **port**: click-to-open, asynchronous results, and preview. Simulated selection, cancellation, and backend error all ran; sampled frames matched. Native picker and JPEG decoding are not verified (SDL 3.4's built-in loader supports BMP/PNG). |
| `input/joystick-polling` | **Port** layout and presentation differ; virtual joystick with axis, button, and hat changes connected in both, but sampled frames differ. |
| `input/joystick-events` | **Port** event log and layout differ; virtual input injected, not exhaustive event or unplug parity. |
| `input/gamepad-polling` | Fixed missing upstream diagram; **port** overlay, layout, and presentation still differ. Virtual gamepad injected. |
| `input/gamepad-events` | **Port** log presentation and event coverage differ. Virtual gamepad injected; not full event parity. |
| `input/gamepad-rumble` | **Port** display/control differences remain; the virtual controller run is not evidence that a physical motor worked. |
| `demo/snake` | **Port** game logic and graphics differ; there are pure Haskell game tests, but the paired default frames did not match. |
| `demo/woodeneye-008` | **Port** still has one player instead of upstream split-screen multiplayer and uses a different scene/controls. |
| `demo/infinite-monkeys` | **Port** uses a simplified prefix simulation instead of the upstream monkey buffers and passage display; not equivalent. |
| `demo/bytepusher` | Fixed **port**: upstream help screen, command-line/drop ROM loading, signed 8-bit audio, keypad and Return input-mode switch. The dropped test ROM produced matching help/VM frames and both submitted 30 × 256 audio bytes. The optional `--builtin` ROM is a local extension. Key mappings were compared in source, not on multiple physical layouts. |
| `asyncio/load-bitmaps` | Fixed **port**: workers load real upstream PNG files and the render thread creates each texture once. Completed frames matched; worker completion order/frame can differ. Implemented with Haskell workers, not SDL's AsyncIO queue. |
| `pen/drawing-lines` | Fixed **port**: persistent target, pressure-controlled stroke opacity, and tilt display. The sampled frames matched with injected SDL pen motion/pressure events; no physical tablet verified. |
| `camera/read-and-draw` | Fixed **port + wrapper leak/coverage gap**: native camera format, camera permission events, deferred streaming texture/window resize, and release of the device list. Both fail explicitly with no camera; capture/permission with hardware remains unverified. |
| `storage/user` | A paired injected click wrote a save file. **Port** still writes a text value and does not implement upstream's read path or save-state display; this is not a storage round-trip check. The library's storage tests exercise reading/writing separately. |
| `gpu/orbital-simulation` | First issue was **wrapper + port**: missing configurable compute uniforms and wrong SPIR-V descriptor sets. Motion is verified by readback. Remaining **backend/version + port** gap: pinned C source requires WGSL/WebGPU (not provided by SDL 3.4.20 headers/backend); the Haskell demo uses Vulkan/SPIR-V and a different scene, camera, and controls. It is not the upstream simulation. |
| `cam-info` | Local diagnostic; ran and reported no camera. |
| `gpu-info` | Local diagnostic; the GPU-only swapchain path ran without an SDL 2D renderer. |
| `gpu-triangle` | Local diagnostic; ran and saved its triangle readback. |
| `gpu-texture` | Local diagnostic; ran and saved its texture readback. |
| `gpu-compute` | Local diagnostic; readback yielded `[2, 4, 6, 8]`. |
| `gpu-uniform` | Local diagnostic; pure-blue tint was visible in the center-pixel readback. |
| `gpu-depth` | Local diagnostic; overlap pixels changed as expected when depth was enabled. |
