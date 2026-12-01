# Haskell API design for `sdl3-middle`

**Recommendation:** keep the effects of SDL explicit, use Haskell types to
describe SDL values and resource lifetimes, and move application policy out of
the bindings. A small optional runner can make common 2D apps easy without
asking audio tools, GPU programs, and multi-window apps to use the same loop.
This is a direction for the API, not a change to existing exports.

## Keep the thin layer

- **Use values for data.** `Event` is already a sum type, and
  `pollEvent :: IO (Maybe Event)` represents an empty queue as `Nothing`.
  Use `Maybe` for expected absence, and `SdlException` for SDL calls where
  the underlying API reports an error.
- **Use scopes for ownership.** Keep `withSdl`, `withWindow`, and `withRenderer`.
  Use `withSdl` at the top level: it ends the whole session, so it is not
  interchangeable with the nestable `withSubsystem`. Keep explicit create and
  destroy operations for non-lexical lifetimes. A scope guarantees cleanup
  after successful acquisition, not that a handle can't escape the callback.
  Main-thread requirements still apply; wrapping an SDL action in a monad
  doesn't change which thread may call it.
- **Wrap SDL protocols, not application policy.** For example, a proposed
  `withCameraFrame :: Camera -> (Surface -> IO a) -> IO (Maybe a)` could pair
  `acquireFrame` with `releaseFrame`, skip the callback when there is no frame,
  and release a borrowed frame if the callback throws. This is more useful in
  the thin layer than adding another way to run a game. Keep raw accessors as
  escape hatches and document which handles are owned or borrowed.
- **Make common drawing operations explicit at the call site.** Today a fill
  gets its colour from the last `setDrawColor`. An additive
  `fillRectWithColor :: Renderer -> Color -> FRect -> IO ()` could pair the two
  calls for simple draws; document that it changes the current colour. Keep
  `setDrawColor` and the existing batch operations for drawing many shapes
  with the same colour. This doesn't require a scene graph or a draw monad.

## Separate update from drawing

The current `App` is convenient for ports of SDL's callbacks. But `appFrame`
both draws and returns a new state, so even a callback that only draws has to
return the old state. `AppM` removes that plumbing by making the environment
and state implicit, but both are still available everywhere, and its
initialisation adapter starts from an `error` placeholder. A monad stack is an
option for applications that need one, not what makes the wrapper Haskell-like.

Start with pure model transitions and an effectful draw function. The
[README example](../README.md#writing-an-application) uses this split with
today's `App`. Snake already has the more interesting case: `turn` and
`advanceGame` in [`SDL3.Demo.Snake`](../src/SDL3/Demo/Snake.hs) are pure, and
[`Demo01Snake`](../example/Examples/Demo01Snake.hs) reads the clock and draws
the resulting value. Its rules can be tested without running SDL.

If that split repeats in several applications, try a small 2D runner with this
shape, rather than replacing `App`:

```haskell
data FrameInput = FrameInput
  { events  :: ![Event]
  , elapsed :: !NominalDiffTime  -- since the loop started
  , delta   :: !NominalDiffTime  -- since the previous frame (zero initially)
  }

runLoop2D
  :: Renderer
  -> FrameRate
  -> (Event -> Bool)                   -- quit policy
  -> model
  -> (FrameInput -> model -> model)    -- update
  -> (Renderer -> model -> IO ())      -- draw
  -> IO ()
```

The caller owns the SDL session, renderer and assets, so it can bracket them
outside the runner and close over assets in `draw`. The runner owns polling,
timing, pacing and presentation. It delivers events in queue order, stops
without drawing if the quit predicate matches, and presents once after each
successful draw. The update is testable with recorded frame inputs. Apps that
need to enumerate devices in response to an event or play audio on a transition
can use the effectful callbacks in `App`. GPU or multi-window apps can own the
loop directly. Don't add a command language or a mandatory effect stack before
there is a concrete use case for one.

## First experiment

Use this shape for one interactive example before committing to a new API.
Leave the existing SDL ports in their comparable callback form, and check that
the new example can test model updates without SDL, initialize resources before
the first frame, and clean them up if drawing throws. Keep the current entry
points as compatibility paths.
