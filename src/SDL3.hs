-- | Idiomatic Haskell bindings to SDL3.
--
-- /Middle-level/: past the C, before your game. "SDL3-bindgen-sys" gives you
-- the headers as Haskell types; this package gives you windows, renderers,
-- events and the GPU without pointers, and leaves the shape of your
-- application to you.
--
-- The API is organised by area:
--
-- * "SDL3.Middle.Init" — sessions, subsystems, app metadata
-- * "SDL3.Middle.Window" — windows and displays
-- * "SDL3.Middle.Render" — the 2D renderer
-- * "SDL3.Middle.Events" — the event queue
-- * "SDL3.Middle.Color" — colours and pixel formats
-- * "SDL3.Middle.Geometry" — points, sizes and rectangles
--
-- Everything is also re-exported from "SDL3.Middle".
--
-- A minimal application:
--
-- > import SDL3.Middle
-- >
-- > main = withSdl [Video, Events] $
-- >   withWindow defaultWindowConfig \window ->
-- >     withRenderer window \renderer -> do
-- >       clear renderer black
-- >       present renderer
module SDL3
  ( module SDL3.Middle
  ) where

import SDL3.Middle
