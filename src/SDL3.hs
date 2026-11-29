-- | High-level, idiomatic Haskell bindings to SDL3.
--
-- The API is organised by area:
--
-- * "SDL3.High.Init" — sessions, subsystems, app metadata
-- * "SDL3.High.Window" — windows and displays
-- * "SDL3.High.Render" — the 2D renderer
-- * "SDL3.High.Events" — the event queue
-- * "SDL3.High.Color" — colours and pixel formats
-- * "SDL3.High.Geometry" — points, sizes and rectangles
--
-- Everything is also re-exported from "SDL3.High".
--
-- A minimal application:
--
-- > import SDL3.High
-- >
-- > main = withSdl [Video, Events] $
-- >   withWindow defaultWindowConfig \window ->
-- >     withRenderer window \renderer -> do
-- >       clear renderer black
-- >       present renderer
module SDL3
  ( module SDL3.High
  ) where

import SDL3.High
