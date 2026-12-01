-- | The whole API, re-exported in one module.
--
-- /Middle/ because that is the layer it sits at: above @sdl3-bindgen-sys@,
-- which is a transcription of the C headers, and below the abstractions a
-- program builds once it knows what it is drawing. Nothing here is a raw
-- pointer or a C enum, and nothing here decides what a game loop or a scene
-- graph should look like.
--
-- @
-- import SDL3.Middle
-- @
--
-- brings in window creation, rendering, events, colours, geometry and timing. The
-- per-area modules are the better choice once a program grows; this umbrella
-- exists so examples and small tools stay one import short.
module SDL3.Middle
  ( module SDL3.Middle.App
  , module SDL3.Middle.Audio
  , module SDL3.Middle.Camera
  , module SDL3.Middle.Clipboard
  , module SDL3.Middle.Color
  , module SDL3.Middle.Dialog
  , module SDL3.Middle.Events
  , module SDL3.Middle.Gamepad
  , module SDL3.Middle.Geometry
  , module SDL3.Middle.Joystick
  , module SDL3.Middle.Locale
  , module SDL3.Middle.Pen
  , module SDL3.Middle.Power
  , module SDL3.Middle.Key
  , module SDL3.Middle.Gpu
  , module SDL3.Middle.Init
  , module SDL3.Middle.Render
  , module SDL3.Middle.Storage
  , module SDL3.Middle.Surface
  , module SDL3.Middle.Window
  , module SDL3.Middle.Time

    -- * Errors
  , SdlException
  , sdlExceptionMessage
  ) where

import SDL3.Middle.App
import SDL3.Middle.Audio
import SDL3.Middle.Camera
import SDL3.Middle.Clipboard
import SDL3.Middle.Color
import SDL3.Middle.Dialog
import SDL3.Middle.Events
import SDL3.Middle.Gamepad
import SDL3.Middle.Geometry
import SDL3.Middle.Joystick
import SDL3.Middle.Locale
import SDL3.Middle.Pen
import SDL3.Middle.Power
import SDL3.Middle.Key
import SDL3.Middle.Gpu
import SDL3.Middle.Init
import SDL3.Middle.Internal (SdlException (..), sdlExceptionMessage)
import SDL3.Middle.Render
import SDL3.Middle.Storage
import SDL3.Middle.Surface
import SDL3.Middle.Time
import SDL3.Middle.Window
