-- | The high-level API, re-exported in one module.
--
-- @
-- import SDL3.High
-- @
--
-- brings in window creation, rendering, events, colours, geometry and timing. The
-- per-area modules are the better choice once a program grows; this umbrella
-- exists so examples and small tools stay one import short.
module SDL3.High
  ( module SDL3.High.App
  , module SDL3.High.Audio
  , module SDL3.High.Camera
  , module SDL3.High.Clipboard
  , module SDL3.High.Color
  , module SDL3.High.Dialog
  , module SDL3.High.Events
  , module SDL3.High.Gamepad
  , module SDL3.High.Geometry
  , module SDL3.High.Joystick
  , module SDL3.High.Locale
  , module SDL3.High.Pen
  , module SDL3.High.Power
  , module SDL3.High.Key
  , module SDL3.High.Gpu
  , module SDL3.High.Init
  , module SDL3.High.Render
  , module SDL3.High.Storage
  , module SDL3.High.Surface
  , module SDL3.High.Window
  , module SDL3.High.Time

    -- * Errors
  , SdlException
  , sdlExceptionMessage
  ) where

import SDL3.High.App
import SDL3.High.Audio
import SDL3.High.Camera
import SDL3.High.Clipboard
import SDL3.High.Color
import SDL3.High.Dialog
import SDL3.High.Events
import SDL3.High.Gamepad
import SDL3.High.Geometry
import SDL3.High.Joystick
import SDL3.High.Locale
import SDL3.High.Pen
import SDL3.High.Power
import SDL3.High.Key
import SDL3.High.Gpu
import SDL3.High.Init
import SDL3.High.Internal (SdlException (..), sdlExceptionMessage)
import SDL3.High.Render
import SDL3.High.Storage
import SDL3.High.Surface
import SDL3.High.Time
import SDL3.High.Window
