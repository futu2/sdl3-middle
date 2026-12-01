-- | What the loop hands to an application: the window, the renderer, and the
-- flag that stops the loop.
--
-- Split out of "SDL3.Middle.App" so that "SDL3.Middle.App.Types" can name it
-- without importing the loop itself.
module SDL3.Middle.App.Env
  ( AppEnv (..)
  ) where

import Data.IORef (IORef)

import SDL3.Middle.Init (Version)
import SDL3.Middle.Render (Renderer)
import SDL3.Middle.Window (Window)

-- | What 'SDL3.Middle.App.runApp' provides to an application's callbacks.
data AppEnv = AppEnv
  { -- | The window being drawn into.
    window :: !Window
  , -- | The renderer for that window, with its logical size already set.
    renderer :: !Renderer
  , -- | The version of SDL in use, for diagnostics.
    sdlVersion :: !Version
  , -- | Set this to make the loop exit at the next frame boundary.
    quitRequested :: !(IORef Bool)
  }
