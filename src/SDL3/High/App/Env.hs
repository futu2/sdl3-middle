-- | What the loop hands to an application: the window, the renderer, and the
-- flag that stops the loop.
--
-- Split out of "SDL3.High.App" so that "SDL3.High.App.Types" can name it
-- without importing the loop itself.
module SDL3.High.App.Env
  ( AppEnv (..)
  ) where

import Data.IORef (IORef)

import SDL3.High.Init (Version)
import SDL3.High.Render (Renderer)
import SDL3.High.Window (Window)

-- | What 'SDL3.High.App.runApp' provides to an application's callbacks.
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
