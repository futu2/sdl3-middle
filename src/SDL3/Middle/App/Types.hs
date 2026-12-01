-- | The monad an application's callbacks run in.
--
-- The raw loop hands each callback an environment and the current state, and
-- expects the next state back. That shape works, but every example ends up
-- threading both arguments by hand:
--
-- > appFrame = \env state -> do
-- >   clear env.renderer black
-- >   pure state
--
-- 'AppT' packages the two as ordinary reader and state effects, so the same
-- callback reads:
--
-- > appFrame = do
-- >   renderer <- rendererOf
-- >   liftApp (clear renderer black)
--
-- Nothing about the loop changes; the application just stops carrying the
-- arguments around.
module SDL3.Middle.App.Types
  ( AppT
  , AppM
  , runAppT
  , askEnv
  , asksEnv
  , getState
  , putState
  , modifyState
  , liftApp
  , rendererOf
  , windowOf
  ) where

import Control.Monad.IO.Class (MonadIO (..))
import Control.Monad.Reader (MonadReader, ReaderT, ask, asks, runReaderT)
import Control.Monad.State.Strict (MonadState, StateT, get, put, runStateT)

import SDL3.Middle.App.Env (AppEnv (..))
import SDL3.Middle.Render (Renderer)
import SDL3.Middle.Window (Window)

-- | An application callback: a reader over the process environment, a state
-- over the application's own world, and 'IO' underneath for everything SDL
-- does.
newtype AppT state m a = AppT (ReaderT AppEnv (StateT state m) a)
  deriving newtype
    ( Functor
    , Applicative
    , Monad
    , MonadIO
    , MonadReader AppEnv
    , MonadState state
    )

-- | The usual case: 'AppT' straight over 'IO'.
type AppM state = AppT state IO

-- | Run a callback with an environment and an initial state.
--
-- Returns the callback's result together with the state it left behind, which
-- is exactly what the loop needs.
runAppT :: AppT state m a -> AppEnv -> state -> m (a, state)
runAppT (AppT action) env state = runStateT (runReaderT action env) state

-- | The environment.
askEnv :: MonadReader AppEnv m => m AppEnv
askEnv = ask

-- | Project a field out of the environment.
asksEnv :: MonadReader AppEnv m => (AppEnv -> b) -> m b
asksEnv = asks

-- | The application's current state.
getState :: MonadState state m => m state
getState = get

-- | Replace the application's state.
putState :: MonadState state m => state -> m ()
putState = put

-- | Update the application's state through a pure function.
modifyState :: MonadState state m => (state -> state) -> m ()
modifyState f = get >>= put . f

-- | Run a plain 'IO' action.
liftApp :: MonadIO m => IO a -> m a
liftApp = liftIO

-- | The renderer from the environment.
rendererOf :: MonadReader AppEnv m => m Renderer
rendererOf = asks (.renderer)

-- | The window from the environment.
windowOf :: MonadReader AppEnv m => m Window
windowOf = asks (.window)
