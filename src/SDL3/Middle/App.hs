-- | The application loop.
--
-- Nearly every SDL program is the same shape: bring up a window and renderer,
-- drain events, draw a frame, repeat until the user quits. Writing that out by
-- hand means repeating the same fifteen lines of setup, getting the teardown
-- order right, and remembering to handle 'Quit' — and a program that forgets
-- needs a force-kill.
--
-- This module packages the shape once. An application supplies what it draws
-- and how it reacts; 'runApp' supplies the rest:
--
-- > data World = World {ball :: FPoint, speed :: FPoint}
-- >
-- > main :: IO ()
-- > main = runApp defaultConfig
-- >   { appTitle = "bounce"
-- >   , appSize = Size 640 480
-- >   , appInit = \_ -> pure (World (FPoint 100 100) (FPoint 120 90))
-- >   , appFrame = \app world -> do
-- >       clear app.renderer black
-- >       setDrawColor app.renderer crimson
-- >       fillRect app.renderer (FRect world.ball.x world.ball.y 32 32)
-- >   }
--
-- The loop tears down in the right order whether or not a callback throws,
-- stops on 'Quit' or Escape, and paces frames to a target rate.
module SDL3.Middle.App
  ( -- * Description
    App (..)
  , AppEnv (..)
  , AppM
  , AppT
  , runAppT
  , runAppM
  , withAppMCallbacks
  , defaultConfig

    -- * Running
  , runApp
  , runAppWith
  , runFrames
  , runAppForFrames

    -- * Frame pacing
  , FrameRate
  , unlimited
  , atMost

    -- * Cooperative shutdown
  , requestQuit
  , quitting

    -- * Helpers
  , isQuitEvent
  ) where

import Control.Monad (foldM, when)
import Data.List (nub)
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.Text (Text)
import Prelude hiding (init)

import SDL3.Middle.Events (Event (..), WindowEventType (WindowCloseRequested), isKey, pollEvents)
import SDL3.Middle.App.Env (AppEnv (..))
import SDL3.Middle.Geometry (Size (..))
import SDL3.Middle.Init
  ( AppMetadata (..)
  , Subsystem (..)
  , getVersion
  , setAppMetadata
  , withSdl
  )
import SDL3.Middle.Key (Key, pattern KeyEscape)
import SDL3.Middle.App.Types (AppM, AppT, getState, putState, runAppT)
import SDL3.Middle.Render (present, setLogicalSize, withRenderer)
import SDL3.Middle.Time qualified as Time
import SDL3.Middle.Window (WindowConfig (..), defaultWindowConfig, flagResizable, withWindow)

-- | How fast to run the loop.
--
-- 'unlimited' spins as fast as the machine allows, which is right for a
-- benchmark and wrong for a desktop application: it will pin a core.
newtype FrameRate = FrameRate (Maybe Double)

-- | Draw as fast as possible.
unlimited :: FrameRate
unlimited = FrameRate Nothing

-- | Target a frame rate in frames per second.
atMost :: Double -> FrameRate
atMost fps
  | fps <= 0 = unlimited
  | otherwise = FrameRate (Just fps)

-- | An application: its startup state, and how it responds each frame.
--
-- The @state@ type is whatever the application needs. It is threaded through
-- the callbacks rather than kept in mutable globals, so an application with
-- little state can use @()@.
data App state = App
  { -- | Window title, also used as the application name.
    appTitle :: Text
  , -- | Window size in pixels.
    appSize :: Size
  , -- | Whether the window can be resized.
    appResizable :: Bool
  , -- | The initial state, built once the window and renderer exist.
    appInit :: AppEnv -> IO state
  , -- | Handle one event, returning the possibly updated state.
    appEvent :: AppEnv -> state -> Event -> IO state
  , -- | Draw one frame, returning the possibly updated state.
    --
    -- A frame that only draws returns its argument unchanged; a frame that
    -- advances an animation returns the new state, which is what lets time-based
    -- motion live here rather than in an 'IORef'.
    appFrame :: AppEnv -> state -> IO state
  , -- | SDL subsystems to bring up, in addition to video and events.
    --
    -- Audio, gamepads and joysticks each need their subsystem initialised
    -- before SDL will report them.
    appSubsystems :: [Subsystem]
  , -- | Target frame rate.
    appFrameRate :: FrameRate
  , -- | Stop after this many seconds. 'Nothing' runs until quit.
    --
    -- This is for the examples and for headless testing; a real application
    -- leaves it as 'Nothing'.
    appDuration :: Maybe Double
  }

-- | An application that runs until quit, at 60 fps, resizable, whose state
-- starts as the value you give it. Override any field with record update.
defaultConfig :: state -> App state
defaultConfig initialState =
  App
    { appTitle = "sdl3"
    , appSize = Size 640 480
    , appResizable = True
    , appInit = \_ -> pure initialState
    , appEvent = \_ state _ -> pure state
    , appFrame = \_ state -> pure state
    , appSubsystems = []
    , appFrameRate = atMost 60
    , appDuration = Nothing
    }

-- | Ask the loop to stop at the next frame boundary.
requestQuit :: AppEnv -> IO ()
requestQuit env = writeIORef env.quitRequested True

-- | Has a quit been requested?
quitting :: AppEnv -> IO Bool
quitting env = readIORef env.quitRequested

-- | Should the loop stop because of this event?
--
-- A window close request and Escape both count. Nothing else does: an
-- application that wants another key to quit handles it in 'appEvent' and
-- calls 'requestQuit'.
isQuitEvent :: Event -> Bool
isQuitEvent Quit = True
isQuitEvent (WindowEvent _ WindowCloseRequested) = True
isQuitEvent (KeyDown k) = isKey k escapeKey
isQuitEvent _ = False

escapeKey :: Key
escapeKey = KeyEscape

-- | An application whose callbacks run in 'AppM'.
--
-- Same loop, same guarantees, but the callbacks read the environment and the
-- state as effects instead of taking them as arguments:
--
-- > main :: IO ()
-- > main = runAppM
-- >   (defaultConfig {appTitle = "bounce"})
-- >   (pure (World (FPoint 100 100) (FPoint 120 90)))
-- >   react
-- >   frame
-- >
-- > react :: Event -> AppM World ()
-- > react = \case
-- >   KeyDown k | isKey k KeySpace -> modifyState jump
-- >   _ -> pure ()
-- >
-- > frame :: AppM World ()
-- > frame = do
-- >   renderer <- rendererOf
-- >   world <- getState
-- >   liftApp (draw renderer world)
--
-- The quit keys are handled by the loop itself, so @react@ does not have to
-- check for them.
runAppM
  :: App state
  -- ^ The description, minus the callbacks.
  -> AppM state ()
  -- ^ Produce the initial state.
  -> (Event -> AppM state ())
  -- ^ Handle one event.
  -> AppM state ()
  -- ^ Draw one frame, updating the state if the frame advances anything.
  -> IO ()
runAppM description initialise react frame =
  runApp (withAppMCallbacks description initialise react frame)

-- | Install monadic callbacks on an app description for use with any runner.
withAppMCallbacks
  :: App state -> AppM state () -> (Event -> AppM state ()) -> AppM state () -> App state
withAppMCallbacks description initialise react frame =
  description
    { appInit = \env -> do
        (state, _) <- runAppT (initialise >> getState) env (error "runAppM: state read before it was built")
        pure state
    , appEvent = \env state event -> do
        (state', _) <- runAppT (putState state >> react event >> getState) env state
        pure state'
    , appFrame = \env state -> do
        (state', _) <- runAppT (putState state >> frame >> getState) env state
        pure state'
    }

-- | Run an application until it quits.
runApp :: App state -> IO ()
runApp = runAppWith (\_ -> pure ())

-- | Run an application, calling a hook once the window and renderer exist but
-- before the first frame.
--
-- The hook is where a program installs anything that needs the renderer, such
-- as a texture loaded from disk or a font atlas.
runAppWith :: (AppEnv -> IO ()) -> App state -> IO ()
runAppWith = runWithFrameBudget Nothing

runWithFrameBudget :: Maybe Int -> (AppEnv -> IO ()) -> App state -> IO ()
runWithFrameBudget budget setup app =
  withSdl (nub ([Video, Events] <> app.appSubsystems)) do
    setAppMetadata
      AppMetadata
        { name = app.appTitle
        , version = "1.0"
        , identifier = "com.example." <> app.appTitle
        }
    withWindow (windowConfig app) \win ->
      withRenderer win \renderer -> do
        setLogicalSize renderer app.appSize
        quitRef <- newIORef False
        version <- getVersion
        let env = AppEnv {window = win, renderer = renderer, sdlVersion = version, quitRequested = quitRef}
        setup env
        state <- app.appInit env
        startedAt <- Time.now
        loop env app startedAt budget state

-- | The loop proper. @startedAt@ anchors 'appDuration'.
loop :: AppEnv -> App state -> Time.Nanos -> Maybe Int -> state -> IO ()
loop env app startedAt budget state = when (maybe True (> 0) budget) do
  frameStart <- Time.now
  events <- pollEvents
  state' <- foldM (app.appEvent env) state events
  when (any isQuitEvent events) (requestQuit env)
  askedToQuit <- quitting env
  if askedToQuit
    then pure ()
    else do
      state'' <- app.appFrame env state'
      present env.renderer
      done <- quitting env
      when (not done && maybe True (> 1) budget) do
        case app.appFrameRate of
          FrameRate Nothing -> pure ()
          FrameRate (Just fps) -> do
            elapsed <- Time.nanosSince frameStart
            Time.limitFrameRate fps elapsed
        stillRunning <- withinDuration app startedAt
        when stillRunning (loop env app startedAt (subtract 1 <$> budget) state'')

-- | Has a bounded run used up its time?
withinDuration :: App state -> Time.Nanos -> IO Bool
withinDuration app startedAt = case app.appDuration of
  Nothing -> pure True
  Just seconds -> do
    runFor <- Time.toSeconds <$> Time.nanosSince startedAt
    pure (runFor < seconds)

-- | Draw at most @count@ frames using the regular application loop, but
-- without frame pacing or a wall-clock deadline. The app can still quit early.
-- Select a headless SDL video driver when running without a display.
runFrames :: Int -> App state -> IO ()
runFrames count app =
  runWithFrameBudget (Just count) (const (pure ()))
    app {appFrameRate = unlimited, appDuration = Nothing}

-- | Limit the regular app loop to @count@ frames while retaining its pacing.
-- Useful for timed animations and demos that need processing time between frames.
runAppForFrames :: Int -> App state -> IO ()
runAppForFrames count = runWithFrameBudget (Just count) (const (pure ()))

-- | The window a given 'App' asks for.
windowConfig :: App state -> WindowConfig
windowConfig app =
  defaultWindowConfig
    { title = app.appTitle
    , size = app.appSize
    , flags = if app.appResizable then flagResizable else mempty
    }
