-- | Time: clocks, frame pacing, and sleeping.
--
-- A frame loop needs to know how long the previous frame took, and it usually
-- needs to stop running at unbounded speed. This module provides both:
--
-- > start <- now
-- > -- ... draw ...
-- > elapsed <- nanosSince start
-- > limitFrameRate 60 elapsed
--
-- Durations are 'NominalDiffTime' so they can be added to 'UTCTime' and
-- printed, and the conversions to seconds ('toSeconds') and milliseconds
-- ('toMilliseconds') are right there.
module SDL3.Middle.Time
  ( -- * Clocks
    now
  , Nanos (..)
  , nanosSince
  , nanosToDiffTime
  , diffTimeToNanos

    -- * Frame pacing
  , frameDelay
  , limitFrameRate
  , sleepFor
  , sleepPrecise

    -- * Conversions
  , toSeconds
  , toMilliseconds
  , fromMilliseconds
  , fromSeconds

    -- * Raw counters
  , ticksMS
  , ticksNS
  , performanceCounter
  , performanceFrequency
  ) where

import Data.Word (Word64)
import Data.Time.Clock (NominalDiffTime)

import SDL3.Sys.Timer qualified as SDL

-- | A monotonic timestamp in nanoseconds, as reported by SDL.
--
-- It is only meaningful relative to other 'Nanos' values; the zero point is
-- SDL's initialisation, not the Unix epoch.
newtype Nanos = Nanos {unwrapNanos :: Word64}
  deriving stock (Eq, Ord, Show)

-- | Read the current monotonic clock.
now :: IO Nanos
now = Nanos <$> SDL.getTicksNS

-- | Time elapsed between two readings.
nanosSince :: Nanos -> IO NominalDiffTime
nanosSince (Nanos start) = do
  Nanos stop <- now
  pure (nanosToDiffTime (Nanos stop) - nanosToDiffTime (Nanos start))

-- | Convert nanoseconds to a duration.
nanosToDiffTime :: Nanos -> NominalDiffTime
nanosToDiffTime (Nanos n) = fromIntegral n / 1_000_000_000

-- | Convert a duration to nanoseconds.
diffTimeToNanos :: NominalDiffTime -> Nanos
diffTimeToNanos dt = Nanos (round (dt * 1_000_000_000))

-- | Convert to seconds.
toSeconds :: NominalDiffTime -> Double
toSeconds = realToFrac

-- | Convert to milliseconds.
toMilliseconds :: NominalDiffTime -> Double
toMilliseconds dt = realToFrac dt * 1000

-- | Build a duration from milliseconds.
fromMilliseconds :: Double -> NominalDiffTime
fromMilliseconds ms = realToFrac (ms / 1000)

-- | Build a duration from seconds.
fromSeconds :: Double -> NominalDiffTime
fromSeconds = realToFrac

-- | How long to wait at the end of a frame that is capped at a given rate.
--
-- Returns 'Nothing' when the frame already took at least as long as its
-- budget, which is the caller's cue to render another frame immediately
-- (catching up on a slow machine instead of falling further behind).
frameDelay :: Double -> NominalDiffTime -> Maybe NominalDiffTime
frameDelay fps elapsed
  | fps <= 0 = Nothing
  | budget > elapsed = Just (budget - elapsed)
  | otherwise = Nothing
 where
  budget = fromSeconds (1 / fps)

-- | Keep a frame loop at a fixed rate, given how long the frame took.
--
-- @
-- let target = 60
-- start <- now
-- ''... render ...''
-- elapsed <- nanosSince start
-- limitFrameRate target elapsed
-- @
--
-- A non-positive rate disables the limit.
limitFrameRate :: Double -> NominalDiffTime -> IO ()
limitFrameRate fps elapsed = case frameDelay fps elapsed of
  Nothing -> pure ()
  Just remaining -> sleepPrecise remaining

-- | Sleep for a duration using SDL's coarse millisecond timer.
sleepFor :: NominalDiffTime -> IO ()
sleepFor dt = SDL.delaySafe (round (toMilliseconds dt))

-- | Sleep for a duration using SDL's nanosecond-precision busy-wait.
--
-- More accurate than 'sleepFor' but it spins, so keep it to short waits. This
-- is what 'limitFrameRate' uses.
sleepPrecise :: NominalDiffTime -> IO ()
sleepPrecise dt = let Nanos n = diffTimeToNanos dt in SDL.delayPreciseSafe n

-- | Milliseconds since SDL initialised, truncated to whole milliseconds.
ticksMS :: IO Word64
ticksMS = SDL.getTicks

-- | Nanoseconds since SDL initialised.
ticksNS :: IO Word64
ticksNS = SDL.getTicksNS

-- | The high-resolution counter, for profiling.
performanceCounter :: IO Word64
performanceCounter = SDL.getPerformanceCounter

-- | Ticks per second of 'performanceCounter'.
performanceFrequency :: IO Word64
performanceFrequency = SDL.getPerformanceFrequency
