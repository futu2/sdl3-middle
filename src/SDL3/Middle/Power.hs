-- | Battery and power state.
--
-- A desktop machine usually has no battery, so this is only interesting on a
-- laptop or a handheld. The two readings answer different questions: 'powerState'
-- says whether the machine is on battery or plugged in, and 'batteryLevel'
-- says how much is left. Either can be unknown — SDL reports what the OS
-- chooses to expose, and some systems expose nothing.
module SDL3.Middle.Power
  ( -- * Reading
    powerInfo
  , PowerInfo (..)
  , powerState
  , batteryLevel

    -- * Classification
  , PowerState (..)
  , onBattery
  , isCharging
  , hasBattery
  ) where

import Foreign.Marshal.Alloc (alloca)
import Foreign.Storable (peek)

import SDL3.Sys.Power qualified as SDL

-- | How the machine is powered, and how much charge is left.
data PowerInfo = PowerInfo
  { -- | Whether the machine is on battery, plugged in, or something else.
    state :: !PowerState
  , -- | Percentage remaining, or 'Nothing' when the OS does not say.
    level :: !(Maybe Int)
  , -- | Estimated seconds of battery life left, or 'Nothing' when unavailable.
    secondsLeft :: !(Maybe Int)
  }
  deriving stock (Eq, Show)

-- | How the machine is currently powered.
data PowerState
  = -- | SDL could not determine the state.
    PowerUnknown
  | -- | Running on battery.
    PowerOnBattery
  | -- | Plugged in with no battery available.
    PowerNoBattery
  | -- | Plugged in and charging.
    PowerCharging
  | -- | Plugged in and fully charged.
    PowerCharged
  | -- | SDL hit an error reading the state.
    PowerError
  deriving stock (Eq, Ord, Show, Enum, Bounded)

-- | Read the machine's power state. The readings are estimates, and calls to
-- this function must not run concurrently.
powerInfo :: IO PowerInfo
powerInfo =
  alloca \secondsPtr -> alloca \levelPtr -> do
    raw <- SDL.getPowerInfoSafe secondsPtr levelPtr
    percent <- peek levelPtr
    seconds <- peek secondsPtr
    pure
      PowerInfo
        { state = toState raw
        , level = if percent < 0 then Nothing else Just (fromIntegral percent)
        , secondsLeft = if seconds < 0 then Nothing else Just (fromIntegral seconds)
        }

toState :: SDL.SDL_PowerState -> PowerState
toState raw
  | raw == SDL.SDL_POWERSTATE_ON_BATTERY = PowerOnBattery
  | raw == SDL.SDL_POWERSTATE_NO_BATTERY = PowerNoBattery
  | raw == SDL.SDL_POWERSTATE_CHARGING = PowerCharging
  | raw == SDL.SDL_POWERSTATE_CHARGED = PowerCharged
  | raw == SDL.SDL_POWERSTATE_ERROR = PowerError
  | otherwise = PowerUnknown

-- | Just the state, for callers that do not care about the numbers.
powerState :: IO PowerState
powerState = (.state) <$> powerInfo

-- | Just the battery percentage, if the OS reports one.
batteryLevel :: IO (Maybe Int)
batteryLevel = (.level) <$> powerInfo

-- | Is the machine running on battery?
onBattery :: PowerInfo -> Bool
onBattery info = info.state == PowerOnBattery

-- | Is the machine plugged in and charging?
isCharging :: PowerInfo -> Bool
isCharging info = info.state == PowerCharging

-- | Does this machine have a battery at all?
--
-- A desktop reports 'PowerNoBattery' or 'PowerUnknown'; a laptop reports one
-- of the battery states.
hasBattery :: PowerInfo -> Bool
hasBattery info = case info.state of
  PowerOnBattery -> True
  PowerCharging -> True
  PowerCharged -> True
  _ -> False
