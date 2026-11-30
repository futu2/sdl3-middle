-- | GPU device availability.
--
-- SDL3's GPU API is a full graphics layer — shader pipelines, command buffers,
-- render and compute passes, transfer passes. Wrapping it properly is a large
-- piece of work, and this module does not attempt it yet. What it does offer is
-- the part an application needs in order to decide whether to use a GPU path at
-- all: whether a device can be created, and which drivers SDL can reach.
--
-- > drivers <- availableDrivers
-- > when (null drivers) (fallBackToSoftwareRenderer)
module SDL3.High.Gpu
  ( -- * Availability
    availableDrivers
  , DeviceInfo (..)
  , deviceInfo

    -- * Shader formats
  , ShaderFormat (..)
  ) where

import Control.Exception (SomeException, try)
import Data.Text (Text)
import Foreign.C.Types (CChar)
import Data.Bits ((.|.))
import Data.Text qualified as Data.Text
import Foreign.Ptr (Ptr, nullPtr)

import SDL3.High.Internal (constPtr, peekTextConst)
import SDL3.Sys.Gpu qualified as SDL

-- | The shader binary formats SDL can load.
--
-- Which one is usable depends on the backend: Vulkan takes SPIR-V, D3D12 takes
-- DXIL, Metal takes MSL or a metallib. A portable program asks for all of them
-- and lets SDL pick.
data ShaderFormat
  = SpirV
  | Dxbc
  | Dxil
  | Msl
  | MetalLib
  deriving stock (Eq, Ord, Show, Enum, Bounded)

shaderFormatFlag :: ShaderFormat -> SDL.SDL_GPUShaderFormat
shaderFormatFlag format = case format of
  SpirV -> SDL.SDL_GPU_SHADERFORMAT_SPIRV
  Dxbc -> SDL.SDL_GPU_SHADERFORMAT_DXBC
  Dxil -> SDL.SDL_GPU_SHADERFORMAT_DXIL
  Msl -> SDL.SDL_GPU_SHADERFORMAT_MSL
  MetalLib -> SDL.SDL_GPU_SHADERFORMAT_METALLIB

-- | What a device creation attempt says about this machine.
data DeviceInfo = DeviceInfo
  { -- | Driver names SDL can offer, e.g. @"vulkan"@ or @"metal"@.
    drivers :: ![Text]
  , -- | Did a device actually open?
    --
    -- A machine can list a driver and still fail to open a device — a missing
    -- ICD, a driver without the needed features, a headless session.
    deviceCreated :: !Bool
  , -- | Why it failed, when it did.
    failure :: !(Maybe Text)
  }
  deriving stock (Eq, Show)

-- | Ask SDL what GPU support this machine has.
--
-- This opens and immediately closes a device, so it is a probe rather than
-- something to call every frame.
deviceInfo :: IO DeviceInfo
deviceInfo = do
  count <- SDL.getNumGPUDriversSafe
  names <- mapM driverName [0 .. count - 1]
  attempt <-
    try @SomeException
      ( SDL.createGPUDeviceSafe allFormats False (constPtr (nullPtr :: Ptr CChar))
      )
  case attempt of
    Left exception ->
      pure
        DeviceInfo
          { drivers = names
          , deviceCreated = False
          , failure = Just (Data.Text.pack (show exception))
          }
    Right device
      | device == nullPtr ->
          pure
            DeviceInfo
              { drivers = names
              , deviceCreated = False
              , failure = Just "SDL_CreateGPUDevice returned NULL"
              }
      | otherwise -> do
          SDL.destroyGPUDeviceSafe device
          pure DeviceInfo {drivers = names, deviceCreated = True, failure = Nothing}
 where
  driverName index = do
    raw <- SDL.getGPUDriverSafe (fromIntegral index)
    peekTextConst raw

-- | Every format at once; SDL picks one the backend supports.
allFormats :: SDL.SDL_GPUShaderFormat
allFormats =
  foldr1
    (.|.)
    (map shaderFormatFlag [minBound .. maxBound])

-- | The driver names this machine offers.
availableDrivers :: IO [Text]
availableDrivers = (.drivers) <$> deviceInfo
