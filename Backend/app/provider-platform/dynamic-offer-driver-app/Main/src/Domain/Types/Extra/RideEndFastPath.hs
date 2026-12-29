{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Domain.Types.Extra.RideEndFastPath where

import Data.Aeson (withObject, (.!=), (.:?))
import qualified Data.Aeson.Types as A
import qualified Data.HashMap.Strict as HM
import Kernel.Prelude

-- | How much of the faster ride end a city runs. Each level includes the ones before it.
data RideEndLevel
  = -- | 0: every read at its old place.
    ReadInPlace
  | -- | 1: everything a ride end reads is loaded once, side by side.
    LoadOnce
  | -- | 2: every ride-end change: what the driver does not need in the reply is done beside the save or after it.
    AllChanges
  deriving stock (Eq, Ord, Show, Generic)

instance ToJSON RideEndLevel where
  toJSON level = toJSON @Int $ case level of
    ReadInPlace -> 0
    LoadOnce -> 1
    AllChanges -> 2

-- | A level this build does not know turns the fast path off instead of failing the whole config.
instance FromJSON RideEndLevel where
  parseJSON value = pure $ case A.parseMaybe (A.parseJSON @Int) value of
    Just 1 -> LoadOnce
    Just 2 -> AllChanges
    _ -> ReadInPlace

data RideEndFastPathConfig = RideEndFastPathConfig
  { defaultLevel :: RideEndLevel,
    -- | Keyed by merchant operating city id.
    cityLevels :: HM.HashMap Text RideEndLevel
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON)

instance FromJSON RideEndFastPathConfig where
  parseJSON = withObject "RideEndFastPathConfig" $ \o -> do
    defaultLevel <- o .:? "defaultLevel" .!= ReadInPlace
    cityLevels <- o .:? "cityLevels" .!= HM.empty
    pure RideEndFastPathConfig {defaultLevel, cityLevels}

fastPathOff :: RideEndFastPathConfig
fastPathOff = RideEndFastPathConfig {defaultLevel = ReadInPlace, cityLevels = HM.empty}
