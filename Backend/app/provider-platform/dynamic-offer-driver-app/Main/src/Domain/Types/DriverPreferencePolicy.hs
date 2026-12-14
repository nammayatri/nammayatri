module Domain.Types.DriverPreferencePolicy where

import Data.Aeson ((.!=), (.:?))
import qualified Data.Aeson as A
import qualified Data.Aeson.Types as A
import Domain.Types.Common (ServiceTierType)
import Kernel.Prelude

data DriverPreference
  = ServiceTier
  | AirConditioned
  | IntraCity
  | InterCity
  | Rental
  | TripDistance
  | AreaPreference
  | CashRide
  deriving (Eq, Ord, Show, Read, Enum, Bounded, Generic, ToJSON, FromJSON, ToSchema)

data PreferenceValue = ToggleValue Bool | AutoAssignTiers
  deriving (Eq, Show, Generic, ToJSON, FromJSON, ToSchema)

data RuleMode = Locked | DefaultOnJoin
  deriving (Eq, Show, Generic, ToJSON, FromJSON, ToSchema)

data PreferenceRule = PreferenceRule {preference :: DriverPreference, mode :: RuleMode, value :: Maybe PreferenceValue}
  deriving (Eq, Show, Generic, ToJSON, FromJSON, ToSchema)

data PreferencePolicy = PreferencePolicy {hidden :: [DriverPreference], rules :: [PreferenceRule]}
  deriving (Eq, Show, Generic, ToJSON, ToSchema)

instance FromJSON PreferencePolicy where
  parseJSON = A.withObject "PreferencePolicy" $ \o ->
    PreferencePolicy <$> o .:? "hidden" .!= [] <*> o .:? "rules" .!= []

decodeStoredPolicy :: A.Value -> Maybe PreferencePolicy
decodeStoredPolicy = A.parseMaybe $
  A.withObject "PreferencePolicy" $ \o -> do
    hidden <- readable <$> o .:? "hidden" .!= []
    rules <- readable <$> o .:? "rules" .!= []
    pure PreferencePolicy {hidden, rules}
  where
    readable :: FromJSON a => [A.Value] -> [a]
    readable = mapMaybe (A.parseMaybe parseJSON)

data PreferenceControl = PreferenceControl
  { preference :: DriverPreference,
    locked :: Bool,
    hidden :: Bool,
    lockedValue :: Maybe PreferenceValue,
    lockedTiers :: Maybe [ServiceTierType]
  }
  deriving (Eq, Show, Generic, ToJSON, FromJSON, ToSchema)
