-- | What a fleet locks, hides or defaults for its drivers (fleet_config.preference_policy). The JSON is both the
-- /fleet/config wire format and the stored jsonb, so constructor and field names must stay stable.
module Domain.Types.DriverPreferencePolicy where

import Data.Aeson ((.!=), (.:?))
import qualified Data.Aeson as A
import qualified Data.Aeson.Types as A
import Domain.Types.Common (ServiceTierType)
import Kernel.Prelude

data DriverPreference = ServiceTier | AirConditioned | IntraCity | InterCity | Rental | TripDistance | AreaPreference | CashRide
  deriving (Eq, Ord, Show, Read, Enum, Bounded, Generic, ToJSON, FromJSON, ToSchema)

data PreferenceValue = ToggleValue Bool | AutoAssignTiers
  deriving (Eq, Show, Generic, ToJSON, FromJSON, ToSchema)

-- | Locked: the driver can't move the preference away from the value (no value: can't change it at all).
-- DefaultOnJoin: the value is set when the driver joins the fleet or gets a vehicle; the driver may change it later.
data RuleMode = Locked | DefaultOnJoin
  deriving (Eq, Show, Generic, ToJSON, FromJSON, ToSchema)

data PreferenceRule = PreferenceRule {preference :: DriverPreference, mode :: RuleMode, value :: Maybe PreferenceValue}
  deriving (Eq, Show, Generic, ToJSON, FromJSON, ToSchema)

data PreferencePolicy = PreferencePolicy {hidden :: [DriverPreference], rules :: [PreferenceRule]}
  deriving (Eq, Show, Generic, ToJSON, ToSchema)

-- | Strict, for requests: an entry this build can't read fails the save.
instance FromJSON PreferencePolicy where
  parseJSON = A.withObject "PreferencePolicy" $ \o ->
    PreferencePolicy <$> o .:? "hidden" .!= [] <*> o .:? "rules" .!= []

-- | Tolerant, for the stored column: skips entries this build can't read (added by a newer release).
decodeStoredPolicy :: A.Value -> Maybe PreferencePolicy
decodeStoredPolicy = A.parseMaybe $
  A.withObject "PreferencePolicy" $ \o -> do
    hidden <- readable <$> o .:? "hidden" .!= []
    rules <- readable <$> o .:? "rules" .!= []
    pure PreferencePolicy {hidden, rules}
  where
    readable :: FromJSON a => [A.Value] -> [a]
    readable = mapMaybe (A.parseMaybe parseJSON)

-- | One entry per preference in the driver's tier GET. lockedTiers: ServiceTier only, the tiers its lock protects.
data PreferenceControl = PreferenceControl
  { preference :: DriverPreference,
    locked :: Bool,
    hidden :: Bool,
    lockedValue :: Maybe PreferenceValue,
    lockedTiers :: Maybe [ServiceTierType]
  }
  deriving (Eq, Show, Generic, ToJSON, FromJSON, ToSchema)
