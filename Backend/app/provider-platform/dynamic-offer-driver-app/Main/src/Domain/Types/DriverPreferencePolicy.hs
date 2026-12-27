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

data PreferenceValue
  = ToggleValue Bool
  | AutoAssignTiers
  | -- | Each tier the vehicle serves is set by its own entry in perTier, else by allOn/allAutoAssign.
    ServedTiers {allOn :: Maybe Bool, allAutoAssign :: Bool, perTier :: [TierSetting]}
  deriving (Eq, Show, Generic, ToJSON, FromJSON, ToSchema)

-- | What a lock sets one tier to. A hidden tier is left out of the driver's tier screen; it still counts as the lock sets it.
data TierSetting = TierSetting {tier :: ServiceTierType, isOn :: Bool, autoAssign :: Bool, hidden :: Bool}
  deriving (Eq, Show, Generic, ToJSON, ToSchema)

-- | A rule stored before tiers could be hidden has no "hidden": it is not hidden.
instance FromJSON TierSetting where
  parseJSON = A.withObject "TierSetting" $ \o ->
    TierSetting <$> o A..: "tier" <*> o A..: "isOn" <*> o A..: "autoAssign" <*> o .:? "hidden" .!= False

data RuleMode = Locked | DefaultOnJoin
  deriving (Eq, Show, Generic, ToJSON, FromJSON, ToSchema)

data PreferenceRule = PreferenceRule
  { preference :: DriverPreference,
    mode :: RuleMode,
    value :: Maybe PreferenceValue,
    -- Ops-authored text the driver app shows when this lock blocks a change (e.g. names the
    -- campaign/fleet). Data-driven so a new DriverPreference needs no FE change; gated by showToDriver.
    message :: Maybe Text,
    showToDriver :: Bool
  }
  deriving (Eq, Show, Generic, ToJSON, ToSchema)

-- | Defaults message/showToDriver so policies stored before these fields were added still parse.
instance FromJSON PreferenceRule where
  parseJSON = A.withObject "PreferenceRule" $ \o ->
    PreferenceRule
      <$> o A..: "preference"
      <*> o A..: "mode"
      <*> o .:? "value"
      <*> o .:? "message"
      <*> o .:? "showToDriver" .!= False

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
    lockedTiers :: Maybe [ServiceTierType],
    -- Data-driven lock reason for the driver app: the ops-authored text and whether to surface it.
    -- A new DriverPreference needs no FE change — FE just renders these for whatever controls it gets.
    message :: Maybe Text,
    showToDriver :: Bool
  }
  deriving (Eq, Show, Generic, ToJSON, FromJSON, ToSchema)
