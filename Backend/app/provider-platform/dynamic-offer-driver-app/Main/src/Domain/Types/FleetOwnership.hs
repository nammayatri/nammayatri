{-# LANGUAGE TemplateHaskell #-}

-- | Fleet type and the ownership it implies for drivers attached to the fleet.
-- Lives in its own module (not in the generated FleetOwnerInformation) so that
-- DriverInformation can carry these values without an import cycle
-- (FleetOwnerInformation already imports DriverInformation).
module Domain.Types.FleetOwnership where

import qualified Dashboard.Common.VehicleOwnership as DVO
import Data.Aeson
import Data.OpenApi (ToSchema (..))
import qualified Data.Text as T
import qualified Domain.Types.Person as DP
import Kernel.Prelude
import qualified Kernel.Storage.ClickhouseV2 as CH
import Kernel.Utils.TH
import qualified Text.Show (show)
import Tools.Beam.UtilsTH

data FleetType = RENTAL_FLEET | NORMAL_FLEET | BUSINESS_FLEET | NORMAL_PRIVATE_VEHICLE_FLEET | DRIVER_PAID_FLEET
  deriving (Eq, Ord, Show, Read, Generic, ToJSON, FromJSON, ToSchema, ToParamSchema, Bounded, Enum)

data FleetOnboardingType = AnyFleet | Fleet FleetType
  deriving (Eq, Ord, Generic)

instance Show FleetOnboardingType where
  show = \case
    AnyFleet -> "AnyFleet"
    Fleet fleetType -> "Fleet_" <> show fleetType

instance Read FleetOnboardingType where
  readsPrec _ input = [(fleetOnboardingType, rest) | (token, rest) <- lex input, Just fleetOnboardingType <- [fleetOnboardingTypeFromTokens (T.splitOn "_" (T.pack token))]]

fleetOnboardingTypeFromTokens :: [Text] -> Maybe FleetOnboardingType
fleetOnboardingTypeFromTokens = \case
  ["AnyFleet"] -> Just AnyFleet
  "Fleet" : fleetType -> Fleet <$> readMaybe (T.unpack (T.intercalate "_" fleetType))
  _ -> Nothing

instance ToJSON FleetOnboardingType where
  toJSON = String . show

instance FromJSON FleetOnboardingType where
  parseJSON = withText "FleetOnboardingType" $ maybe (fail "invalid FleetOnboardingType") pure . fleetOnboardingTypeFromTokens . T.splitOn "_"

instance ToSchema FleetOnboardingType where
  declareNamedSchema _ = declareNamedSchema (Proxy :: Proxy Text)

data OnboardingType = Individual VehicleType DVO.VehicleOwnership CompanyOwnership | FleetOnboarding FleetOnboardingType
  deriving (Eq, Ord, Generic)

instance Show OnboardingType where
  show = \case
    Individual vehicleType vehicleOwnership companyOwnership -> T.unpack $ T.intercalate "_" ["Individual", show vehicleType, show vehicleOwnership, show companyOwnership]
    FleetOnboarding fleetOnboardingType -> show fleetOnboardingType

instance Read OnboardingType where
  readsPrec _ input = [(onboardingType, rest) | (token, rest) <- lex input, Just onboardingType <- [onboardingTypeFromText token]]

onboardingTypeFromText :: String -> Maybe OnboardingType
onboardingTypeFromText token = case T.splitOn "_" (T.pack token) of
  ["Individual", vehicleType, vehicleOwnership, companyOwnership] -> Individual <$> readMaybe (T.unpack vehicleType) <*> readMaybe (T.unpack vehicleOwnership) <*> readMaybe (T.unpack companyOwnership)
  tokens -> FleetOnboarding <$> fleetOnboardingTypeFromTokens tokens

instance ToJSON OnboardingType where
  toJSON = String . show

instance FromJSON OnboardingType where
  parseJSON = withText "OnboardingType" $ maybe (fail "invalid OnboardingType") pure . onboardingTypeFromText . T.unpack

instance ToSchema OnboardingType where
  declareNamedSchema _ = declareNamedSchema (Proxy :: Proxy Text)

data VehicleType = Private | Commercial
  deriving (Eq, Ord, Show, Read, Generic, ToJSON, FromJSON, ToSchema, ToParamSchema, Bounded, Enum)

-- | Who the driver's business belongs to for finance: the driver themself or the fleet.
data CompanyOwnership = NoCompany | DriverOwned | FleetOwned
  deriving (Eq, Ord, Show, Read, Generic, ToJSON, FromJSON, ToSchema, ToParamSchema, Bounded, Enum)

instance CH.ClickhouseValue FleetType

instance CH.ClickhouseValue VehicleType

instance CH.ClickhouseValue CompanyOwnership

$(mkHttpInstancesForEnum ''FleetType)

$(mkHttpInstancesForEnum ''VehicleType)

$(mkHttpInstancesForEnum ''CompanyOwnership)

$(mkBeamInstancesForEnumAndList ''FleetType)

$(mkBeamInstancesForEnumAndList ''VehicleType)

$(mkBeamInstancesForEnumAndList ''FleetOnboardingType)

$(mkBeamInstancesForEnumAndList ''OnboardingType)

$(mkBeamInstancesForEnumAndList ''CompanyOwnership)

individualBaseOnboardingType :: OnboardingType
individualBaseOnboardingType = Individual Commercial DVO.DriverOwned NoCompany

fleetTypeDims :: FleetType -> (VehicleType, DVO.VehicleOwnership, CompanyOwnership)
fleetTypeDims = \case
  RENTAL_FLEET -> (Commercial, DVO.FleetOwned, DriverOwned)
  BUSINESS_FLEET -> (Commercial, DVO.FleetOwned, FleetOwned)
  NORMAL_PRIVATE_VEHICLE_FLEET -> (Private, DVO.FleetOwned, NoCompany)
  NORMAL_FLEET -> (Commercial, DVO.FleetOwned, NoCompany)
  DRIVER_PAID_FLEET -> (Commercial, DVO.DriverOwned, DriverOwned)

onboardingTypeDims :: OnboardingType -> (VehicleType, DVO.VehicleOwnership, CompanyOwnership)
onboardingTypeDims = \case
  Individual vehicleType vehicleOwnership companyOwnership -> (vehicleType, vehicleOwnership, companyOwnership)
  FleetOnboarding AnyFleet -> fleetTypeDims BUSINESS_FLEET
  FleetOnboarding (Fleet fleetType) -> fleetTypeDims fleetType

onboardingVehicleType :: OnboardingType -> VehicleType
onboardingVehicleType onboardingType = let (vehicleType, _, _) = onboardingTypeDims onboardingType in vehicleType

onboardingVehicleOwnership :: OnboardingType -> DVO.VehicleOwnership
onboardingVehicleOwnership onboardingType = let (_, vehicleOwnership, _) = onboardingTypeDims onboardingType in vehicleOwnership

onboardingCompanyOwnership :: OnboardingType -> CompanyOwnership
onboardingCompanyOwnership onboardingType = let (_, _, companyOwnership) = onboardingTypeDims onboardingType in companyOwnership

fleetCompanyOwnershipOf :: Maybe FleetType -> CompanyOwnership
fleetCompanyOwnershipOf = maybe NoCompany (onboardingCompanyOwnership . FleetOnboarding . Fleet)

isNormalFleet :: FleetType -> Bool
isNormalFleet = \case
  NORMAL_FLEET -> True
  NORMAL_PRIVATE_VEHICLE_FLEET -> True
  DRIVER_PAID_FLEET -> True
  RENTAL_FLEET -> False
  BUSINESS_FLEET -> False

isFleetOnboardingType :: OnboardingType -> Bool
isFleetOnboardingType = \case
  Individual {} -> False
  _ -> True

isFleetRole :: DP.Role -> Bool
isFleetRole = \case
  DP.FLEET_OWNER -> True
  DP.FLEET_BUSINESS -> True
  _ -> False
