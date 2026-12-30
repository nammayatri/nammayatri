{-# LANGUAGE ApplicativeDo #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Domain.Types.SavedReqLocation where

import qualified BecknV2.FRFS.Enums
import Data.Aeson
import qualified Domain.Types.Merchant
import qualified Domain.Types.MerchantOperatingCity
import qualified Domain.Types.Person
import qualified Domain.Types.ServiceTierType
import qualified Kernel.Beam.Lib.UtilsTH
import Kernel.Prelude
import qualified Kernel.Types.Id
import qualified Kernel.Utils.TH
import qualified Tools.Beam.UtilsTH

data SavedReqLocation = SavedReqLocation
  { activityPushToken :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    activityStartedAt :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    area :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    areaCode :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    building :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    city :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    country :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    createdAt :: Kernel.Prelude.UTCTime,
    door :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    fromStopCode :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    id :: Kernel.Types.Id.Id Domain.Types.SavedReqLocation.SavedReqLocation,
    isMoved :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    kind :: Kernel.Prelude.Maybe Domain.Types.SavedReqLocation.SavedReqLocationKind,
    lat :: Kernel.Prelude.Double,
    liveShard :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    locationName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    lon :: Kernel.Prelude.Double,
    merchantId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Merchant.Merchant),
    merchantOperatingCityId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity),
    notifyOnce :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    notifyOnceDate :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    placeId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    preferredServiceTierType :: Kernel.Prelude.Maybe Domain.Types.ServiceTierType.ServiceTierType,
    recurrenceRuleDays :: Kernel.Prelude.Maybe [Kernel.Prelude.Int],
    reminderScheduleVersion :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    reminderServiceTiers :: Kernel.Prelude.Maybe [BecknV2.FRFS.Enums.ServiceTierType],
    reminderTime :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    reminderWindowMins :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    riderGeoHash :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    riderId :: Kernel.Types.Id.Id Domain.Types.Person.Person,
    routeCode :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    state :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    street :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    tag :: Kernel.Prelude.Text,
    updatedAt :: Kernel.Prelude.UTCTime,
    ward :: Kernel.Prelude.Maybe Kernel.Prelude.Text
  }
  deriving (Generic, Show, FromJSON, ToJSON)

data SavedReqLocationAPIEntity = SavedReqLocationAPIEntity
  { area :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    areaCode :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    building :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    city :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    country :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    door :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    fromStopCode :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    kind :: Kernel.Prelude.Maybe Domain.Types.SavedReqLocation.SavedReqLocationKind,
    lat :: Kernel.Prelude.Double,
    locationName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    lon :: Kernel.Prelude.Double,
    placeId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    preferredServiceTierType :: Kernel.Prelude.Maybe Domain.Types.ServiceTierType.ServiceTierType,
    routeCode :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    state :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    street :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    tag :: Kernel.Prelude.Text,
    ward :: Kernel.Prelude.Maybe Kernel.Prelude.Text
  }
  deriving (Generic, FromJSON, ToJSON, Show, ToSchema)

data SavedReqLocationKind
  = PLACE
  | BUS_ROUTE
  | FAVOURITE_BUS
  deriving (Show, Eq, Ord, Read, Generic, ToJSON, FromJSON, ToSchema, ToParamSchema)

$(Kernel.Beam.Lib.UtilsTH.mkBeamInstancesForEnumAndList ''SavedReqLocationKind)

$(Kernel.Utils.TH.mkFromHttpInstanceForEnum ''SavedReqLocationKind)

$(Kernel.Utils.TH.mkToHttpInstanceForEnum ''SavedReqLocationKind)
