{-# LANGUAGE ApplicativeDo #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Domain.Types.ShuttleTrip where

import Data.Aeson
import qualified Data.Time
import qualified Domain.Types.Merchant
import qualified Domain.Types.MerchantOperatingCity
import qualified Domain.Types.Person
import qualified Kernel.Beam.Lib.UtilsTH
import Kernel.Prelude
import qualified Kernel.Types.Id
import qualified Kernel.Utils.TH
import qualified Tools.Beam.UtilsTH

data ShuttleTrip = ShuttleTrip
  { bppRideId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    chosenPlan :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    createdAt :: Data.Time.UTCTime,
    id :: Kernel.Types.Id.Id Domain.Types.ShuttleTrip.ShuttleTrip,
    merchantId :: Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    merchantOperatingCityId :: Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity,
    officeLat :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    officeLon :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    officeName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    officeStopCode :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    officeTime :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    personId :: Kernel.Types.Id.Id Domain.Types.Person.Person,
    routeId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    serviceDate :: Data.Time.Day,
    session :: Domain.Types.ShuttleTrip.ShuttleSession,
    status :: Domain.Types.ShuttleTrip.ShuttleTripStatus,
    stopCode :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    stopLat :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    stopLon :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    stopName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    stopTime :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    timeSlot :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    tripId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    updatedAt :: Data.Time.UTCTime
  }
  deriving (Generic, Show, ToJSON, FromJSON, ToSchema)

data ShuttleSession
  = MORNING
  | EVENING
  deriving (Show, (Eq), (Ord), (Read), (Generic), (ToJSON), (FromJSON), (ToSchema), (ToParamSchema))

data ShuttleTripStatus
  = SCHEDULED
  | CANCELLED
  | CONFIRMED
  deriving (Show, (Eq), (Ord), (Read), (Generic), (ToJSON), (FromJSON), (ToSchema), (ToParamSchema))

$(Kernel.Beam.Lib.UtilsTH.mkBeamInstancesForEnum (''ShuttleSession))

$(Kernel.Beam.Lib.UtilsTH.mkBeamInstancesForEnum (''ShuttleTripStatus))

$(Kernel.Utils.TH.mkHttpInstancesForEnum (''ShuttleSession))
