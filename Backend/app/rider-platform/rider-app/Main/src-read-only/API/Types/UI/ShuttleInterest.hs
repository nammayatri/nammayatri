{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Types.UI.ShuttleInterest where

import Data.OpenApi (ToSchema)
import qualified Data.Time
import qualified Data.Time.Calendar
import qualified Data.Time.LocalTime
import qualified Domain.Types.ShuttleInterest
import qualified Domain.Types.ShuttleTrip
import EulerHS.Prelude hiding (id)
import qualified Kernel.Prelude
import qualified Kernel.Types.Common
import Servant
import Tools.Auth

data ShuttleCommute = ShuttleCommute {daysOfWeek :: [Data.Time.Calendar.DayOfWeek], tripType :: Domain.Types.ShuttleInterest.ShuttleTripType}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ShuttleEligibilityResp = ShuttleEligibilityResp
  { companyName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    eligible :: Kernel.Prelude.Bool,
    hasSubmittedInterest :: Kernel.Prelude.Bool,
    officeAddress :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    officeLat :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    officeLon :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    workEmailVerified :: Kernel.Prelude.Bool
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ShuttleInterestDetails = ShuttleInterestDetails
  { companyDomain :: Kernel.Prelude.Text,
    daysOfWeek :: [Data.Time.Calendar.DayOfWeek],
    dropAccuracyMeters :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    dropAddress :: Kernel.Prelude.Text,
    dropLat :: Kernel.Prelude.Double,
    dropLocationSource :: Kernel.Prelude.Maybe Domain.Types.ShuttleInterest.ShuttleLocationSource,
    dropLon :: Kernel.Prelude.Double,
    dropTime :: Kernel.Prelude.Maybe Data.Time.LocalTime.TimeOfDay,
    pickupAccuracyMeters :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    pickupAddress :: Kernel.Prelude.Text,
    pickupLat :: Kernel.Prelude.Double,
    pickupLocationSource :: Kernel.Prelude.Maybe Domain.Types.ShuttleInterest.ShuttleLocationSource,
    pickupLon :: Kernel.Prelude.Double,
    pickupTime :: Kernel.Prelude.Maybe Data.Time.LocalTime.TimeOfDay,
    submittedAt :: Kernel.Prelude.UTCTime,
    tripType :: Domain.Types.ShuttleInterest.ShuttleTripType,
    updatedAt :: Kernel.Prelude.UTCTime
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ShuttleInterestReq = ShuttleInterestReq
  { daysOfWeek :: [Data.Time.Calendar.DayOfWeek],
    dropAccuracyMeters :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    dropAddress :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    dropLat :: Kernel.Prelude.Double,
    dropLocationSource :: Kernel.Prelude.Maybe Domain.Types.ShuttleInterest.ShuttleLocationSource,
    dropLon :: Kernel.Prelude.Double,
    dropTime :: Kernel.Prelude.Maybe Data.Time.LocalTime.TimeOfDay,
    pickupAccuracyMeters :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    pickupAddress :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    pickupLat :: Kernel.Prelude.Double,
    pickupLocationSource :: Kernel.Prelude.Maybe Domain.Types.ShuttleInterest.ShuttleLocationSource,
    pickupLon :: Kernel.Prelude.Double,
    pickupTime :: Kernel.Prelude.Maybe Data.Time.LocalTime.TimeOfDay,
    tripType :: Domain.Types.ShuttleInterest.ShuttleTripType
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ShuttleInterestResp = ShuttleInterestResp {interest :: Kernel.Prelude.Maybe ShuttleInterestDetails}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ShuttleStopItem = ShuttleStopItem {distanceMeters :: Kernel.Prelude.Maybe Kernel.Prelude.Int, lat :: Kernel.Prelude.Double, lon :: Kernel.Prelude.Double, name :: Kernel.Prelude.Text, stopCode :: Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ShuttleStopsResp = ShuttleStopsResp
  { companyName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    officeName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    officeStopCode :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    stops :: [ShuttleStopItem]
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ShuttleSubscribeReq = ShuttleSubscribeReq {daysOfWeek :: [Data.Time.Calendar.DayOfWeek], stopCode :: Kernel.Prelude.Text, tripType :: Domain.Types.ShuttleInterest.ShuttleTripType}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ShuttleSubscription = ShuttleSubscription
  { amount :: Kernel.Types.Common.HighPrecMoney,
    endDate :: Data.Time.Day,
    passCode :: Kernel.Prelude.Text,
    startDate :: Data.Time.Day,
    status :: Kernel.Prelude.Text,
    stopCode :: Kernel.Prelude.Maybe Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ShuttleSubscriptionResp = ShuttleSubscriptionResp {subscription :: Kernel.Prelude.Maybe ShuttleSubscription}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ShuttleTripCancelReq = ShuttleTripCancelReq {cancel :: Kernel.Prelude.Bool, serviceDate :: Data.Time.Day, session :: Domain.Types.ShuttleTrip.ShuttleSession}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ShuttleTripResp = ShuttleTripResp
  { finalised :: Kernel.Prelude.Bool,
    routeId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    serviceDate :: Data.Time.Day,
    session :: Domain.Types.ShuttleTrip.ShuttleSession,
    status :: Kernel.Prelude.Maybe Domain.Types.ShuttleTrip.ShuttleTripStatus,
    stopCode :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    ticketId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    tripId :: Kernel.Prelude.Maybe Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)
