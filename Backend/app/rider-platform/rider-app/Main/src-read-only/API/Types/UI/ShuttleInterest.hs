{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Types.UI.ShuttleInterest where

import Data.OpenApi (ToSchema)
import qualified Data.Time
import qualified Data.Time.Calendar
import qualified Data.Time.LocalTime
import qualified Domain.Types.ShuttleInterest
import qualified Domain.Types.ShuttleTrip
import qualified Domain.Types.TranslationKey
import EulerHS.Prelude hiding (id)
import qualified Kernel.Prelude
import qualified Kernel.Types.Common
import Servant
import Tools.Auth

data ShuttleBannerAction
  = VERIFY_WORK_EMAIL
  | FILL_INTEREST
  | RESUME
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ShuttleBannerResp = ShuttleBannerResp {action :: Kernel.Prelude.Maybe ShuttleBannerAction, showBanner :: Kernel.Prelude.Bool}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ShuttleCommute = ShuttleCommute {daysOfWeek :: [Data.Time.Calendar.DayOfWeek], tripType :: Domain.Types.ShuttleInterest.ShuttleTripType}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ShuttleCurrentStop = ShuttleCurrentStop {name :: Kernel.Prelude.Text, stopCode :: Kernel.Prelude.Text}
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
    eveningDropAddress :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    eveningDropLat :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    eveningDropLon :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    eveningRouteId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    eveningStop :: Kernel.Prelude.Maybe ShuttleInterestStop,
    morningRouteId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    pausedFrom :: Kernel.Prelude.Maybe Data.Time.Day,
    pausedUntil :: Kernel.Prelude.Maybe Data.Time.Day,
    pickupAccuracyMeters :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    pickupAddress :: Kernel.Prelude.Text,
    pickupLat :: Kernel.Prelude.Double,
    pickupLocationSource :: Kernel.Prelude.Maybe Domain.Types.ShuttleInterest.ShuttleLocationSource,
    pickupLon :: Kernel.Prelude.Double,
    pickupTime :: Kernel.Prelude.Maybe Data.Time.LocalTime.TimeOfDay,
    stop :: Kernel.Prelude.Maybe ShuttleInterestStop,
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
    eveningDropAccuracyMeters :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    eveningDropAddress :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    eveningDropLat :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    eveningDropLocationSource :: Kernel.Prelude.Maybe Domain.Types.ShuttleInterest.ShuttleLocationSource,
    eveningDropLon :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    eveningStopCode :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    pickupAccuracyMeters :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    pickupAddress :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    pickupLat :: Kernel.Prelude.Double,
    pickupLocationSource :: Kernel.Prelude.Maybe Domain.Types.ShuttleInterest.ShuttleLocationSource,
    pickupLon :: Kernel.Prelude.Double,
    pickupTime :: Kernel.Prelude.Maybe Data.Time.LocalTime.TimeOfDay,
    stopCode :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    tripType :: Domain.Types.ShuttleInterest.ShuttleTripType
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ShuttleInterestResp = ShuttleInterestResp
  { allowNewStops :: Kernel.Prelude.Bool,
    currentStop :: Kernel.Prelude.Maybe ShuttleCurrentStop,
    interest :: Kernel.Prelude.Maybe ShuttleInterestDetails,
    previousInterest :: Kernel.Prelude.Maybe ShuttleInterestDetails,
    reviewNote :: Kernel.Prelude.Maybe Domain.Types.TranslationKey.TranslatedText,
    reviewedAt :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    stopRequestType :: Kernel.Prelude.Maybe Domain.Types.ShuttleInterest.ShuttleStopRequestType,
    stopStatus :: Kernel.Prelude.Maybe Domain.Types.ShuttleInterest.ShuttleStopStatus
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ShuttleInterestStop = ShuttleInterestStop {name :: Kernel.Prelude.Text, status :: Domain.Types.ShuttleInterest.ShuttleStopStatus, stopCode :: Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ShuttleNearbyStopsResp = ShuttleNearbyStopsResp {atStop :: Kernel.Prelude.Maybe ShuttleStopItem, nearest :: [ShuttleStopItem]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ShuttlePauseReq = ShuttlePauseReq {fromDate :: Data.Time.Day, untilDate :: Kernel.Prelude.Maybe Data.Time.Day}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ShuttlePauseResp = ShuttlePauseResp {tripsCancelled :: Kernel.Prelude.Int, tripsKept :: Kernel.Prelude.Int}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ShuttleRescheduleOption = ShuttleRescheduleOption
  { arrivalTime :: Kernel.Prelude.UTCTime,
    boardingTime :: Kernel.Prelude.UTCTime,
    freeSeats :: Kernel.Prelude.Int,
    routeId :: Kernel.Prelude.Text,
    tripId :: Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ShuttleRescheduleOptionsResp = ShuttleRescheduleOptionsResp {options :: [ShuttleRescheduleOption]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ShuttleStopItem = ShuttleStopItem
  { distanceMeters :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    lat :: Kernel.Prelude.Double,
    lon :: Kernel.Prelude.Double,
    name :: Kernel.Prelude.Text,
    routeCodes :: [Kernel.Prelude.Text],
    stopCode :: Kernel.Prelude.Text
  }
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

data ShuttleTripRescheduleReq = ShuttleTripRescheduleReq {serviceDate :: Data.Time.Day, session :: Domain.Types.ShuttleTrip.ShuttleSession, tripId :: Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ShuttleTripResp = ShuttleTripResp
  { arrivalTime :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    boardingTime :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    canCancel :: Kernel.Prelude.Bool,
    canReschedule :: Kernel.Prelude.Bool,
    canUndoCancel :: Kernel.Prelude.Bool,
    changeWindowClosesAt :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    driverMobileNumber :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    driverName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    fare :: Kernel.Prelude.Maybe Kernel.Types.Common.PriceAPIEntity,
    finalised :: Kernel.Prelude.Bool,
    officeName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    plan :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    routeId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    serviceDate :: Data.Time.Day,
    session :: Domain.Types.ShuttleTrip.ShuttleSession,
    showRide :: Kernel.Prelude.Bool,
    status :: Kernel.Prelude.Maybe Domain.Types.ShuttleTrip.ShuttleTripStatus,
    stopCode :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    stopLat :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    stopLon :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    stopName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    tripId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    vehicleModel :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    vehicleNumber :: Kernel.Prelude.Maybe Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ShuttleUpcomingTripsResp = ShuttleUpcomingTripsResp {trips :: [ShuttleTripResp]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)
