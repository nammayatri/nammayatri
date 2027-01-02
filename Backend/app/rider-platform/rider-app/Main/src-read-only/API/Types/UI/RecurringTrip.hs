{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Types.UI.RecurringTrip where

import Data.OpenApi (ToSchema)
import qualified Data.Time
import qualified Data.Time.Calendar
import qualified Data.Time.LocalTime
import qualified Domain.Types.Booking
import qualified Domain.Types.PassOrganization
import qualified Domain.Types.RecurringTrip
import qualified Domain.Types.RecurringTripLeg
import qualified Domain.Types.ServiceTierType
import qualified Domain.Types.TranslationKey
import EulerHS.Prelude hiding (id)
import qualified Kernel.Prelude
import qualified Kernel.Types.Id
import Servant
import Tools.Auth

data RecurringCommitReq = RecurringCommitReq {activeFrom :: Data.Time.Day}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data RecurringLegDetails = RecurringLegDetails
  { departAt :: Data.Time.LocalTime.TimeOfDay,
    direction :: Kernel.Prelude.Maybe Domain.Types.RecurringTripLeg.LegDirection,
    from :: RecurringPlace,
    id :: Kernel.Types.Id.Id Domain.Types.RecurringTripLeg.RecurringTripLeg,
    routeCode :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    stop :: Kernel.Prelude.Maybe RecurringStop,
    to :: RecurringPlace,
    tripId :: Kernel.Prelude.Maybe Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data RecurringLegReq = RecurringLegReq
  { departAt :: Data.Time.LocalTime.TimeOfDay,
    direction :: Kernel.Prelude.Maybe Domain.Types.RecurringTripLeg.LegDirection,
    from :: RecurringPlaceReq,
    stopCode :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    to :: RecurringPlaceReq
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data RecurringPauseReq = RecurringPauseReq
  { discontinueReason :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    fromDate :: Data.Time.Day,
    recurringTripId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.RecurringTrip.RecurringTrip),
    untilDate :: Kernel.Prelude.Maybe Data.Time.Day
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data RecurringPauseResp = RecurringPauseResp {tripsCancelled :: Kernel.Prelude.Int, tripsKept :: Kernel.Prelude.Int}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data RecurringPlace = RecurringPlace
  { accuracyMeters :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    address :: Kernel.Prelude.Text,
    lat :: Kernel.Prelude.Double,
    locationSource :: Kernel.Prelude.Maybe Domain.Types.RecurringTripLeg.PlaceSource,
    lon :: Kernel.Prelude.Double
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data RecurringPlaceReq = RecurringPlaceReq
  { accuracyMeters :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    address :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    lat :: Kernel.Prelude.Double,
    locationSource :: Kernel.Prelude.Maybe Domain.Types.RecurringTripLeg.PlaceSource,
    lon :: Kernel.Prelude.Double
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data RecurringProgram = RecurringProgram
  { hubAddress :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    hubLat :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    hubLon :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    id :: Kernel.Types.Id.Id Domain.Types.PassOrganization.PassOrganization,
    name :: Kernel.Prelude.Text,
    routeCodePrefix :: Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data RecurringRideRescheduleReq = RecurringRideRescheduleReq {bookingId :: Kernel.Types.Id.Id Domain.Types.Booking.Booking, tripId :: Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data RecurringStop = RecurringStop
  { lat :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    lon :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    name :: Kernel.Prelude.Text,
    source :: Domain.Types.RecurringTripLeg.StopSource,
    stopCode :: Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data RecurringTripDetails = RecurringTripDetails
  { activeFrom :: Kernel.Prelude.Maybe Data.Time.Day,
    committedAt :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    daysOfWeek :: [Data.Time.Calendar.DayOfWeek],
    id :: Kernel.Types.Id.Id Domain.Types.RecurringTrip.RecurringTrip,
    legs :: [RecurringLegDetails],
    pausedFrom :: Kernel.Prelude.Maybe Data.Time.Day,
    pausedUntil :: Kernel.Prelude.Maybe Data.Time.Day,
    reviewNote :: Kernel.Prelude.Maybe Domain.Types.TranslationKey.TranslatedText,
    reviewedAt :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    status :: Domain.Types.RecurringTrip.RecurringTripStatus,
    submittedAt :: Kernel.Prelude.UTCTime,
    updatedAt :: Kernel.Prelude.UTCTime,
    vehiclePreference :: Kernel.Prelude.Maybe Domain.Types.ServiceTierType.ServiceTierType
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data RecurringTripReq = RecurringTripReq
  { anyVehicle :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    daysOfWeek :: [Data.Time.Calendar.DayOfWeek],
    legs :: [RecurringLegReq],
    officeId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.PassOrganization.PassOrganization),
    vehiclePreference :: Kernel.Prelude.Maybe Domain.Types.ServiceTierType.ServiceTierType
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data RecurringTripResp = RecurringTripResp
  { allowNewStops :: Kernel.Prelude.Bool,
    approved :: Kernel.Prelude.Maybe RecurringTripDetails,
    currentDropStop :: Kernel.Prelude.Maybe RecurringStop,
    currentStop :: Kernel.Prelude.Maybe RecurringStop,
    enrolmentClosesAt :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    eveningSlots :: [Data.Time.LocalTime.TimeOfDay],
    morningSlots :: [Data.Time.LocalTime.TimeOfDay],
    offices :: [RecurringProgram],
    program :: Kernel.Prelude.Maybe RecurringProgram,
    request :: Kernel.Prelude.Maybe RecurringTripDetails,
    vehicles :: [Domain.Types.ServiceTierType.ServiceTierType]
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)
