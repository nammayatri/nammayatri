{-# LANGUAGE ApplicativeDo #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

-- | Corporate shuttle: one employee's trip on one service date and session (morning to the office, evening home).
--
-- Not a table of its own: each trip is a search request, quote and booking of the employee's, read and written by
-- SharedLogic.CorporateShuttle.Trips, whose header says which standard column keeps each part. One per employee, date and session.
--   SCHEDULED  made ahead for everyone subscribed and riding that session, with their base route, trip and stop
--   CANCELLED  they cancelled before the window closed: no route, trip or stop
--   CONFIRMED  the window closed: their final route, trip and times on the session's plan (FR or DR, or MANUAL). Final: the
--              driver platform's run of that trip carries the trip's CONFIRMED employees
--   NO_SHOW    confirmed, but ops marked that they did not turn up at their stop (the trip and its seat are kept as they were)
-- A trip's riders are the trips with its tripId and serviceDate, and its stops are theirs in stopTime order with the office.
-- vehicleServiceTier: the vehicle the trip's route runs with (the route decides it, Domain.Action.Dashboard.AppManagement.
-- ShuttleInterest.routeTier); the seat is sold and the run made with it. None: a sedan.
module Domain.Types.ShuttleTrip where

import Data.Aeson
import qualified Data.Time
import qualified Domain.Types.Merchant
import qualified Domain.Types.MerchantOperatingCity
import qualified Domain.Types.Person
import qualified Domain.Types.ServiceTierType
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
    vehicleServiceTier :: Kernel.Prelude.Maybe Domain.Types.ServiceTierType.ServiceTierType,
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
  | NO_SHOW
  deriving (Show, (Eq), (Ord), (Read), (Generic), (ToJSON), (FromJSON), (ToSchema), (ToParamSchema))

$(Kernel.Beam.Lib.UtilsTH.mkBeamInstancesForEnum (''ShuttleSession))

$(Kernel.Beam.Lib.UtilsTH.mkBeamInstancesForEnum (''ShuttleTripStatus))

$(Kernel.Utils.TH.mkHttpInstancesForEnum (''ShuttleSession))
