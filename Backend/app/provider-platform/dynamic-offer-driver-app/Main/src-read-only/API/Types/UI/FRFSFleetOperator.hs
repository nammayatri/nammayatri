{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Types.UI.FRFSFleetOperator where

import qualified BecknV2.FRFS.Enums
import Data.OpenApi (ToSchema)
import qualified Data.Text
import qualified Domain.Types.FleetOperatorIncidentType
import qualified Domain.Types.FleetOperatorTripAction
import EulerHS.Prelude hiding (id)
import qualified Kernel.External.Maps.Types
import qualified Kernel.Prelude
import qualified Kernel.Types.Common
import qualified Kernel.Types.TimeBound
import qualified Lib.BmsBackend.Types
import Servant
import Tools.Auth

data AttendanceHistoryItem = AttendanceHistoryItem {dutyDate :: Data.Text.Text, markedAt :: Kernel.Prelude.UTCTime, waybillNo :: Data.Text.Text}
  deriving stock (Generic, Show)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data AttendanceHistoryReq = AttendanceHistoryReq {limit :: Kernel.Prelude.Maybe Kernel.Prelude.Int}
  deriving stock (Generic, Show)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data AttendanceHistoryResp = AttendanceHistoryResp {records :: [AttendanceHistoryItem]}
  deriving stock (Generic, Show)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data AttendanceMarkReq = AttendanceMarkReq
  { gimsConductorId :: Kernel.Prelude.Maybe Data.Text.Text,
    gimsDriverId :: Kernel.Prelude.Maybe Data.Text.Text,
    idempotencyKey :: Kernel.Prelude.Maybe Data.Text.Text,
    waybillNo :: Data.Text.Text
  }
  deriving stock (Generic, Show)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data AttendanceMarkResp = AttendanceMarkResp {dutyDate :: Data.Text.Text}
  deriving stock (Generic, Show)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data BusTripScheduleResp = BusTripScheduleResp {schedules :: [FleetBusTripSchedule]}
  deriving stock (Generic, Show)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data FRFSActiveManifestReq = FRFSActiveManifestReq {routeId :: Kernel.Prelude.Maybe Data.Text.Text, tripId :: Kernel.Prelude.Maybe Data.Text.Text}
  deriving stock (Generic, Show)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data FRFSActiveManifestResp = FRFSActiveManifestResp {manifest :: [PassengerStopManifest], routeId :: Kernel.Prelude.Maybe Data.Text.Text, tripId :: Kernel.Prelude.Maybe Data.Text.Text}
  deriving stock (Generic, Show)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data FRFSRouteAPI = FRFSRouteAPI
  { code :: Data.Text.Text,
    endPoint :: Kernel.External.Maps.Types.LatLong,
    integratedBppConfigId :: Data.Text.Text,
    longName :: Data.Text.Text,
    shortName :: Data.Text.Text,
    startPoint :: Kernel.External.Maps.Types.LatLong,
    stops :: Kernel.Prelude.Maybe [FRFSStationAPI],
    timeBounds :: Kernel.Prelude.Maybe Kernel.Types.TimeBound.TimeBound,
    totalStops :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    waypoints :: Kernel.Prelude.Maybe [Kernel.External.Maps.Types.LatLong]
  }
  deriving stock (Generic, Show)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data FRFSStationAPI = FRFSStationAPI
  { address :: Kernel.Prelude.Maybe Data.Text.Text,
    code :: Data.Text.Text,
    color :: Kernel.Prelude.Maybe Data.Text.Text,
    distance :: Kernel.Prelude.Maybe Kernel.Types.Common.Meters,
    integratedBppConfigId :: Data.Text.Text,
    lat :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    lon :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    name :: Kernel.Prelude.Maybe Data.Text.Text,
    parentStopCode :: Kernel.Prelude.Maybe Data.Text.Text,
    routeCodes :: Kernel.Prelude.Maybe [Data.Text.Text],
    sequenceNum :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    stationType :: Kernel.Prelude.Maybe Data.Text.Text,
    timeTakenToTravelUpcomingStop :: Kernel.Prelude.Maybe Kernel.Types.Common.Seconds,
    towards :: Kernel.Prelude.Maybe Data.Text.Text
  }
  deriving stock (Generic, Show)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data FRFSTripPassengerManifestResp = FRFSTripPassengerManifestResp {manifest :: [PassengerStopManifest]}
  deriving stock (Generic, Show)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data FleetBusStopETA = FleetBusStopETA
  { arrivalTime :: Kernel.Prelude.UTCTime,
    arrivalTimeUnix :: Kernel.Prelude.Int,
    etaSeconds :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    stopCode :: Data.Text.Text,
    stopName :: Kernel.Prelude.Maybe Data.Text.Text
  }
  deriving stock (Generic, Show)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data FleetBusTripSchedule = FleetBusTripSchedule
  { eta :: [FleetBusStopETA],
    isActiveTrip :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    serviceTier :: BecknV2.FRFS.Enums.ServiceTierType,
    tripNumber :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    vehicleNo :: Data.Text.Text,
    waybillNo :: Kernel.Prelude.Maybe Data.Text.Text
  }
  deriving stock (Generic, Show)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data FleetOperatorCurrentOperationReq = FleetOperatorCurrentOperationReq {gimsConductorId :: Kernel.Prelude.Maybe Data.Text.Text, gimsDriverId :: Kernel.Prelude.Maybe Data.Text.Text, vehicleNumber :: Kernel.Prelude.Maybe Data.Text.Text}
  deriving stock (Generic, Show)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data FleetOperatorCurrentOperationResp = FleetOperatorCurrentOperationResp
  { current :: Kernel.Prelude.Maybe OperatorTripInfo,
    gimsConductorId :: Kernel.Prelude.Maybe Data.Text.Text,
    gimsDriverId :: Kernel.Prelude.Maybe Data.Text.Text,
    gtfsId :: Data.Text.Text,
    history :: [OperatorTripInfo],
    upcoming :: [OperatorTripInfo],
    vehicleNumber :: Data.Text.Text,
    waybillNo :: Data.Text.Text
  }
  deriving stock (Generic, Show)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data FleetOperatorIncidentReq = FleetOperatorIncidentReq
  { description :: Kernel.Prelude.Maybe Data.Text.Text,
    gimsConductorId :: Kernel.Prelude.Maybe Data.Text.Text,
    gimsDriverId :: Kernel.Prelude.Maybe Data.Text.Text,
    idempotencyKey :: Kernel.Prelude.Maybe Data.Text.Text,
    incidentType :: Domain.Types.FleetOperatorIncidentType.FleetOperatorIncidentType,
    location :: Kernel.Prelude.Maybe Kernel.External.Maps.Types.LatLong,
    vehicleNumber :: Kernel.Prelude.Maybe Data.Text.Text
  }
  deriving stock (Generic, Show)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data FleetOperatorTripActionReq = FleetOperatorTripActionReq
  { action :: Domain.Types.FleetOperatorTripAction.FleetOperatorTripAction,
    gimsConductorId :: Kernel.Prelude.Maybe Data.Text.Text,
    gimsDriverId :: Kernel.Prelude.Maybe Data.Text.Text,
    location :: Kernel.Prelude.Maybe Kernel.External.Maps.Types.LatLong,
    vehicleNumber :: Kernel.Prelude.Maybe Data.Text.Text
  }
  deriving stock (Generic, Show)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data FleetOperatorTripActionResp = FleetOperatorTripActionResp {currentTripNumber :: Kernel.Prelude.Int, hasUpcomingTrips :: Kernel.Prelude.Bool}
  deriving stock (Generic, Show)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data IssueOnboardTicketsReq = IssueOnboardTicketsReq {sales :: [OnboardSaleReq]}
  deriving stock (Generic, Show)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data IssueOnboardTicketsResp = IssueOnboardTicketsResp {results :: [OnboardSaleResult]}
  deriving stock (Generic, Show)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data OnboardDutyPackBridgeReq = OnboardDutyPackBridgeReq {conductorId :: Data.Text.Text, routeId :: Data.Text.Text, tripId :: Data.Text.Text, vehicleNumber :: Data.Text.Text}
  deriving stock (Generic, Show)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data OnboardDutyPackReq = OnboardDutyPackReq {vehicleNumber :: Data.Text.Text}
  deriving stock (Generic, Show)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data OnboardDutyPackResp = OnboardDutyPackResp
  { fares :: [OnboardPackFare],
    packVersion :: Data.Text.Text,
    routeId :: Data.Text.Text,
    serverTime :: Kernel.Prelude.UTCTime,
    serviceTier :: BecknV2.FRFS.Enums.ServiceTierType,
    stops :: [OnboardPackStop],
    tripId :: Data.Text.Text,
    voidWindowSeconds :: Kernel.Prelude.Int
  }
  deriving stock (Generic, Show)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data OnboardPackFare = OnboardPackFare {fare :: Kernel.Types.Common.HighPrecMoney, fromIndex :: Kernel.Prelude.Int, toIndex :: Kernel.Prelude.Int}
  deriving stock (Generic, Show)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data OnboardPackStop = OnboardPackStop {stage :: Kernel.Prelude.Maybe Kernel.Prelude.Int, stopCode :: Data.Text.Text, stopName :: Kernel.Prelude.Maybe Data.Text.Text}
  deriving stock (Generic, Show)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data OnboardSaleReq = OnboardSaleReq
  { clientTxnId :: Data.Text.Text,
    conductorId :: Data.Text.Text,
    depotNo :: Kernel.Prelude.Maybe Data.Text.Text,
    deviceFare :: Kernel.Types.Common.HighPrecMoney,
    deviceId :: Data.Text.Text,
    driverId :: Kernel.Prelude.Maybe Data.Text.Text,
    driverName :: Kernel.Prelude.Maybe Data.Text.Text,
    fromSource :: Kernel.Prelude.Maybe Data.Text.Text,
    fromStopCode :: Data.Text.Text,
    fromStopName :: Kernel.Prelude.Maybe Data.Text.Text,
    issuedAt :: Kernel.Prelude.UTCTime,
    packVersion :: Kernel.Prelude.Maybe Data.Text.Text,
    quantity :: Kernel.Prelude.Int,
    receiptNo :: Data.Text.Text,
    routeCode :: Data.Text.Text,
    serviceTier :: Kernel.Prelude.Maybe BecknV2.FRFS.Enums.ServiceTierType,
    toStopCode :: Data.Text.Text,
    toStopName :: Kernel.Prelude.Maybe Data.Text.Text,
    tripId :: Data.Text.Text,
    vehicleNumber :: Kernel.Prelude.Maybe Data.Text.Text
  }
  deriving stock (Generic, Show)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data OnboardSaleResult = OnboardSaleResult {clientTxnId :: Data.Text.Text, reason :: Kernel.Prelude.Maybe Data.Text.Text, result :: Data.Text.Text, ticketId :: Kernel.Prelude.Maybe Data.Text.Text}
  deriving stock (Generic, Show)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data OnboardUpiStatusReq = OnboardUpiStatusReq {clientTxnId :: Data.Text.Text}
  deriving stock (Generic, Show)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data OnboardVoidReq = OnboardVoidReq {clientTxnId :: Data.Text.Text, conductorId :: Data.Text.Text, reason :: Kernel.Prelude.Maybe Data.Text.Text, voidedAt :: Kernel.Prelude.UTCTime}
  deriving stock (Generic, Show)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data OnboardVoidResult = OnboardVoidResult {clientTxnId :: Data.Text.Text, result :: Data.Text.Text}
  deriving stock (Generic, Show)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data OperatorTripInfo = OperatorTripInfo
  { dutyDate :: Kernel.Prelude.Maybe Data.Text.Text,
    endTime :: Kernel.Prelude.Maybe Data.Text.Text,
    isActiveTrip :: Kernel.Prelude.Bool,
    routeId :: Data.Text.Text,
    routeName :: Data.Text.Text,
    routeNumber :: Data.Text.Text,
    startTime :: Kernel.Prelude.Maybe Data.Text.Text,
    tripNumber :: Kernel.Prelude.Int
  }
  deriving stock (Generic, Show)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data PassengerInfo = PassengerInfo
  { bookingId :: Data.Text.Text,
    checkedIn :: Kernel.Prelude.Bool,
    name :: Data.Text.Text,
    personId :: Data.Text.Text,
    phone :: Data.Text.Text,
    quantity :: Kernel.Prelude.Maybe Kernel.Prelude.Int
  }
  deriving stock (Generic, Show)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data PassengerStopManifest = PassengerStopManifest {alightingPassengers :: [PassengerInfo], boardingPassengers :: [PassengerInfo], stopCode :: Data.Text.Text, stopName :: Kernel.Prelude.Maybe Data.Text.Text}
  deriving stock (Generic, Show)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data SubmitVehicleInspectionReq = SubmitVehicleInspectionReq
  { checklistItems :: [Lib.BmsBackend.Types.InspectionChecklistItem],
    gimsConductorId :: Kernel.Prelude.Maybe Data.Text.Text,
    gimsDriverId :: Kernel.Prelude.Maybe Data.Text.Text,
    idempotencyKey :: Kernel.Prelude.Maybe Data.Text.Text,
    overallNote :: Kernel.Prelude.Maybe Data.Text.Text,
    vehicleNumber :: Kernel.Prelude.Maybe Data.Text.Text
  }
  deriving stock (Generic, Show)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data SubmitVehicleInspectionResp = SubmitVehicleInspectionResp {hasIssues :: Kernel.Prelude.Bool, id :: Data.Text.Text}
  deriving stock (Generic, Show)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data UpiSaleResp = UpiSaleResp
  { amount :: Kernel.Types.Common.HighPrecMoney,
    clientTxnId :: Data.Text.Text,
    paymentOrderId :: Kernel.Prelude.Maybe Data.Text.Text,
    paymentWebLink :: Kernel.Prelude.Maybe Data.Text.Text,
    status :: Data.Text.Text,
    ticketId :: Data.Text.Text,
    upiDeepLink :: Kernel.Prelude.Maybe Data.Text.Text
  }
  deriving stock (Generic, Show)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data UpiSaleStatusReq = UpiSaleStatusReq {clientTxnId :: Data.Text.Text, conductorId :: Data.Text.Text}
  deriving stock (Generic, Show)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data VoidOnboardTicketsReq = VoidOnboardTicketsReq {voids :: [OnboardVoidReq]}
  deriving stock (Generic, Show)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data VoidOnboardTicketsResp = VoidOnboardTicketsResp {results :: [OnboardVoidResult]}
  deriving stock (Generic, Show)
  deriving anyclass (ToJSON, FromJSON, ToSchema)
