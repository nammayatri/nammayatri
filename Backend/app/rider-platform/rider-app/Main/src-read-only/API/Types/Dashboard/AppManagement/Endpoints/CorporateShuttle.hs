{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE StandaloneKindSignatures #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Types.Dashboard.AppManagement.Endpoints.CorporateShuttle where

import Data.OpenApi (ToSchema)
import qualified Data.Singletons.TH
import qualified Data.Time
import qualified Data.Time.Calendar
import qualified Data.Time.LocalTime
import qualified "this" Domain.Types.PassOrganization
import qualified "this" Domain.Types.Person
import qualified "this" Domain.Types.RecurringTripLeg
import qualified Domain.Types.ServiceTierType
import qualified "this" Domain.Types.ShuttleTrip
import EulerHS.Prelude hiding (id, state)
import qualified Kernel.Prelude
import qualified Kernel.Types.APISuccess
import Kernel.Types.Common
import Kernel.Types.HideSecrets
import qualified Kernel.Types.HideSecrets
import qualified Kernel.Types.Id
import Servant

data ShuttleAnalysisLeg = ShuttleAnalysisLeg
  { bufferMinutes :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    pickupShiftMinutes :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    pickupTime :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    rideMinutes :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    routeCode :: Kernel.Prelude.Text,
    stopCode :: Kernel.Prelude.Text,
    stopName :: Kernel.Prelude.Text,
    totalMinutes :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    tripId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    walkMeters :: Kernel.Prelude.Int,
    walkMinutes :: Kernel.Prelude.Int
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ShuttleAnalysisResp = ShuttleAnalysisResp
  { baseNotInGims :: [Kernel.Prelude.Text],
    baseReadAt :: Kernel.Prelude.Maybe Data.Time.UTCTime,
    baseSource :: Kernel.Prelude.Text,
    baselineRoutes :: [ShuttlePublishedRoute],
    bufferMaxMinutes :: Kernel.Prelude.Int,
    bufferWarnMinutes :: Kernel.Prelude.Int,
    chosenPlan :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    dynamicFallback :: [Kernel.Prelude.Text],
    finalised :: Kernel.Prelude.Bool,
    maxPickupShiftMinutes :: Kernel.Prelude.Int,
    plans :: [ShuttlePlanView],
    recomputed :: Kernel.Prelude.Bool,
    recomputedRoutes :: [ShuttlePublishedRoute],
    riders :: [ShuttleAnalysisRider],
    selectedPlan :: Kernel.Prelude.Text,
    serviceDate :: Data.Time.Day,
    session :: Domain.Types.ShuttleTrip.ShuttleSession
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ShuttleAnalysisRider = ShuttleAnalysisRider
  { attendance :: Kernel.Prelude.Text,
    baseline :: Kernel.Prelude.Maybe ShuttleAnalysisLeg,
    companyName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    directMeters :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    directMinutes :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    dynamic :: Kernel.Prelude.Maybe ShuttleAnalysisLeg,
    employeeName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    fixed :: Kernel.Prelude.Maybe ShuttleAnalysisLeg,
    homeAddress :: Kernel.Prelude.Text,
    homeLat :: Kernel.Prelude.Double,
    homeLon :: Kernel.Prelude.Double,
    personId :: Kernel.Types.Id.Id Domain.Types.Person.Person,
    recomputed :: Kernel.Prelude.Maybe ShuttleAnalysisLeg
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ShuttleCompanyStopModeItem = ShuttleCompanyStopModeItem
  { allowAnyLocation :: Kernel.Prelude.Bool,
    cityDefault :: Kernel.Prelude.Bool,
    companyName :: Kernel.Prelude.Text,
    passOrganizationId :: Kernel.Types.Id.Id Domain.Types.PassOrganization.PassOrganization
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ShuttleCompanyStopModeListResp = ShuttleCompanyStopModeListResp {companies :: [ShuttleCompanyStopModeItem]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ShuttleCompanyStopModeReq = ShuttleCompanyStopModeReq {allowAnyLocation :: Kernel.Prelude.Maybe Kernel.Prelude.Bool, passOrganizationId :: Kernel.Types.Id.Id Domain.Types.PassOrganization.PassOrganization}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets ShuttleCompanyStopModeReq where
  hideSecrets = Kernel.Prelude.identity

data ShuttleHistoryResp = ShuttleHistoryResp {sessions :: [ShuttleHistorySession]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ShuttleHistoryRider = ShuttleHistoryRider
  { driverAssigned :: Kernel.Prelude.Bool,
    name :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    officeTime :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    personId :: Kernel.Prelude.Text,
    plan :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    status :: Kernel.Prelude.Text,
    stopName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    stopTime :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    tripId :: Kernel.Prelude.Maybe Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ShuttleHistorySession = ShuttleHistorySession
  { cancelled :: Kernel.Prelude.Int,
    confirmed :: Kernel.Prelude.Int,
    plan :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    riders :: [ShuttleHistoryRider],
    scheduled :: Kernel.Prelude.Int,
    serviceDate :: Data.Time.Day,
    session :: Domain.Types.ShuttleTrip.ShuttleSession,
    withDriver :: Kernel.Prelude.Int
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ShuttleLeave = ShuttleLeave {fromDate :: Data.Time.Day, personId :: Kernel.Types.Id.Id Domain.Types.Person.Person, reason :: Kernel.Prelude.Text, toDate :: Data.Time.Day}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets ShuttleLeave where
  hideSecrets = Kernel.Prelude.identity

data ShuttleManualRider = ShuttleManualRider {mobileNumber :: Kernel.Prelude.Text, name :: Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ShuttleManualRiderT = ShuttleManualRiderT {name :: Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON)

instance Kernel.Types.HideSecrets.HideSecrets ShuttleManualRider where
  type ReqWithoutSecrets ShuttleManualRider = ShuttleManualRiderT
  hideSecrets (ShuttleManualRider {..}) = (ShuttleManualRiderT {..})

data ShuttleManualRoute = ShuttleManualRoute
  { driverMobileNumber :: Kernel.Prelude.Text,
    driverName :: Kernel.Prelude.Text,
    officeTime :: Kernel.Prelude.Text,
    routeCode :: Kernel.Prelude.Text,
    stops :: [ShuttleManualStop],
    vehicle :: Domain.Types.ServiceTierType.ServiceTierType
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ShuttleManualRouteT = ShuttleManualRouteT {officeTime :: Kernel.Prelude.Text, routeCode :: Kernel.Prelude.Text, stops :: [ShuttleManualStopT], vehicle :: Domain.Types.ServiceTierType.ServiceTierType}
  deriving stock (Generic)
  deriving anyclass (ToJSON)

instance Kernel.Types.HideSecrets.HideSecrets ShuttleManualRoute where
  type ReqWithoutSecrets ShuttleManualRoute = ShuttleManualRouteT
  hideSecrets (ShuttleManualRoute {..}) = (ShuttleManualRouteT {stops = map hideSecrets stops, ..})

data ShuttleManualRunsReq = ShuttleManualRunsReq
  { officeLat :: Kernel.Prelude.Double,
    officeLon :: Kernel.Prelude.Double,
    officeName :: Kernel.Prelude.Text,
    routes :: [ShuttleManualRoute],
    serviceDate :: Data.Time.Day,
    session :: Domain.Types.ShuttleTrip.ShuttleSession
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ShuttleManualRunsTReq = ShuttleManualRunsTReq
  { officeLat :: Kernel.Prelude.Double,
    officeLon :: Kernel.Prelude.Double,
    officeName :: Kernel.Prelude.Text,
    routes :: [ShuttleManualRouteT],
    serviceDate :: Data.Time.Day,
    session :: Domain.Types.ShuttleTrip.ShuttleSession
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON)

instance Kernel.Types.HideSecrets.HideSecrets ShuttleManualRunsReq where
  type ReqWithoutSecrets ShuttleManualRunsReq = ShuttleManualRunsTReq
  hideSecrets (ShuttleManualRunsReq {..}) = (ShuttleManualRunsTReq {routes = map hideSecrets routes, ..})

data ShuttleManualRunsResp = ShuttleManualRunsResp {created :: Kernel.Prelude.Int, existing :: Kernel.Prelude.Int, failures :: [Kernel.Prelude.Text], newRiders :: [Kernel.Prelude.Text], trips :: [ShuttleManualTrip]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ShuttleManualStop = ShuttleManualStop {lat :: Kernel.Prelude.Double, lon :: Kernel.Prelude.Double, name :: Kernel.Prelude.Text, riders :: [ShuttleManualRider], time :: Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ShuttleManualStopT = ShuttleManualStopT {lat :: Kernel.Prelude.Double, lon :: Kernel.Prelude.Double, name :: Kernel.Prelude.Text, riders :: [ShuttleManualRiderT], time :: Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON)

instance Kernel.Types.HideSecrets.HideSecrets ShuttleManualStop where
  type ReqWithoutSecrets ShuttleManualStop = ShuttleManualStopT
  hideSecrets (ShuttleManualStop {..}) = (ShuttleManualStopT {riders = map hideSecrets riders, ..})

data ShuttleManualTrip = ShuttleManualTrip {driverName :: Kernel.Prelude.Text, riders :: Kernel.Prelude.Int, routeCode :: Kernel.Prelude.Text, tripId :: Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ShuttleNewStop = ShuttleNewStop {lat :: Kernel.Prelude.Double, lon :: Kernel.Prelude.Double, name :: Kernel.Prelude.Maybe Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets ShuttleNewStop where
  hideSecrets = Kernel.Prelude.identity

data ShuttleOffDay = ShuttleOffDay {company :: Kernel.Prelude.Text, reason :: Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets ShuttleOffDay where
  hideSecrets = Kernel.Prelude.identity

data ShuttlePlanMetrics = ShuttlePlanMetrics
  { avgBufferMinutes :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    avgPickupShiftMinutes :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    kmPerRider :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    maxBufferMinutes :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    p90BufferMinutes :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    ridersCarried :: Kernel.Prelude.Int,
    ridersNearBuffer :: Kernel.Prelude.Int,
    ridersOverBuffer :: Kernel.Prelude.Int,
    ridersShiftedOverLimit :: Kernel.Prelude.Int,
    routesChanged :: Kernel.Prelude.Int,
    routesNotRun :: Kernel.Prelude.Int,
    seatUtilisationPct :: Kernel.Prelude.Int,
    stopsSkipped :: Kernel.Prelude.Int,
    totalDriveMinutes :: Kernel.Prelude.Int,
    totalKm :: Kernel.Prelude.Double,
    vans :: Kernel.Prelude.Int
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ShuttlePlanRouteInfo = ShuttlePlanRouteInfo
  { avgBufferMinutes :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    change :: Kernel.Prelude.Text,
    direction :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    distanceMeters :: Kernel.Prelude.Int,
    driveMinutes :: Kernel.Prelude.Int,
    driverName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    firstPickup :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    fromBaseRoutes :: [Kernel.Prelude.Text],
    maxBufferMinutes :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    officeTime :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    riders :: Kernel.Prelude.Int,
    routeCode :: Kernel.Prelude.Text,
    runStatus :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    seats :: Kernel.Prelude.Int,
    skippedStops :: [Kernel.Prelude.Text],
    slot :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    tripId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    vehicleNo :: Kernel.Prelude.Maybe Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ShuttlePlanView = ShuttlePlanView {metrics :: ShuttlePlanMetrics, plan :: Kernel.Prelude.Text, routeInfo :: [ShuttlePlanRouteInfo], routes :: [ShuttlePublishedRoute]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ShuttlePreferenceEdit = ShuttlePreferenceEdit
  { clearVehicle :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    daysOfWeek :: Kernel.Prelude.Maybe [Kernel.Prelude.Text],
    dropTime :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    personId :: Kernel.Types.Id.Id Domain.Types.Person.Person,
    pickupTime :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    vehicle :: Kernel.Prelude.Maybe Domain.Types.ServiceTierType.ServiceTierType
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets ShuttlePreferenceEdit where
  hideSecrets = Kernel.Prelude.identity

data ShuttlePublishedRoute = ShuttlePublishedRoute
  { distanceMeters :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    durationMinutes :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    firstDeparture :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    name :: Kernel.Prelude.Text,
    passOrganizationId :: Kernel.Types.Id.Id Domain.Types.PassOrganization.PassOrganization,
    routeCode :: Kernel.Prelude.Text,
    routeType :: Kernel.Prelude.Text,
    shape :: [[Kernel.Prelude.Double]],
    shortName :: Kernel.Prelude.Text,
    stops :: [ShuttlePublishedStop],
    tripCount :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    trips :: [ShuttlePublishedTripInfo],
    vehicle :: Domain.Types.ServiceTierType.ServiceTierType
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ShuttlePublishedRoutesResp = ShuttlePublishedRoutesResp
  { feedKey :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    maxWalkMeters :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    routes :: [ShuttlePublishedRoute],
    unserved :: [ShuttleUnservedRider]
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ShuttlePublishedStop = ShuttlePublishedStop
  { lat :: Kernel.Prelude.Double,
    lon :: Kernel.Prelude.Double,
    minutesFromStart :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    name :: Kernel.Prelude.Text,
    riderDirectMinutes :: Kernel.Prelude.Maybe [Kernel.Prelude.Maybe Kernel.Prelude.Int],
    riderWalkMeters :: Kernel.Prelude.Maybe [Kernel.Prelude.Int],
    riders :: Kernel.Prelude.Maybe [Kernel.Prelude.Text],
    sequence :: Kernel.Prelude.Int,
    stopCode :: Kernel.Prelude.Text,
    walks :: Kernel.Prelude.Maybe [ShuttleStopWalk]
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ShuttlePublishedTripInfo = ShuttlePublishedTripInfo
  { days :: [Kernel.Prelude.Text],
    departure :: Kernel.Prelude.Text,
    direction :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    riders :: Kernel.Prelude.Int,
    slot :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    tripId :: Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ShuttleRequestDecisionsReq = ShuttleRequestDecisionsReq
  { allowed :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    assignments :: [ShuttleRouteAssignment],
    edits :: Kernel.Prelude.Maybe [ShuttleRouteEdit],
    leaves :: [ShuttleLeave],
    preferences :: [ShuttlePreferenceEdit],
    reconsiders :: [Kernel.Types.Id.Id Domain.Types.Person.Person],
    rejections :: [ShuttleRequestRejection],
    routes :: Kernel.Prelude.Maybe [ShuttleRoutePlan],
    suboptimal :: Kernel.Prelude.Maybe [Kernel.Prelude.Text]
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ShuttleRequestDecisionsTReq = ShuttleRequestDecisionsTReq
  { allowed :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    assignments :: [ShuttleRouteAssignmentT],
    edits :: Kernel.Prelude.Maybe [ShuttleRouteEditT],
    leaves :: [ShuttleLeave],
    preferences :: [ShuttlePreferenceEdit],
    reconsiders :: [Kernel.Types.Id.Id Domain.Types.Person.Person],
    rejections :: [ShuttleRequestRejection],
    routes :: Kernel.Prelude.Maybe [ShuttleRoutePlanT],
    suboptimal :: Kernel.Prelude.Maybe [Kernel.Prelude.Text]
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON)

instance Kernel.Types.HideSecrets.HideSecrets ShuttleRequestDecisionsReq where
  type ReqWithoutSecrets ShuttleRequestDecisionsReq = ShuttleRequestDecisionsTReq
  hideSecrets (ShuttleRequestDecisionsReq {..}) = (ShuttleRequestDecisionsTReq {assignments = map hideSecrets assignments, edits = fmap (map hideSecrets) edits, leaves = map hideSecrets leaves, preferences = map hideSecrets preferences, rejections = map hideSecrets rejections, routes = fmap (map hideSecrets) routes, ..})

data ShuttleRequestRejection = ShuttleRequestRejection {note :: Kernel.Prelude.Text, personId :: Kernel.Types.Id.Id Domain.Types.Person.Person}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets ShuttleRequestRejection where
  hideSecrets = Kernel.Prelude.identity

data ShuttleRideChangesReq = ShuttleRideChangesReq
  { absent :: [Kernel.Types.Id.Id Domain.Types.Person.Person],
    cancellations :: [ShuttleTripCancellation],
    crew :: [ShuttleTripCrew],
    noShow :: [Kernel.Types.Id.Id Domain.Types.Person.Person],
    notify :: Kernel.Prelude.Bool,
    offDays :: [ShuttleOffDay],
    placements :: [ShuttleTripPlacement],
    reschedules :: [ShuttleTripReschedule],
    serviceDate :: Data.Time.Day,
    session :: Domain.Types.ShuttleTrip.ShuttleSession
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ShuttleRideChangesTReq = ShuttleRideChangesTReq
  { absent :: [Kernel.Types.Id.Id Domain.Types.Person.Person],
    cancellations :: [ShuttleTripCancellation],
    crew :: [ShuttleTripCrewT],
    noShow :: [Kernel.Types.Id.Id Domain.Types.Person.Person],
    notify :: Kernel.Prelude.Bool,
    offDays :: [ShuttleOffDay],
    placements :: [ShuttleTripPlacementT],
    reschedules :: [ShuttleTripReschedule],
    serviceDate :: Data.Time.Day,
    session :: Domain.Types.ShuttleTrip.ShuttleSession
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON)

instance Kernel.Types.HideSecrets.HideSecrets ShuttleRideChangesReq where
  type ReqWithoutSecrets ShuttleRideChangesReq = ShuttleRideChangesTReq
  hideSecrets (ShuttleRideChangesReq {..}) = (ShuttleRideChangesTReq {cancellations = map hideSecrets cancellations, crew = map hideSecrets crew, offDays = map hideSecrets offDays, placements = map hideSecrets placements, reschedules = map hideSecrets reschedules, ..})

data ShuttleRideChangesResp = ShuttleRideChangesResp {failures :: [Kernel.Prelude.Text], newRiders :: [Kernel.Prelude.Text]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ShuttleRouteAssignment = ShuttleRouteAssignment
  { newStop :: Kernel.Prelude.Maybe ShuttleNewStop,
    personId :: Kernel.Types.Id.Id Domain.Types.Person.Person,
    routeCode :: Kernel.Prelude.Text,
    session :: Domain.Types.ShuttleTrip.ShuttleSession,
    stopCode :: Kernel.Prelude.Maybe Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ShuttleRouteAssignmentT = ShuttleRouteAssignmentT
  { newStop :: Kernel.Prelude.Maybe ShuttleNewStop,
    personId :: Kernel.Types.Id.Id Domain.Types.Person.Person,
    routeCode :: Kernel.Prelude.Text,
    session :: Domain.Types.ShuttleTrip.ShuttleSession,
    stopCode :: Kernel.Prelude.Maybe Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON)

instance Kernel.Types.HideSecrets.HideSecrets ShuttleRouteAssignment where
  type ReqWithoutSecrets ShuttleRouteAssignment = ShuttleRouteAssignmentT
  hideSecrets (ShuttleRouteAssignment {..}) = (ShuttleRouteAssignmentT {newStop = hideSecrets <$> newStop, ..})

data ShuttleRouteEdit = ShuttleRouteEdit {routeCode :: Kernel.Prelude.Text, stops :: [ShuttleRouteEditStop], vehicle :: Kernel.Prelude.Maybe Domain.Types.ServiceTierType.ServiceTierType}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ShuttleRouteEditT = ShuttleRouteEditT {routeCode :: Kernel.Prelude.Text, stops :: [ShuttleRouteEditStop], vehicle :: Kernel.Prelude.Maybe Domain.Types.ServiceTierType.ServiceTierType}
  deriving stock (Generic)
  deriving anyclass (ToJSON)

instance Kernel.Types.HideSecrets.HideSecrets ShuttleRouteEdit where
  type ReqWithoutSecrets ShuttleRouteEdit = ShuttleRouteEditT
  hideSecrets (ShuttleRouteEdit {..}) = (ShuttleRouteEditT {stops = map hideSecrets stops, ..})

data ShuttleRouteEditStop = ShuttleRouteEditStop
  { lat :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    lon :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    name :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    stopCode :: Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets ShuttleRouteEditStop where
  hideSecrets = Kernel.Prelude.identity

data ShuttleRoutePlan = ShuttleRoutePlan
  { passOrganizationId :: Kernel.Types.Id.Id Domain.Types.PassOrganization.PassOrganization,
    routeCode :: Kernel.Prelude.Text,
    session :: Domain.Types.ShuttleTrip.ShuttleSession,
    slot :: Kernel.Prelude.Text,
    stops :: [ShuttleRoutePlanStop],
    vehicle :: Domain.Types.ServiceTierType.ServiceTierType
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ShuttleRoutePlanT = ShuttleRoutePlanT
  { passOrganizationId :: Kernel.Types.Id.Id Domain.Types.PassOrganization.PassOrganization,
    routeCode :: Kernel.Prelude.Text,
    session :: Domain.Types.ShuttleTrip.ShuttleSession,
    slot :: Kernel.Prelude.Text,
    stops :: [ShuttleRoutePlanStop],
    vehicle :: Domain.Types.ServiceTierType.ServiceTierType
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON)

instance Kernel.Types.HideSecrets.HideSecrets ShuttleRoutePlan where
  type ReqWithoutSecrets ShuttleRoutePlan = ShuttleRoutePlanT
  hideSecrets (ShuttleRoutePlan {..}) = (ShuttleRoutePlanT {stops = map hideSecrets stops, ..})

data ShuttleRoutePlanStop = ShuttleRoutePlanStop
  { lat :: Kernel.Prelude.Double,
    lon :: Kernel.Prelude.Double,
    name :: Kernel.Prelude.Text,
    riders :: [Kernel.Types.Id.Id Domain.Types.Person.Person],
    stopCode :: Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets ShuttleRoutePlanStop where
  hideSecrets = Kernel.Prelude.identity

data ShuttleRoutesPublishReq = ShuttleRoutesPublishReq {edits :: [ShuttleRouteEdit]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ShuttleRoutesPublishTReq = ShuttleRoutesPublishTReq {edits :: [ShuttleRouteEditT]}
  deriving stock (Generic)
  deriving anyclass (ToJSON)

instance Kernel.Types.HideSecrets.HideSecrets ShuttleRoutesPublishReq where
  type ReqWithoutSecrets ShuttleRoutesPublishReq = ShuttleRoutesPublishTReq
  hideSecrets (ShuttleRoutesPublishReq {..}) = ShuttleRoutesPublishTReq {edits = map hideSecrets edits}

data ShuttleRoutesPublishResp = ShuttleRoutesPublishResp {fileName :: Kernel.Prelude.Text, gtfsZipBase64 :: Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ShuttleSessionStatusResp = ShuttleSessionStatusResp
  { cancelled :: Kernel.Prelude.Int,
    coming :: Kernel.Prelude.Int,
    confirmed :: Kernel.Prelude.Int,
    departsAt :: Kernel.Prelude.Maybe Data.Time.UTCTime,
    finaliseAt :: Kernel.Prelude.Maybe Data.Time.UTCTime,
    finalised :: Kernel.Prelude.Bool,
    routes :: [Kernel.Prelude.Text],
    runsPending :: Kernel.Prelude.Int,
    serviceDate :: Data.Time.Day,
    session :: Domain.Types.ShuttleTrip.ShuttleSession
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ShuttleStopGimsCheckItem = ShuttleStopGimsCheckItem
  { detail :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    options :: [ShuttleStopGimsOption],
    personId :: Kernel.Types.Id.Id Domain.Types.Person.Person,
    reason :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    routes :: [ShuttleStopGimsRoute],
    served :: Kernel.Prelude.Bool
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ShuttleStopGimsCheckReq = ShuttleStopGimsCheckReq {personIds :: [Kernel.Types.Id.Id Domain.Types.Person.Person], replan :: Kernel.Prelude.Maybe Kernel.Prelude.Bool, vehicles :: Kernel.Prelude.Maybe [ShuttleVehicleCount]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ShuttleStopGimsCheckTReq = ShuttleStopGimsCheckTReq {personIds :: [Kernel.Types.Id.Id Domain.Types.Person.Person], replan :: Kernel.Prelude.Maybe Kernel.Prelude.Bool, vehicles :: Kernel.Prelude.Maybe [ShuttleVehicleCount]}
  deriving stock (Generic)
  deriving anyclass (ToJSON)

instance Kernel.Types.HideSecrets.HideSecrets ShuttleStopGimsCheckReq where
  type ReqWithoutSecrets ShuttleStopGimsCheckReq = ShuttleStopGimsCheckTReq
  hideSecrets (ShuttleStopGimsCheckReq {..}) = (ShuttleStopGimsCheckTReq {vehicles = fmap (map hideSecrets) vehicles, ..})

data ShuttleStopGimsCheckResp = ShuttleStopGimsCheckResp {results :: [ShuttleStopGimsCheckItem], routes :: [ShuttleRoutePlan]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ShuttleStopGimsOption = ShuttleStopGimsOption
  { extraRidePercent :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    place :: ShuttleStopGimsRoute,
    riders :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    time :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    vehicle :: Kernel.Prelude.Maybe Domain.Types.ServiceTierType.ServiceTierType,
    walkMeters :: Kernel.Prelude.Maybe Kernel.Prelude.Int
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ShuttleStopGimsRoute = ShuttleStopGimsRoute
  { kind :: Kernel.Prelude.Text,
    lat :: Kernel.Prelude.Double,
    lon :: Kernel.Prelude.Double,
    routeCode :: Kernel.Prelude.Text,
    routeName :: Kernel.Prelude.Text,
    session :: Domain.Types.ShuttleTrip.ShuttleSession,
    slots :: [Kernel.Prelude.Text],
    stopCode :: Kernel.Prelude.Text,
    stopName :: Kernel.Prelude.Text,
    walkMeters :: Kernel.Prelude.Maybe Kernel.Prelude.Int
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ShuttleStopWalk = ShuttleStopWalk {meters :: Kernel.Prelude.Int, personId :: Kernel.Types.Id.Id Domain.Types.Person.Person}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ShuttleSubscriptionItem = ShuttleSubscriptionItem
  { amount :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    attendance :: Kernel.Prelude.Text,
    companyName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    daysOfWeek :: [Data.Time.Calendar.DayOfWeek],
    destinationStopCode :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    directions :: [Domain.Types.RecurringTripLeg.LegDirection],
    driverAssigned :: Kernel.Prelude.Bool,
    dropTime :: Kernel.Prelude.Maybe Data.Time.LocalTime.TimeOfDay,
    employeeName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    endDate :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    officeName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    officeTime :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    passCode :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    passStatus :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    personId :: Kernel.Types.Id.Id Domain.Types.Person.Person,
    pickupAddress :: Kernel.Prelude.Text,
    pickupTime :: Kernel.Prelude.Maybe Data.Time.LocalTime.TimeOfDay,
    plan :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    routeId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    sourceStopCode :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    startDate :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    stopCode :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    stopName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    stopTime :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    timeSlot :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    tripId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    tripStatus :: Kernel.Prelude.Maybe Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ShuttleSubscriptionListResp = ShuttleSubscriptionListResp {finalised :: Kernel.Prelude.Bool, subscriptions :: [ShuttleSubscriptionItem]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ShuttleTripCancellation = ShuttleTripCancellation {reason :: Kernel.Prelude.Text, routeCode :: Kernel.Prelude.Text, slot :: Kernel.Prelude.Maybe Kernel.Prelude.Text, tripId :: Kernel.Prelude.Maybe Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets ShuttleTripCancellation where
  hideSecrets = Kernel.Prelude.identity

data ShuttleTripCrew = ShuttleTripCrew
  { driverMobileNumber :: Kernel.Prelude.Text,
    driverName :: Kernel.Prelude.Text,
    reason :: Kernel.Prelude.Text,
    routeCode :: Kernel.Prelude.Text,
    slot :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    tripId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    vehicleNo :: Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ShuttleTripCrewT = ShuttleTripCrewT
  { reason :: Kernel.Prelude.Text,
    routeCode :: Kernel.Prelude.Text,
    slot :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    tripId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    vehicleNo :: Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON)

instance Kernel.Types.HideSecrets.HideSecrets ShuttleTripCrew where
  type ReqWithoutSecrets ShuttleTripCrew = ShuttleTripCrewT
  hideSecrets (ShuttleTripCrew {..}) = (ShuttleTripCrewT {..})

data ShuttleTripPlacement = ShuttleTripPlacement
  { guestMobileNumber :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    guestName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    personId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
    routeCode :: Kernel.Prelude.Text,
    slot :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    stopCode :: Kernel.Prelude.Text,
    tripId :: Kernel.Prelude.Maybe Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ShuttleTripPlacementT = ShuttleTripPlacementT
  { guestName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    personId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
    routeCode :: Kernel.Prelude.Text,
    slot :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    stopCode :: Kernel.Prelude.Text,
    tripId :: Kernel.Prelude.Maybe Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON)

instance Kernel.Types.HideSecrets.HideSecrets ShuttleTripPlacement where
  type ReqWithoutSecrets ShuttleTripPlacement = ShuttleTripPlacementT
  hideSecrets (ShuttleTripPlacement {..}) = (ShuttleTripPlacementT {..})

data ShuttleTripReschedule = ShuttleTripReschedule {firstPickup :: Kernel.Prelude.Text, routeCode :: Kernel.Prelude.Text, slot :: Kernel.Prelude.Maybe Kernel.Prelude.Text, tripId :: Kernel.Prelude.Maybe Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets ShuttleTripReschedule where
  hideSecrets = Kernel.Prelude.identity

data ShuttleUnservedRider = ShuttleUnservedRider
  { companyName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    detail :: Kernel.Prelude.Text,
    employeeName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    homeAddress :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    homeLat :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    homeLon :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    personId :: Kernel.Types.Id.Id Domain.Types.Person.Person,
    reason :: Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ShuttleVehicleCount = ShuttleVehicleCount {count :: Kernel.Prelude.Int, serviceTier :: Domain.Types.ServiceTierType.ServiceTierType}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets ShuttleVehicleCount where
  hideSecrets = Kernel.Prelude.identity

type GetCorporateShuttlePublishedRoutes =
  "publishedRoutes" :> QueryParam "day" Kernel.Prelude.Text :> QueryParam "subscribedOnly" Kernel.Prelude.Bool
    :> QueryParam
         "serviceDate"
         Data.Time.Day
    :> QueryParam "session" Domain.Types.ShuttleTrip.ShuttleSession
    :> Get '[JSON] ShuttlePublishedRoutesResp

type PostCorporateShuttleRoutesPublish =
  "routes" :> "publish" :> QueryParam "subscribedOnly" Kernel.Prelude.Bool :> QueryParam "serviceDate" Data.Time.Day
    :> ReqBody
         '[JSON]
         ShuttleRoutesPublishReq
    :> Post '[JSON] ShuttleRoutesPublishResp

type GetCorporateShuttleSubscriptions =
  "subscriptions" :> QueryParam "serviceDate" Data.Time.Day :> QueryParam "session" Domain.Types.ShuttleTrip.ShuttleSession
    :> Get
         '[JSON]
         ShuttleSubscriptionListResp

type GetCorporateShuttleSessionStatus =
  "sessionStatus" :> MandatoryQueryParam "serviceDate" Data.Time.Day :> MandatoryQueryParam "session" Domain.Types.ShuttleTrip.ShuttleSession
    :> Get
         '[JSON]
         ShuttleSessionStatusResp

type PostCorporateShuttleSessionFinalise =
  "session" :> "finalise" :> QueryParam "routes" Kernel.Prelude.Text :> MandatoryQueryParam "serviceDate" Data.Time.Day
    :> MandatoryQueryParam
         "session"
         Domain.Types.ShuttleTrip.ShuttleSession
    :> Post '[JSON] Kernel.Types.APISuccess.APISuccess

type PostCorporateShuttleSessionReset =
  "session" :> "reset" :> MandatoryQueryParam "serviceDate" Data.Time.Day
    :> MandatoryQueryParam
         "session"
         Domain.Types.ShuttleTrip.ShuttleSession
    :> Post '[JSON] Kernel.Types.APISuccess.APISuccess

type PostCorporateShuttleSessionInGims =
  "session" :> "inGims" :> MandatoryQueryParam "serviceDate" Data.Time.Day
    :> MandatoryQueryParam
         "session"
         Domain.Types.ShuttleTrip.ShuttleSession
    :> MandatoryQueryParam "what" Kernel.Prelude.Text
    :> Post '[JSON] Kernel.Types.APISuccess.APISuccess

type GetCorporateShuttleHistory = "history" :> MandatoryQueryParam "from" Data.Time.Day :> MandatoryQueryParam "to" Data.Time.Day :> Get '[JSON] ShuttleHistoryResp

type PostCorporateShuttleRequestsGimsCheck = "requests" :> "gimsCheck" :> ReqBody '[JSON] ShuttleStopGimsCheckReq :> Post '[JSON] ShuttleStopGimsCheckResp

type GetCorporateShuttleCompaniesStopMode = "companies" :> "stopMode" :> Get '[JSON] ShuttleCompanyStopModeListResp

type PostCorporateShuttleCompaniesStopMode = "companies" :> "stopMode" :> ReqBody '[JSON] ShuttleCompanyStopModeReq :> Post '[JSON] Kernel.Types.APISuccess.APISuccess

type PostCorporateShuttleManualRuns = "manual" :> "runs" :> ReqBody '[JSON] ShuttleManualRunsReq :> Post '[JSON] ShuttleManualRunsResp

type PostCorporateShuttleRequestsDecisions = "requests" :> "decisions" :> ReqBody '[JSON] ShuttleRequestDecisionsReq :> Post '[JSON] Kernel.Types.APISuccess.APISuccess

type PostCorporateShuttleSessionReplan = "session" :> "replan" :> ReqBody '[JSON] ShuttleRideChangesReq :> Post '[JSON] ShuttleRideChangesResp

data CorporateShuttleUserActionType
  = GET_CORPORATE_SHUTTLE_PUBLISHED_ROUTES
  | POST_CORPORATE_SHUTTLE_ROUTES_PUBLISH
  | GET_CORPORATE_SHUTTLE_SUBSCRIPTIONS
  | GET_CORPORATE_SHUTTLE_SESSION_STATUS
  | POST_CORPORATE_SHUTTLE_SESSION_FINALISE
  | POST_CORPORATE_SHUTTLE_SESSION_RESET
  | POST_CORPORATE_SHUTTLE_SESSION_IN_GIMS
  | GET_CORPORATE_SHUTTLE_HISTORY
  | POST_CORPORATE_SHUTTLE_REQUESTS_GIMS_CHECK
  | GET_CORPORATE_SHUTTLE_COMPANIES_STOP_MODE
  | POST_CORPORATE_SHUTTLE_COMPANIES_STOP_MODE
  | POST_CORPORATE_SHUTTLE_MANUAL_RUNS
  | POST_CORPORATE_SHUTTLE_REQUESTS_DECISIONS
  | POST_CORPORATE_SHUTTLE_SESSION_REPLAN
  deriving stock (Show, Read, Generic, Eq, Ord)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

$(Data.Singletons.TH.genSingletons [''CorporateShuttleUserActionType])
