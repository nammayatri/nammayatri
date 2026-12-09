{-# LANGUAGE StandaloneKindSignatures #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Types.Dashboard.AppManagement.Endpoints.ShuttleInterest where

import Data.OpenApi (ToSchema)
import qualified Data.Singletons.TH
import qualified Data.Time
import qualified Data.Time.Calendar
import qualified Data.Time.LocalTime
import qualified "this" Domain.Types.PassOrganization
import qualified "this" Domain.Types.Person
import qualified "this" Domain.Types.ShuttleInterest
import qualified "this" Domain.Types.ShuttleTrip
import EulerHS.Prelude hiding (id, state)
import qualified EulerHS.Types
import qualified Kernel.Prelude
import qualified Kernel.Types.APISuccess
import Kernel.Types.Common
import qualified Kernel.Types.Common
import qualified Kernel.Types.HideSecrets
import qualified Kernel.Types.Id
import Servant
import Servant.Client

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

data ShuttleInterestItem = ShuttleInterestItem
  { companyDomain :: Kernel.Prelude.Text,
    companyName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    createdAt :: Data.Time.UTCTime,
    daysOfWeek :: [Data.Time.Calendar.DayOfWeek],
    dropAddress :: Kernel.Prelude.Text,
    dropLat :: Kernel.Prelude.Double,
    dropLon :: Kernel.Prelude.Double,
    dropTime :: Kernel.Prelude.Maybe Data.Time.LocalTime.TimeOfDay,
    employeeName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    eveningStopCode :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    eveningStopName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    morningStopCode :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    morningStopName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    passOrganizationId :: Kernel.Types.Id.Id Domain.Types.PassOrganization.PassOrganization,
    personId :: Kernel.Types.Id.Id Domain.Types.Person.Person,
    pickupAddress :: Kernel.Prelude.Text,
    pickupLat :: Kernel.Prelude.Double,
    pickupLon :: Kernel.Prelude.Double,
    pickupTime :: Kernel.Prelude.Maybe Data.Time.LocalTime.TimeOfDay,
    stopName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    stopRequestType :: Kernel.Prelude.Maybe Domain.Types.ShuttleInterest.ShuttleStopRequestType,
    stopStatus :: Kernel.Prelude.Maybe Domain.Types.ShuttleInterest.ShuttleStopStatus,
    tripType :: Domain.Types.ShuttleInterest.ShuttleTripType,
    updatedAt :: Data.Time.UTCTime
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ShuttleInterestListResp = ShuttleInterestListResp {interests :: [ShuttleInterestItem], limit :: Kernel.Prelude.Int, offset :: Kernel.Prelude.Int}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ShuttleInterestMapPoint = ShuttleInterestMapPoint
  { companyDomain :: Kernel.Prelude.Text,
    companyName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    dropAddress :: Kernel.Prelude.Text,
    dropLat :: Kernel.Prelude.Double,
    dropLon :: Kernel.Prelude.Double,
    employeeName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    passOrganizationId :: Kernel.Types.Id.Id Domain.Types.PassOrganization.PassOrganization,
    personId :: Kernel.Types.Id.Id Domain.Types.Person.Person,
    pickupAddress :: Kernel.Prelude.Text,
    pickupLat :: Kernel.Prelude.Double,
    pickupLon :: Kernel.Prelude.Double,
    tripType :: Domain.Types.ShuttleInterest.ShuttleTripType
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ShuttleInterestMapResp = ShuttleInterestMapResp {points :: [ShuttleInterestMapPoint]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ShuttleManualRider = ShuttleManualRider {mobileNumber :: Kernel.Prelude.Text, name :: Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ShuttleManualRoute = ShuttleManualRoute {driverMobileNumber :: Kernel.Prelude.Text, driverName :: Kernel.Prelude.Text, officeTime :: Kernel.Prelude.Text, routeCode :: Kernel.Prelude.Text, stops :: [ShuttleManualStop]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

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

instance Kernel.Types.HideSecrets.HideSecrets ShuttleManualRunsReq where
  hideSecrets = Kernel.Prelude.identity

data ShuttleManualRunsResp = ShuttleManualRunsResp {created :: Kernel.Prelude.Int, existing :: Kernel.Prelude.Int, failures :: [Kernel.Prelude.Text], newRiders :: [Kernel.Prelude.Text], trips :: [ShuttleManualTrip]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ShuttleManualStop = ShuttleManualStop {lat :: Kernel.Prelude.Double, lon :: Kernel.Prelude.Double, name :: Kernel.Prelude.Text, riders :: [ShuttleManualRider], time :: Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ShuttleManualTrip = ShuttleManualTrip {driverName :: Kernel.Prelude.Text, riders :: Kernel.Prelude.Int, routeCode :: Kernel.Prelude.Text, tripId :: Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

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

data ShuttlePublishedRoute = ShuttlePublishedRoute
  { distanceMeters :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    durationMinutes :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    fareAmount :: Kernel.Types.Common.HighPrecMoney,
    firstDeparture :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    name :: Kernel.Prelude.Text,
    passOrganizationId :: Kernel.Types.Id.Id Domain.Types.PassOrganization.PassOrganization,
    routeCode :: Kernel.Prelude.Text,
    routeType :: Kernel.Prelude.Text,
    shape :: [[Kernel.Prelude.Double]],
    shortName :: Kernel.Prelude.Text,
    stops :: [ShuttlePublishedStop],
    tripCount :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    trips :: [ShuttlePublishedTripInfo]
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ShuttlePublishedRoutesResp = ShuttlePublishedRoutesResp {feedKey :: Kernel.Prelude.Maybe Kernel.Prelude.Text, routes :: [ShuttlePublishedRoute], unserved :: [ShuttleUnservedRider]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ShuttlePublishedStop = ShuttlePublishedStop
  { lat :: Kernel.Prelude.Double,
    lon :: Kernel.Prelude.Double,
    minutesFromStart :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    name :: Kernel.Prelude.Text,
    sequence :: Kernel.Prelude.Int,
    stopCode :: Kernel.Prelude.Text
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

data ShuttleRoutesPublishResp = ShuttleRoutesPublishResp {fileName :: Kernel.Prelude.Text, gtfsZipBase64 :: Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ShuttleSessionStatusResp = ShuttleSessionStatusResp
  { cancelled :: Kernel.Prelude.Int,
    coming :: Kernel.Prelude.Int,
    confirmBy :: Kernel.Prelude.Maybe Data.Time.UTCTime,
    confirmed :: Kernel.Prelude.Int,
    confirmedPlan :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    cutoff :: Kernel.Prelude.Maybe Data.Time.UTCTime,
    droppedStops :: [Kernel.Prelude.Text],
    finalised :: Kernel.Prelude.Bool,
    routes :: [Kernel.Prelude.Text],
    scheduled :: Kernel.Prelude.Int,
    serviceDate :: Data.Time.Day,
    session :: Domain.Types.ShuttleTrip.ShuttleSession
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ShuttleStopRequestItem = ShuttleStopRequestItem
  { companyName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    employeeName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    passOrganizationId :: Kernel.Types.Id.Id Domain.Types.PassOrganization.PassOrganization,
    personId :: Kernel.Types.Id.Id Domain.Types.Person.Person,
    pickupAddress :: Kernel.Prelude.Text,
    pickupLat :: Kernel.Prelude.Double,
    pickupLon :: Kernel.Prelude.Double,
    requestType :: Kernel.Prelude.Maybe Domain.Types.ShuttleInterest.ShuttleStopRequestType,
    reviewNote :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    reviewedAt :: Kernel.Prelude.Maybe Data.Time.UTCTime,
    status :: Kernel.Prelude.Maybe Domain.Types.ShuttleInterest.ShuttleStopStatus,
    stopCode :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    stopName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    submittedAt :: Data.Time.UTCTime
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ShuttleStopRequestListResp = ShuttleStopRequestListResp {requests :: [ShuttleStopRequestItem]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ShuttleStopRequestReviewReq = ShuttleStopRequestReviewReq {approve :: Kernel.Prelude.Bool, note :: Kernel.Prelude.Maybe Kernel.Prelude.Text, personId :: Kernel.Types.Id.Id Domain.Types.Person.Person}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets ShuttleStopRequestReviewReq where
  hideSecrets = Kernel.Prelude.identity

data ShuttleSubscriptionItem = ShuttleSubscriptionItem
  { amount :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    attendance :: Kernel.Prelude.Text,
    companyName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    daysOfWeek :: [Data.Time.Calendar.DayOfWeek],
    destinationStopCode :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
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
    stopName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    stopTime :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    timeSlot :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    tripId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    tripStatus :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    tripType :: Domain.Types.ShuttleInterest.ShuttleTripType
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ShuttleSubscriptionListResp = ShuttleSubscriptionListResp {finalised :: Kernel.Prelude.Bool, subscriptions :: [ShuttleSubscriptionItem]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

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

type API = "shuttleInterest" :> (GetShuttleInterestList :<|> (GetShuttleInterestMapPoints :<|> (GetShuttleInterestPublishedRoutes :<|> (PostShuttleInterestShuttleRoutesPublish :<|> (GetShuttleInterestSubscriptions :<|> (GetShuttleInterestSessionStatus :<|> (GetShuttleInterestAnalysis :<|> (PostShuttleInterestAnalysisCancel :<|> (PostShuttleInterestSessionSelect :<|> (PostShuttleInterestSessionReset :<|> (PostShuttleInterestSessionInGims :<|> (GetShuttleInterestHistory :<|> (PostShuttleInterestSessionWindow :<|> (GetShuttleInterestStopRequests :<|> (PostShuttleInterestStopRequestsReview :<|> (GetShuttleInterestCompaniesStopMode :<|> (PostShuttleInterestCompaniesStopMode :<|> PostShuttleInterestManualRuns)))))))))))))))))

type GetShuttleInterestList =
  "list"
    :> ( QueryParam "passOrganizationId" (Kernel.Types.Id.Id Domain.Types.PassOrganization.PassOrganization)
           :> ( QueryParam
                  "companyDomain"
                  Kernel.Prelude.Text
                  :> ( QueryParam "limit" Kernel.Prelude.Int
                         :> ( QueryParam "offset" Kernel.Prelude.Int
                                :> Get
                                     ('[JSON])
                                     ShuttleInterestListResp
                            )
                     )
              )
       )

type GetShuttleInterestMapPoints =
  "mapPoints"
    :> ( QueryParam "passOrganizationId" (Kernel.Types.Id.Id Domain.Types.PassOrganization.PassOrganization)
           :> ( QueryParam
                  "companyDomain"
                  Kernel.Prelude.Text
                  :> Get ('[JSON]) ShuttleInterestMapResp
              )
       )

type GetShuttleInterestPublishedRoutes =
  "publishedRoutes"
    :> ( QueryParam "day" Kernel.Prelude.Text
           :> ( QueryParam "subscribedOnly" Kernel.Prelude.Bool
                  :> ( QueryParam
                         "serviceDate"
                         Data.Time.Day
                         :> (QueryParam "session" Domain.Types.ShuttleTrip.ShuttleSession :> Get ('[JSON]) ShuttlePublishedRoutesResp)
                     )
              )
       )

type PostShuttleInterestShuttleRoutesPublish =
  "shuttleRoutes"
    :> ( "publish"
           :> ( QueryParam "subscribedOnly" Kernel.Prelude.Bool
                  :> ( QueryParam "serviceDate" Data.Time.Day
                         :> Post
                              ('[JSON])
                              ShuttleRoutesPublishResp
                     )
              )
       )

type GetShuttleInterestSubscriptions =
  "subscriptions"
    :> ( QueryParam "serviceDate" Data.Time.Day
           :> ( QueryParam "session" Domain.Types.ShuttleTrip.ShuttleSession
                  :> Get
                       ('[JSON])
                       ShuttleSubscriptionListResp
              )
       )

type GetShuttleInterestSessionStatus =
  "sessionStatus"
    :> ( MandatoryQueryParam "serviceDate" Data.Time.Day
           :> ( MandatoryQueryParam "session" Domain.Types.ShuttleTrip.ShuttleSession
                  :> Get
                       ('[JSON])
                       ShuttleSessionStatusResp
              )
       )

type GetShuttleInterestAnalysis =
  "analysis"
    :> ( QueryParam "recompute" Kernel.Prelude.Bool
           :> ( MandatoryQueryParam "serviceDate" Data.Time.Day
                  :> ( MandatoryQueryParam
                         "session"
                         Domain.Types.ShuttleTrip.ShuttleSession
                         :> Get ('[JSON]) ShuttleAnalysisResp
                     )
              )
       )

type PostShuttleInterestAnalysisCancel =
  "analysis"
    :> ( "cancel"
           :> ( MandatoryQueryParam "personId" (Kernel.Types.Id.Id Domain.Types.Person.Person)
                  :> ( MandatoryQueryParam
                         "serviceDate"
                         Data.Time.Day
                         :> ( MandatoryQueryParam "session" Domain.Types.ShuttleTrip.ShuttleSession
                                :> ( MandatoryQueryParam
                                       "cancel"
                                       Kernel.Prelude.Bool
                                       :> Post
                                            ('[JSON])
                                            Kernel.Types.APISuccess.APISuccess
                                   )
                            )
                     )
              )
       )

type PostShuttleInterestSessionSelect =
  "session"
    :> ( "select"
           :> ( MandatoryQueryParam "serviceDate" Data.Time.Day
                  :> ( MandatoryQueryParam
                         "session"
                         Domain.Types.ShuttleTrip.ShuttleSession
                         :> (MandatoryQueryParam "plan" Kernel.Prelude.Text :> Post ('[JSON]) Kernel.Types.APISuccess.APISuccess)
                     )
              )
       )

type PostShuttleInterestSessionReset =
  "session"
    :> ( "reset"
           :> ( MandatoryQueryParam "serviceDate" Data.Time.Day
                  :> ( MandatoryQueryParam
                         "session"
                         Domain.Types.ShuttleTrip.ShuttleSession
                         :> Post ('[JSON]) Kernel.Types.APISuccess.APISuccess
                     )
              )
       )

type PostShuttleInterestSessionInGims =
  "session"
    :> ( "inGims"
           :> ( MandatoryQueryParam "serviceDate" Data.Time.Day
                  :> ( MandatoryQueryParam
                         "session"
                         Domain.Types.ShuttleTrip.ShuttleSession
                         :> (MandatoryQueryParam "what" Kernel.Prelude.Text :> Post ('[JSON]) Kernel.Types.APISuccess.APISuccess)
                     )
              )
       )

type GetShuttleInterestHistory = "history" :> (MandatoryQueryParam "from" Data.Time.Day :> (MandatoryQueryParam "to" Data.Time.Day :> Get ('[JSON]) ShuttleHistoryResp))

type PostShuttleInterestSessionWindow =
  "session"
    :> ( "window"
           :> ( MandatoryQueryParam "serviceDate" Data.Time.Day
                  :> ( MandatoryQueryParam
                         "session"
                         Domain.Types.ShuttleTrip.ShuttleSession
                         :> (MandatoryQueryParam "minutes" Kernel.Prelude.Int :> Post ('[JSON]) Kernel.Types.APISuccess.APISuccess)
                     )
              )
       )

type GetShuttleInterestStopRequests =
  "stopRequests"
    :> ( QueryParam "status" Domain.Types.ShuttleInterest.ShuttleStopStatus
           :> ( QueryParam
                  "passOrganizationId"
                  (Kernel.Types.Id.Id Domain.Types.PassOrganization.PassOrganization)
                  :> Get ('[JSON]) ShuttleStopRequestListResp
              )
       )

type PostShuttleInterestStopRequestsReview = "stopRequests" :> ("review" :> (ReqBody ('[JSON]) ShuttleStopRequestReviewReq :> Post ('[JSON]) Kernel.Types.APISuccess.APISuccess))

type GetShuttleInterestCompaniesStopMode = "companies" :> ("stopMode" :> Get ('[JSON]) ShuttleCompanyStopModeListResp)

type PostShuttleInterestCompaniesStopMode = "companies" :> ("stopMode" :> (ReqBody ('[JSON]) ShuttleCompanyStopModeReq :> Post ('[JSON]) Kernel.Types.APISuccess.APISuccess))

type PostShuttleInterestManualRuns = "manual" :> ("runs" :> (ReqBody ('[JSON]) ShuttleManualRunsReq :> Post ('[JSON]) ShuttleManualRunsResp))

data ShuttleInterestAPIs = ShuttleInterestAPIs
  { getShuttleInterestList :: (Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.PassOrganization.PassOrganization) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Text) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Int) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Int) -> EulerHS.Types.EulerClient ShuttleInterestListResp)))),
    getShuttleInterestMapPoints :: (Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.PassOrganization.PassOrganization) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Text) -> EulerHS.Types.EulerClient ShuttleInterestMapResp)),
    getShuttleInterestPublishedRoutes :: (Kernel.Prelude.Maybe (Kernel.Prelude.Text) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Bool) -> (Kernel.Prelude.Maybe (Data.Time.Day) -> (Kernel.Prelude.Maybe (Domain.Types.ShuttleTrip.ShuttleSession) -> EulerHS.Types.EulerClient ShuttlePublishedRoutesResp)))),
    postShuttleInterestShuttleRoutesPublish :: (Kernel.Prelude.Maybe (Kernel.Prelude.Bool) -> (Kernel.Prelude.Maybe (Data.Time.Day) -> EulerHS.Types.EulerClient ShuttleRoutesPublishResp)),
    getShuttleInterestSubscriptions :: (Kernel.Prelude.Maybe (Data.Time.Day) -> (Kernel.Prelude.Maybe (Domain.Types.ShuttleTrip.ShuttleSession) -> EulerHS.Types.EulerClient ShuttleSubscriptionListResp)),
    getShuttleInterestSessionStatus :: (Data.Time.Day -> (Domain.Types.ShuttleTrip.ShuttleSession -> EulerHS.Types.EulerClient ShuttleSessionStatusResp)),
    getShuttleInterestAnalysis :: (Kernel.Prelude.Maybe (Kernel.Prelude.Bool) -> (Data.Time.Day -> (Domain.Types.ShuttleTrip.ShuttleSession -> EulerHS.Types.EulerClient ShuttleAnalysisResp))),
    postShuttleInterestAnalysisCancel :: (Kernel.Types.Id.Id Domain.Types.Person.Person -> (Data.Time.Day -> (Domain.Types.ShuttleTrip.ShuttleSession -> (Kernel.Prelude.Bool -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess)))),
    postShuttleInterestSessionSelect :: (Data.Time.Day -> (Domain.Types.ShuttleTrip.ShuttleSession -> (Kernel.Prelude.Text -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess))),
    postShuttleInterestSessionReset :: (Data.Time.Day -> (Domain.Types.ShuttleTrip.ShuttleSession -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess)),
    postShuttleInterestSessionInGims :: (Data.Time.Day -> (Domain.Types.ShuttleTrip.ShuttleSession -> (Kernel.Prelude.Text -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess))),
    getShuttleInterestHistory :: (Data.Time.Day -> (Data.Time.Day -> EulerHS.Types.EulerClient ShuttleHistoryResp)),
    postShuttleInterestSessionWindow :: (Data.Time.Day -> (Domain.Types.ShuttleTrip.ShuttleSession -> (Kernel.Prelude.Int -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess))),
    getShuttleInterestStopRequests :: (Kernel.Prelude.Maybe (Domain.Types.ShuttleInterest.ShuttleStopStatus) -> (Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.PassOrganization.PassOrganization) -> EulerHS.Types.EulerClient ShuttleStopRequestListResp)),
    postShuttleInterestStopRequestsReview :: (ShuttleStopRequestReviewReq -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess),
    getShuttleInterestCompaniesStopMode :: (EulerHS.Types.EulerClient ShuttleCompanyStopModeListResp),
    postShuttleInterestCompaniesStopMode :: (ShuttleCompanyStopModeReq -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess),
    postShuttleInterestManualRuns :: (ShuttleManualRunsReq -> EulerHS.Types.EulerClient ShuttleManualRunsResp)
  }

mkShuttleInterestAPIs :: Client EulerHS.Types.EulerClient API -> ShuttleInterestAPIs
mkShuttleInterestAPIs shuttleInterestClient = (ShuttleInterestAPIs {..})
  where
    getShuttleInterestList :<|> getShuttleInterestMapPoints :<|> getShuttleInterestPublishedRoutes :<|> postShuttleInterestShuttleRoutesPublish :<|> getShuttleInterestSubscriptions :<|> getShuttleInterestSessionStatus :<|> getShuttleInterestAnalysis :<|> postShuttleInterestAnalysisCancel :<|> postShuttleInterestSessionSelect :<|> postShuttleInterestSessionReset :<|> postShuttleInterestSessionInGims :<|> getShuttleInterestHistory :<|> postShuttleInterestSessionWindow :<|> getShuttleInterestStopRequests :<|> postShuttleInterestStopRequestsReview :<|> getShuttleInterestCompaniesStopMode :<|> postShuttleInterestCompaniesStopMode :<|> postShuttleInterestManualRuns = shuttleInterestClient

data ShuttleInterestUserActionType
  = GET_SHUTTLE_INTEREST_LIST
  | GET_SHUTTLE_INTEREST_MAP_POINTS
  | GET_SHUTTLE_INTEREST_PUBLISHED_ROUTES
  | POST_SHUTTLE_INTEREST_SHUTTLE_ROUTES_PUBLISH
  | GET_SHUTTLE_INTEREST_SUBSCRIPTIONS
  | GET_SHUTTLE_INTEREST_SESSION_STATUS
  | GET_SHUTTLE_INTEREST_ANALYSIS
  | POST_SHUTTLE_INTEREST_ANALYSIS_CANCEL
  | POST_SHUTTLE_INTEREST_SESSION_SELECT
  | POST_SHUTTLE_INTEREST_SESSION_RESET
  | POST_SHUTTLE_INTEREST_SESSION_IN_GIMS
  | GET_SHUTTLE_INTEREST_HISTORY
  | POST_SHUTTLE_INTEREST_SESSION_WINDOW
  | GET_SHUTTLE_INTEREST_STOP_REQUESTS
  | POST_SHUTTLE_INTEREST_STOP_REQUESTS_REVIEW
  | GET_SHUTTLE_INTEREST_COMPANIES_STOP_MODE
  | POST_SHUTTLE_INTEREST_COMPANIES_STOP_MODE
  | POST_SHUTTLE_INTEREST_MANUAL_RUNS
  deriving stock (Show, Read, Generic, Eq, Ord)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

$(Data.Singletons.TH.genSingletons [(''ShuttleInterestUserActionType)])
