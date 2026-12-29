{-# LANGUAGE StandaloneKindSignatures #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Types.Dashboard.AppManagement.Endpoints.RecurringTrip where

import Data.OpenApi (ToSchema)
import qualified Data.Singletons.TH
import qualified Data.Time
import qualified Data.Time.Calendar
import qualified Data.Time.LocalTime
import qualified "this" Domain.Types.PassOrganization
import qualified "this" Domain.Types.Person
import qualified "this" Domain.Types.RecurringTrip
import qualified "this" Domain.Types.RecurringTripLeg
import qualified Domain.Types.ServiceTierType
import EulerHS.Prelude hiding (id, state)
import qualified Kernel.Prelude
import qualified Kernel.Types.APISuccess
import Kernel.Types.Common
import qualified Kernel.Types.HideSecrets
import qualified Kernel.Types.Id
import Servant

data RecurringLegItem = RecurringLegItem
  { baseRouteCode :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    baseStopCode :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    baseStopName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    baseTripId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    departAt :: Data.Time.LocalTime.TimeOfDay,
    direction :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    from :: RiderPlace,
    id :: Kernel.Types.Id.Id Domain.Types.RecurringTripLeg.RecurringTripLeg,
    opsRouteCode :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    opsStopCode :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    stopCode :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    stopName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    stopSource :: Kernel.Prelude.Maybe Domain.Types.RecurringTripLeg.StopSource,
    to :: RiderPlace
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data RecurringRequestListResp = RecurringRequestListResp {requests :: [RecurringTripItem]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data RecurringRequestReviewReq = RecurringRequestReviewReq {approve :: Kernel.Prelude.Bool, id :: Kernel.Types.Id.Id Domain.Types.RecurringTrip.RecurringTrip, note :: Kernel.Prelude.Maybe Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets RecurringRequestReviewReq where
  hideSecrets = Kernel.Prelude.identity

data RecurringTripItem = RecurringTripItem
  { activeFrom :: Kernel.Prelude.Maybe Data.Time.Day,
    committedAt :: Kernel.Prelude.Maybe Data.Time.UTCTime,
    createdAt :: Data.Time.UTCTime,
    daysOfWeek :: [Data.Time.Calendar.DayOfWeek],
    discontinueReason :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    id :: Kernel.Types.Id.Id Domain.Types.RecurringTrip.RecurringTrip,
    legs :: [RecurringLegItem],
    pausedFrom :: Kernel.Prelude.Maybe Data.Time.Day,
    pausedUntil :: Kernel.Prelude.Maybe Data.Time.Day,
    programId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.PassOrganization.PassOrganization),
    programName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    replaces :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.RecurringTrip.RecurringTrip),
    reviewNote :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    reviewedAt :: Kernel.Prelude.Maybe Data.Time.UTCTime,
    riderId :: Kernel.Types.Id.Id Domain.Types.Person.Person,
    riderName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    status :: Domain.Types.RecurringTrip.RecurringTripStatus,
    updatedAt :: Data.Time.UTCTime,
    vehiclePreference :: Kernel.Prelude.Maybe Domain.Types.ServiceTierType.ServiceTierType
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data RecurringTripListResp = RecurringTripListResp {limit :: Kernel.Prelude.Int, offset :: Kernel.Prelude.Int, trips :: [RecurringTripItem]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data RecurringTripMapResp = RecurringTripMapResp {points :: [RecurringTripItem]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data RiderPlace = RiderPlace {address :: Kernel.Prelude.Text, lat :: Kernel.Prelude.Double, lon :: Kernel.Prelude.Double}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

type GetRecurringTripList =
  "list" :> QueryParam "programId" (Kernel.Types.Id.Id Domain.Types.PassOrganization.PassOrganization)
    :> QueryParam
         "status"
         Domain.Types.RecurringTrip.RecurringTripStatus
    :> QueryParam "limit" Kernel.Prelude.Int
    :> QueryParam "offset" Kernel.Prelude.Int
    :> Get
         '[JSON]
         RecurringTripListResp

type GetRecurringTripMapPoints = "mapPoints" :> QueryParam "programId" (Kernel.Types.Id.Id Domain.Types.PassOrganization.PassOrganization) :> Get '[JSON] RecurringTripMapResp

type GetRecurringTripRequests =
  "requests" :> QueryParam "status" Domain.Types.RecurringTrip.RecurringTripStatus
    :> QueryParam
         "programId"
         (Kernel.Types.Id.Id Domain.Types.PassOrganization.PassOrganization)
    :> Get '[JSON] RecurringRequestListResp

type PostRecurringTripRequestsReview = "requests" :> "review" :> ReqBody '[JSON] RecurringRequestReviewReq :> Post '[JSON] Kernel.Types.APISuccess.APISuccess

data RecurringTripUserActionType
  = GET_RECURRING_TRIP_LIST
  | GET_RECURRING_TRIP_MAP_POINTS
  | GET_RECURRING_TRIP_REQUESTS
  | POST_RECURRING_TRIP_REQUESTS_REVIEW
  deriving stock (Show, Read, Generic, Eq, Ord)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

$(Data.Singletons.TH.genSingletons [''RecurringTripUserActionType])
