{-# LANGUAGE StandaloneKindSignatures #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Types.ProviderPlatform.Management.Endpoints.SpecialZoneQueue where

import qualified Dashboard.Common
import Data.OpenApi (ToSchema)
import qualified Data.Singletons.TH
import EulerHS.Prelude hiding (id, state)
import qualified EulerHS.Types
import qualified Kernel.Prelude
import qualified Kernel.Types.APISuccess
import Kernel.Types.Common
import qualified Kernel.Types.HideSecrets
import qualified Kernel.Types.Id
import Servant
import Servant.Client

data DriverQueueHistoryRes = DriverQueueHistoryRes {trackingState :: Kernel.Prelude.Maybe QueueTrackingState, currentRank :: Kernel.Prelude.Maybe Kernel.Prelude.Int, events :: [QueueHistoryEvent]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data DriverQueuePositionRes = DriverQueuePositionRes {queuePosition :: Kernel.Prelude.Maybe Kernel.Prelude.Int, queueSize :: Kernel.Prelude.Int}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data DriverQueueRequestInfo = DriverQueueRequestInfo
  { requestId :: Kernel.Prelude.Text,
    driverId :: Kernel.Types.Id.Id Dashboard.Common.Driver,
    gateId :: Kernel.Prelude.Text,
    gateName :: Kernel.Prelude.Text,
    specialLocationId :: Kernel.Prelude.Text,
    specialLocationName :: Kernel.Prelude.Text,
    vehicleType :: Kernel.Prelude.Text,
    status :: QueueRequestStatus,
    response :: Kernel.Prelude.Maybe QueueRequestResponse,
    triggerSource :: Kernel.Prelude.Maybe QueueRequestTriggerSource,
    triggerRequestId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    createdAt :: Kernel.Prelude.UTCTime,
    updatedAt :: Kernel.Prelude.UTCTime,
    validTill :: Kernel.Prelude.UTCTime,
    arrivalDeadlineTime :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data DriverQueueRequestsRes = DriverQueueRequestsRes
  { driverId :: Kernel.Types.Id.Id Dashboard.Common.Driver,
    driverName :: Kernel.Prelude.Text,
    fromTime :: Kernel.Prelude.UTCTime,
    toTime :: Kernel.Prelude.UTCTime,
    totalCount :: Kernel.Prelude.Int,
    truncated :: Kernel.Prelude.Bool,
    summary :: DriverQueueRequestsSummary,
    requests :: [DriverQueueRequestInfo]
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data DriverQueueRequestsSummary = DriverQueueRequestsSummary
  { total :: Kernel.Prelude.Int,
    accepted :: Kernel.Prelude.Int,
    rejected :: Kernel.Prelude.Int,
    ignored :: Kernel.Prelude.Int,
    noShow :: Kernel.Prelude.Int,
    cancelled :: Kernel.Prelude.Int,
    noResponse :: Kernel.Prelude.Int
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ManualQueueAddReq = ManualQueueAddReq {specialLocationId :: Kernel.Prelude.Text, vehicleType :: Kernel.Prelude.Text, driverId :: Kernel.Prelude.Text, queuePosition :: Kernel.Prelude.Int}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets ManualQueueAddReq where
  hideSecrets = Kernel.Prelude.identity

data ManualQueueRemoveReq = ManualQueueRemoveReq {specialLocationId :: Kernel.Prelude.Text, vehicleType :: Kernel.Prelude.Text, driverId :: Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets ManualQueueRemoveReq where
  hideSecrets = Kernel.Prelude.identity

data QueueDriverDetail = QueueDriverDetail
  { driverId :: Kernel.Prelude.Text,
    lat :: Kernel.Prelude.Double,
    lon :: Kernel.Prelude.Double,
    queuePosition :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    inPickupZone :: Kernel.Prelude.Bool,
    acceptedQueueRequest :: Kernel.Prelude.Bool,
    committedToPickup :: Kernel.Prelude.Bool
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data QueueHistoryEvent = QueueHistoryEvent {timestamp :: Kernel.Prelude.Double, value :: Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data QueueRequestResponse
  = Accept
  | Reject
  | Ignored
  | NoShow
  | Cancelled
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data QueueRequestStatus
  = Active
  | Accepted
  | Completed
  | Expired
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data QueueRequestTriggerSource
  = App
  | Dashboard
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data QueueTrackingState = QueueTrackingState {specialLocationId :: Kernel.Prelude.Text, vehicleType :: Kernel.Prelude.Text, consecutiveExitPings :: Kernel.Prelude.Int, lastRecordedRank :: Kernel.Prelude.Int}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data SpecialZoneQueueStatsRes = SpecialZoneQueueStatsRes
  { gateId :: Kernel.Prelude.Text,
    gateName :: Kernel.Prelude.Text,
    specialLocationName :: Kernel.Prelude.Text,
    canQueueUpOnGate :: Kernel.Prelude.Bool,
    vehicleStats :: [VehicleQueueStats],
    totalDriversInQueue :: Kernel.Prelude.Int,
    totalInPickupZone :: Kernel.Prelude.Int,
    totalOutsidePickupZone :: Kernel.Prelude.Int,
    totalPendingDemand :: Kernel.Prelude.Int,
    totalDriversCommittedToPickup :: Kernel.Prelude.Int,
    totalAcceptedQueueRequests :: Kernel.Prelude.Int
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data TriggerSpecialZoneQueueNotifyReq = TriggerSpecialZoneQueueNotifyReq
  { gateId :: Kernel.Prelude.Text,
    vehicleType :: Kernel.Prelude.Text,
    driversToNotify :: Kernel.Prelude.Int,
    forceNotifyDriverIds :: Kernel.Prelude.Maybe [Kernel.Prelude.Text],
    isDemandHigh :: Kernel.Prelude.Maybe Kernel.Prelude.Bool
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets TriggerSpecialZoneQueueNotifyReq where
  hideSecrets = Kernel.Prelude.identity

data TriggerSpecialZoneQueueNotifyRes = TriggerSpecialZoneQueueNotifyRes {requestId :: Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data TriggerSpecialZoneQueueNotifyStatus = TriggerSpecialZoneQueueNotifyStatus
  { requestId :: Kernel.Prelude.Text,
    gateId :: Kernel.Prelude.Text,
    requiredAccepts :: Kernel.Prelude.Int,
    totalRequested :: Kernel.Prelude.Int,
    accepted :: Kernel.Prelude.Int,
    rejected :: Kernel.Prelude.Int,
    pendingResponse :: Kernel.Prelude.Int,
    ignored :: Kernel.Prelude.Int
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data TriggerSpecialZoneQueueNotifyStatusRes = TriggerSpecialZoneQueueNotifyStatusRes {activeRequests :: [TriggerSpecialZoneQueueNotifyStatus]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data VehicleQueueStats = VehicleQueueStats
  { vehicleType :: Kernel.Prelude.Text,
    specialZoneTierLabel :: Kernel.Prelude.Text,
    totalInQueue :: Kernel.Prelude.Int,
    inPickupZone :: Kernel.Prelude.Int,
    outsidePickupZone :: Kernel.Prelude.Int,
    pendingDemand :: Kernel.Prelude.Int,
    driversCommittedToPickup :: Kernel.Prelude.Int,
    acceptedQueueRequests :: Kernel.Prelude.Int,
    demandThreshold :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    minDriverThreshold :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    maxDriverThreshold :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    drivers :: [QueueDriverDetail],
    queueVariants :: [Dashboard.Common.VehicleVariant]
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

type API = ("specialZoneQueue" :> (PostSpecialZoneQueueTriggerNotify :<|> GetSpecialZoneQueueTriggerNotifyStatus :<|> GetSpecialZoneQueueQueueStats :<|> PostSpecialZoneQueueManualQueueAdd :<|> PostSpecialZoneQueueManualQueueRemove :<|> GetSpecialZoneQueueDriverQueuePosition :<|> GetSpecialZoneQueueDriverQueueHistory :<|> GetSpecialZoneQueueDriverQueueRequests))

type PostSpecialZoneQueueTriggerNotify = ("triggerNotify" :> ReqBody '[JSON] TriggerSpecialZoneQueueNotifyReq :> Post '[JSON] TriggerSpecialZoneQueueNotifyRes)

type GetSpecialZoneQueueTriggerNotifyStatus = ("triggerNotify" :> "status" :> Get '[JSON] TriggerSpecialZoneQueueNotifyStatusRes)

type GetSpecialZoneQueueQueueStats = ("queueStats" :> Capture "gateId" Kernel.Prelude.Text :> Get '[JSON] SpecialZoneQueueStatsRes)

type PostSpecialZoneQueueManualQueueAdd = ("manualQueueAdd" :> ReqBody '[JSON] ManualQueueAddReq :> Post '[JSON] Kernel.Types.APISuccess.APISuccess)

type PostSpecialZoneQueueManualQueueRemove = ("manualQueueRemove" :> ReqBody '[JSON] ManualQueueRemoveReq :> Post '[JSON] Kernel.Types.APISuccess.APISuccess)

type GetSpecialZoneQueueDriverQueuePosition =
  ( "driverQueuePosition" :> MandatoryQueryParam "driverId" Kernel.Prelude.Text
      :> MandatoryQueryParam
           "specialLocationId"
           Kernel.Prelude.Text
      :> MandatoryQueryParam "vehicleType" Kernel.Prelude.Text
      :> Get '[JSON] DriverQueuePositionRes
  )

type GetSpecialZoneQueueDriverQueueHistory = ("driverQueueHistory" :> MandatoryQueryParam "driverId" Kernel.Prelude.Text :> Get '[JSON] DriverQueueHistoryRes)

type GetSpecialZoneQueueDriverQueueRequests =
  ( "driverQueueRequests" :> QueryParam "phoneNumber" Kernel.Prelude.Text :> QueryParam "vehicleNumber" Kernel.Prelude.Text
      :> QueryParam
           "from"
           Kernel.Prelude.UTCTime
      :> QueryParam "to" Kernel.Prelude.UTCTime
      :> QueryParam
           "limit"
           Kernel.Prelude.Int
      :> QueryParam
           "offset"
           Kernel.Prelude.Int
      :> Get
           '[JSON]
           DriverQueueRequestsRes
  )

data SpecialZoneQueueAPIs = SpecialZoneQueueAPIs
  { postSpecialZoneQueueTriggerNotify :: TriggerSpecialZoneQueueNotifyReq -> EulerHS.Types.EulerClient TriggerSpecialZoneQueueNotifyRes,
    getSpecialZoneQueueTriggerNotifyStatus :: EulerHS.Types.EulerClient TriggerSpecialZoneQueueNotifyStatusRes,
    getSpecialZoneQueueQueueStats :: Kernel.Prelude.Text -> EulerHS.Types.EulerClient SpecialZoneQueueStatsRes,
    postSpecialZoneQueueManualQueueAdd :: ManualQueueAddReq -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess,
    postSpecialZoneQueueManualQueueRemove :: ManualQueueRemoveReq -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess,
    getSpecialZoneQueueDriverQueuePosition :: Kernel.Prelude.Text -> Kernel.Prelude.Text -> Kernel.Prelude.Text -> EulerHS.Types.EulerClient DriverQueuePositionRes,
    getSpecialZoneQueueDriverQueueHistory :: Kernel.Prelude.Text -> EulerHS.Types.EulerClient DriverQueueHistoryRes,
    getSpecialZoneQueueDriverQueueRequests :: Kernel.Prelude.Maybe Kernel.Prelude.Text -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> Kernel.Prelude.Maybe Kernel.Prelude.Int -> Kernel.Prelude.Maybe Kernel.Prelude.Int -> EulerHS.Types.EulerClient DriverQueueRequestsRes
  }

mkSpecialZoneQueueAPIs :: (Client EulerHS.Types.EulerClient API -> SpecialZoneQueueAPIs)
mkSpecialZoneQueueAPIs specialZoneQueueClient = (SpecialZoneQueueAPIs {..})
  where
    postSpecialZoneQueueTriggerNotify :<|> getSpecialZoneQueueTriggerNotifyStatus :<|> getSpecialZoneQueueQueueStats :<|> postSpecialZoneQueueManualQueueAdd :<|> postSpecialZoneQueueManualQueueRemove :<|> getSpecialZoneQueueDriverQueuePosition :<|> getSpecialZoneQueueDriverQueueHistory :<|> getSpecialZoneQueueDriverQueueRequests = specialZoneQueueClient

data SpecialZoneQueueUserActionType
  = POST_SPECIAL_ZONE_QUEUE_TRIGGER_NOTIFY
  | GET_SPECIAL_ZONE_QUEUE_TRIGGER_NOTIFY_STATUS
  | GET_SPECIAL_ZONE_QUEUE_QUEUE_STATS
  | POST_SPECIAL_ZONE_QUEUE_MANUAL_QUEUE_ADD
  | POST_SPECIAL_ZONE_QUEUE_MANUAL_QUEUE_REMOVE
  | GET_SPECIAL_ZONE_QUEUE_DRIVER_QUEUE_POSITION
  | GET_SPECIAL_ZONE_QUEUE_DRIVER_QUEUE_HISTORY
  | GET_SPECIAL_ZONE_QUEUE_DRIVER_QUEUE_REQUESTS
  deriving stock (Show, Read, Generic, Eq, Ord)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

$(Data.Singletons.TH.genSingletons [''SpecialZoneQueueUserActionType])
