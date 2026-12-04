{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Domain.Action.UI.Ride.CancelRide
  ( CancelRideReq (..),
    CancelRideResp (..),
    ServiceHandle (..),
    RequestorId (..),
    cancelRideHandle,
    driverCancelRideHandler,
    dashboardCancelRideHandler,
    cancelRideImpl,
  )
where

import qualified Control.Monad.Catch as C
import qualified Data.HashMap.Strict as HM
import qualified Data.HashMap.Strict as HMS
import qualified Data.Map as M
import qualified Data.Text as Text
import qualified Domain.Action.UI.DriverGoHomeRequest as Fields
import qualified Domain.Action.UI.Ride.CancelRide.Internal as CInternal
import qualified Domain.SharedLogic.Cancel as SharedCancel
import qualified Domain.Types as DTC
import qualified Domain.Types.Booking as SRB
import qualified Domain.Types.BookingCancellationReason as DBCR
import Domain.Types.CancellationReason (CancellationReasonCode (..))
import qualified Domain.Types.DriverGoHomeRequest as DDGR
import qualified Domain.Types.GoHomeConfig as Fields
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Person as DP
import qualified Domain.Types.Ride as DRide
import Environment
import qualified EulerHS.Language as L
import qualified Kernel.Beam.Functions as B
import Kernel.Beam.Types (TxnIdKey (..))
import Kernel.External.Maps
import Kernel.External.Types (ServiceFlow)
import Kernel.Prelude
import qualified Kernel.Storage.Clickhouse.Config as CH
import qualified Kernel.Storage.ClickhouseV2 as CHV2
import Kernel.Storage.Esqueleto.Config (EsqDBReplicaFlow)
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Streaming.Kafka.Producer.Types
import Kernel.Tools.Metrics.CoreMetrics (CoreMetrics, DeploymentVersion)
import qualified Kernel.Types.APISuccess as APISuccess
import Kernel.Types.Common
import Kernel.Types.Id
import Kernel.Types.Version (CloudType)
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getConfig)
import qualified Lib.DriverCoins.Coins as DC
import qualified Lib.Finance.Core.Types as Finance
import Lib.Finance.Storage.Beam.BeamFlow (BeamFlow)
import qualified Lib.IncentiveJourney.Storage.Beam.BeamFlow as IJBeamFlow
import Lib.Scheduler (SchedulerType)
import Lib.SessionizerMetrics.Types.Event
import qualified SharedLogic.Analytics as Analytics
import SharedLogic.CallBAPInternal
import SharedLogic.DriverOnboarding (isFleetRole)
import qualified SharedLogic.External.LocationTrackingService.Flow as LF
import qualified SharedLogic.External.LocationTrackingService.Types as LT
import SharedLogic.GoogleTranslate (TranslateFlow)
import qualified SharedLogic.IncentiveJourney.MgCampaign as MgCampaign
import Storage.Beam.IncentiveJourney ()
import qualified Storage.CachedQueries.Driver.GoHomeRequest as CQDGR
import Storage.ConfigPilot.Config.FleetConfig (fleetForbidsDriverCancellation, getCityFleetConfigs)
import Storage.ConfigPilot.Config.GoHomeConfig (GoHomeConfigDimensions (..))
import qualified Storage.Queries.Booking as QRB
import qualified Storage.Queries.DriverGoHomeRequest as QDGR
import qualified Storage.Queries.DriverInformation as QDI
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.Ride as QRide
import Tools.Error
import qualified Tools.Fields as Fields
import qualified Tools.Metrics as Metrics
import TransactionLogs.Types

data ServiceHandle m = ServiceHandle
  { findRideById :: Id DRide.Ride -> m (Maybe DRide.Ride),
    findById :: Id DP.Person -> m (Maybe DP.Person),
    cancelRide :: Id DRide.Ride -> DRide.RideEndedBy -> DBCR.BookingCancellationReason -> Bool -> Maybe Bool -> Bool -> m (),
    findBookingByIdInReplica :: Id SRB.Booking -> m (Maybe SRB.Booking),
    pickUpDistance :: SRB.Booking -> LatLong -> LatLong -> m Meters
  }

cancelRideHandle ::
  ( EncFlow m r,
    EsqDBReplicaFlow m r,
    CacheFlow m r,
    EsqDBFlow m r,
    HasField "searchRequestExpirationSeconds" r NominalDiffTime,
    HasField "jobInfoMap" r (M.Map Text Bool),
    HasField "maxShards" r Int,
    HasField "schedulerSetName" r Text,
    HasField "schedulerType" r SchedulerType,
    Metrics.HasSendSearchRequestToDriverMetrics m r,
    Metrics.HasDriverSearchRequestResponseMetrics m r,
    HasFlowEnv m r '["kafkaProducerTools" ::: KafkaProducerTools],
    HasHttpClientOptions r c,
    HasLongDurationRetryCfg r c,
    HasField "singleBatchProcessingTempDelay" r NominalDiffTime,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasFlowEnv m r '["ondcTokenHashMap" ::: HMS.HashMap KeyConfig TokenConfig],
    HasFlowEnv m r '["fabricGatewayBaseUrl" ::: BaseUrl],
    HasFlowEnv m r '["nwAddress" ::: BaseUrl],
    TranslateFlow m r,
    LT.HasLocationService m r,
    HasFlowEnv m r '["cloudType" ::: Maybe CloudType],
    HasFlowEnv m r '["maxNotificationShards" ::: Int],
    HasShortDurationRetryCfg r c,
    EventStreamFlow m r,
    MonadFlow m,
    Metrics.HasCoreMetrics r,
    Metrics.HasBPPMetrics m r,
    HasField "enableAPILatencyLogging" r Bool,
    HasField "enableAPIPrometheusMetricLogging" r Bool,
    HasFlowEnv m r '["appBackendBapInternal" ::: AppBackendBapInternal],
    HasField "serviceClickhouseCfg" r CH.ClickhouseCfg,
    HasField "serviceClickhouseEnv" r CH.ClickhouseEnv,
    CHV2.HasClickhouseEnv CHV2.APP_SERVICE_CLICKHOUSE m,
    HasField "blackListedJobs" r [Text],
    HasField "enableLtsPoolDataForPooling" r Bool,
    HasField "ijBehaviorTickPublisherCfg" r (Maybe RideEventsPublisherCfg),
    Redis.HedisLTSFlowEnv r,
    CH.ClickhouseFlow m r,
    Finance.HasActorInfo m r,
    BeamFlow m r,
    IJBeamFlow.BeamFlow m r,
    CoreMetrics m,
    HasField "driverQuoteExpirationSeconds" r NominalDiffTime,
    HasFlowEnv m r '["version" ::: DeploymentVersion],
    HasPrettyLogger m r,
    ServiceFlow m r,
    HasField "quoteRespondCoolDown" r Int,
    HasField "driverUnlockDelay" r Seconds,
    C.MonadCatch m,
    Analytics.PublishesFleetAnalytics m
  ) =>
  ServiceHandle m
cancelRideHandle =
  ServiceHandle
    { findRideById = QRide.findById,
      findById = QPerson.findById,
      cancelRide = CInternal.cancelRideImpl,
      findBookingByIdInReplica = B.runInReplica . QRB.findById,
      pickUpDistance = CInternal.driverDistanceToPickup
    }

data CancelRideReq = CancelRideReq
  { reasonCode :: CancellationReasonCode,
    additionalInfo :: Maybe Text,
    doCancellationRateBasedBlocking :: Maybe Bool
  }

data CancelRideResp = CancelRideResp
  { result :: Text,
    goHomeCancellationCount :: Maybe Int,
    isGoHomeDisabled :: Maybe Bool
  }
  deriving (Generic, Show, FromJSON, ToJSON, ToSchema)

data RequestorId = PersonRequestorId (Id DP.Person) | DashboardRequestorId (Id DM.Merchant, Id DMOC.MerchantOperatingCity) | ApplicationRequestorId Text | MerchantRequestorId (Id DM.Merchant, Id DMOC.MerchantOperatingCity)

driverCancelRideHandler ::
  ServiceHandle Flow ->
  Id DP.Person ->
  Id DRide.Ride ->
  CancelRideReq ->
  Flow CancelRideResp
driverCancelRideHandler shandle personId rideId req =
  withLogTag ("rideId-" <> rideId.getId) $
    cancelRideHandler shandle (PersonRequestorId personId) rideId req

dashboardCancelRideHandler ::
  ServiceHandle Flow ->
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  Id DRide.Ride ->
  CancelRideReq ->
  Bool ->
  Flow APISuccess.APISuccess
dashboardCancelRideHandler shandle merchantId merchantOpCityId rideId req allowSnapshotVehicleFallback =
  withLogTag ("merchantId-" <> merchantId.getId) $ do
    void $ cancelRideImpl shandle (DashboardRequestorId (merchantId, merchantOpCityId)) rideId req False allowSnapshotVehicleFallback
    return APISuccess.Success

cancelRideHandler ::
  ServiceHandle Flow ->
  RequestorId ->
  Id DRide.Ride ->
  CancelRideReq ->
  Flow CancelRideResp
cancelRideHandler sh requestorId rideId req = withLogTag ("rideId-" <> rideId.getId) do
  (cancellationCnt, isGoToDisabled) <- cancelRideImpl sh requestorId rideId req False False
  pure $ buildCancelRideResp cancellationCnt isGoToDisabled
  where
    buildCancelRideResp cancelCnt isGoToDisabled =
      CancelRideResp
        { result = "success",
          goHomeCancellationCount = cancelCnt,
          isGoHomeDisabled = isGoToDisabled
        }

cancelRideImpl ::
  ( EsqDBFlow m r,
    EncFlow m r,
    CacheFlow m r,
    EsqDBReplicaFlow m r,
    LT.HasLocationService m r,
    DC.EventFlow m r,
    CHV2.HasClickhouseEnv CHV2.APP_SERVICE_CLICKHOUSE m,
    HasShortDurationRetryCfg r c,
    HasKafkaProducer r,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasField "ltsHedisEnv" r Redis.HedisEnv
  ) =>
  ServiceHandle m ->
  RequestorId ->
  Id DRide.Ride ->
  CancelRideReq ->
  Bool ->
  Bool ->
  m (Maybe Int, Maybe Bool)
cancelRideImpl ServiceHandle {..} requestorId rideId req isForceReallocation allowSnapshotVehicleFallback = do
  ride <- findRideById rideId >>= fromMaybeM (RideDoesNotExist rideId.getId)
  unless (isValidRide ride) $ throwError $ RideInvalidStatus ("This ride cannot be canceled" <> Text.pack (show ride.status))
  let driverId = ride.driverId
  booking <- findBookingByIdInReplica ride.bookingId >>= fromMaybeM (BookingNotFound ride.bookingId.getId)
  L.setOptionLocal TxnIdKey booking.transactionId
  if booking.bookingType == SRB.NudgeRide
    then do
      let nudgeReason = DBCR.BookingCancellationReason {bookingId = ride.bookingId, rideId = Just ride.id, source = DBCR.ByDriver, driverId = Just driverId, reasonCode = Nothing, distanceUnit = ride.distanceUnit, merchantId = Nothing, merchantOperatingCityId = Nothing, ondcCancellationReasonId = Nothing, driverCancellationLocation = Nothing, driverDistToPickup = Nothing, additionalInfo = Nothing, createdAt = Nothing, updatedAt = Nothing}
      SharedCancel.tryCancellationLock booking.transactionId $
        cancelRide rideId DRide.Driver nudgeReason False Nothing False
      pure (Nothing, Nothing)
    else do
      driver <- findById driverId >>= fromMaybeM (PersonNotFound driverId.getId)
      (rideCancelationReason, cancellationCnt, isGoToDisabled, driverGoHomeRequestId, dghInfo, goHomeConfig, _disToPickup, rideEndedBy) <- case requestorId of
        PersonRequestorId personId -> do
          authPerson <-
            findById personId
              >>= fromMaybeM (PersonNotFound personId.getId)
          (rideCancellationReason, mbCancellationCnt, isGoToDisabled, driverGoHomeRequestId, dghInfo, goHomeConfig, disToPickup, rideEndedBy) <- case authPerson.role of
            DP.ADMIN -> do
              unless (authPerson.merchantId == driver.merchantId) $ throwError (RideDoesNotExist rideId.getId)
              logTagInfo "admin -> cancelRide : " ("DriverId " <> getId driverId <> ", RideId " <> getId ride.id)
              buildRideCancelationReason Nothing Nothing Nothing DBCR.ByMerchant ride (Just driver.merchantId) >>= \res -> return (res, Nothing, Nothing, Nothing, Nothing, Nothing, Nothing, DRide.CallBased)
            role | isFleetRole role -> do
              when (ride.fleetOwnerId /= Just authPerson.id) $ throwError (RideDoesNotExist rideId.getId)
              logTagInfo "fleetOwner -> cancelRide : " ("DriverId " <> getId driverId <> ", RideId " <> getId ride.id)
              buildRideCancelationReason Nothing Nothing Nothing DBCR.ByFleetOwner ride (Just driver.merchantId) >>= \res -> return (res, Nothing, Nothing, Nothing, Nothing, Nothing, Nothing, DRide.FleetOwner)
            _ -> do
              unless (authPerson.id == driverId) $ throwError NotAnExecutor
              -- Fare-params snapshot of the service-tier/fare-policy config; dashboard and system requestors stay exempt.
              when (booking.fareParams.driverCancellationNotAllowed == Just True) $ throwError $ DriverCancellationNotAllowedOnRide ride.id.getId
              -- Static-quote: MG snapshot on DI first; else fleet (dynamic rides already stamped fare params above).
              unless (DTC.isDynamicOfferTrip booking.tripCategory) $ do
                mbDriverInfo <- QDI.findById driverId
                mgSource <- MgCampaign.resolveMgPerkSource booking.merchantOperatingCityId mbDriverInfo
                case MgCampaign.mgForbidsDriverCancellation mgSource of
                  Just True -> throwError $ DriverCancellationNotAllowedOnRide ride.id.getId
                  Just False -> pure () -- MG member: no fleet fallback
                  Nothing ->
                    whenJust ride.fleetOwnerId $ \fleetOwnerId -> do
                      fleetConfigs <- getCityFleetConfigs booking.merchantOperatingCityId
                      when (fleetForbidsDriverCancellation (M.lookup fleetOwnerId.getId fleetConfigs)) $ throwError $ DriverCancellationNotAllowedOnRide ride.id.getId
              goHomeConfig <- getConfig (GoHomeConfigDimensions {merchantOperatingCityId = booking.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (InvalidRequest $ "GoHome Config not found for MerchantOperatingCity: " <> booking.merchantOperatingCityId.getId)
              dghInfo <- CQDGR.getDriverGoHomeRequestInfo driverId booking.merchantOperatingCityId (Just goHomeConfig)
              (cancellationCount, isGoToDisabled, driverGoHomeRequestId) <-
                if dghInfo.status == Just DDGR.ACTIVE
                  then do
                    dghReqId <- fromMaybeM (InternalError "Status active but goHomeRequestId not found") dghInfo.driverGoHomeRequestId
                    driverGoHomeReq <- QDGR.findById dghReqId >>= fromMaybeM (InternalError "DriverGoHomeRequestId present but DriverGoHome Request Entry not found")
                    let cancelCnt = if (isNothing booking.exotelDeclinedCallStatusReceivingTime) then driverGoHomeReq.numCancellation + 1 else driverGoHomeReq.numCancellation
                    return (Just cancelCnt, Just $ cancelCnt == goHomeConfig.cancellationCnt, Just driverGoHomeReq.id)
                  else do
                    return (Nothing, Nothing, Nothing)
              logTagInfo "driver -> cancelRide : " ("DriverId " <> getId driverId <> ", RideId " <> getId ride.id)
              mbLocation <- do
                driverLocations <- LF.driversLocation [driverId]
                return $ listToMaybe driverLocations
              disToPickup <- forM mbLocation $ \location -> do
                pickUpDistance booking (getCoordinates location) (getCoordinates booking.fromLocation)
              -- Temporary for debug issue with huge values
              let disToPickupThreshold = 1000000 --1000km can be max valid distance
              updatedDisToPickup :: Maybe Meters <- case disToPickup of
                Just dis -> if abs (toInteger dis) > disToPickupThreshold then logWarning ("Invalid disToPickup received:" <> show disToPickup) >> return Nothing else return (Just dis)
                Nothing -> return Nothing
              let currentDriverLocation = getCoordinates <$> mbLocation
              buildRideCancelationReason currentDriverLocation updatedDisToPickup (Just driverId) DBCR.ByDriver ride (Just driver.merchantId) >>= \res -> return (res, cancellationCount, isGoToDisabled, driverGoHomeRequestId, Just dghInfo, Just goHomeConfig, disToPickup, DRide.Driver)
          return (rideCancellationReason, mbCancellationCnt, isGoToDisabled, driverGoHomeRequestId, dghInfo, goHomeConfig, disToPickup, rideEndedBy)
        DashboardRequestorId (reqMerchantId, _) -> do
          unless (driver.merchantId == reqMerchantId) $ throwError (RideDoesNotExist rideId.getId)
          logTagInfo "dashboard -> cancelRide : " ("DriverId " <> getId driverId <> ", RideId " <> getId ride.id)
          buildRideCancelationReason Nothing Nothing Nothing DBCR.ByMerchant ride (Just driver.merchantId) >>= \res -> return (res, Nothing, Nothing, Nothing, Nothing, Nothing, Nothing, DRide.Dashboard) -- is it correct DBCR.ByMerchant?
        ApplicationRequestorId jobId -> do
          logTagInfo "Allocator -> cancelRide : " ("DriverId " <> getId driverId <> ", RideId " <> getId ride.id <> "JobId " <> jobId)
          buildRideCancelationReason Nothing Nothing Nothing DBCR.ByApplication ride (Just driver.merchantId) >>= \res -> return (res, Nothing, Nothing, Nothing, Nothing, Nothing, Nothing, DRide.Allocator)
        MerchantRequestorId (reqMerchantId, mocId) -> do
          unless (driver.merchantId == reqMerchantId && mocId == driver.merchantOperatingCityId) $ throwError (RideDoesNotExist rideId.getId)
          logTagInfo "Allocator : ByMerchant -> cancelRide : " ("DriverId " <> getId driverId <> ", RideId " <> getId ride.id)
          buildRideCancelationReason Nothing Nothing Nothing DBCR.ByMerchant ride (Just driver.merchantId) >>= \res -> return (res, Nothing, Nothing, Nothing, Nothing, Nothing, Nothing, DRide.Allocator)
      -- Lock Description: This is a Shared Lock held Between Booking Cancel for Customer & Driver, At a time only one of them can do the full Cancel to OnCancel/Reallocation flow.
      -- Lock Release: Held for 30 seconds and released at the end of the OnCancel/EstimateRepitition-OnUpdate/QuoteRepitition-OnUpdate.
      SharedCancel.tryCancellationLock booking.transactionId $ do
        when (rideCancelationReason.source == DBCR.ByDriver) $ do
          mapM_
            ( \(cancelCnt, driverGoHomeReqId, goHomeCfg, driverGoHomeReqInfo) -> do
                QDGR.updateCancellationCount cancelCnt driverGoHomeReqId
                when (cancelCnt == goHomeCfg.cancellationCnt) $
                  CQDGR.deactivateDriverGoHomeRequest booking.merchantOperatingCityId driverId DDGR.SUCCESS driverGoHomeReqInfo (Just False)
            )
            ((,,,) <$> cancellationCnt <*> driverGoHomeRequestId <*> goHomeConfig <*> dghInfo)
        cancelRide rideId rideEndedBy rideCancelationReason isForceReallocation req.doCancellationRateBasedBlocking allowSnapshotVehicleFallback
      pure (cancellationCnt, isGoToDisabled)
  where
    isValidRide ride = ride.status `elem` [DRide.NEW, DRide.UPCOMING]
    buildRideCancelationReason currentDriverLocation disToPickup mbDriverId source ride merchantId = do
      let CancelRideReq {..} = req
      now <- getCurrentTime
      return $
        DBCR.BookingCancellationReason
          { bookingId = ride.bookingId,
            rideId = Just ride.id,
            merchantId = merchantId,
            source = source,
            reasonCode = Just reasonCode,
            driverId = mbDriverId,
            ondcCancellationReasonId = Nothing,
            driverCancellationLocation = currentDriverLocation,
            driverDistToPickup = disToPickup,
            distanceUnit = ride.distanceUnit,
            merchantOperatingCityId = Just ride.merchantOperatingCityId,
            createdAt = Just now,
            updatedAt = Just now,
            ..
          }
