module Domain.Action.UI.EditBooking where

import API.Types.UI.EditBooking
import qualified BecknV2.OnDemand.Enums as Enums
import qualified Data.Geohash as DG
import Data.Text as T
import qualified Domain.Action.UI.Ride.StartRide.Internal as SInternal
import qualified Domain.Types.Booking
import Domain.Types.BookingUpdateRequest
import qualified Domain.Types.DriverInformation as Fields
import qualified Domain.Types.Location
import qualified Domain.Types.LocationMapping as DLM
import qualified Domain.Types.Merchant
import qualified Domain.Types.MerchantOperatingCity
import qualified Domain.Types.OnUpdate as OU
import qualified Domain.Types.Person
import qualified Domain.Types.Ride as DRide
import Domain.Types.RideRoute
import qualified Domain.Types.StopInformation as DSI
import qualified Environment
import EulerHS.Prelude hiding (id)
import qualified Kernel.Beam.Functions as B
import Kernel.External.Maps (LatLong (..))
import qualified Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.APISuccess
import Kernel.Types.Common
import Kernel.Types.Error
import qualified Kernel.Types.Id
import Kernel.Utils.Error.Throwing
import Kernel.Utils.Logging (logError)
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import Lib.LocationUpdates.Internal (updatePassedThroughDrop)
import qualified SharedLogic.AcUpgradeFlow as AcUpgradeFlow
import qualified SharedLogic.CallBAP as CallBAP
import qualified SharedLogic.External.LocationTrackingService.Flow as LF
import qualified SharedLogic.FarePolicy as SFP
import qualified SharedLogic.FleetEngine as FleetEngine
import qualified SharedLogic.LocationMapping as SLM
import SharedLogic.Ride
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import qualified Storage.Queries.Booking as QB
import qualified Storage.Queries.BookingUpdateRequest as QBUR
import qualified Storage.Queries.DriverInformation as QDI
import qualified Storage.Queries.FareParameters as QFP
import qualified Storage.Queries.Location as QL
import qualified Storage.Queries.LocationMapping as QLM
import qualified Storage.Queries.Person as SQP
import qualified Storage.Queries.QueriesExtra.SearchRequestLite as QSRLite
import qualified Storage.Queries.Ride as QR
import qualified Storage.Queries.SearchRequest as QSR
import qualified Storage.Queries.StopInformation as QSI
import qualified Tools.Fields as Fields
import qualified Tools.Notifications as Notify

postEditResult ::
  ( ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
      Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
    ) ->
    Kernel.Types.Id.Id Domain.Types.BookingUpdateRequest.BookingUpdateRequest ->
    API.Types.UI.EditBooking.EditBookingRespondAPIReq ->
    Environment.Flow Kernel.Types.APISuccess.APISuccess
  )
postEditResult (mbPersonId, _, _) bookingUpdateReqId EditBookingRespondAPIReq {..} = do
  driverId <- fromMaybeM (PersonDoesNotExist "Nothing") mbPersonId
  now <- getCurrentTime
  bookingUpdateReq <- B.runInReplica $ QBUR.findById bookingUpdateReqId >>= fromMaybeM (InternalError $ "BookingUpdateRequest not found with id:" <> bookingUpdateReqId.getId)
  -- An AC upgrade has no route to apply: it has its own steps, which read the request again under the lock and check
  -- its state and deadline there (the deadline moves when the rider confirms, so a replica may still hold the old one).
  if bookingUpdateReq.changeType == Just AC_UPGRADE
    then AcUpgradeFlow.respondAcUpgrade driverId bookingUpdateReqId (action == ACCEPT) (action == IGNORED)
    else do
      when (bookingUpdateReq.status /= USER_CONFIRMED) $ throwError $ InvalidRequest "BookingUpdateRequest is not in USER_CONFIRMED state"
      when (bookingUpdateReq.validTill < now) $ throwError $ InvalidRequest "BookingUpdateRequest is expired"
      let clearIOSPayload = void $ Redis.withCrossAppRedis $ Redis.del (Notify.editDestinationPayloadKey driverId bookingUpdateReqId)
      booking <- QB.findById bookingUpdateReq.bookingId >>= fromMaybeM (BookingDoesNotExist bookingUpdateReq.bookingId.getId)
      lockEditDestination <- Redis.tryLockRedis (editDestinationLockKey driverId) 20
      if action == ACCEPT && lockEditDestination
        then do
          ride <- QR.findActiveByRBId bookingUpdateReq.bookingId >>= fromMaybeM (InternalError $ "Ride not found for bookingId: " <> bookingUpdateReq.bookingId.getId)
          -- The AC fee changed after this change was priced: an AC upgrade accepted since (the change's fare has no
          -- fee, so applying it would drop the one the rider agreed to), or a reallocation that dropped the fee (the
          -- change's fare would put it back on a non-AC booking). Read under the lock the AC answer takes too; the
          -- rider asks again and gets a fare that matches.
          lockedBooking <- QB.findById bookingUpdateReq.bookingId >>= fromMaybeM (BookingDoesNotExist bookingUpdateReq.bookingId.getId)
          acFeeChanged <- acFeeChangedSincePriced lockedBooking bookingUpdateReq
          when acFeeChanged $ do
            CallBAP.sendUpdateEditDestErrToBAP booking bookingUpdateReq.bapBookingUpdateRequestId Enums.NOT_POSSIBLE_NOW "Your ride's fare changed after this change was priced. Please ask again."
            clearIOSPayload
            QBUR.updateStatusById DRIVER_REJECTED bookingUpdateReqId
            void $ Redis.unlockRedis (editDestinationLockKey driverId)
            throwError $ InvalidRequest "The ride's fare changed after this change was priced, so it can't be applied."
          let isAdvanceRide = ride.status == DRide.NEW && ride.isAdvanceBooking
          hasAdvancedRide <- QDI.findById driverId <&> maybe False (.hasAdvanceBooking)
          if hasAdvancedRide && not isAdvanceRide
            then do
              CallBAP.sendUpdateEditDestErrToBAP booking bookingUpdateReq.bapBookingUpdateRequestId Enums.DRIVER_HAS_UPCOMING_RIDE "Driver has an upcoming ride near your drop location. "
              void $ Redis.unlockRedis (editDestinationLockKey driverId)
              throwError $ InvalidRequest "You have an upcoming ride near your current drop location."
            else do
              -- Read before any write, so a missing route leaves the booking as it was.
              mbRouteInfo :: Maybe RouteInfo <- Redis.runInMultiCloudRedisMaybeResult (Redis.get (bookingRequestKeySoftUpdate booking.id.getId))
              routeInfo <- case mbRouteInfo of
                Just routeInfo -> pure routeInfo
                Nothing -> do
                  void $ Redis.unlockRedis (editDestinationLockKey driverId)
                  throwError $ InternalError $ "BookingRequestRoute not found for bookingId: " <> booking.id.getId
              multipleRoutes :: Maybe [RouteAndDeviationInfo] <- Redis.runInMultiCloudRedisMaybeResult $ Redis.safeGet $ multipleRouteKeySoftUpdate booking.id.getId
              clearIOSPayload
              QBUR.updateStatusById DRIVER_ACCEPTED bookingUpdateReqId
              QB.updateIsPickupOrDestinationEdited (Just True) booking.id
              fork "updateIsReallocationEnabled" $ do
                searchReq <- QSRLite.findByTransactionIdAndMerchantIdLite booking.transactionId bookingUpdateReq.merchantId >>= fromMaybeM (SearchRequestNotFound $ "transactionId-" <> booking.transactionId <> ",merchantId-" <> bookingUpdateReq.merchantId.getId)
                QSR.updateIsReallocationEnabled (Just False) searchReq.id
              dropLocMapping <- QLM.getLatestEndByEntityId bookingUpdateReqId.getId >>= fromMaybeM (InternalError $ "Latest drop location mapping not found for bookingUpdateReqId: " <> bookingUpdateReqId.getId)
              mbDropLocation <- QL.findById dropLocMapping.locationId
              whenJust mbDropLocation $ \dl -> do
                let dropLatLong = LatLong {lat = dl.lat, lon = dl.lon}
                QDI.updateTripCategoryAndTripEndLocationByDriverId (Kernel.Types.Id.cast driverId) Nothing (Just dropLatLong)
                unless isAdvanceRide $ updatePassedThroughDrop driverId
              let isStopChange = bookingUpdateReq.changeType == Just STOPS
              rideDropLocationId <-
                if isStopChange
                  then do
                    applyBookingUpdateRequestStops booking ride bookingUpdateReq dropLocMapping.locationId
                    pure dropLocMapping.locationId
                  else do
                    prevOrder <- QLM.maxOrderByEntity bookingUpdateReq.bookingId.getId
                    dropLocMapBooking <- SLM.buildLocationMapping' dropLocMapping.locationId bookingUpdateReq.bookingId.getId DLM.BOOKING (Just bookingUpdateReq.merchantId) (Just bookingUpdateReq.merchantOperatingCityId) prevOrder
                    prevOrderforRide <- QLM.maxOrderByEntity ride.id.getId
                    dropLocMapRide <- SLM.buildLocationMapping' dropLocMapping.locationId ride.id.getId DLM.RIDE (Just bookingUpdateReq.merchantId) (Just bookingUpdateReq.merchantOperatingCityId) prevOrderforRide
                    QLM.create dropLocMapBooking
                    QLM.create dropLocMapRide
                    pure dropLocMapRide.locationId
              Redis.setExp (searchRequestKey booking.transactionId) routeInfo 3600
              whenJust multipleRoutes $ \allRoutes -> do
                Redis.setExp (multipleRouteKey booking.transactionId) allRoutes 3600
              let estimatedDistance = highPrecMetersToMeters <$> bookingUpdateReq.estimatedDistance
              QB.updateMultipleById bookingUpdateReq.estimatedFare bookingUpdateReq.maxEstimatedDistance estimatedDistance bookingUpdateReq.estimatedDuration bookingUpdateReq.estimatedStaticDuration bookingUpdateReq.fareParamsId.getId bookingUpdateReq.bookingId
              promoteEditFarePolicyToQuote booking bookingUpdateReq
              recomputeRideFinancialsForFareUpdate booking ride bookingUpdateReq ((\dropLocation -> LatLong {lat = dropLocation.lat, lon = dropLocation.lon}) <$> mbDropLocation)
              updatedBooking <- QB.findById bookingUpdateReq.bookingId >>= fromMaybeM (BookingDoesNotExist bookingUpdateReq.bookingId.getId)
              -- The ride as recomputed above, so the callback carries the discount it now keeps.
              updatedRide <- QR.findById ride.id >>= fromMaybeM (InternalError $ "Ride not found: " <> ride.id.getId)
              CallBAP.sendUpdateEditDestToBAP updatedBooking (Just updatedRide) bookingUpdateReq Nothing Nothing OU.CONFIRM_UPDATE
              void $ Redis.unlockRedis (editDestinationLockKey driverId)
              driver <- SQP.findById driverId >>= fromMaybeM (PersonNotFound driverId.getId)
              mbUpdatedloc <- QL.findById rideDropLocationId
              whenJust mbUpdatedloc $ \updatedloc -> do
                let (lat, lon) = (updatedloc.lat, updatedloc.lon)
                let mbGeohash = T.pack <$> DG.encode 9 (lat, lon)
                whenJust mbGeohash $ \geohash -> do
                  Redis.setExp (editDestinationUpdatedLocGeohashKey driverId) geohash (2 * 60 * 60)
                fork "FleetEngine:notifyDropoffChanged" $
                  FleetEngine.notifyDropoffChanged ride.merchantOperatingCityId ride.id LatLong {lat = lat, lon = lon}
                when (ride.status == DRide.INPROGRESS) $
                  whenJust ride.tripStartPos $ \startPoint -> do
                    -- LTS checks pickup arrival on every RideInfo it gets, so a manual-arrival ride must keep the flag here too.
                    mbTransporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = ride.merchantOperatingCityId.getId}) Nothing
                    -- LTS tracks the ride's stops too, so a stop change sends the ride as it is now.
                    rideForLts <- if isStopChange then QR.findById ride.id >>= fromMaybeM (InternalError $ "Ride not found: " <> ride.id.getId) else pure ride
                    rideInfo <- SInternal.mkInProgressRideLtsInfo rideForLts {DRide.toLocation = Just updatedloc} startPoint (mbTransporterConfig >>= (.enableManualArrival))
                    void $ LF.rideStart ride.id startPoint.lat startPoint.lon bookingUpdateReq.merchantId driverId (Just rideInfo)
              if isStopChange
                then Notify.notifyStopsChangeAccepted ride.merchantOperatingCityId driver
                else Notify.notifyEditDestination ride.merchantOperatingCityId driver -- when ride.status in [INPROGRESS, NEW]
              return Success
        else do
          let (errorReason, errorMessage) = errorMessageByBookingType lockEditDestination
          CallBAP.sendUpdateEditDestErrToBAP booking bookingUpdateReq.bapBookingUpdateRequestId errorReason errorMessage
          clearIOSPayload
          QBUR.updateStatusById DRIVER_REJECTED bookingUpdateReqId
          -- A reject or ignore took the lock too; holding it until it expires (20s) made the driver's next accept
          -- fail with NOT_POSSIBLE_NOW. Release only a lock this call took.
          when lockEditDestination $ void $ Redis.unlockRedis (editDestinationLockKey driverId)
          return Success
  where
    errorMessageByBookingType :: Bool -> (Enums.EditDestinationError, Text)
    errorMessageByBookingType isLockAquired = do
      if isLockAquired && action /= ACCEPT
        then
          if action == IGNORED
            then (Enums.UNANSWERED_BY_DRIVER, "Your driver did not respond to the request. Kindly check with them offline before requesting again.")
            else (Enums.DECLINED_BY_DRIVER, "Request was declined by your driver. Kindly check with them offline before requesting again.")
        else (Enums.NOT_POSSIBLE_NOW, "Edit Destination is not possible at this moment. Please try again later.")

-- Skips all driver-coupled work (ride mapping, driver FCM, geohash, notifyEditDestination) since there is no Ride.
postEditResultNoRide ::
  Domain.Types.Booking.Booking ->
  Domain.Types.BookingUpdateRequest.BookingUpdateRequest ->
  Domain.Types.Location.Location ->
  Environment.Flow ()
postEditResultNoRide booking bookingUpdateReq dropLocation = do
  -- As on the accept above: a reallocation may have dropped the AC fee this change's fare still carries.
  acFeeChanged <- acFeeChangedSincePriced booking bookingUpdateReq
  if acFeeChanged
    then do
      CallBAP.sendUpdateEditDestErrToBAP booking bookingUpdateReq.bapBookingUpdateRequestId Enums.NOT_POSSIBLE_NOW "Your ride's fare changed after this change was priced. Please ask again."
      QBUR.updateStatusById DRIVER_REJECTED bookingUpdateReq.id
    else applyEditWithoutRide booking bookingUpdateReq dropLocation

-- | Whether only one of the booking and this change's fare has an AC upgrade fee.
acFeeChangedSincePriced :: Domain.Types.Booking.Booking -> Domain.Types.BookingUpdateRequest.BookingUpdateRequest -> Environment.Flow Bool
acFeeChangedSincePriced booking bookingUpdateReq = do
  mbChangeFareParams <- QFP.findById bookingUpdateReq.fareParamsId
  pure $ maybe False (\changeFareParams -> isJust changeFareParams.acUpgradeCharge /= isJust booking.fareParams.acUpgradeCharge) mbChangeFareParams

applyEditWithoutRide ::
  Domain.Types.Booking.Booking ->
  Domain.Types.BookingUpdateRequest.BookingUpdateRequest ->
  Domain.Types.Location.Location ->
  Environment.Flow ()
applyEditWithoutRide booking bookingUpdateReq dropLocation = do
  QBUR.updateStatusById DRIVER_ACCEPTED bookingUpdateReq.id
  QB.updateIsPickupOrDestinationEdited (Just True) booking.id
  routeInfo :: RouteInfo <- Redis.runInMultiCloudRedisMaybeResult (Redis.get (bookingRequestKeySoftUpdate booking.id.getId)) >>= fromMaybeM (InternalError $ "BookingRequestRoute not found for bookingId: " <> booking.id.getId)
  multipleRoutes :: Kernel.Prelude.Maybe [RouteAndDeviationInfo] <- Redis.runInMultiCloudRedisMaybeResult $ Redis.safeGet $ multipleRouteKeySoftUpdate booking.id.getId
  Redis.setExp (searchRequestKey booking.transactionId) routeInfo 3600
  whenJust multipleRoutes $ \allRoutes ->
    Redis.setExp (multipleRouteKey booking.transactionId) allRoutes 3600
  burDropLocMapping <- QLM.getLatestEndByEntityId bookingUpdateReq.id.getId >>= fromMaybeM (InternalError $ "Latest drop location mapping not found for bookingUpdateReqId: " <> bookingUpdateReq.id.getId)
  prevOrder <- QLM.maxOrderByEntity booking.id.getId
  dropLocMapBooking <- SLM.buildLocationMapping' burDropLocMapping.locationId booking.id.getId DLM.BOOKING (Just booking.providerId) (Just booking.merchantOperatingCityId) prevOrder
  QLM.create dropLocMapBooking
  fork "updateIsReallocationEnabled" $ do
    searchReq <- QSRLite.findByTransactionIdAndMerchantIdLite booking.transactionId booking.providerId >>= fromMaybeM (SearchRequestNotFound $ "transactionId-" <> booking.transactionId <> ",merchantId-" <> booking.providerId.getId)
    QSR.updateIsReallocationEnabled (Just False) searchReq.id
  let estimatedDistance = highPrecMetersToMeters <$> bookingUpdateReq.estimatedDistance
  recomputeBookingDiscountForFareUpdate booking bookingUpdateReq (Just LatLong {lat = dropLocation.lat, lon = dropLocation.lon})
  QB.updateMultipleById bookingUpdateReq.estimatedFare bookingUpdateReq.maxEstimatedDistance estimatedDistance bookingUpdateReq.estimatedDuration bookingUpdateReq.estimatedStaticDuration bookingUpdateReq.fareParamsId.getId bookingUpdateReq.bookingId
  promoteEditFarePolicyToQuote booking bookingUpdateReq
  updatedBooking <- QB.findById bookingUpdateReq.bookingId >>= fromMaybeM (BookingDoesNotExist bookingUpdateReq.bookingId.getId)
  CallBAP.sendUpdateEditDestToBAP updatedBooking Nothing bookingUpdateReq (Just dropLocation) Nothing OU.CONFIRM_UPDATE

promoteEditFarePolicyToQuote ::
  Domain.Types.Booking.Booking ->
  Domain.Types.BookingUpdateRequest.BookingUpdateRequest ->
  Environment.Flow ()
promoteEditFarePolicyToQuote booking bookingUpdateReq =
  SFP.getFarePolicyByBookingUpdateRequestId bookingUpdateReq.id.getId >>= \case
    Just farePolicy
      | SFP.keepFarePolicyForWholeTrip booking.isScheduled booking.tripCategory -> SFP.cacheFarePolicyByScheduledEstOrQuoteId booking.quoteId booking.startTime booking.returnTime farePolicy
      | otherwise -> SFP.cacheFarePolicyByQuoteId booking.quoteId farePolicy
    Nothing -> logError $ "Edit destination fare policy not found for bookingUpdateRequestId: " <> bookingUpdateReq.id.getId <> ", quote fare policy left unchanged for bookingId: " <> booking.id.getId

getEditDestination ::
  ( ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
      Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
    ) ->
    Kernel.Types.Id.Id Domain.Types.BookingUpdateRequest.BookingUpdateRequest ->
    Environment.Flow Notify.EditDestinationPayload
  )
getEditDestination (mbPersonId, _, _) bookingUpdateReqId = do
  driverId <- fromMaybeM (PersonDoesNotExist "Nothing") mbPersonId
  Redis.withCrossAppRedis (Redis.safeGet (Notify.editDestinationPayloadKey driverId bookingUpdateReqId))
    >>= fromMaybeM (InvalidRequest "Edit destination request expired or not found")

-- | Applies an accepted stop change: the booking's and the ride's stops become the ones reached by now followed
-- by the request's stops still to reach ('SLM.stopsOnAccept'), with the unchanged drop after them.
applyBookingUpdateRequestStops :: Domain.Types.Booking.Booking -> DRide.Ride -> BookingUpdateRequest -> Kernel.Types.Id.Id Domain.Types.Location.Location -> Environment.Flow ()
applyBookingUpdateRequestStops booking ride bookingUpdateReq dropLocationId = do
  let locationsOf entityId =
        QLM.getLatestStopsByEntityId entityId
          >>= mapM (\mapping -> QL.findById mapping.locationId >>= fromMaybeM (InternalError $ "Stop location not found: " <> mapping.locationId.getId))
  requestedStops <- locationsOf bookingUpdateReq.id.getId
  -- Reached now, not at the fare preview: the driver may have reached a stop while answering.
  reachedStopIds <- if ride.hasStops == Just True then Kernel.Prelude.map (.stopLocId) <$> QSI.findAllByRideId ride.id else pure []
  reachedStops <- Kernel.Prelude.filter (\stop -> stop.id `Kernel.Prelude.elem` reachedStopIds) <$> locationsOf ride.id.getId
  let finalStops = SLM.stopsOnAccept (\a b -> a.id == b.id) SLM.isSameSpot reachedStops requestedStops
      stopIds = Kernel.Prelude.map (.id) finalStops
  SLM.syncStopMappings' booking.id.getId DLM.BOOKING (Just booking.providerId) (Just booking.merchantOperatingCityId) stopIds dropLocationId
  SLM.syncStopMappings' ride.id.getId DLM.RIDE ride.merchantId (Just ride.merchantOperatingCityId) stopIds dropLocationId
  QB.updateHasStops booking.id (Just True)
  QR.updateHasStops ride.id (Just True)
  fork "FleetEngine:notifyStopsChanged" $
    FleetEngine.notifyStopsChanged ride.merchantOperatingCityId ride.id (Kernel.Prelude.map (\location -> LatLong {lat = location.lat, lon = location.lon}) finalStops)
