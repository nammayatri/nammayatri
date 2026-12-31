-- | The steps of an AC upgrade ('SharedLogic.AcUpgrade' holds its rules and fee):
--
-- 1. The rider asks (on-us update AC_UPGRADE, SOFT_UPDATE): the booking is checked, a booking update request
--    (changeType AC_UPGRADE) is saved with fare parameters carrying the fee, and the fee and new fare go back as a
--    soft on_update.
-- 2. The rider confirms (CONFIRM_UPDATE): the request goes to the driver as a trip-edit push (changeType AC_UPGRADE)
--    with the AC_UPGRADE_REQUEST overlay, the fares and the time to answer.
-- 3. The driver answers through the edit-booking respond API ('respondAcUpgrade'). On accept the booking and ride
--    are marked AC, the booking takes the new fare, the rider gets a confirmed on_update and the driver a push that
--    refreshes the ride; otherwise the rider gets an error.
--
-- Nothing changes on the booking or ride before the driver accepts.
module SharedLogic.AcUpgradeFlow
  ( AcUpgradeReq (..),
    requestAcUpgrade,
    respondAcUpgrade,
    acUpgradeChargeForEdit,
  )
where

import qualified BecknV2.OnDemand.Enums as Enums
import qualified Data.Text as T
import qualified Domain.Action.UI.Ride.Common as RideCommon
import qualified Domain.Action.UI.Ride.EndRide.DrivenSoFar as DrivenSoFar
import qualified Domain.Types.Booking as DBooking
import qualified Domain.Types.BookingUpdateRequest as DBUR
import qualified Domain.Types.DriverInformation as Fields
import qualified Domain.Types.FareParameters as DFParams
import qualified Domain.Types.FarePolicy as Fields
import qualified Domain.Types.OnUpdate as OU
import qualified Domain.Types.Overlay as DOverlay
import qualified Domain.Types.Person as DP
import qualified Domain.Types.Ride as DRide
import qualified Domain.Types.RideEditChargeConfig as DRECC
import qualified Domain.Types.TransporterConfig as Fields
import Environment
import Kernel.External.Maps.Types (LatLong (..))
import Kernel.External.Notification.FCM.Types as FCM
import qualified Kernel.External.Notification.FCM.Types as CallAPIDetails (CallAPIDetails (..))
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.APISuccess (APISuccess (Success))
import Kernel.Types.Common
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Utils.Common
import Kernel.Utils.Error.BaseError.HTTPError.BecknAPIError (BecknAPICallError (..))
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import qualified SharedLogic.AcUpgrade as AC
import qualified SharedLogic.CallBAP as CallBAP
import qualified SharedLogic.External.LocationTrackingService.Flow as LTS
import qualified SharedLogic.External.LocationTrackingService.Types as Fields
import qualified SharedLogic.FarePolicy as SFP
import SharedLogic.Ride (cancelRideTransactionKey, editDestinationLockKey, recomputeRideFinancialsForFareUpdate, startRideTransactionKey)
import qualified SharedLogic.SearchTryLocker as CS
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import qualified Storage.Queries.Booking as QRB
import qualified Storage.Queries.BookingUpdateRequest as QBUR
import qualified Storage.Queries.DriverInformation as QDI
import qualified Storage.Queries.FareParameters as QFP
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.Ride as QRide
import Tools.Error
import qualified Tools.Notifications as Notify

-- | The rider's request, as the BAP sent it.
data AcUpgradeReq = AcUpgradeReq
  { bookingId :: Id DBooking.Booking,
    rideId :: Id DRide.Ride,
    status :: Enums.OrderStatus,
    bapBookingUpdateRequestId :: Text
  }

requestAcUpgrade :: AcUpgradeReq -> Flow ()
requestAcUpgrade req = do
  booking <- QRB.findById req.bookingId >>= fromMaybeM (BookingDoesNotExist req.bookingId.getId)
  ride <- QRide.findById req.rideId >>= fromMaybeM (RideNotFound req.rideId.getId)
  unless (ride.bookingId == booking.id) $ throwError (InvalidRequest $ "Ride " <> ride.id.getId <> " does not belong to bookingId " <> booking.id.getId)
  case req.status of
    Enums.SOFT_UPDATE -> previewAcUpgrade booking ride req.bapBookingUpdateRequestId
    Enums.CONFIRM_UPDATE -> confirmAcUpgrade booking ride req.bapBookingUpdateRequestId
    _ -> throwError (InvalidRequest "Invalid status for AC upgrade request")

-- | Checks the booking and, when it can be upgraded, saves the request and sends the fee and the fare it makes.
previewAcUpgrade :: DBooking.Booking -> DRide.Ride -> Text -> Flow ()
previewAcUpgrade booking ride bapBookingUpdateRequestId = do
  now <- getCurrentTime
  travelled <- distanceTravelledForFee booking ride
  (mbRule, eligibility) <- AC.checkAcUpgrade booking ride {DRide.traveledDistance = travelled}
  case eligibility of
    Left reason -> do
      logInfo $ "AC upgrade refused for bookingId " <> booking.id.getId <> ": " <> show reason
      CallBAP.sendAcUpgradeErrToBAP booking bapBookingUpdateRequestId (show reason) (AC.ineligibilityMessage reason)
    Right charge -> do
      farePolicy <- SFP.getFarePolicyByEstOrQuoteIdWithoutFallback booking.quoteId >>= fromMaybeM (InternalError $ "Fare policy not found for quoteId: " <> booking.quoteId)
      transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = booking.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound booking.merchantOperatingCityId.getId)
      fareParams <- withAcUpgradeCharge booking.fareParams charge
      QFP.create fareParams
      requestId <- generateGUID
      let timeout = maybe transporterConfig.editLocTimeThreshold Seconds (mbRule >>= (.requestTimeoutSeconds))
          bookingUpdateReq =
            DBUR.BookingUpdateRequest
              { id = requestId,
                bookingId = booking.id,
                bapBookingUpdateRequestId,
                status = DBUR.SOFT,
                -- Where the ride stood when the rider asked: a slab fee is worked out again from here on a later edit.
                travelledDistance = Just travelled,
                estimatedDistance = metersToHighPrecMeters <$> booking.estimatedDistance,
                maxEstimatedDistance = booking.maxEstimatedDistance,
                -- The booked fare plus the fee: a static quote's booked fare leaves conditional charges out, and the
                -- fee is all the rider agrees to add (a reallocation takes off just the fee).
                estimatedFare = booking.estimatedFare + charge,
                totalDistance = Nothing,
                currentPointLat = Nothing,
                currentPointLon = Nothing,
                oldEstimatedFare = booking.estimatedFare,
                oldEstimatedDistance = metersToHighPrecMeters <$> booking.estimatedDistance,
                oldMaxEstimatedDistance = booking.maxEstimatedDistance,
                distanceUnit = booking.distanceUnit,
                oldFareParamsId = booking.fareParams.id,
                createdAt = now,
                updatedAt = now,
                validTill = addUTCTime (fromIntegral timeout) now,
                fareParamsId = fareParams.id,
                farePolicyId = farePolicy.id,
                merchantId = booking.providerId,
                merchantOperatingCityId = booking.merchantOperatingCityId,
                getRouteReq = Nothing,
                routeInfoResp = Nothing,
                snapToRoadFailed = Nothing,
                -- The fee takes no discount: the trip keeps the discount it has. The ride's only: an edit out of a fixed
                -- price's zone clears it there, while the booking keeps the old one.
                discountAmount = ride.discountAmount,
                changeType = Just DBUR.AC_UPGRADE,
                estimatedDuration = booking.estimatedDuration,
                estimatedStaticDuration = booking.estimatedStaticDuration
              }
      QBUR.create bookingUpdateReq
      CallBAP.sendAcUpgradeUpdateToBAP booking ride.id bookingUpdateReq fareParams charge OU.SOFT_UPDATE

-- | The distance driven so far, which a slab fee mid-ride goes by. The ride's own travelled distance stays 0 until the
-- end when the driver follows the route, so the GPS points not measured yet are added to it: those buffered here, then
-- those the location tracking service still holds. If that service can't be reached, the buffered points alone are used.
-- Any other fee doesn't depend on it, so nothing is read.
distanceTravelledForFee :: DBooking.Booking -> DRide.Ride -> Flow HighPrecMeters
distanceTravelledForFee booking ride = do
  mbRule <- AC.getAcUpgradeRule booking.merchantOperatingCityId booking.vehicleServiceTier
  if ride.status == DRide.INPROGRESS && ((.chargeType) <$> mbRule) == Just DRECC.SLAB
    then do
      (startPoint, bufferedPoints) <- DrivenSoFar.pathNotSnappedYet booking ride
      latestPoints <-
        withTryCatch "acUpgrade:driverLocation" (LTS.driverLocation ride.id booking.providerId ride.driverId) >>= \case
          Right res -> pure $ map (\point -> LatLong point.lat point.lon) res.loc
          Left err -> do
            logWarning $ "AC upgrade: driver location not read for rideId " <> ride.id.getId <> ", using the buffered points: " <> show err
            pure []
      let travelled = ride.traveledDistance + DrivenSoFar.pathLength (maybeToList startPoint <> bufferedPoints <> latestPoints)
      logInfo $ "AC upgrade: distance travelled so far for rideId " <> ride.id.getId <> ": " <> show travelled <> " (measured " <> show ride.traveledDistance <> ", points " <> show (length bufferedPoints + length latestPoints) <> ")"
      pure travelled
    else pure ride.traveledDistance

-- | The rider confirmed the fee: the request goes to the driver. The booking is checked again, since the driver's car,
-- the ride or another request may have changed since the preview; the driver's time to answer starts now.
confirmAcUpgrade :: DBooking.Booking -> DRide.Ride -> Text -> Flow ()
confirmAcUpgrade booking ride bapBookingUpdateRequestId = do
  now <- getCurrentTime
  bookingUpdateReq <- QBUR.findByBAPBUReqId bapBookingUpdateRequestId >>= fromMaybeM (InternalError $ "BookingUpdateRequest not found with BAPBookingUpdateRequestId " <> bapBookingUpdateRequestId)
  unless (bookingUpdateReq.bookingId == booking.id) $ throwError (InvalidRequest $ "BookingUpdateRequest " <> bapBookingUpdateRequestId <> " does not belong to bookingId " <> booking.id.getId)
  unless (bookingUpdateReq.changeType == Just DBUR.AC_UPGRADE) $ throwError (InvalidRequest "BookingUpdateRequest is not an AC upgrade")
  when (bookingUpdateReq.status /= DBUR.SOFT) $ throwError (InvalidRequest "BookingUpdateRequest is not in SOFT state")
  travelled <- distanceTravelledForFee booking ride
  (_, eligibility) <- AC.checkAcUpgrade booking ride {DRide.traveledDistance = travelled}
  -- These run after the update was acknowledged, so a refusal goes back to the rider as an error, not as a throw.
  let mbRefusal
        | bookingUpdateReq.validTill < now = Just AC.AC_PREVIEW_EXPIRED
        -- The fee was previewed for an earlier driver: the booking was reallocated since.
        | bookingUpdateReq `AC.requestPredatesRide` ride = Just AC.AC_DRIVER_CHANGED
        | otherwise = either Just (const Nothing) eligibility
  case mbRefusal of
    Just refusal -> do
      logInfo $ "AC upgrade refused at confirm for bookingId " <> booking.id.getId <> ": " <> show refusal
      QBUR.updateStatusById DBUR.DRIVER_REJECTED bookingUpdateReq.id
      CallBAP.sendAcUpgradeErrToBAP booking bapBookingUpdateRequestId (show refusal) (AC.ineligibilityMessage refusal)
    Nothing -> sendToDriver now bookingUpdateReq
  where
    sendToDriver now bookingUpdateReq = do
      driver <- QPerson.findById ride.driverId >>= fromMaybeM (PersonNotFound ride.driverId.getId)
      fareParams <- QFP.findById bookingUpdateReq.fareParamsId >>= fromMaybeM (FareParametersNotFound bookingUpdateReq.fareParamsId.getId)
      charge <- fareParams.acUpgradeCharge & fromMaybeM (InternalError $ "No AC upgrade charge on fare parameters " <> fareParams.id.getId)
      mbOverlay <- AC.findAcUpgradeOverlay booking driver
      case mbOverlay of
        Nothing -> do
          logError $ "Overlay " <> AC.acUpgradeOverlayKey <> " not found for merchantOperatingCityId " <> booking.merchantOperatingCityId.getId
          QBUR.updateStatusById DBUR.DRIVER_REJECTED bookingUpdateReq.id
          CallBAP.sendAcUpgradeErrToBAP booking bapBookingUpdateRequestId (show AC.NOT_ENABLED) (AC.ineligibilityMessage AC.NOT_ENABLED)
        Just overlay -> do
          -- The time to answer is the rule's timeout, saved at the preview; it runs from now, not from the preview.
          let answerBy = addUTCTime (diffUTCTime bookingUpdateReq.validTill bookingUpdateReq.createdAt) now
          QBUR.updateByPrimaryKey bookingUpdateReq {DBUR.status = DBUR.USER_CONFIRMED, DBUR.validTill = answerBy, DBUR.updatedAt = now}
          hasAdvanceBooking <- maybe False (.hasAdvanceBooking) <$> QDI.findById ride.driverId
          let fillTemplate = T.replace (Notify.templateText "acUpgradeCharge") (showPrice charge fareParams.currency) . T.replace (Notify.templateText "bookingUpdateRequestId") bookingUpdateReq.id.getId
              overlay' =
                overlay
                  { DOverlay.title = fillTemplate <$> overlay.title,
                    DOverlay.description = fillTemplate <$> overlay.description,
                    DOverlay.actions2 = map (withRequestId bookingUpdateReq.id.getId) overlay.actions2,
                    DOverlay.secondaryActions2 = map (withRequestId bookingUpdateReq.id.getId) <$> overlay.secondaryActions2
                  }
              distance = fromMaybe 0 bookingUpdateReq.estimatedDistance
              distanceWithUnit = convertHighPrecMetersToDistance bookingUpdateReq.distanceUnit distance
              -- The route doesn't change: no locations, and the same distance before and after.
              entityData =
                Notify.UpdateLocationNotificationReq
                  { rideId = ride.id,
                    hasAdvanceBooking,
                    origin = Nothing,
                    destination = Nothing,
                    stops = Nothing,
                    oldStops = Nothing,
                    changeType = bookingUpdateReq.changeType,
                    bookingUpdateRequestId = bookingUpdateReq.id,
                    newEstimatedDistance = distance,
                    newEstimatedDistanceWithUnit = distanceWithUnit,
                    newEstimatedFare = bookingUpdateReq.estimatedFare,
                    oldEstimatedDistance = distance,
                    oldEstimatedDistanceWithUnit = distanceWithUnit,
                    oldEstimatedFare = bookingUpdateReq.oldEstimatedFare,
                    validTill = answerBy,
                    notifiedAt = Just now
                  }
          Notify.sendUpdateLocOverlay booking.merchantOperatingCityId driver (Notify.mkOverlayReq overlay') entityData
    showPrice amount currency = show currency <> " " <> highPrecMoneyToText amount

-- | The overlay's API actions carry the request id the driver answers.
withRequestId :: Text -> FCM.FCMActions -> FCM.FCMActions
withRequestId bookingUpdateReqId action =
  FCM.FCMActions
    { primaryAction = case action.primaryAction of
        FCM.CALL_API details -> FCM.CALL_API details {CallAPIDetails.endPoint = T.replace (Notify.templateText "bookingUpdateRequestId") bookingUpdateReqId details.endPoint}
        other -> other,
      dependentActions = map (withRequestId bookingUpdateReqId) action.dependentActions
    }

-- | The driver's answer to an AC upgrade, from the edit-booking respond API. All of it runs under the ride's edit lock,
-- which an edit's answer and the unanswered-request job take too, so only one of them saves an answer.
respondAcUpgrade :: Id DP.Person -> Id DBUR.BookingUpdateRequest -> Bool -> Bool -> Flow APISuccess
respondAcUpgrade driverId bookingUpdateReqId accepted ignored = do
  result <- Redis.whenWithLockRedisAndReturnValue (editDestinationLockKey driverId) 20 $ do
    now <- getCurrentTime
    bookingUpdateReq <- QBUR.findById bookingUpdateReqId >>= fromMaybeM (InternalError $ "BookingUpdateRequest not found with id:" <> bookingUpdateReqId.getId)
    when (bookingUpdateReq.status /= DBUR.USER_CONFIRMED) $ throwError (InvalidRequest "BookingUpdateRequest is not in USER_CONFIRMED state")
    booking <- QRB.findById bookingUpdateReq.bookingId >>= fromMaybeM (BookingDoesNotExist bookingUpdateReq.bookingId.getId)
    ride <- QRide.findActiveByRBId booking.id >>= fromMaybeM (InternalError $ "Ride not found for bookingId: " <> booking.id.getId)
    unless (ride.driverId == driverId && not (bookingUpdateReq `AC.requestPredatesRide` ride)) $ throwError (InvalidRequest "This ride is not assigned to you")
    facts <- acceptFactsFor booking ride bookingUpdateReq
    -- Only an accept must come in time. A decline, or the app saying the driver didn't answer, may come late: it
    -- changes no fare, and it tells the rider. So may the retry of an accept that stopped part way (the booking has
    -- this request's fare already): it finishes the accept and tells the rider.
    let resumingAccept = AC.acceptApplied facts
    when (accepted && not resumingAccept && bookingUpdateReq.validTill < now) $ throwError (InvalidRequest "BookingUpdateRequest is expired")
    -- An accept that stopped part way left the booking with the fee: any answer finishes it, since the driver did
    -- accept and the fee is on the booking already. A decline then would leave the fee to be billed.
    if not accepted && not resumingAccept
      then do
        QBUR.updateStatusById DBUR.DRIVER_REJECTED bookingUpdateReq.id
        let code = if ignored then AC.AC_UNANSWERED_BY_DRIVER else AC.AC_DECLINED_BY_DRIVER
        CallBAP.sendAcUpgradeErrToBAP booking bookingUpdateReq.bapBookingUpdateRequestId (show code) (AC.ineligibilityMessage code)
      else acceptAcUpgrade booking ride bookingUpdateReq facts
    -- Answered: the iOS app must not open the request again from its saved copy.
    void . Redis.withCrossAppRedis $ Redis.del (Notify.editDestinationPayloadKey driverId bookingUpdateReqId)
  either (const $ throwError (InvalidRequest "Another change to this ride is being saved. Please try again.")) (const $ pure Success) result

-- | What the accept decision needs from the booking and its requests.
acceptFactsFor :: DBooking.Booking -> DRide.Ride -> DBUR.BookingUpdateRequest -> Flow AC.AcceptFacts
acceptFactsFor booking ride bookingUpdateReq = do
  requests <- QBUR.findAllByBookingId Nothing Nothing booking.id
  pure
    AC.AcceptFacts
      { bookingFareParamsId = booking.fareParams.id,
        requestFareParamsId = bookingUpdateReq.fareParamsId,
        requestOldFareParamsId = bookingUpdateReq.oldFareParamsId,
        bookingHasAcFee = isJust booking.fareParams.acUpgradeCharge,
        bookingIsAc = booking.isAirConditioned == Just True,
        otherAcRequestAccepted = AC.otherAcAcceptedOnRide ride.createdAt bookingUpdateReq.id [(r.id, r.changeType, r.status, r.createdAt) | r <- requests]
      }

-- | The driver accepted: the booking takes the fee, and the request is marked accepted only once every write is done
-- and the rider has been told, so a failed write or a lost callback leaves it open for the driver to accept again.
acceptAcUpgrade :: DBooking.Booking -> DRide.Ride -> DBUR.BookingUpdateRequest -> AC.AcceptFacts -> Flow ()
acceptAcUpgrade booking ride bookingUpdateReq facts =
  case AC.planAccept facts ride.status of
    AC.RefuseAccept refusal -> refuse refusal
    AC.FinishAfterEdit -> do
      -- The booking is right already: the request takes its fare, and only the rider is told. Never undone: the fare
      -- before it is the edit's, not this request's.
      charge <- acFeeOn booking.fareParams
      let bookingUpdateReq' = bookingUpdateReq {DBUR.fareParamsId = booking.fareParams.id, DBUR.estimatedFare = booking.estimatedFare}
      QBUR.updateByPrimaryKey bookingUpdateReq'
      sendAccept booking ride bookingUpdateReq' booking.fareParams charge False
    plan -> do
      requestFareParams <- QFP.findById bookingUpdateReq.fareParamsId >>= fromMaybeM (FareParametersNotFound bookingUpdateReq.fareParamsId.getId)
      charge <- acFeeOn requestFareParams
      (bookingUpdateReq', fareParams) <-
        if plan /= AC.RebaseOnEdit
          then pure (bookingUpdateReq, requestFareParams)
          else do
            -- An edit accepted since the fare preview gave the booking new fare parameters: put the fee on those.
            fresh <- withAcUpgradeCharge booking.fareParams charge
            QFP.create fresh
            let updated =
                  bookingUpdateReq
                    { DBUR.fareParamsId = fresh.id,
                      DBUR.estimatedFare = booking.estimatedFare + charge,
                      DBUR.oldFareParamsId = booking.fareParams.id,
                      DBUR.oldEstimatedFare = booking.estimatedFare,
                      -- The edit set the trip's discount: the request keeps it, not the one from its preview.
                      DBUR.discountAmount = ride.discountAmount
                    }
            QBUR.updateByPrimaryKey updated
            pure (updated, fresh)
      saved <- fmap join . whenNotBeingEnded ride . whenRideRowFree booking ride $ do
        -- Read again under the locks: the ride may have ended since it was first read, and its bill must stay as it is.
        openForAccept <- maybe False (AC.rideOpenForAccept . (.status)) <$> QRide.findById ride.id
        if not openForAccept
          then pure Nothing
          else do
            QRB.updateAcUpgradeFare booking.id (Just True) fareParams.id bookingUpdateReq'.estimatedFare
            -- A cancel marks the ride cancelled before it takes the fee off the booking, so one that did both since the
            -- ride was read shows here: without this the next driver's ride would carry the fee.
            rideNow <- QRide.findById ride.id
            if ((.status) <$> rideNow) == Just DRide.CANCELLED
              then AC.dropAcUpgradeForReallocation booking $> Nothing
              else do
                QRide.updateIsAirConditioned ride.id (Just True)
                -- The ride's discount is worked out against the booking as it was before this request.
                let bookingBefore = if plan == AC.ResumeAccept then booking {DBooking.estimatedFare = bookingUpdateReq'.oldEstimatedFare} else booking
                recomputeRideFinancialsForFareUpdate bookingBefore ride bookingUpdateReq' Nothing
                Just <$> (QRB.findById booking.id >>= fromMaybeM (BookingDoesNotExist booking.id.getId))
      case saved of
        -- Nothing was written: the driver can accept again, if the ride is still on.
        Nothing -> throwError (InvalidRequest "Another change to this ride is being saved. Please try again.")
        Just Nothing -> refuse AC.RIDE_STATUS_NOT_ALLOWED
        Just (Just updatedBooking) -> sendAccept updatedBooking ride bookingUpdateReq' fareParams charge True
  where
    refuse refusal = do
      QBUR.updateStatusById DBUR.DRIVER_REJECTED bookingUpdateReq.id
      CallBAP.sendAcUpgradeErrToBAP booking bookingUpdateReq.bapBookingUpdateRequestId (show refusal) (AC.ineligibilityMessage refusal)

-- | Runs the action unless the ride is being ended: Nothing if it is. An end holds the lock taken here while it works
-- out the bill, and waits for it (about 2s) before it reads the booking, so the bill has the fee or the accept is
-- refused. Tried a few times: a stop's arrival holds the same lock for a moment.
whenNotBeingEnded :: DRide.Ride -> Flow a -> Flow (Maybe a)
whenNotBeingEnded ride = RideCommon.whenWithRideStopsLock 5 ride.id

-- | Runs the writes of an accept unless the ride is being started or cancelled: Nothing if it is. A ride's row is
-- written whole, so a write that overlaps would put the ride back to its status before. A start and a driver-side
-- cancel each hold a lock taken here; a rider-side cancel marks the booking first, well before it writes the ride.
whenRideRowFree :: DBooking.Booking -> DRide.Ride -> Flow a -> Flow (Maybe a)
whenRideRowFree booking ride writes =
  whenLocked (startRideTransactionKey ride.id) . whenLocked (cancelRideTransactionKey ride.id) $ do
    riderCancelling <- CS.isBookingCancelled booking.id
    if riderCancelling then pure Nothing else Just <$> writes
  where
    whenLocked key = fmap (either (const Nothing) identity) . Redis.whenWithLockRedisAndReturnValue key 15

acFeeOn :: DFParams.FareParameters -> Flow HighPrecMoney
acFeeOn fareParams = fareParams.acUpgradeCharge & fromMaybeM (InternalError $ "No AC upgrade charge on fare parameters " <> fareParams.id.getId)

-- | Tells the rider side. A refusal of its own check (INVALID_REQUEST, raised before it writes) takes the fee off again
-- when 'canUndo'; any other failure may come after its writes, so the fee stays and the accept is sent again.
sendAccept :: DBooking.Booking -> DRide.Ride -> DBUR.BookingUpdateRequest -> DFParams.FareParameters -> HighPrecMoney -> Bool -> Flow ()
sendAccept booking ride bookingUpdateReq fareParams charge canUndo = do
  sent <- withTryCatch "acUpgrade:sendAcceptToBAP" $ CallBAP.sendAcUpgradeUpdateToBAP booking ride.id bookingUpdateReq fareParams charge OU.CONFIRM_UPDATE
  case sent of
    Right _ -> QBUR.updateStatusById DBUR.DRIVER_ACCEPTED bookingUpdateReq.id >> notifyDriver
    Left err
      | isAcceptRefusal err -> do
        logError $ "AC upgrade accept refused by the rider side for bookingId " <> booking.id.getId <> ": " <> show err
        undone <- if canUndo then undoAccept booking ride bookingUpdateReq fareParams else pure False
        -- The fee stays on the booking while the rider side has no accept: billed without being told.
        unless undone $ logAcceptUndelivered booking.id ride.id ("refused by the rider side, and the fee can't be taken off: " <> show err)
        throwM err
      | otherwise -> do
        -- A timeout or a lost reply: the rider side may have saved it. The driver accepted and turns the AC on, so the
        -- fee stays, and the accept is sent again in the background (a repeat changes nothing on the rider side).
        -- Tagged: the resends run in this pod's memory, so a restart before they finish leaves this as the last log.
        logError $ "AC_UPGRADE_ACCEPT_RESENDING: AC upgrade accept for bookingId " <> booking.id.getId <> ", rideId " <> ride.id.getId <> " not confirmed by the rider side, sending again: " <> show err
        fork "acUpgrade:resendAccept" $ resendAccept booking.id ride.id bookingUpdateReq (3 :: Int)
        notifyDriver
  where
    -- The fee is on the driver's booking: the app refreshes the fare. Forked: a failed push must not fail the accept.
    notifyDriver = fork "acUpgrade:notifyDriver" $ do
      driver <- QPerson.findById ride.driverId >>= fromMaybeM (PersonNotFound ride.driverId.getId)
      Notify.notifyAcUpgradeAccepted booking.merchantOperatingCityId driver charge fareParams.currency

-- | Only the rider side's own check (INVALID_REQUEST, raised before it writes) is a refusal: any other error may come
-- after some of its writes, so it is treated like a lost reply.
isAcceptRefusal :: SomeException -> Bool
isAcceptRefusal err = case fromException @BecknAPICallError err of
  Just (BecknAPICallError _ becknErr) -> becknErr.code == "INVALID_REQUEST"
  Nothing -> False

-- | The rider side refused the accept: the booking goes back to its fare without the fee, and the request stays open,
-- so the driver can accept again while it is valid. Only if the booking still has this accept's fare: the driver's
-- lock can run out during the call, and an edit accepted meanwhile must not be undone. Nor is it undone once the ride
-- has ended, or while it is being ended: the bill has the fee then.
undoAccept :: DBooking.Booking -> DRide.Ride -> DBUR.BookingUpdateRequest -> DFParams.FareParameters -> Flow Bool
undoAccept booking ride bookingUpdateReq fareParams = fmap (fromMaybe False) . whenNotBeingEnded ride $ do
  bookingNow <- QRB.findById booking.id >>= fromMaybeM (BookingDoesNotExist booking.id.getId)
  rideBefore <- QRide.findById ride.id
  if bookingNow.fareParams.id /= fareParams.id || ((.status) <$> rideBefore) == Just DRide.COMPLETED
    then pure False
    else do
      QRB.updateAcUpgradeFare booking.id (Just False) bookingUpdateReq.oldFareParamsId bookingUpdateReq.oldEstimatedFare
      let undo =
            bookingUpdateReq
              { DBUR.fareParamsId = bookingUpdateReq.oldFareParamsId,
                DBUR.estimatedFare = bookingUpdateReq.oldEstimatedFare,
                DBUR.oldFareParamsId = fareParams.id,
                DBUR.oldEstimatedFare = bookingUpdateReq.estimatedFare
              }
      -- A ride being cancelled is left as it is: it isn't billed.
      void . whenRideRowFree booking ride $ do
        rideNow <- QRide.findById ride.id <&> fromMaybe ride
        when (AC.rideOpenForAccept rideNow.status) $ do
          QRide.updateIsAirConditioned ride.id (Just False)
          recomputeRideFinancialsForFareUpdate booking rideNow undo Nothing
      pure True

-- | Sends an accept again whose callback got no answer, 20s apart, while it still stands. Each time with the booking's
-- fare as it is then: an edit accepted meanwhile carried the fee to a new fare, which the rider side must not lose.
resendAccept :: Id DBooking.Booking -> Id DRide.Ride -> DBUR.BookingUpdateRequest -> Int -> Flow ()
resendAccept bookingId rideId bookingUpdateReq triesLeft = do
  threadDelaySec 20
  mbRide <- QRide.findById rideId
  booking <- QRB.findById bookingId >>= fromMaybeM (BookingDoesNotExist bookingId.getId)
  mbRequest <- QBUR.findById bookingUpdateReq.id
  let delivered = ((.status) <$> mbRequest) == Just DBUR.DRIVER_ACCEPTED
  case (AC.resendStep ((.status) <$> mbRide) (isJust booking.fareParams.acUpgradeCharge) delivered, mbRide) of
    (AC.StopDelivered, _) -> logInfo $ "AC upgrade accept for bookingId " <> bookingId.getId <> " got through with a later answer"
    (AC.StopRideCancelled, _) -> logInfo $ "AC upgrade accept for bookingId " <> bookingId.getId <> " not sent again: the ride was cancelled or reallocated"
    (AC.StopRideCompleted, _) -> logUndelivered "the ride completed first"
    (AC.ResendAccept, Just ride) -> do
      charge <- acFeeOn booking.fareParams
      let request
            | booking.fareParams.id == bookingUpdateReq.fareParamsId = bookingUpdateReq
            | otherwise = bookingUpdateReq {DBUR.fareParamsId = booking.fareParams.id, DBUR.estimatedFare = booking.estimatedFare}
      when (request.fareParamsId /= bookingUpdateReq.fareParamsId) $ QBUR.updateByPrimaryKey request
      result <- withTryCatch "acUpgrade:resendAccept" $ CallBAP.sendAcUpgradeUpdateToBAP booking ride.id request booking.fareParams charge OU.CONFIRM_UPDATE
      case result of
        Right _ -> do
          QBUR.updateStatusById DBUR.DRIVER_ACCEPTED bookingUpdateReq.id
          logInfo $ "AC_UPGRADE_ACCEPT_RESENT: AC upgrade accept for bookingId " <> bookingId.getId <> " confirmed by the rider side"
        Left err
          | triesLeft > 1 && not (isAcceptRefusal err) -> resendAccept bookingId rideId request (triesLeft - 1)
          | otherwise -> logUndelivered (show err)
    (AC.ResendAccept, Nothing) -> logUndelivered "the ride is gone"
  where
    logUndelivered = logAcceptUndelivered bookingId rideId

-- | The fee is on the booking, and the rider side doesn't have the accept: it shows "no answer" or "refused" and the
-- old fare while the ride is billed with the fee, and keeps that record after the ride. Known gap, to be fixed later:
-- edits and stops have the same one. The proper fix, for all of them together: an alert to ops when a change's
-- callback can't be delivered, and a ride sync that resends the accepted change. Until then, this log tag.
logAcceptUndelivered :: Id DBooking.Booking -> Id DRide.Ride -> Text -> Flow ()
logAcceptUndelivered bookingId rideId reason =
  logError $ "AC_UPGRADE_ACCEPT_UNDELIVERED: AC upgrade accept for bookingId " <> bookingId.getId <> ", rideId " <> rideId.getId <> " never confirmed by the rider side: " <> reason

-- | The AC fee an edit's new fare parameters carry: see 'AC.acUpgradeChargeAfterEdit'. The distance travelled when
-- the upgrade was asked for is on its accepted request.
acUpgradeChargeForEdit :: DBooking.Booking -> Meters -> Flow (Maybe HighPrecMoney)
acUpgradeChargeForEdit booking newDistance = case booking.fareParams.acUpgradeCharge of
  Nothing -> pure Nothing
  Just currentCharge -> do
    mbRule <- AC.getAcUpgradeRule booking.merchantOperatingCityId booking.vehicleServiceTier
    requests <- QBUR.findAllByBookingId Nothing Nothing booking.id
    let accepted = filter (\r -> r.changeType == Just DBUR.AC_UPGRADE && r.status == DBUR.DRIVER_ACCEPTED) requests
        travelledAtUpgrade = maybe 0 highPrecMetersToMeters (listToMaybe (reverse accepted) >>= (.travelledDistance))
    pure $ AC.acUpgradeChargeAfterEdit mbRule (Just currentCharge) travelledAtUpgrade newDistance

-- | A copy of the fare parameters, under a new id, carrying the AC fee.
withAcUpgradeCharge :: DFParams.FareParameters -> HighPrecMoney -> Flow DFParams.FareParameters
withAcUpgradeCharge fareParams charge = do
  newId <- generateGUID
  now <- getCurrentTime
  pure fareParams {DFParams.id = newId, DFParams.acUpgradeCharge = Just charge, DFParams.updatedAt = now}
