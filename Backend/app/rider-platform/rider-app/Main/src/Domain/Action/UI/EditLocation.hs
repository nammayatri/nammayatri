module Domain.Action.UI.EditLocation where

import API.Types.UI.EditLocation
import qualified Beckn.ACL.Update as ACL
import qualified Beckn.Types.Core.Taxi.Common.Location as Common
import qualified BecknV2.OnDemand.Enums as BecknEnums
import Data.Time (addUTCTime, diffUTCTime)
import qualified Domain.Action.UI.Location as DLoc
import qualified Domain.Types.BookingPartiesLink as DBPL
import qualified Domain.Types.BookingUpdateRequest
import qualified Domain.Types.BookingUpdateRequest as DBUR
import qualified Domain.Types.Location as QL
import qualified Domain.Types.LocationMapping as Fields
import qualified Domain.Types.Merchant
import qualified Domain.Types.Person
import qualified Domain.Types.Ride as Fields
import qualified Domain.Types.StopInformation as DSI
import qualified Environment
import EulerHS.Prelude hiding (id)
import qualified Kernel.Beam.Functions as B
import qualified Kernel.Prelude
import Kernel.Types.APISuccess
import Kernel.Types.Error
import qualified Kernel.Types.Id
import Kernel.Utils.Common (getCurrentTime, withTryCatch)
import Kernel.Utils.Error.Throwing
import Kernel.Utils.Servant.Client
import Lib.ConfigPilot.Interface.Types (getConfig)
import SharedLogic.AcUpgradeLock (withAcUpgradeLock)
import qualified SharedLogic.CallBPP as CallBPP
import qualified SharedLogic.EditLocationThrottle as EditLocationThrottle
import qualified Storage.CachedQueries.Merchant as CQM
import Storage.ConfigPilot.Config.RiderConfig (RiderConfigDimensions (..))
import qualified Storage.Queries.Booking as QB
import qualified Storage.Queries.BookingPartiesLink as QBPL
import qualified Storage.Queries.BookingUpdateRequest as QBUR
import qualified Storage.Queries.Location as QL
import qualified Storage.Queries.LocationMapping as QLM
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.Ride as QR
import qualified Storage.Queries.StopInformation as QSI
import Tools.Error
import qualified Tools.Fields as Fields
import qualified Tools.Notifications as Notify

getEditResult ::
  ( ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
    ) ->
    Kernel.Types.Id.Id Domain.Types.BookingUpdateRequest.BookingUpdateRequest ->
    Environment.Flow API.Types.UI.EditLocation.EditLocationResultAPIResp
  )
getEditResult (mbPersonId, merchantId) bookingUpdateReqId = do
  void $ CQM.findById merchantId >>= fromMaybeM (InvalidRequest "Invalid merchant id")
  personId <- fromMaybeM (InvalidRequest "Invalid person id") mbPersonId
  bookingUpdateReq <- B.runInReplica (QBUR.findById bookingUpdateReqId) >>= fromMaybeM (InvalidRequest "Invalid booking update request id") >>= markUnansweredAcUpgrade personId
  -- A stop change also returns its stop list (reached stops first), for the preview.
  stops <-
    if bookingUpdateReq.changeType == Just DBUR.STOPS
      then do
        stopMappings <- B.runInReplica $ QLM.getLatestStopsByEntityId bookingUpdateReqId.getId
        Just <$> forM stopMappings (\mapping -> B.runInReplica (QL.findById mapping.locationId) >>= fromMaybeM (InternalError $ "Stop location not found: " <> mapping.locationId.getId) <&> DLoc.makeLocationAPIEntity)
      else pure Nothing
  return $ EditLocationResultAPIResp {bookingUpdateRequestDetails = bookingUpdateReq, stops}

postEditResultConfirm ::
  ( ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
    ) ->
    Kernel.Types.Id.Id Domain.Types.BookingUpdateRequest.BookingUpdateRequest ->
    Environment.Flow Kernel.Types.APISuccess.APISuccess
  )
postEditResultConfirm (mbPersonId, merchantId) bookingUpdateReqId = do
  personId <- fromMaybeM (InvalidRequest "Invalid person id") mbPersonId
  merchant <- CQM.findById merchantId >>= fromMaybeM (InvalidRequest "Invalid merchant id")
  bookingUpdateReq <- B.runInReplica $ QBUR.findById bookingUpdateReqId >>= fromMaybeM (InvalidRequest "Invalid booking update request id")
  if bookingUpdateReq.changeType == Just DBUR.AC_UPGRADE
    then confirmAcUpgrade merchant personId bookingUpdateReq
    else do
      dropLocMapping <- B.runInReplica $ QLM.getLatestEndByEntityId bookingUpdateReqId.getId >>= fromMaybeM (InternalError $ "Latest drop location mapping not found for bookingUpdateRequestId: " <> bookingUpdateReqId.getId)
      destination' <- B.runInReplica $ QL.findById dropLocMapping.locationId >>= fromMaybeM (InternalError $ "Location not found for locationId: " <> dropLocMapping.locationId.getId)
      booking <- B.runInReplica $ QB.findById bookingUpdateReq.bookingId >>= fromMaybeM (InternalError $ "Invalid booking id" <> bookingUpdateReq.bookingId.getId)
      -- A delivery's sender and receiver see the booking too, and can edit it.
      unless (booking.riderId == personId) $ do
        parties <- QBPL.findAllActiveByBookingId booking.id
        unless (any (\party -> party.partyId == personId) (parties :: [DBPL.BookingPartiesLink])) $ throwError AccessDenied
      mbRide <- B.runInReplica $ QR.findActiveByRBId booking.id
      when (isNothing mbRide) $ do
        riderConfig <-
          getConfig (RiderConfigDimensions {merchantOperatingCityId = booking.merchantOperatingCityId.getId}) Nothing
            >>= fromMaybeM (RiderConfigDoesNotExist booking.merchantOperatingCityId.getId)
        unless (fromMaybe False riderConfig.enableEditLocationWithoutRide) $
          throwError $ InvalidRequest "Edit location without an assigned ride is not enabled for this city"
      bppBookingId <- booking.bppBookingId & fromMaybeM (BookingFieldNotPresent "bppBookingId")
      -- A stop change confirms with the EDIT_STOPS tag, so the BPP takes the stop-change path, and the same stops
      -- as its SOFT_UPDATE: only those still to be reached. The request's list starts with the stops already
      -- reached, which keep the booking's locations; the BPP applies the stops it saved at SOFT_UPDATE.
      stops <-
        if bookingUpdateReq.changeType == Just DBUR.STOPS
          then do
            reachedStopIds <- maybe (pure []) (fmap (map (.stopId)) . QSI.findAllByRideIdFromKVAndDB . (.id)) mbRide
            stopMappings <- B.runInReplica $ QLM.getLatestStopsByEntityId bookingUpdateReqId.getId
            Just <$> forM (filter (\mapping -> mapping.locationId `notElem` reachedStopIds) stopMappings) (\mapping -> B.runInReplica (QL.findById mapping.locationId) >>= fromMaybeM (InternalError $ "Stop location not found: " <> mapping.locationId.getId))
          else pure Nothing
      let dUpdateReq =
            ACL.UpdateBuildReq
              { bppId = booking.providerId,
                bppUrl = booking.providerUrl,
                transactionId = booking.transactionId,
                messageId = bookingUpdateReq.id.getId,
                city = merchant.defaultCity, -- TODO: Correct during interoperability
                details =
                  ACL.UEditLocationBuildReqDetails $
                    ACL.EditLocationBuildReqDetails
                      { bppRideId = (.bppRideId) <$> mbRide,
                        origin = Nothing,
                        status = ACL.CONFIRM_UPDATE,
                        destination = Just destination',
                        stops
                      },
                ..
              }
      becknUpdateReq <- ACL.buildUpdateReq dUpdateReq
      EditLocationThrottle.decEditLocConfirmAttempts booking.id merchant.numOfAllowedEditLocationAttemptsThreshold
      QBUR.updateStatusById DBUR.CONFIRM bookingUpdateReqId
      void . withShortRetry $ CallBPP.updateV2 booking.merchantId booking.providerUrl becknUpdateReq
      return Success

-- | Sends a rider's AC upgrade to the driver: the provider asks the driver, and answers with on_update.
confirmAcUpgrade :: Domain.Types.Merchant.Merchant -> Kernel.Types.Id.Id Domain.Types.Person.Person -> DBUR.BookingUpdateRequest -> Environment.Flow Kernel.Types.APISuccess.APISuccess
confirmAcUpgrade merchant personId bookingUpdateReq = do
  unless (bookingUpdateReq.status == DBUR.SOFT) $ throwError (InvalidRequest "This AC request was already sent")
  -- The provider's fare preview has not come back yet, or said no.
  when (isNothing bookingUpdateReq.acUpgradeCharge) $ throwError (InvalidRequest "This AC request has no fee yet")
  now <- getCurrentTime
  -- The provider would refuse it after replying, and the rider would wait for a driver who was never asked.
  when (maybe False (< now) bookingUpdateReq.validTill) $ throwError AcUpgradePreviewExpired
  booking <- B.runInReplica $ QB.findById bookingUpdateReq.bookingId >>= fromMaybeM (InternalError $ "Invalid booking id" <> bookingUpdateReq.bookingId.getId)
  unless (booking.riderId == personId) $ throwError AccessDenied
  ride <- B.runInReplica (QR.findActiveByRBId booking.id) >>= fromMaybeM (RideDoesNotExist $ "for bookingId " <> booking.id.getId)
  bppBookingId <- booking.bppBookingId & fromMaybeM (BookingFieldNotPresent "bppBookingId")
  becknUpdateReq <-
    ACL.buildUpdateReq
      ACL.UpdateBuildReq
        { bppBookingId,
          bppId = booking.providerId,
          bppUrl = booking.providerUrl,
          transactionId = booking.transactionId,
          merchant,
          messageId = bookingUpdateReq.id.getId,
          city = merchant.defaultCity,
          details = ACL.UAcUpgradeBuildReqDetails ACL.AcUpgradeBuildReqDetails {bppRideId = ride.bppRideId, status = ACL.CONFIRM_UPDATE}
        }
  QBUR.updateStatusById DBUR.CONFIRM bookingUpdateReq.id
  -- The driver's time to answer runs from now, as on the provider: the app counts down to this.
  whenJust bookingUpdateReq.validTill $ \previewValidTill ->
    QBUR.updateValidTillById (Just $ addUTCTime (diffUTCTime previewValidTill bookingUpdateReq.createdAt) now) bookingUpdateReq.id
  sent <- withTryCatch "acUpgradeConfirm:updateV2" . withShortRetry $ CallBPP.updateV2 booking.merchantId booking.providerUrl becknUpdateReq
  case sent of
    Right _ -> return Success
    Left err -> do
      -- The provider may never have got it: back to the fare preview, so the rider can confirm again instead of
      -- waiting for a driver who was never asked. Had it got it (only the reply was lost), it ignores a second confirm,
      -- and the driver's answer to the first is still taken: an accept is taken for a request back in preview too.
      -- An answer that came while the call was being retried shows the provider did get it: the answer stays.
      answered <- withAcUpgradeLock booking.id $ do
        current <- QBUR.findById bookingUpdateReq.id >>= fromMaybeM (InvalidRequest "Invalid booking update request id")
        let hasAnswer = isJust current.bppStatus || isJust current.errorObj
        unless hasAnswer $ do
          QBUR.updateStatusById DBUR.SOFT bookingUpdateReq.id
          QBUR.updateValidTillById bookingUpdateReq.validTill bookingUpdateReq.id
        pure hasAnswer
      if answered then return Success else throwM err

-- | An AC request the driver hasn't answered by its deadline is marked unanswered when it is read. The driver app
-- tells the provider when its prompt times out, but not when the phone is offline or the app was closed. The grace
-- leaves time for an answer already on its way, and a late accept from the provider still wins: it clears the mark.
markUnansweredAcUpgrade :: Kernel.Types.Id.Id Domain.Types.Person.Person -> DBUR.BookingUpdateRequest -> Environment.Flow DBUR.BookingUpdateRequest
markUnansweredAcUpgrade personId bookingUpdateReq = do
  now <- getCurrentTime
  if isOverdue now bookingUpdateReq
    then do
      booking <- QB.findById bookingUpdateReq.bookingId >>= fromMaybeM (InternalError $ "Invalid booking id" <> bookingUpdateReq.bookingId.getId)
      -- Only the rider who asked marks their request.
      unless (booking.riderId == personId) $ throwError AccessDenied
      -- Under the lock the accept takes, and read again: an accept saved just now wins.
      withAcUpgradeLock booking.id $ do
        current <- QBUR.findById bookingUpdateReq.id >>= fromMaybeM (InvalidRequest "Invalid booking update request id")
        if not (isOverdue now current)
          then pure current
          else do
            person <- QPerson.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
            let code = BecknEnums.AC_UNANSWERED_BY_DRIVER
            (title, body) <- Notify.editDestErrorContent True person (show code) "Your driver hasn't responded yet. Your original fare remains unchanged"
            let errorObj = DBUR.ErrorObj {errorCode = title, errorMessage = body}
            QBUR.updateErrorObjById (Just errorObj) current.id
            QBUR.updateBppStatusById (Just DBUR.DRIVER_UNANSWERED) current.id
            pure current {DBUR.errorObj = Just errorObj, DBUR.bppStatus = Just DBUR.DRIVER_UNANSWERED}
    else pure bookingUpdateReq
  where
    acAnswerGraceSeconds = 10
    isOverdue now req =
      req.changeType == Just DBUR.AC_UPGRADE
        && req.status == DBUR.CONFIRM
        && isNothing req.bppStatus
        && isNothing req.errorObj
        && maybe False (\deadline -> addUTCTime acAnswerGraceSeconds deadline < now) req.validTill

mkLocation :: QL.Location -> Common.Location
mkLocation QL.Location {..} =
  Common.Location
    { gps =
        Common.Gps
          { lat,
            lon
          },
      address =
        Common.Address
          { locality = address.area,
            area_code = address.areaCode,
            state = address.state,
            country = address.country,
            building = address.building,
            street = address.street,
            city = address.city,
            ward = address.ward,
            door = address.door
          }
    }
