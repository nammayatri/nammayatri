module Domain.Action.UI.EditLocation where

import API.Types.UI.EditLocation
import qualified Beckn.ACL.Update as ACL
import qualified Beckn.Types.Core.Taxi.Common.Location as Common
import qualified Domain.Action.UI.Location as DLoc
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
import Kernel.Utils.Error.Throwing
import Kernel.Utils.Servant.Client
import Lib.ConfigPilot.Interface.Types (getConfig)
import qualified SharedLogic.CallBPP as CallBPP
import qualified SharedLogic.EditLocationThrottle as EditLocationThrottle
import qualified Storage.CachedQueries.Merchant as CQM
import Storage.ConfigPilot.Config.RiderConfig (RiderConfigDimensions (..))
import qualified Storage.Queries.Booking as QB
import qualified Storage.Queries.BookingUpdateRequest as QBUR
import qualified Storage.Queries.Location as QL
import qualified Storage.Queries.LocationMapping as QLM
import qualified Storage.Queries.Ride as QR
import qualified Storage.Queries.StopInformation as QSI
import Tools.Error
import qualified Tools.Fields as Fields

getEditResult ::
  ( ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
    ) ->
    Kernel.Types.Id.Id Domain.Types.BookingUpdateRequest.BookingUpdateRequest ->
    Environment.Flow API.Types.UI.EditLocation.EditLocationResultAPIResp
  )
getEditResult (mbPersonId, merchantId) bookingUpdateReqId = do
  void $ fromMaybeM (InvalidRequest "Invalid person id") mbPersonId
  void $ CQM.findById merchantId >>= fromMaybeM (InvalidRequest "Invalid merchant id")
  bookingUpdateReq <- B.runInReplica $ QBUR.findById bookingUpdateReqId >>= fromMaybeM (InvalidRequest "Invalid booking update request id")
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
  void $ fromMaybeM (InvalidRequest "Invalid person id") mbPersonId
  merchant <- CQM.findById merchantId >>= fromMaybeM (InvalidRequest "Invalid merchant id")
  bookingUpdateReq <- B.runInReplica $ QBUR.findById bookingUpdateReqId >>= fromMaybeM (InvalidRequest "Invalid booking update request id")
  dropLocMapping <- B.runInReplica $ QLM.getLatestEndByEntityId bookingUpdateReqId.getId >>= fromMaybeM (InternalError $ "Latest drop location mapping not found for bookingUpdateRequestId: " <> bookingUpdateReqId.getId)
  destination' <- B.runInReplica $ QL.findById dropLocMapping.locationId >>= fromMaybeM (InternalError $ "Location not found for locationId: " <> dropLocMapping.locationId.getId)
  booking <- B.runInReplica $ QB.findById bookingUpdateReq.bookingId >>= fromMaybeM (InternalError $ "Invalid booking id" <> bookingUpdateReq.bookingId.getId)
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
