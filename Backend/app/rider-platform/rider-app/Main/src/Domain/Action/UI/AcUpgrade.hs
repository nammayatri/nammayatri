-- | A rider on a non-AC tier asks their driver to turn the AC on, for a fee. This step saves a booking update
-- request (changeType AC_UPGRADE) and asks the provider for the fee and the fare it makes (SOFT_UPDATE). The app
-- then reads the request with GET /edit/{id}/result and sends it to the driver with POST /edit/result/{id}/confirm,
-- like an edit. The provider checks the ride, the driver and the fee; this side only checks what is its own.
module Domain.Action.UI.AcUpgrade (postRideAcUpgrade) where

import qualified API.Types.UI.AcUpgrade as API
import qualified Beckn.ACL.Update as ACL
import qualified Domain.Action.UI.Ride as DRide
import qualified Domain.Types.Booking as Fields
import qualified Domain.Types.BookingUpdateRequest as DBUR
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.Person as DP
import qualified Domain.Types.Ride as DRideT
import qualified Domain.Types.RideStatus as DRideStatus
import qualified Domain.Types.RiderConfig as Fields
import Environment
import Kernel.Prelude
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getConfig)
import qualified SharedLogic.CallBPP as CallBPP
import SharedLogic.EditLocationThrottle (decAcUpgradeAsks, isWaitingForDriver)
import qualified Storage.CachedQueries.Merchant as CQM
import Storage.ConfigPilot.Config.RiderConfig (RiderConfigDimensions (..))
import qualified Storage.Queries.Booking as QRB
import qualified Storage.Queries.BookingUpdateRequest as QBUR
import qualified Storage.Queries.JourneyLeg as QJourneyLeg
import qualified Storage.Queries.Ride as QRide
import Tools.Error

postRideAcUpgrade ::
  (Maybe (Id DP.Person), Id DM.Merchant) ->
  Id DRideT.Ride ->
  Flow API.AcUpgradeResp
postRideAcUpgrade (mbPersonId, merchantId) rideId = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  ride <- QRide.findById rideId >>= fromMaybeM (RideDoesNotExist rideId.getId)
  booking <- QRB.findById ride.bookingId >>= fromMaybeM (BookingDoesNotExist ride.bookingId.getId)
  unless (booking.riderId == personId) $ throwError (InvalidRequest "This ride is not yours")
  -- Only once the ride has started: the driver can't change after that, so the fee stays with the one who agreed to it.
  unless (ride.status == DRideStatus.INPROGRESS) $ throwError (AcUpgradeInvalidRideStatus (show ride.status))
  riderConfig <-
    getConfig (RiderConfigDimensions {merchantOperatingCityId = booking.merchantOperatingCityId.getId}) Nothing
      >>= fromMaybeM (RiderConfigNotFound booking.merchantOperatingCityId.getId)
  -- The offer comes with the ride from the provider, only where the city allows AC upgrades.
  unless (riderConfig.enableAcUpgrade == Just True && isJust ride.acUpgradeOffer) $ throwError AcUpgradeNotAvailable
  -- A journey leg's fare is the journey's: not in v1.
  mbJourneyLeg <- QJourneyLeg.findByLegSearchId (Just booking.transactionId)
  when (isJust mbJourneyLeg) $ throwError AcUpgradeNotSupportedForJourney
  now <- getCurrentTime
  requests <- QBUR.findAllByBookingId booking.id
  when (any (isWaitingForDriver now) requests) $
    throwError (InvalidRequest "A change to this ride is waiting for the driver's answer")
  -- Each ask adds a request and fare rows on both sides, confirmed or not: capped per booking, like edit previews.
  decAcUpgradeAsks booking.id
  bppBookingId <- booking.bppBookingId & fromMaybeM (BookingFieldNotPresent "bppBookingId")
  merchant <- CQM.findById merchantId >>= fromMaybeM (MerchantDoesNotExist merchantId.getId)
  bookingUpdateReq <- DRide.buildbookingUpdateRequest booking <&> \bur -> bur {DBUR.changeType = Just DBUR.AC_UPGRADE}
  QBUR.create bookingUpdateReq
  updateReq <-
    ACL.buildUpdateReq
      ACL.UpdateBuildReq
        { bppBookingId,
          bppId = booking.providerId,
          bppUrl = booking.providerUrl,
          transactionId = booking.transactionId,
          merchant,
          -- The provider finds the request by this id at confirm and in its answers.
          messageId = bookingUpdateReq.id.getId,
          city = merchant.defaultCity,
          details = ACL.UAcUpgradeBuildReqDetails ACL.AcUpgradeBuildReqDetails {bppRideId = ride.bppRideId, status = ACL.SOFT_UPDATE}
        }
  void . withShortRetry $ CallBPP.updateV2 booking.merchantId booking.providerUrl updateReq
  pure API.AcUpgradeResp {bookingUpdateRequestId = bookingUpdateReq.id}
