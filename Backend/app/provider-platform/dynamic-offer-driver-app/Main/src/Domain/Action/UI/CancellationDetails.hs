{-# OPTIONS_GHC -Wwarn=unused-imports #-}

module Domain.Action.UI.CancellationDetails (getRideCancellationDetails) where

import qualified API.Types.UI.CancellationDetails
import Data.Char (toUpper)
import qualified Data.Text as T
import qualified Domain.Action.UI.Ride.Common as RideCommon
import qualified Domain.Types.BookingCancellationReason as DBCR
import Domain.Types.CancellationReason (CancellationReasonCode (..))
import qualified Domain.Types.Coins.CoinHistory as DCoinHistory
import qualified Domain.Types.Merchant
import qualified Domain.Types.MerchantOperatingCity
import qualified Domain.Types.Person
import qualified Domain.Types.Ride
import Domain.Types.TranslationKey (translatedTextWithFallback)
import Domain.Types.TranslationKeys (TranslationKey (..))
import qualified Domain.Types.TransporterConfig as DTC
import qualified Environment
import EulerHS.Prelude hiding (id)
import qualified Kernel.External.Types as Language
import qualified Kernel.Prelude
import qualified Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import qualified SharedLogic.CancellationSignals as CancellationSignals
import qualified Storage.CachedQueries.Translations as CQTranslations
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import qualified Storage.Queries.Booking as QBooking
import qualified Storage.Queries.BookingCancellationReason as QBCR
import qualified Storage.Queries.CancellationDuesDetails as QCDD
import qualified Storage.Queries.Coins.CoinHistory as QCoinHistory
import qualified Storage.Queries.FareParameters as QFP
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.Ride as QRide
import Tools.Error

-- | Everything the driver's "Customer cancelled" self-check screen shows for one cancelled ride.
-- Calls, compensation and "arrived" reuse the same definitions the fault verdict and ride history use,
-- so this screen never disagrees with them.
getRideCancellationDetails ::
  ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
  ) ->
  Kernel.Types.Id.Id Domain.Types.Ride.Ride ->
  Environment.Flow API.Types.UI.CancellationDetails.CancellationDetailsRes
getRideCancellationDetails (mbDriverId, _merchantId, _merchantOpCityId) rideId = do
  -- Only the driver's own, cancelled ride
  driverId <- mbDriverId & fromMaybeM (PersonNotFound "No person found")
  ride <- QRide.findById rideId >>= fromMaybeM (RideNotFound rideId.getId)
  unless (ride.driverId == driverId) $ throwError (InvalidRequest "Ride does not belong to this driver")
  unless (ride.status == Domain.Types.Ride.CANCELLED) $ throwError (InvalidRequest "Ride is not cancelled")

  person <- QPerson.findById driverId >>= fromMaybeM (PersonNotFound driverId.getId)
  booking <- QBooking.findById ride.bookingId >>= fromMaybeM (BookingDoesNotExist ride.bookingId.getId)
  mbBcr <- QBCR.findByRideId (Just rideId)
  mbTransporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = ride.merchantOperatingCityId.getId}) Nothing

  -- Same call count the fault rules use
  callAttemptCount <- CancellationSignals.getCallAttemptCount rideId

  -- Same compensation the ride history shows
  finalFareParams <- maybe (pure Nothing) QFP.findById ride.fareParametersId
  mbCancellationDuesDetails <- if isJust ride.cancellationChargesOnCancel then QCDD.findByRideId ride.id else pure Nothing
  let amounts = RideCommon.computeRideAmounts finalFareParams mbCancellationDuesDetails booking ride
      showGrossFares = fromMaybe False (mbTransporterConfig >>= (.showGrossFares))
      compensation = if showGrossFares then amounts.cancellationCompensationGross else amounts.cancellationCompensationNet

  -- Who cancelled and why: the ride's own copy first. The booking's cancellation row is shared by
  -- every ride of a reallocated booking and gets rewritten, so it is only a fallback for older rides
  -- that have no copy on the ride.
  let rideHasOwnCopy = isJust ride.cancelledBy
      cancelledBy =
        if rideHasOwnCopy
          then ride.cancelledBy >>= (readMaybe . toString)
          else (.source) <$> mbBcr
      mbReasonCodeRaw = if rideHasOwnCopy then ride.cancellationReasonCode else mbBcr >>= (.reasonCode)
      additionalInfo = if rideHasOwnCopy then ride.cancellationAdditionalInfo else mbBcr >>= (.additionalInfo)

  -- Customer's reason in the driver's language; readable English when no translation exists
  let driverLanguage = fromMaybe Language.ENGLISH person.language
      mbReasonCode = (\(CancellationReasonCode code) -> code) <$> mbReasonCodeRaw
  reasonMessage <- forM mbReasonCode $ \code ->
    translatedTextWithFallback (readableReasonCode code) <$> CQTranslations.findTextByKey (Just ride.merchantOperatingCityId) driverLanguage (Untyped_Key code)

  -- Cancel time and distance live only on the booking's row. Use them only when that row was
  -- written for this ride, not carried over from an earlier ride of a reallocated booking.
  let mbOwnBcr = mfilter (\bcr -> bcr.rideId == Just ride.id && maybe False (>= ride.createdAt) bcr.createdAt) mbBcr
      cancelledAt = mbOwnBcr >>= (.createdAt)
      waitingSeconds = mfilter (>= 0) $ (\c a -> round (diffUTCTime c a)) <$> cancelledAt <*> ride.driverArrivalTime
      distanceToPickup = mbOwnBcr >>= (.driverDistToPickup)
  -- Same "arrived" rule as the fault logic: tapped Arrived, or within the city's arrival distance
  let isDistanceArrived = fromMaybe False $ (\tc d -> d < highPrecMetersToMeters tc.arrivedPickupThreshold) <$> mbTransporterConfig <*> distanceToPickup
      isArrivedAtPickup = isJust ride.driverArrivalTime || isDistanceArrived

  coinRows <- QCoinHistory.findByDriverIdAndEntityId driverId rideId.getId
  let coins =
        map
          ( \c ->
              API.Types.UI.CancellationDetails.CancellationCoinItem
                { coins = c.coins,
                  eventFunction = show c.eventFunction,
                  createdAt = c.createdAt
                }
          )
          coinRows

  pure
    API.Types.UI.CancellationDetails.CancellationDetailsRes
      { rideId = ride.id,
        cancelledBy,
        reasonCode = mbReasonCode,
        reasonMessage,
        additionalInfo,
        acceptedAt = ride.createdAt,
        arrivedAt = ride.driverArrivalTime,
        isArrivedAtPickup,
        cancelledAt,
        waitingSeconds,
        distanceToPickup,
        callAttemptCount,
        faultVerdict = ride.cancellationFaultVerdict,
        compensation,
        penaltyAmount = ride.driverCancellationPenaltyAmount,
        penaltyWaivedReason = ride.driverCancellationPenaltyWaivedReason,
        coins
      }

-- | "CHANGE_OF_PLANS" -> "Change of plans", shown when a reason code has no translation row.
readableReasonCode :: Text -> Text
readableReasonCode code =
  case T.uncons (T.toLower (T.replace "_" " " code)) of
    Just (c, rest) -> T.cons (toUpper c) rest
    Nothing -> code
