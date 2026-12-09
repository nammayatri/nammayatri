{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Domain.Action.Beckn.OnCancel
  ( onCancel,
    validateRequest,
    onSoftCancel,
    OnCancelReq (..),
    ValidatedOnCancelReq (..),
    SoftCancelQuote (..),
    getSoftCancelQuote,
  )
where

import qualified BecknV2.OnDemand.Enums as Enums
import qualified BecknV2.OnDemand.Settlement as Settlement
import qualified Data.Text as T
import qualified Domain.Action.Beckn.Common as Common
import qualified Domain.Action.UI.Payment as DPaymentAction
import qualified Domain.SharedLogic.Cancel as SharedCancel
import qualified Domain.Types.Booking as SRB
import qualified Domain.Types.BookingCancellationReason as SBCR
import qualified Domain.Types.BookingStatus as SRB
import qualified Domain.Types.FareBreakup as DFareBreakup
import qualified Domain.Types.Ride as SRide
import qualified Domain.Types.RideStatus as SRide
import qualified Domain.Types.RiderConfig as DRC
import Environment
import Environment ()
import Kernel.Beam.Functions
import Kernel.Prelude
import Kernel.Storage.Esqueleto.Config (EsqDBReplicaFlow)
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getConfig)
import qualified SharedLogic.BookingDeposit as BookingDeposit
import qualified SharedLogic.EditLocationThrottle as EditLocationThrottle
import qualified SharedLogic.FareBreakupInfo as SFareBreakupInfo
import qualified SharedLogic.SharedRoute.Seats as Seats
import Storage.ConfigPilot.Config.RiderConfig (RiderConfigDimensions (..))
import qualified Storage.Queries.Booking as QRB
import qualified Storage.Queries.Ride as QRide
import Tools.Error
import qualified Tools.Notifications as Notify

data OnCancelReq = BookingCancelledReq
  { bppBookingId :: Id SRB.BPPBooking,
    cancellationSource :: Maybe Text,
    cancellationFee :: Maybe PriceAPIEntity,
    cancellationFeeTax :: Maybe PriceAPIEntity,
    cancellationFeeTotal :: Maybe PriceAPIEntity,
    cancellationReasonCode :: Maybe Text,
    fareBreakups :: [Common.DFareBreakup],
    -- BPP consequence-matrix handoff (on_cancel order tags); Nothing on old BPPs
    collectionMode :: Maybe Text,
    customerCancellationNotificationKey :: Maybe Text,
    cancellationFaultParty :: Maybe Text,
    cancellationSettlement :: Settlement.SettlementTags
  }

data ValidatedOnCancelReq = ValidatedBookingCancelledReq
  { bppBookingId :: Id SRB.BPPBooking,
    cancellationSource :: Maybe Text,
    booking :: SRB.Booking,
    cancellationFee :: Maybe PriceAPIEntity,
    cancellationFeeTax :: Maybe PriceAPIEntity,
    cancellationFeeTotal :: Maybe PriceAPIEntity,
    mbRide :: Maybe SRide.Ride,
    cancellationReasonCode :: Maybe Text,
    fareBreakups :: [Common.DFareBreakup],
    collectionMode :: Maybe Text,
    customerCancellationNotificationKey :: Maybe Text,
    cancellationFaultParty :: Maybe Text,
    cancellationSettlement :: Settlement.SettlementTags
  }

onCancel :: ValidatedOnCancelReq -> Flow ()
onCancel ValidatedBookingCancelledReq {..} = do
  let cancellationSource_ :: Maybe Enums.CancellationSource = readMaybe . T.unpack =<< cancellationSource
  logTagInfo ("BookingId-" <> getId booking.id) ""
  whenJust cancellationSource $ \source -> logTagInfo ("Cancellation source " <> source) ""
  let castedCancellationSource =
        if isJust booking.supersededByBookingId
          then SBCR.ByAllocator
          else castCancellatonSource cancellationSource_
      -- A superseded booking is cast to ByAllocator above, so its old ride's verdict never blames the rider.
      mbFaultParty :: Maybe SBCR.FaultParty = guard (castedCancellationSource == SBCR.ByDriver) *> cancellationFaultParty >>= readMaybe . T.unpack
  riderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = booking.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (RiderConfigDoesNotExist booking.merchantOperatingCityId.getId)
  let immediateCharge = isJust cancellationFee && resolveImmediateCapture riderConfig collectionMode castedCancellationSource
  whenJust booking.bookingDepositAmount $ \_ ->
    void . withTryCatch "onCancel:reconcileDeposit" $ DPaymentAction.reconcileDepositPayment True booking
  abandonedPayScreen <- BookingDeposit.isUnpaidDepositAbandon booking castedCancellationSource
  -- a shared-route run: the run's cancel is every seat's (the one validated here, then the others)
  when (Seats.isSeat booking) $ do
    otherSeats <- filter ((/= booking.id) . (.id)) <$> Seats.activeSeats bppBookingId
    forM_ otherSeats $ \seat -> Seats.safely "run cancelled" $ do
      mbSeatRide <- QRide.findActiveByRBId seat.id
      Common.cancellationTransaction seat mbSeatRide castedCancellationSource mbFaultParty cancellationReasonCode Nothing Nothing Nothing False False (Settlement.settlementFromTags Nothing)
  Common.cancellationTransaction booking mbRide castedCancellationSource mbFaultParty cancellationReasonCode cancellationFee cancellationFeeTax cancellationFeeTotal immediateCharge (resolveBapCollectsFee riderConfig collectionMode) cancellationSettlement
  -- rider push for the cancellation consequence, keyed by the matrix row's notification key
  unless abandonedPayScreen $
    whenJust customerCancellationNotificationKey $ \pnKey ->
      fork "cancellationConsequencePN" $ Notify.notifyCancellationConsequence booking.riderId booking.id.getId pnKey
  whenJust mbRide $ \ride -> do
    fareBreakupEntries <- traverse (Common.buildFareBreakupV2 ride.id.getId DFareBreakup.RIDE) fareBreakups
    SFareBreakupInfo.setFareBreakupInfoFromFareBreakups (Just booking.merchantId) (Just booking.merchantOperatingCityId) fareBreakupEntries
  SharedCancel.releaseCancellationLock booking.transactionId
  EditLocationThrottle.clearBookingEditAttempts booking.id
  where
    castCancellatonSource = \case
      Just Enums.CONSUMER -> SBCR.ByUser
      _ -> SBCR.ByDriver

-- | The fee from one soft cancel, keyed by its Beckn message id, so the soft-cancel API that sent the
-- request can return it.
data SoftCancelQuote = SoftCancelQuote
  { cancellationFee :: Maybe PriceAPIEntity,
    cancellationFeeImmediateCapture :: Maybe Bool
  }
  deriving (Generic, Show, ToJSON, FromJSON)

softCancelQuoteKey :: Text -> Text
softCancelQuoteKey messageId = "SoftCancelQuote:" <> messageId

getSoftCancelQuote :: CacheFlow m r => Text -> m (Maybe SoftCancelQuote)
getSoftCancelQuote = Redis.safeGet . softCancelQuoteKey

onSoftCancel :: Text -> ValidatedOnCancelReq -> Flow ()
onSoftCancel messageId ValidatedBookingCancelledReq {..} = do
  mbImmediateCapture <- forM cancellationFee $ \_ -> do
    riderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = booking.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (RiderConfigDoesNotExist booking.merchantOperatingCityId.getId)
    -- Soft cancel is always rider-initiated; tells the UI whether the fee would be captured now or carried to the next ride
    pure $ resolveImmediateCapture riderConfig collectionMode SBCR.ByUser
  let feeTotal = cancellationFee *> cancellationFeeTotal
  -- always overwrite, so a no-fee quote clears an earlier one
  whenJust mbRide $ \ride ->
    QRide.updateCancellationFeeIfCancelledField ((.amount) <$> feeTotal) mbImmediateCapture ride.id
  Redis.setExp (softCancelQuoteKey messageId) (SoftCancelQuote feeTotal mbImmediateCapture) 60

-- | Immediate-capture is configured separately for rider- vs driver-initiated cancellations.
-- When true we capture the fee now; when false the fee becomes a pending due.
-- Defaults to true to preserve prior behaviour (rider-cancel always immediate, driver no-show immediate).
resolveImmediateCapture :: DRC.RiderConfig -> Maybe Text -> SBCR.CancellationSource -> Bool
resolveImmediateCapture riderConfig collectionMode cancellationSource =
  case collectionMode of
    -- The BPP's consequence matrix decided the collection mode (carried on the
    -- on_cancel order tags) — it is authoritative when present.
    Just "ImmediateCapture" -> True
    Just "NextRideDues" -> False
    Just "PayBeforeNextRide" -> False
    -- Old BPP (no mode on the wire): legacy rider-config flags decide.
    _ -> case cancellationSource of
      SBCR.ByUser -> fromMaybe True riderConfig.immediateCaptureRiderCancellationFee
      _ -> fromMaybe True riderConfig.immediateCaptureDriverCancellationFee

resolveBapCollectsFee :: DRC.RiderConfig -> Maybe Text -> Bool
resolveBapCollectsFee riderConfig collectionMode = case collectionMode of
  Just "ImmediateCapture" -> True
  Just "PayBeforeNextRide" -> True
  Just "NextRideDues" -> False
  _ -> riderConfig.settleCancellationFeeBeforeNextRide == Just True

validateRequest ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    EsqDBReplicaFlow m r,
    HasHttpClientOptions r c,
    HasLongDurationRetryCfg r c,
    HasField "minTripDistanceForReferralCfg" r (Maybe Distance)
  ) =>
  OnCancelReq ->
  m ValidatedOnCancelReq
validateRequest BookingCancelledReq {..} = do
  booking <- runInReplica $ QRB.findByBPPBookingId bppBookingId >>= fromMaybeM (BookingDoesNotExist $ "BppBookingId: " <> bppBookingId.getId)
  mbRide <- QRide.findActiveByRBId booking.id
  let isRideCancellable = maybe False (\ride -> ride.status `notElem` [SRide.INPROGRESS, SRide.CANCELLED]) mbRide
      bookingAlreadyCancelled = booking.status == SRB.CANCELLED
  unless (isBookingCancellable booking || (isRideCancellable && bookingAlreadyCancelled)) $
    throwError (BookingInvalidStatus (show booking.status))
  return $ ValidatedBookingCancelledReq {cancellationReasonCode = cancellationReasonCode, ..}
  where
    isBookingCancellable booking =
      booking.status `elem` [SRB.NEW, SRB.CONFIRMED, SRB.AWAITING_REASSIGNMENT, SRB.TRIP_ASSIGNED]
