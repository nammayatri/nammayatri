{-# OPTIONS_GHC -Wno-dodgy-exports #-}
{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Storage.Queries.Ride (module Storage.Queries.Ride, module ReExport) where

import qualified BecknV2.OnDemand.FareBreakup.Tax
import qualified Domain.Types.Booking
import qualified Domain.Types.RefundRequest
import qualified Domain.Types.Ride
import qualified Domain.Types.RideStatus
import Kernel.Beam.Functions
import Kernel.External.Encryption
import Kernel.Prelude
import qualified Kernel.Prelude
import qualified Kernel.Types.Common
import Kernel.Types.Error
import qualified Kernel.Types.Id
import qualified Kernel.Types.Price
import Kernel.Utils.Common (CacheFlow, EsqDBFlow, MonadFlow, fromMaybeM, getCurrentTime)
import qualified Safety.Domain.Types.Sos
import qualified Sequelize as Se
import qualified Storage.Beam.Ride as Beam
import Storage.Queries.RideExtra as ReExport

findById :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Types.Id.Id Domain.Types.Ride.Ride -> m (Maybe Domain.Types.Ride.Ride)
findById id = do findOneWithKV [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

findByRBId :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Types.Id.Id Domain.Types.Booking.Booking -> m (Maybe Domain.Types.Ride.Ride)
findByRBId bookingId = do findOneWithKV [Se.Is Beam.bookingId $ Se.Eq (Kernel.Types.Id.getId bookingId)]

findRideByRideShortId :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Types.Id.ShortId Domain.Types.Ride.Ride -> m (Maybe Domain.Types.Ride.Ride)
findRideByRideShortId shortId = do findOneWithKV [Se.Is Beam.shortId $ Se.Eq (Kernel.Types.Id.getShortId shortId)]

markPaymentStatus :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Domain.Types.Ride.PaymentStatus -> Kernel.Types.Id.Id Domain.Types.Ride.Ride -> m ()
markPaymentStatus paymentStatus id = do
  _now <- getCurrentTime
  updateOneWithKV [Se.Set Beam.paymentStatus (Kernel.Prelude.Just paymentStatus), Se.Set Beam.updatedAt _now] [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

updateAcUpgradeById ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney ->
  Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney ->
  Kernel.Types.Id.Id Domain.Types.Ride.Ride ->
  m ()
updateAcUpgradeById acUpgradeOffer acUpgradeCharge id = do
  _now <- getCurrentTime
  updateOneWithKV [Se.Set Beam.acUpgradeOffer acUpgradeOffer, Se.Set Beam.acUpgradeCharge acUpgradeCharge, Se.Set Beam.updatedAt _now] [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

updateCancellationChargesOnCancel ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney ->
  Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney ->
  Kernel.Prelude.Maybe BecknV2.OnDemand.FareBreakup.Tax.TaxBreakup ->
  Kernel.Types.Id.Id Domain.Types.Ride.Ride ->
  m ()
updateCancellationChargesOnCancel cancellationChargesOnCancel cancellationPaymentCharge cancellationPaymentChargeTaxBreakup id = do
  _now <- getCurrentTime
  updateOneWithKV
    [ Se.Set Beam.cancellationChargesOnCancel cancellationChargesOnCancel,
      Se.Set Beam.cancellationPaymentCharge cancellationPaymentCharge,
      Se.Set Beam.cancellationPaymentChargeTaxBreakup (Kernel.Prelude.toJSON <$> cancellationPaymentChargeTaxBreakup),
      Se.Set Beam.updatedAt _now
    ]
    [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

updateCancellationFeeIfCancelledField ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney ->
  Kernel.Prelude.Maybe Kernel.Prelude.Bool ->
  Kernel.Types.Id.Id Domain.Types.Ride.Ride ->
  m ()
updateCancellationFeeIfCancelledField cancellationFeeIfCancelled cancellationFeeImmediateCapture id = do
  _now <- getCurrentTime
  updateOneWithKV
    [ Se.Set Beam.cancellationFeeIfCancelled cancellationFeeIfCancelled,
      Se.Set Beam.cancellationFeeImmediateCapture cancellationFeeImmediateCapture,
      Se.Set Beam.updatedAt _now
    ]
    [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

updateCancellationFeeStatus :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Prelude.Maybe Domain.Types.Ride.CancellationFeeStatus -> Kernel.Types.Id.Id Domain.Types.Ride.Ride -> m ()
updateCancellationFeeStatus cancellationFeeStatus id = do
  _now <- getCurrentTime
  updateOneWithKV [Se.Set Beam.cancellationFeeStatus cancellationFeeStatus, Se.Set Beam.updatedAt _now] [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

updateCollectedFare ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Kernel.Prelude.Maybe Kernel.Types.Common.Price ->
  Kernel.Prelude.Maybe Kernel.Types.Common.Price ->
  Kernel.Prelude.Maybe Kernel.Prelude.UTCTime ->
  Kernel.Prelude.Maybe Kernel.Prelude.Bool ->
  Kernel.Types.Id.Id Domain.Types.Ride.Ride ->
  Domain.Types.RideStatus.RideStatus ->
  m ()
updateCollectedFare collectedFare collectedFareDiscount collectedFareAt collectedFareTollPendingConfirmation id status = do
  _now <- getCurrentTime
  updateOneWithKV
    [ Se.Set Beam.collectedFare (Kernel.Prelude.fmap Kernel.Types.Price.getPriceAmount collectedFare),
      Se.Set Beam.collectedFareDiscount (Kernel.Prelude.fmap Kernel.Types.Price.getPriceAmount collectedFareDiscount),
      Se.Set Beam.collectedFareAt collectedFareAt,
      Se.Set Beam.collectedFareTollPendingConfirmation collectedFareTollPendingConfirmation,
      Se.Set Beam.updatedAt _now
    ]
    [Se.And [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id), Se.Is Beam.status $ Se.Eq status]]

updateDestinationReachedAt :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> Kernel.Types.Id.Id Domain.Types.Ride.Ride -> m ()
updateDestinationReachedAt destinationReachedAt id = do
  _now <- getCurrentTime
  updateOneWithKV [Se.Set Beam.destinationReachedAt destinationReachedAt, Se.Set Beam.updatedAt _now] [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

updateEstimatedEndTimeRange :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Prelude.Maybe Domain.Types.Ride.EstimatedEndTimeRange -> Kernel.Types.Id.Id Domain.Types.Ride.Ride -> m ()
updateEstimatedEndTimeRange estimatedEndTimeRange id = do
  _now <- getCurrentTime
  updateOneWithKV
    [ Se.Set Beam.estimatedEndTimeRangeEnd (Kernel.Prelude.fmap Domain.Types.Ride.end estimatedEndTimeRange),
      Se.Set Beam.estimatedEndTimeRangeStart (Kernel.Prelude.fmap Domain.Types.Ride.start estimatedEndTimeRange),
      Se.Set Beam.updatedAt _now
    ]
    [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

updateFeedbackSkipped :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Prelude.Bool -> Kernel.Types.Id.Id Domain.Types.Ride.Ride -> m ()
updateFeedbackSkipped feedbackSkipped id = do
  _now <- getCurrentTime
  updateOneWithKV [Se.Set Beam.feedbackSkipped (Kernel.Prelude.Just feedbackSkipped), Se.Set Beam.updatedAt _now] [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

updatePickupEtaLogicVersion :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Prelude.Maybe Kernel.Prelude.Int -> Kernel.Types.Id.Id Domain.Types.Ride.Ride -> m ()
updatePickupEtaLogicVersion pickupEtaLogicVersion id = do
  _now <- getCurrentTime
  updateOneWithKV [Se.Set Beam.pickupEtaLogicVersion pickupEtaLogicVersion, Se.Set Beam.updatedAt _now] [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

updatePickupRouteCallCount :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Prelude.Maybe Kernel.Prelude.Int -> Kernel.Types.Id.Id Domain.Types.Ride.Ride -> m ()
updatePickupRouteCallCount pickupRouteCallCount id = do
  _now <- getCurrentTime
  updateOneWithKV [Se.Set Beam.pickupRouteCallCount pickupRouteCallCount, Se.Set Beam.updatedAt _now] [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

updatePickupSpeedInMPS :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Prelude.Maybe Kernel.Prelude.Double -> Kernel.Types.Id.Id Domain.Types.Ride.Ride -> m ()
updatePickupSpeedInMPS pickupSpeedInMPS id = do
  _now <- getCurrentTime
  updateOneWithKV [Se.Set Beam.pickupSpeedInMPS pickupSpeedInMPS, Se.Set Beam.updatedAt _now] [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

updateRefundRequestStatus :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Prelude.Maybe Domain.Types.RefundRequest.RefundRequestStatus -> Kernel.Types.Id.Id Domain.Types.Ride.Ride -> m ()
updateRefundRequestStatus refundRequestStatus id = do
  _now <- getCurrentTime
  updateOneWithKV [Se.Set Beam.refundRequestStatus refundRequestStatus, Se.Set Beam.updatedAt _now] [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

updateReturnOtp :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Prelude.Maybe Kernel.Prelude.Text -> Kernel.Types.Id.Id Domain.Types.Ride.Ride -> m ()
updateReturnOtp returnOtp id = do _now <- getCurrentTime; updateOneWithKV [Se.Set Beam.returnOtp returnOtp, Se.Set Beam.updatedAt _now] [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

updateReturnStartedAt :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> Kernel.Types.Id.Id Domain.Types.Ride.Ride -> m ()
updateReturnStartedAt returnStartedAt id = do
  _now <- getCurrentTime
  updateOneWithKV [Se.Set Beam.returnStartedAt returnStartedAt, Se.Set Beam.updatedAt _now] [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

updateSosId :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Prelude.Maybe (Kernel.Types.Id.Id Safety.Domain.Types.Sos.Sos) -> Kernel.Types.Id.Id Domain.Types.Ride.Ride -> m ()
updateSosId sosId id = do _now <- getCurrentTime; updateOneWithKV [Se.Set Beam.sosId (Kernel.Types.Id.getId <$> sosId), Se.Set Beam.updatedAt _now] [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

updateTalkedWithDriver :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Prelude.Maybe Kernel.Prelude.Bool -> Kernel.Types.Id.Id Domain.Types.Ride.Ride -> m ()
updateTalkedWithDriver talkedWithDriver id = do
  _now <- getCurrentTime
  updateOneWithKV [Se.Set Beam.talkedWithDriver talkedWithDriver, Se.Set Beam.updatedAt _now] [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

updateTipByRideId :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Prelude.Maybe Kernel.Types.Common.Price -> Kernel.Types.Id.Id Domain.Types.Ride.Ride -> m ()
updateTipByRideId tipAmount id = do
  _now <- getCurrentTime
  updateOneWithKV [Se.Set Beam.tipAmount (Kernel.Prelude.fmap Kernel.Types.Price.getPriceAmount tipAmount), Se.Set Beam.updatedAt _now] [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]
