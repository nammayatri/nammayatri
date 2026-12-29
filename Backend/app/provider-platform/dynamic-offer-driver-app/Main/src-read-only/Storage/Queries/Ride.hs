{-# OPTIONS_GHC -Wno-dodgy-exports #-}
{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Storage.Queries.Ride (module Storage.Queries.Ride, module ReExport) where

import qualified BecknV2.OnDemand.FareBreakup.Tax
import qualified Data.Aeson
import qualified Domain.Types.CancellationReason
import qualified Domain.Types.FarePolicy
import qualified Domain.Types.Person
import qualified Domain.Types.Ride
import qualified Domain.Types.RiderDetails
import qualified Domain.Types.SubscriptionPurchase
import Kernel.Beam.Functions
import Kernel.External.Encryption
import qualified Kernel.External.Maps
import qualified Kernel.External.Maps.Types
import Kernel.Prelude
import qualified Kernel.Prelude
import qualified Kernel.Types.Common
import Kernel.Types.Error
import qualified Kernel.Types.Id
import Kernel.Utils.Common (CacheFlow, EsqDBFlow, MonadFlow, fromMaybeM, getCurrentTime)
import qualified Lib.Yudhishthira.Tools.Utils
import qualified Lib.Yudhishthira.Types
import qualified Safety.Domain.Types.Sos
import qualified Sequelize as Se
import qualified Storage.Beam.Ride as Beam
import Storage.Queries.RideExtra as ReExport
import Storage.Queries.Transformers.Ride

existsByDriverId :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Types.Id.Id Domain.Types.Person.Person -> m Bool
existsByDriverId driverId = do atLeastOneExist [Se.Is Beam.driverId $ Se.Eq (Kernel.Types.Id.getId driverId)]

findByShortId :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Types.Id.ShortId Domain.Types.Ride.Ride -> m (Maybe Domain.Types.Ride.Ride)
findByShortId shortId = do findOneWithKV [Se.Is Beam.shortId $ Se.Eq (Kernel.Types.Id.getShortId shortId)]

updateBapSettled :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Prelude.Maybe Kernel.Prelude.Bool -> Kernel.Types.Id.Id Domain.Types.Ride.Ride -> m ()
updateBapSettled bapSettled id = do _now <- getCurrentTime; updateOneWithKV [Se.Set Beam.bapSettled bapSettled, Se.Set Beam.updatedAt _now] [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

updateCancellationChargesOnCancel :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney -> Kernel.Types.Id.Id Domain.Types.Ride.Ride -> m ()
updateCancellationChargesOnCancel cancellationChargesOnCancel id = do
  _now <- getCurrentTime
  updateOneWithKV [Se.Set Beam.cancellationChargesOnCancel cancellationChargesOnCancel, Se.Set Beam.updatedAt _now] [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

updateCancellationDetails ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Kernel.Prelude.Maybe Kernel.Prelude.Text ->
  Kernel.Prelude.Maybe Domain.Types.CancellationReason.CancellationReasonCode ->
  Kernel.Prelude.Maybe Kernel.Prelude.Text ->
  Kernel.Types.Id.Id Domain.Types.Ride.Ride ->
  m ()
updateCancellationDetails cancelledBy cancellationReasonCode cancellationAdditionalInfo id = do
  _now <- getCurrentTime
  updateOneWithKV
    [ Se.Set Beam.cancelledBy cancelledBy,
      Se.Set Beam.cancellationReasonCode ((\(Domain.Types.CancellationReason.CancellationReasonCode x) -> x) <$> cancellationReasonCode),
      Se.Set Beam.cancellationAdditionalInfo cancellationAdditionalInfo,
      Se.Set Beam.updatedAt _now
    ]
    [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

updateCancellationFaultVerdict ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Kernel.Prelude.Maybe Kernel.Prelude.Text ->
  Kernel.Prelude.Maybe Kernel.Prelude.Text ->
  Kernel.Types.Id.Id Domain.Types.Ride.Ride ->
  m ()
updateCancellationFaultVerdict cancellationFaultVerdict cancellationFaultRule id = do
  _now <- getCurrentTime
  updateOneWithKV
    [ Se.Set Beam.cancellationFaultVerdict cancellationFaultVerdict,
      Se.Set Beam.cancellationFaultRule cancellationFaultRule,
      Se.Set Beam.updatedAt _now
    ]
    [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

updateCancellationFeeIfCancelledField :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney -> Kernel.Types.Id.Id Domain.Types.Ride.Ride -> m ()
updateCancellationFeeIfCancelledField cancellationFeeIfCancelled id = do
  _now <- getCurrentTime
  updateOneWithKV [Se.Set Beam.cancellationFeeIfCancelled cancellationFeeIfCancelled, Se.Set Beam.updatedAt _now] [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

updateCancellationQuoteIfCancelled ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney ->
  Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney ->
  Kernel.Prelude.Maybe Kernel.Prelude.Text ->
  Kernel.Types.Id.Id Domain.Types.Ride.Ride ->
  m ()
updateCancellationQuoteIfCancelled cancellationFeeIfCancelled cancellationFeeTaxIfCancelled cancellationConsequenceRowIdIfCancelled id = do
  _now <- getCurrentTime
  updateOneWithKV
    [ Se.Set Beam.cancellationFeeIfCancelled cancellationFeeIfCancelled,
      Se.Set Beam.cancellationFeeTaxIfCancelled cancellationFeeTaxIfCancelled,
      Se.Set Beam.cancellationConsequenceRowIdIfCancelled cancellationConsequenceRowIdIfCancelled,
      Se.Set Beam.updatedAt _now
    ]
    [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

updateCollectedFare ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney ->
  Kernel.Prelude.Maybe Kernel.Types.Common.Meters ->
  Kernel.Prelude.Maybe Kernel.Prelude.UTCTime ->
  Kernel.Types.Id.Id Domain.Types.Ride.Ride ->
  Domain.Types.Ride.RideStatus ->
  m ()
updateCollectedFare collectedFare collectedChargeableDistance collectedFareAt id status = do
  _now <- getCurrentTime
  updateOneWithKV
    [ Se.Set Beam.collectedFare collectedFare,
      Se.Set Beam.collectedChargeableDistance collectedChargeableDistance,
      Se.Set Beam.collectedFareAt collectedFareAt,
      Se.Set Beam.updatedAt _now
    ]
    [Se.And [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id), Se.Is Beam.status $ Se.Eq status]]

updateCommission :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney -> Kernel.Types.Id.Id Domain.Types.Ride.Ride -> m ()
updateCommission commission id = do _now <- getCurrentTime; updateOneWithKV [Se.Set Beam.commission commission, Se.Set Beam.updatedAt _now] [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

updateCommissionAndDiscount ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney ->
  Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney ->
  Kernel.Prelude.Maybe BecknV2.OnDemand.FareBreakup.Tax.TaxBreakup ->
  Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney ->
  Kernel.Types.Id.Id Domain.Types.Ride.Ride ->
  m ()
updateCommissionAndDiscount commission cancellationDuesCommission cancellationDuesCommissionTaxBreakup discountAmount id = do
  _now <- getCurrentTime
  updateOneWithKV
    [ Se.Set Beam.commission commission,
      Se.Set Beam.cancellationDuesCommission cancellationDuesCommission,
      Se.Set Beam.cancellationDuesCommissionTaxBreakup (toJSON <$> cancellationDuesCommissionTaxBreakup),
      Se.Set Beam.discountAmount discountAmount,
      Se.Set Beam.updatedAt _now
    ]
    [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

updateDiscountAmount :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney -> Kernel.Types.Id.Id Domain.Types.Ride.Ride -> m ()
updateDiscountAmount discountAmount id = do
  _now <- getCurrentTime
  updateOneWithKV [Se.Set Beam.discountAmount discountAmount, Se.Set Beam.updatedAt _now] [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

updateDriverCancellationPenalty ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Kernel.Prelude.Maybe Kernel.Prelude.Text ->
  Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney ->
  Kernel.Types.Id.Id Domain.Types.Ride.Ride ->
  m ()
updateDriverCancellationPenalty driverCancellationPenaltyFeeId driverCancellationPenaltyAmount id = do
  _now <- getCurrentTime
  updateOneWithKV
    [ Se.Set Beam.driverCancellationPenaltyFeeId driverCancellationPenaltyFeeId,
      Se.Set Beam.driverCancellationPenaltyAmount driverCancellationPenaltyAmount,
      Se.Set Beam.updatedAt _now
    ]
    [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

updateDriverCancellationPenaltyWaivedReasonAndAmount ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Kernel.Prelude.Maybe Kernel.Prelude.Text ->
  Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney ->
  Kernel.Types.Id.Id Domain.Types.Ride.Ride ->
  m ()
updateDriverCancellationPenaltyWaivedReasonAndAmount driverCancellationPenaltyWaivedReason driverCancellationPenaltyAmount id = do
  _now <- getCurrentTime
  updateOneWithKV
    [ Se.Set Beam.driverCancellationPenaltyWaivedReason driverCancellationPenaltyWaivedReason,
      Se.Set Beam.driverCancellationPenaltyAmount driverCancellationPenaltyAmount,
      Se.Set Beam.updatedAt _now
    ]
    [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

updateDriverGpsTurnedOff :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Prelude.Maybe Kernel.Prelude.Bool -> Kernel.Types.Id.Id Domain.Types.Ride.Ride -> m ()
updateDriverGpsTurnedOff driverGpsTurnedOff id = do
  _now <- getCurrentTime
  updateOneWithKV [Se.Set Beam.driverGpsTurnedOff driverGpsTurnedOff, Se.Set Beam.updatedAt _now] [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

updateEstimatedEndTimeRange :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Prelude.Maybe Domain.Types.Ride.EstimatedEndTimeRange -> Kernel.Types.Id.Id Domain.Types.Ride.Ride -> m ()
updateEstimatedEndTimeRange estimatedEndTimeRange id = do
  _now <- getCurrentTime
  updateOneWithKV
    [ Se.Set Beam.estimatedEndTimeRangeEnd (Kernel.Prelude.fmap Domain.Types.Ride.end estimatedEndTimeRange),
      Se.Set Beam.estimatedEndTimeRangeStart (Kernel.Prelude.fmap Domain.Types.Ride.start estimatedEndTimeRange),
      Se.Set Beam.updatedAt _now
    ]
    [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

updateFinalFarePolicyId ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.FarePolicy.FarePolicy) ->
  Kernel.Types.Id.Id Domain.Types.Ride.Ride ->
  m ()
updateFinalFarePolicyId finalFarePolicyId id = do
  _now <- getCurrentTime
  updateOneWithKV [Se.Set Beam.finalFarePolicyId (Kernel.Types.Id.getId <$> finalFarePolicyId), Se.Set Beam.updatedAt _now] [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

updateIsPickupOrDestinationEdited :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Prelude.Maybe Kernel.Prelude.Bool -> Kernel.Types.Id.Id Domain.Types.Ride.Ride -> m ()
updateIsPickupOrDestinationEdited isPickupOrDestinationEdited id = do
  _now <- getCurrentTime
  updateOneWithKV [Se.Set Beam.isPickupOrDestinationEdited isPickupOrDestinationEdited, Se.Set Beam.updatedAt _now] [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

updateNudgeRideMetadata :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Prelude.Maybe Data.Aeson.Value -> Kernel.Types.Id.Id Domain.Types.Ride.Ride -> m ()
updateNudgeRideMetadata nudgeRideMetadata id = do
  _now <- getCurrentTime
  updateOneWithKV [Se.Set Beam.nudgeRideMetadata nudgeRideMetadata, Se.Set Beam.updatedAt _now] [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

updatePaymentCharge ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney ->
  Kernel.Prelude.Maybe Kernel.Prelude.Text ->
  Kernel.Types.Id.Id Domain.Types.Ride.Ride ->
  m ()
updatePaymentCharge paymentCharge paymentChargeBearer id = do
  _now <- getCurrentTime
  updateOneWithKV [Se.Set Beam.paymentCharge paymentCharge, Se.Set Beam.paymentChargeBearer paymentChargeBearer, Se.Set Beam.updatedAt _now] [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

updatePickupJourney ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Kernel.Prelude.Maybe Domain.Types.Ride.PickupBehaviour ->
  Kernel.Prelude.Maybe Kernel.Prelude.Int ->
  Kernel.Prelude.Maybe Kernel.Prelude.Int ->
  Kernel.Types.Id.Id Domain.Types.Ride.Ride ->
  m ()
updatePickupJourney pickupBehaviour pickupFaultSeconds pickupDarkSeconds id = do
  _now <- getCurrentTime
  updateOneWithKV
    [ Se.Set Beam.pickupBehaviour pickupBehaviour,
      Se.Set Beam.pickupFaultSeconds pickupFaultSeconds,
      Se.Set Beam.pickupDarkSeconds pickupDarkSeconds,
      Se.Set Beam.updatedAt _now
    ]
    [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

updatePreviousRideTripEndPosAndTime ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Kernel.Prelude.Maybe Kernel.External.Maps.LatLong ->
  Kernel.Prelude.Maybe Kernel.Prelude.UTCTime ->
  Kernel.Types.Id.Id Domain.Types.Ride.Ride ->
  m ()
updatePreviousRideTripEndPosAndTime previousRideTripEndPos previousRideTripEndTime id = do
  _now <- getCurrentTime
  updateOneWithKV
    [ Se.Set Beam.previousRideTripEndLat (Kernel.Prelude.fmap Kernel.External.Maps.Types.lat previousRideTripEndPos),
      Se.Set Beam.previousRideTripEndLon (Kernel.Prelude.fmap Kernel.External.Maps.Types.lon previousRideTripEndPos),
      Se.Set Beam.previousRideTripEndTime previousRideTripEndTime,
      Se.Set Beam.updatedAt _now
    ]
    [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

updateReferralFlagReason :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Prelude.Maybe Domain.Types.RiderDetails.PayoutFlagReason -> Kernel.Types.Id.Id Domain.Types.Ride.Ride -> m ()
updateReferralFlagReason referralFlagReason id = do
  _now <- getCurrentTime
  updateOneWithKV [Se.Set Beam.referralFlagReason referralFlagReason, Se.Set Beam.updatedAt _now] [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

updateReturnOtp :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Prelude.Maybe Kernel.Prelude.Text -> Kernel.Types.Id.Id Domain.Types.Ride.Ride -> m ()
updateReturnOtp returnOtp id = do _now <- getCurrentTime; updateOneWithKV [Se.Set Beam.returnOtp returnOtp, Se.Set Beam.updatedAt _now] [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

updateReturnStartedAt :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> Kernel.Types.Id.Id Domain.Types.Ride.Ride -> m ()
updateReturnStartedAt returnStartedAt id = do
  _now <- getCurrentTime
  updateOneWithKV [Se.Set Beam.returnStartedAt returnStartedAt, Se.Set Beam.updatedAt _now] [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

updateRideTags :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Prelude.Maybe [Lib.Yudhishthira.Types.TagNameValue] -> Kernel.Types.Id.Id Domain.Types.Ride.Ride -> m ()
updateRideTags rideTags id = do
  _now <- getCurrentTime
  updateOneWithKV [Se.Set Beam.rideTags (Lib.Yudhishthira.Tools.Utils.tagsNameValueToTType rideTags), Se.Set Beam.updatedAt _now] [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

updateSosId :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Prelude.Maybe (Kernel.Types.Id.Id Safety.Domain.Types.Sos.Sos) -> Kernel.Types.Id.Id Domain.Types.Ride.Ride -> m ()
updateSosId sosId id = do _now <- getCurrentTime; updateOneWithKV [Se.Set Beam.sosId (Kernel.Types.Id.getId <$> sosId), Se.Set Beam.updatedAt _now] [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

updateSubscriptionPurchaseIds ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Kernel.Prelude.Maybe [Kernel.Types.Id.Id Domain.Types.SubscriptionPurchase.SubscriptionPurchase] ->
  Kernel.Types.Id.Id Domain.Types.Ride.Ride ->
  m ()
updateSubscriptionPurchaseIds subscriptionPurchaseIds id = do
  _now <- getCurrentTime
  updateOneWithKV [Se.Set Beam.subscriptionPurchaseIds ((Kernel.Types.Id.getId <$>) <$> subscriptionPurchaseIds), Se.Set Beam.updatedAt _now] [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

updateTipAmountField :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney -> Kernel.Types.Id.Id Domain.Types.Ride.Ride -> m ()
updateTipAmountField tipAmount id = do _now <- getCurrentTime; updateOneWithKV [Se.Set Beam.tipAmount tipAmount, Se.Set Beam.updatedAt _now] [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]
