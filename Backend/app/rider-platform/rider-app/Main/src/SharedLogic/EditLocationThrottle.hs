module SharedLogic.EditLocationThrottle
  ( gateEditLocAttempts,
    decEditLocSoftAttempts,
    decEditLocConfirmAttempts,
    decEditPickupAttempts,
    clearBookingEditAttempts,
    decAcUpgradeAsks,
    isWaitingForDriver,
  )
where

import qualified Domain.Types.Booking as DB
import qualified Domain.Types.BookingUpdateRequest as DBUR
import qualified Kernel.Beam.Functions as B
import Kernel.Prelude
import Kernel.Storage.Esqueleto.Config (EsqDBReplicaFlow)
import Kernel.Storage.Hedis (HedisFlow)
import qualified Kernel.Storage.Hedis as Hedis
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified Storage.Queries.BookingUpdateRequest as QBUR
import qualified Storage.Queries.LocationMapping as QLM
import Tools.Error

type ThrottleFlow m r = (HedisFlow m r, EsqDBFlow m r, MonadFlow m, CacheFlow m r, EsqDBReplicaFlow m r)

editLocAttemptsKey, editPickupAttemptsKey :: Id DB.Booking -> Text
editLocAttemptsKey b = "BAP:BookingEditLocAttempts:" <> b.getId
editPickupAttemptsKey b = "BAP:BookingEditPickupAttempts:" <> b.getId

locConfirmField, locSoftField, acAskField :: Text
locConfirmField = "location:CONFIRM"
locSoftField = "location:SOFT"
acAskField = "acUpgrade:ASK"

locSoftLimit, acAskLimit, locTtl, pickupTtl :: Int
locSoftLimit = 10

-- | AC asks (fare previews) per booking, the same as edit previews: each adds a request and fare rows on both sides.
acAskLimit = 10

locTtl = 3 * 60 * 60

pickupTtl = 60 * 60

readLocField ::
  ThrottleFlow m r =>
  Id DB.Booking ->
  Text ->
  (DBUR.BookingUpdateRequest -> Bool) ->
  Int ->
  m Int
readLocField bookingId field consumedBy initialBudget = do
  mbVal <- Hedis.hGet (editLocAttemptsKey bookingId) field
  case mbVal of
    Just v -> pure v
    Nothing -> do
      burs <- B.runInReplica $ QBUR.findAllByBookingId bookingId
      -- AC requests have their own limit: they don't use up the rider's edits.
      let r = max 0 (initialBudget - length (filter (\b -> b.changeType /= Just DBUR.AC_UPGRADE && consumedBy b) burs))
      Hedis.hSetExp (editLocAttemptsKey bookingId) field r locTtl
      pure r

gateEditLocAttempts :: ThrottleFlow m r => Id DB.Booking -> Int -> m ()
gateEditLocAttempts bookingId threshold = do
  remaining <- readLocField bookingId locConfirmField (\b -> b.status == DBUR.CONFIRM) threshold
  when (remaining <= 0) $ throwError EditLocationAttemptsExhausted

decEditLocSoftAttempts :: ThrottleFlow m r => Id DB.Booking -> m ()
decEditLocSoftAttempts bookingId = do
  remaining <- readLocField bookingId locSoftField (const True) locSoftLimit
  when (remaining <= 0) $ throwError EditLocationAttemptsExhausted
  Hedis.hSetExp (editLocAttemptsKey bookingId) locSoftField (remaining - 1) locTtl

decEditLocConfirmAttempts :: ThrottleFlow m r => Id DB.Booking -> Int -> m ()
decEditLocConfirmAttempts bookingId threshold = do
  remaining <- readLocField bookingId locConfirmField (\b -> b.status == DBUR.CONFIRM) threshold
  Hedis.hSetExp (editLocAttemptsKey bookingId) locConfirmField (max 0 (remaining - 1)) locTtl

decEditPickupAttempts :: ThrottleFlow m r => Id DB.Booking -> Int -> m ()
decEditPickupAttempts bookingId threshold = do
  mbVal <- Hedis.get (editPickupAttemptsKey bookingId)
  remaining <- case mbVal of
    Just v -> pure v
    Nothing -> do
      mappings <- B.runInReplica $ QLM.findAllByEntityIdAndOrder bookingId.getId 0
      let r = max 0 (threshold - max 0 (length mappings - 1))
      Hedis.setExp (editPickupAttemptsKey bookingId) r pickupTtl
      pure r
  when (remaining <= 0) $ throwError EditLocationAttemptsExhausted
  Hedis.setExp (editPickupAttemptsKey bookingId) (remaining - 1) pickupTtl

-- | Counts an AC ask, confirmed or not, and refuses one past the limit. AC asks don't use up the rider's edits.
decAcUpgradeAsks :: ThrottleFlow m r => Id DB.Booking -> m ()
decAcUpgradeAsks bookingId = do
  mbVal <- Hedis.hGet (editLocAttemptsKey bookingId) acAskField
  remaining <- case mbVal of
    Just v -> pure v
    Nothing -> do
      burs <- B.runInReplica $ QBUR.findAllByBookingId bookingId
      pure $ max 0 (acAskLimit - length (filter (\b -> b.changeType == Just DBUR.AC_UPGRADE) burs))
  when (remaining <= 0) $ throwError AcUpgradeTooManyAsks
  Hedis.hSetExp (editLocAttemptsKey bookingId) acAskField (remaining - 1) locTtl

-- | A change to the ride (a destination, stop or AC request) that the rider confirmed and the driver can still answer.
-- Until then the rider can't ask for another one.
isWaitingForDriver :: UTCTime -> DBUR.BookingUpdateRequest -> Bool
isWaitingForDriver now request = request.status == DBUR.CONFIRM && isNothing request.bppStatus && maybe False (> now) request.validTill

clearBookingEditAttempts :: HedisFlow m env => Id DB.Booking -> m ()
clearBookingEditAttempts bookingId = do
  Hedis.del (editLocAttemptsKey bookingId)
  Hedis.del (editPickupAttemptsKey bookingId)
