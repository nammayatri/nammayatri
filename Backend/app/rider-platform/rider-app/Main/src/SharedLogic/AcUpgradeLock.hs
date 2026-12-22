module SharedLogic.AcUpgradeLock
  ( withAcUpgradeLock,
    acUpgradeChargeOnBooking,
    withoutAcUpgrade,
    dropAcUpgradeOnReallocation,
  )
where

import qualified BecknV2.OnDemand.Enums as Enums
import qualified Domain.Types.Booking as DRB
import qualified Domain.Types.FareBreakup as DFareBreakup
import qualified Domain.Types.FareBreakupInfo as Fields
import qualified Domain.Types.Ride as DRide
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified SharedLogic.FareBreakupInfo as SFareBreakupInfo
import qualified Storage.Queries.Booking as QRB
import qualified Storage.Queries.BookingExtra as QEBooking
import qualified Storage.Queries.Ride as QRide

-- | The rider's AC writes on a booking take turns: the driver's accept, the fee dropped on reallocation, and the
-- "unanswered" mark. Each re-reads what it changes inside, so one that comes second sees what the first wrote.
-- A busy lock is waited for (about two seconds), since a callback that gave up would be lost.
withAcUpgradeLock :: (Redis.HedisFlow m r, MonadFlow m) => Id DRB.Booking -> m a -> m a
withAcUpgradeLock bookingId action = go (20 :: Int)
  where
    key = "AcUpgrade:Booking:" <> bookingId.getId
    go attemptsLeft =
      Redis.whenWithLockRedisAndReturnValue key 10 action >>= \case
        Right result -> pure result
        Left _
          | attemptsLeft > 0 -> threadDelayMilliSec 100 >> go (attemptsLeft - 1)
          | otherwise -> throwError (InternalError $ "AC upgrade lock busy for booking " <> bookingId.getId)

-- | The AC fee a booking's fare carries for this ride: its AC fare line (an edit may have changed a slab fee), else
-- the one saved on the ride; nothing when the ride has no AC upgrade.
acUpgradeChargeOnBooking :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => DRB.Booking -> DRide.Ride -> m (Maybe HighPrecMoney)
acUpgradeChargeOnBooking booking ride =
  forM ride.acUpgradeCharge $ \savedCharge -> do
    mbItems <- fmap (.fareBreakups) <$> SFareBreakupInfo.getFareBreakupInfo booking.id.getId DFareBreakup.BOOKING
    let mbAcLine = find ((== show Enums.AC_UPGRADE_CHARGE) . (.description)) =<< mbItems
    pure $ maybe savedCharge (.amount) mbAcLine

-- | A copy of a booking without the AC upgrade: its fare less the fee, and not AC.
withoutAcUpgrade :: DRB.Booking -> HighPrecMoney -> DRB.Booking
withoutAcUpgrade booking charge =
  booking
    { DRB.estimatedFare = less booking.estimatedFare,
      DRB.estimatedTotalFare = less booking.estimatedTotalFare,
      DRB.isAirConditioned = Just False
    }
  where
    less price = mkPrice (Just price.currency) (price.amount - charge)

-- | The AC fee belonged to the departed driver: the BPP gives the next driver the booking without it (non-AC, the fee
-- off the fare), so the booking here drops it too. The cancelled ride keeps its fee as the record of what was agreed.
-- Returns the booking as given, without the fee if one was dropped.
dropAcUpgradeOnReallocation :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => DRB.Booking -> DRide.Ride -> m DRB.Booking
dropAcUpgradeOnReallocation booking0 ride0 = withAcUpgradeLock booking0.id $ do
  -- The latest booking and ride: an accept applied just before this one took the lock is dropped too.
  booking <- QRB.findById booking0.id <&> fromMaybe booking0
  ride <- QRide.findById ride0.id <&> fromMaybe ride0
  -- Only a booking that is still AC: a repeat of this callback finds it no longer AC, and must not take the fee off
  -- twice (the cancelled ride keeps its fee).
  mbCharge <- if booking.isAirConditioned == Just True then acUpgradeChargeOnBooking booking ride else pure Nothing
  case mbCharge of
    Nothing -> pure booking0
    Just charge -> do
      mbItems <- fmap (.fareBreakups) <$> SFareBreakupInfo.getFareBreakupInfo booking.id.getId DFareBreakup.BOOKING
      let acTitle = show Enums.AC_UPGRADE_CHARGE
          mbAcLine = find ((== acTitle) . (.description)) =<< mbItems
          dropped = withoutAcUpgrade booking charge
      QEBooking.updateAcUpgradeFare booking.id dropped.estimatedFare.amount False
      whenJust mbItems $ \items ->
        when (isJust mbAcLine) $
          SFareBreakupInfo.upsertFareBreakupInfo booking.id.getId DFareBreakup.BOOKING (filter ((/= acTitle) . (.description)) items) (Just booking.merchantId) (Just booking.merchantOperatingCityId)
      logInfo $ "AC upgrade dropped on reallocation for booking " <> booking.id.getId <> ", fee " <> show charge
      pure booking0 {DRB.estimatedFare = dropped.estimatedFare, DRB.estimatedTotalFare = dropped.estimatedTotalFare, DRB.isAirConditioned = dropped.isAirConditioned}
