module Storage.Queries.BookingPaymentExtra where

import qualified Domain.Types.Booking as DRB
import qualified Domain.Types.BookingPayment as DBP
import qualified Domain.Types.Extra.RiderCharge as RC
import qualified Domain.Types.Ride as DRide
import Kernel.Beam.Functions
import Kernel.Prelude
import Kernel.Types.Id
import Kernel.Utils.Common (CacheFlow, EsqDBFlow, MonadFlow)
import qualified Sequelize as Se
import qualified Storage.Beam.BookingPayment as Beam
import Storage.Queries.OrphanInstances.BookingPayment ()

-- | The Charge of a booking for a purpose. A legacy deposit booking may carry several attempt rows;
--   the newest is the Charge.
findByBookingIdAndPurpose :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Id DRB.Booking -> RC.ChargePurpose -> m (Maybe DBP.BookingPayment)
findByBookingIdAndPurpose (Id bookingId) purpose =
  findAllWithOptionsKV [Se.And [Se.Is Beam.bookingId $ Se.Eq bookingId, Se.Is Beam.purpose $ Se.Eq purpose]] (Se.Desc Beam.createdAt) (Just 1) Nothing <&> listToMaybe

findByRideIdAndPurpose :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Id DRide.Ride -> RC.ChargePurpose -> m (Maybe DBP.BookingPayment)
findByRideIdAndPurpose (Id rideId) purpose =
  findAllWithOptionsKV [Se.And [Se.Is Beam.rideId $ Se.Eq (Just rideId), Se.Is Beam.purpose $ Se.Eq purpose]] (Se.Desc Beam.createdAt) (Just 1) Nothing <&> listToMaybe

findAllByBookingId :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Id DRB.Booking -> m [DBP.BookingPayment]
findAllByBookingId (Id bookingId) =
  findAllWithOptionsKV [Se.Is Beam.bookingId $ Se.Eq bookingId] (Se.Desc Beam.createdAt) Nothing Nothing

-- | Every row of a booking for a purpose, newest first (a legacy deposit booking has one per attempt).
findAllByBookingIdAndPurpose :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Id DRB.Booking -> RC.ChargePurpose -> m [DBP.BookingPayment]
findAllByBookingIdAndPurpose (Id bookingId) purpose =
  findAllWithOptionsKV [Se.And [Se.Is Beam.bookingId $ Se.Eq bookingId, Se.Is Beam.purpose $ Se.Eq purpose]] (Se.Desc Beam.createdAt) Nothing Nothing
