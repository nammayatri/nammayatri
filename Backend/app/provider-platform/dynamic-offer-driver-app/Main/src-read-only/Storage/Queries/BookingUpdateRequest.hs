{-# OPTIONS_GHC -Wno-dodgy-exports #-}
{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Storage.Queries.BookingUpdateRequest (module Storage.Queries.BookingUpdateRequest, module ReExport) where

import qualified Domain.Types.Booking
import qualified Domain.Types.BookingUpdateRequest
import Kernel.Beam.Functions
import Kernel.External.Encryption
import Kernel.Prelude
import qualified Kernel.Prelude
import qualified Kernel.Types.Common
import Kernel.Types.Error
import qualified Kernel.Types.Id
import Kernel.Utils.Common (CacheFlow, EsqDBFlow, MonadFlow, fromMaybeM, getCurrentTime)
import qualified Sequelize as Se
import qualified Storage.Beam.BookingUpdateRequest as Beam
import Storage.Queries.BookingUpdateRequestExtra as ReExport

create :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Domain.Types.BookingUpdateRequest.BookingUpdateRequest -> m ()
create = createWithKV

createMany :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => [Domain.Types.BookingUpdateRequest.BookingUpdateRequest] -> m ()
createMany = traverse_ create

findAllByBookingId ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Maybe Int ->
  Maybe Int ->
  Kernel.Types.Id.Id Domain.Types.Booking.Booking ->
  m [Domain.Types.BookingUpdateRequest.BookingUpdateRequest]
findAllByBookingId limit offset bookingId = do findAllWithOptionsKV [Se.Is Beam.bookingId $ Se.Eq (Kernel.Types.Id.getId bookingId)] (Se.Asc Beam.createdAt) limit offset

findByBAPBUReqId :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Prelude.Text -> m (Maybe Domain.Types.BookingUpdateRequest.BookingUpdateRequest)
findByBAPBUReqId bapBookingUpdateRequestId = do findOneWithKV [Se.And [Se.Is Beam.bapBookingUpdateRequestId $ Se.Eq bapBookingUpdateRequestId]]

findByBookingId :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Types.Id.Id Domain.Types.Booking.Booking -> m (Maybe Domain.Types.BookingUpdateRequest.BookingUpdateRequest)
findByBookingId bookingId = do findOneWithKV [Se.And [Se.Is Beam.bookingId $ Se.Eq (Kernel.Types.Id.getId bookingId)]]

findByBookingIdAndStatus ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Kernel.Types.Id.Id Domain.Types.Booking.Booking ->
  Domain.Types.BookingUpdateRequest.BookingUpdateRequestStatus ->
  m (Maybe Domain.Types.BookingUpdateRequest.BookingUpdateRequest)
findByBookingIdAndStatus bookingId status = do findOneWithKV [Se.And [Se.Is Beam.bookingId $ Se.Eq (Kernel.Types.Id.getId bookingId), Se.Is Beam.status $ Se.Eq status]]

findById :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Types.Id.Id Domain.Types.BookingUpdateRequest.BookingUpdateRequest -> m (Maybe Domain.Types.BookingUpdateRequest.BookingUpdateRequest)
findById id = do findOneWithKV [Se.And [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]]

updateMultipleById ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMeters ->
  Kernel.Types.Common.HighPrecMoney ->
  Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMeters ->
  Kernel.Prelude.Maybe Kernel.Prelude.Double ->
  Kernel.Prelude.Maybe Kernel.Prelude.Double ->
  Kernel.Types.Id.Id Domain.Types.BookingUpdateRequest.BookingUpdateRequest ->
  m ()
updateMultipleById travelledDistance estimatedFare totalDistance currentPointLat currentPointLon id = do
  _now <- getCurrentTime
  updateOneWithKV
    [ Se.Set Beam.travelledDistance travelledDistance,
      Se.Set Beam.estimatedFare estimatedFare,
      Se.Set Beam.totalDistance totalDistance,
      Se.Set Beam.currentPointLat currentPointLat,
      Se.Set Beam.currentPointLon currentPointLon,
      Se.Set Beam.updatedAt _now
    ]
    [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

updateStatusByBAPBookingUpdateRequestId :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Domain.Types.BookingUpdateRequest.BookingUpdateRequestStatus -> Kernel.Prelude.Text -> m ()
updateStatusByBAPBookingUpdateRequestId status bapBookingUpdateRequestId = do
  _now <- getCurrentTime
  updateOneWithKV [Se.Set Beam.status status, Se.Set Beam.updatedAt _now] [Se.Is Beam.bapBookingUpdateRequestId $ Se.Eq bapBookingUpdateRequestId]

updateStatusById ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Domain.Types.BookingUpdateRequest.BookingUpdateRequestStatus ->
  Kernel.Types.Id.Id Domain.Types.BookingUpdateRequest.BookingUpdateRequest ->
  m ()
updateStatusById status id = do _now <- getCurrentTime; updateOneWithKV [Se.Set Beam.status status, Se.Set Beam.updatedAt _now] [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

updateTravelledDistanceById ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMeters ->
  Kernel.Types.Id.Id Domain.Types.BookingUpdateRequest.BookingUpdateRequest ->
  m ()
updateTravelledDistanceById travelledDistance id = do
  _now <- getCurrentTime
  updateOneWithKV [Se.Set Beam.travelledDistance travelledDistance, Se.Set Beam.updatedAt _now] [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

findByPrimaryKey ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Kernel.Types.Id.Id Domain.Types.BookingUpdateRequest.BookingUpdateRequest ->
  m (Maybe Domain.Types.BookingUpdateRequest.BookingUpdateRequest)
findByPrimaryKey id = do findOneWithKV [Se.And [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]]

updateByPrimaryKey :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Domain.Types.BookingUpdateRequest.BookingUpdateRequest -> m ()
updateByPrimaryKey (Domain.Types.BookingUpdateRequest.BookingUpdateRequest {..}) = do
  _now <- getCurrentTime
  updateWithKV
    [ Se.Set Beam.bapBookingUpdateRequestId bapBookingUpdateRequestId,
      Se.Set Beam.bookingId (Kernel.Types.Id.getId bookingId),
      Se.Set Beam.changeType changeType,
      Se.Set Beam.currentPointLat currentPointLat,
      Se.Set Beam.currentPointLon currentPointLon,
      Se.Set Beam.discountAmount discountAmount,
      Se.Set Beam.distanceUnit (Kernel.Prelude.Just distanceUnit),
      Se.Set Beam.estimatedDistance estimatedDistance,
      Se.Set Beam.estimatedDuration estimatedDuration,
      Se.Set Beam.estimatedFare estimatedFare,
      Se.Set Beam.estimatedStaticDuration estimatedStaticDuration,
      Se.Set Beam.fareParamsId (Kernel.Types.Id.getId fareParamsId),
      Se.Set Beam.farePolicyId (Kernel.Types.Id.getId farePolicyId),
      Se.Set Beam.getRouteReq getRouteReq,
      Se.Set Beam.maxEstimatedDistance maxEstimatedDistance,
      Se.Set Beam.merchantId (Kernel.Types.Id.getId merchantId),
      Se.Set Beam.merchantOperatingCityId (Kernel.Types.Id.getId merchantOperatingCityId),
      Se.Set Beam.oldEstimatedDistance oldEstimatedDistance,
      Se.Set Beam.oldEstimatedFare oldEstimatedFare,
      Se.Set Beam.oldFareParamsId (Kernel.Types.Id.getId oldFareParamsId),
      Se.Set Beam.oldMaxEstimatedDistance oldMaxEstimatedDistance,
      Se.Set Beam.routeInfoResp routeInfoResp,
      Se.Set Beam.snapToRoadFailed snapToRoadFailed,
      Se.Set Beam.status status,
      Se.Set Beam.totalDistance totalDistance,
      Se.Set Beam.travelledDistance travelledDistance,
      Se.Set Beam.updatedAt _now,
      Se.Set Beam.validTill validTill
    ]
    [Se.And [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]]
