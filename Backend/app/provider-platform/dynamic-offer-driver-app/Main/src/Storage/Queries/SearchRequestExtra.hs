module Storage.Queries.SearchRequestExtra where

import qualified Domain.Types.Location as DL
import qualified Domain.Types.LocationMapping as DLM
import qualified Domain.Types.RiderDetails as RD
import Domain.Types.SearchRequest as Domain
import EulerHS.Prelude (whenNothingM_)
import Kernel.Beam.Functions
import Kernel.Prelude
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified Sequelize as Se
import qualified SharedLogic.LocationMapping as SLM
import qualified Storage.Beam.SearchRequest as BeamSR
import qualified Storage.Queries.Location as QL
import qualified Storage.Queries.LocationMapping as QLM
import Storage.Queries.OrphanInstances.SearchRequest ()

createDSReq' :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => SearchRequest -> m ()
createDSReq' searchReq =
  if searchReq.isScheduled then createWithKVWithOptions Nothing True searchReq else createWithKV searchReq

create :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => SearchRequest -> m ()
create dsReq = do
  void $ whenNothingM_ (QL.findById dsReq.fromLocation.id) $ do QL.create dsReq.fromLocation
  case dsReq.toLocation of
    Just toLocation -> whenNothingM_ (QL.findById toLocation.id) $ do QL.create toLocation
    _ -> return ()
  createDSReq' dsReq

createDSReq :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => SearchRequest -> m ()
createDSReq searchRequest = do
  createStopsLocation searchRequest.stops
  mappings <-
    SLM.buildFreshLocationMappings searchRequest.id.getId DLM.SEARCH_REQUEST (Just searchRequest.providerId) (Just searchRequest.merchantOperatingCityId) $
      [searchRequest.fromLocation.id] <> map (.id) searchRequest.stops <> maybeToList ((.id) <$> searchRequest.toLocation)
  QLM.createMany mappings
  create searchRequest

createStopsLocation :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => [DL.Location] -> m ()
createStopsLocation = QL.createMany

updateAutoAssign ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r) =>
  Id SearchRequest ->
  Bool ->
  m ()
updateAutoAssign searchRequestId autoAssignedEnabled =
  updateOneWithKV
    [Se.Set BeamSR.autoAssignEnabled $ Just autoAssignedEnabled]
    [Se.Is BeamSR.id (Se.Eq $ getId searchRequestId)]

updateRiderId ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r) =>
  Id SearchRequest ->
  Id RD.RiderDetails ->
  m ()
updateRiderId searchRequestId riderId =
  updateOneWithKV
    [Se.Set BeamSR.riderId $ Just $ getId riderId]
    [Se.Is BeamSR.id (Se.Eq $ getId searchRequestId)]

updateMultipleByRequestId ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r) =>
  SearchRequest ->
  Bool ->
  m ()
updateMultipleByRequestId searchRequest isScheduled =
  let updates =
        ( [ Se.Set BeamSR.riderId $ getId <$> searchRequest.riderId,
            Se.Set BeamSR.autoAssignEnabled searchRequest.autoAssignEnabled,
            Se.Set BeamSR.isAdvanceBookingEnabled $ Just searchRequest.isAdvanceBookingEnabled,
            Se.Set BeamSR.parcelType searchRequest.parcelType,
            Se.Set BeamSR.parcelQuantity searchRequest.parcelQuantity,
            Se.Set BeamSR.disabilityTag searchRequest.disabilityTag,
            Se.Set BeamSR.preferSafetyPlus $ Just searchRequest.preferSafetyPlus,
            Se.Set BeamSR.isPetRide $ Just searchRequest.isPetRide,
            Se.Set BeamSR.numberOfPassengers searchRequest.numberOfPassengers,
            Se.Set BeamSR.numberOfCheckInBags searchRequest.numberOfCheckInBags,
            Se.Set BeamSR.numberOfCabinBags searchRequest.numberOfCabinBags
          ]
        )
      condition = [Se.Is BeamSR.id (Se.Eq searchRequest.id.getId)]
   in if isScheduled
        then updateOneWithKVWithOptions Nothing True updates condition
        else updateOneWithKV updates condition

updatePassengerLuggage ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r) =>
  Id SearchRequest ->
  Bool ->
  Maybe Int ->
  Maybe Int ->
  Maybe Int ->
  m ()
updatePassengerLuggage searchRequestId isScheduled numberOfPassengers numberOfCheckInBags numberOfCabinBags =
  let updates =
        [ Se.Set BeamSR.numberOfPassengers numberOfPassengers,
          Se.Set BeamSR.numberOfCheckInBags numberOfCheckInBags,
          Se.Set BeamSR.numberOfCabinBags numberOfCabinBags
        ]
      condition = [Se.Is BeamSR.id (Se.Eq searchRequestId.getId)]
   in if isScheduled
        then updateOneWithKVWithOptions Nothing True updates condition
        else updateOneWithKV updates condition

findSearchRequestById :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => [Id SearchRequest] -> m [SearchRequest]
findSearchRequestById srIds =
  findAllWithKV
    [ Se.And
        [Se.Is BeamSR.id $ Se.In $ getId <$> srIds]
    ]

findRecentByRiderIds :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => [Id RD.RiderDetails] -> Int -> m [SearchRequest]
findRecentByRiderIds riderIds limit =
  findAllFromKvRedis
    [Se.Is BeamSR.riderId $ Se.In (Just . getId <$> riderIds)]
    (Just $ Se.Desc BeamSR.createdAt)
    <&> take limit

-- findSearchRequestById ::
--   (MonadFlow m, EsqDBFlow m r, CacheFlow m r) =>
--   [Id SearchRequest] ->
--   m [(Maybe DL.Location, Maybe DL.Location)]
-- findSearchRequestById srIds =
--   findAllWithKVSelect
--     [ Se.And [Se.Is BeamSR.id $ Se.In $ getId <$> srIds] ]
--     (\row -> (BeamSR.fromLocationId row, BeamSR.toLocationId row))

-- | The search request of a corporate shuttle run dropped by a session reset (SharedLogic.SharedRun.Materialise.dropPlannedRuns).
deleteSharedRunSearchRequest :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id SearchRequest -> m ()
deleteSharedRunSearchRequest searchRequestId = deleteWithKV [Se.Is BeamSR.id $ Se.Eq searchRequestId.getId]
