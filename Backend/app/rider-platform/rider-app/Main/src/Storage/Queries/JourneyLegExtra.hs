module Storage.Queries.JourneyLegExtra where

import qualified BecknV2.FRFS.Enums
import Control.Monad.Extra (mapMaybeM)
import qualified Domain.Types.Booking as DRB
import qualified Domain.Types.Journey as Journey
import qualified Domain.Types.JourneyLeg as JL
import qualified Domain.Types.JourneyLegMapping as DJLM
import qualified Domain.Types.SearchRequest as DSR
import Kernel.Beam.Functions
import Kernel.Prelude
import qualified Kernel.Types.Common as Common
import Kernel.Types.Error
import qualified Kernel.Types.Id
import Kernel.Utils.Common (CacheFlow, EsqDBFlow, MonadFlow, fromMaybeM, getCurrentTime)
import qualified Sequelize as Se
import qualified Storage.Beam.JourneyLeg as Beam
import qualified Storage.Queries.JourneyLegMapping as QJourneyLegMapping
import Storage.Queries.OrphanInstances.JourneyLeg ()
import qualified Storage.Queries.RouteDetails as RD

-- Extra code goes here --

-- | Targeted update of the (assigned) boarded bus number and its tag number on a journey leg. Used to
-- reflect an operator swapping the bus on a waybill onto the customer's ticket (fleetNo + busTagNumber).
-- Scoped to these columns so it does not clobber concurrent writes the way a whole-row updateByPrimaryKey
-- would.
updateFinalBoardedBusById :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Prelude.Maybe Kernel.Prelude.Text -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Kernel.Prelude.Maybe BecknV2.FRFS.Enums.BusVehicleVariant -> Kernel.Types.Id.Id JL.JourneyLeg -> m ()
updateFinalBoardedBusById finalBoardedBusNumber busTagNumber busVehicleVariant id = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set Beam.finalBoardedBusNumber finalBoardedBusNumber,
      Se.Set Beam.busTagNumber busTagNumber,
      Se.Set Beam.busVehicleVariant busVehicleVariant,
      Se.Set Beam.updatedAt now
    ]
    [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

-- | Batch variant of 'findByLegSearchId': fetch all legs for a set of leg-search ids in one indexed
-- lookup (legId is a secondary key), so callers looping over many bookings avoid an N+1 of per-booking
-- reads.
findAllByLegSearchIds :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => [Kernel.Prelude.Text] -> m [JL.JourneyLeg]
findAllByLegSearchIds legSearchIds = findAllWithKV [Se.Is Beam.legId $ Se.In (map Just legSearchIds)]

create' :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => (JL.JourneyLeg -> m ())
create' = createWithKV

create :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => (JL.JourneyLeg -> m ())
create journeyLeg = do
  forM_ (JL.routeDetails journeyLeg) $ \routeDetail -> do
    RD.create routeDetail
  create' journeyLeg
  journeyLegMapping <- mkJourneyLegMapping
  QJourneyLegMapping.create journeyLegMapping
  where
    mkJourneyLegMapping = do
      journeyLegMappingId <- Common.generateGUID
      return $
        DJLM.JourneyLegMapping
          { id = journeyLegMappingId,
            journeyLegId = journeyLeg.id,
            journeyId = journeyLeg.journeyId,
            sequenceNumber = journeyLeg.sequenceNumber,
            isDeleted = fromMaybe False journeyLeg.isDeleted,
            merchantId = journeyLeg.merchantId,
            merchantOperatingCityId = journeyLeg.merchantOperatingCityId,
            createdAt = journeyLeg.createdAt,
            updatedAt = journeyLeg.updatedAt
          }

-- | Whether a ride search can have a journey leg. A leg is linked only to a search made for a journey, and that search
-- always sets these fields. Rows older than the fields have isMultimodalSearch = Nothing, so they count as "can have".
canHaveJourneyLeg :: Maybe Bool -> Maybe Text -> Bool
canHaveJourneyLeg isMultimodalSearch multimodalSearchRequestId = isMultimodalSearch /= Just False || isJust multimodalSearchRequestId

-- | Journey leg of a ride search. No query for a normal ride: it has no leg, so Redis never has one and the lookup
-- would always reach Postgres.
findByRideSearchRequest :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => DSR.SearchRequest -> m (Maybe JL.JourneyLeg)
findByRideSearchRequest searchRequest
  | canHaveJourneyLeg searchRequest.isMultimodalSearch searchRequest.multimodalSearchRequestId = findOneWithKV [Se.Is Beam.legId $ Se.Eq (Just searchRequest.id.getId)]
  | otherwise = pure Nothing

-- | Same as 'findByRideSearchRequest', for a ride booking: it copies the fields from its search.
findByRideBooking :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => DRB.Booking -> m (Maybe JL.JourneyLeg)
findByRideBooking booking
  | canHaveJourneyLeg booking.isMultimodalSearch booking.multimodalSearchRequestId = findOneWithKV [Se.Is Beam.legId $ Se.Eq (Just booking.transactionId)]
  | otherwise = pure Nothing

findByGroupCode :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => (Kernel.Prelude.Maybe Kernel.Prelude.Text -> m [JL.JourneyLeg])
findByGroupCode groupCode = do
  if isNothing groupCode
    then return []
    else findAllWithKV [Se.Is Beam.groupCode $ Se.Eq groupCode]

-- TODO :: Remove Nothing, Post Release and Adoption
getJourneyLegs :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Types.Id.Id Journey.Journey -> m [JL.JourneyLeg]
getJourneyLegs journeyId = do
  journeyLegMappings <- QJourneyLegMapping.findAllLegsMappingByJourneyId Nothing Nothing journeyId False
  if not (null journeyLegMappings)
    then do
      mapMaybeM
        ( \journeyLegMapping -> do
            findOneWithKV [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId journeyLegMapping.journeyLegId)]
              >>= \case
                Just leg -> return $ Just leg
                Nothing -> return Nothing
        )
        journeyLegMappings
    else do
      findAllWithOptionsKV
        [ Se.And
            [ Se.Is Beam.journeyId $ Se.Eq (Just $ Kernel.Types.Id.getId journeyId),
              Se.Or
                [Se.Is Beam.isDeleted $ Se.Eq (Just False), Se.Is Beam.isDeleted $ Se.Eq Nothing]
            ]
        ]
        (Se.Asc Beam.sequenceNumber)
        Nothing
        Nothing

getJourneyLeg ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Kernel.Types.Id.Id Journey.Journey ->
  Kernel.Prelude.Int ->
  m JL.JourneyLeg
getJourneyLeg journeyId sequenceNumber = do
  findByJourneyIdAndSequenceNumber journeyId sequenceNumber >>= fromMaybeM (InvalidRequest $ "Journey Leg not found with journeyId: " <> show journeyId <> " and sequenceNumber: " <> show sequenceNumber)

findByJourneyIdAndSequenceNumber ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  (Kernel.Types.Id.Id Journey.Journey -> Kernel.Prelude.Int -> m (Maybe JL.JourneyLeg))
findByJourneyIdAndSequenceNumber journeyId sequenceNumber = do
  mbJourneyLegMapping <- QJourneyLegMapping.findByJourneyIdAndSequenceNumber journeyId sequenceNumber False
  case mbJourneyLegMapping of
    Just journeyLegMapping -> findOneWithKV [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId journeyLegMapping.journeyLegId)]
    Nothing ->
      findOneWithKV
        [ Se.And
            [ Se.Is Beam.journeyId $ Se.Eq (Just $ Kernel.Types.Id.getId journeyId),
              Se.Is Beam.sequenceNumber $ Se.Eq (Just sequenceNumber),
              Se.Or
                [Se.Is Beam.isDeleted $ Se.Eq (Just False), Se.Is Beam.isDeleted $ Se.Eq Nothing]
            ]
        ]
