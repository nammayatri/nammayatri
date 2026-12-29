-- | The parts of a search request shown to a driver. Storage.Clickhouse.SearchRequest reads whole
-- rows for Zone Live, and toll_names is missing on BT, so it can't hold these fields.
module Storage.Clickhouse.SearchRequestDetails
  ( SearchRequestDetails (..),
    findSearchRequestsByIds,
    findTripCategoriesBySearchTryIds,
  )
where

import qualified Domain.Types.Location as DL
import qualified Domain.Types.SearchRequest as DSR
import qualified Domain.Types.SearchTry as DST
import Kernel.Prelude
import Kernel.Storage.ClickhouseV2 as CH
import qualified Kernel.Storage.ClickhouseV2.UtilsTH as TH
import Kernel.Types.Id
import qualified Storage.Clickhouse.SearchRequestForDriver as CHSRFD

data SearchRequestT f = SearchRequestT
  { id :: C f (Id DSR.SearchRequest),
    fromLocationId :: C f (Maybe (Id DL.Location)),
    toLocationId :: C f (Maybe (Id DL.Location)),
    tollCharges :: C f (Maybe Double),
    -- a JSON array; missing on BT
    tollNames :: C f (Maybe Text),
    tripCategory :: C f (Maybe Text),
    roundTrip :: C f (Maybe Text),
    returnTime :: C f (Maybe UTCTime),
    isScheduled :: C f (Maybe Text),
    specialLocationTag :: C f (Maybe Text),
    -- when the row was written to ClickHouse: the latest copy of a request wins
    writtenAt :: C f CH.DateTime,
    createdAt :: C f UTCTime
  }
  deriving (Generic)

searchRequestTTable :: SearchRequestT (FieldModification SearchRequestT)
searchRequestTTable =
  SearchRequestT
    { id = "id",
      fromLocationId = "from_location_id",
      toLocationId = "to_location_id",
      tollCharges = "toll_charges",
      tollNames = fromString $ CHSRFD.optionalValue "toll_names",
      tripCategory = "trip_category",
      roundTrip = "round_trip",
      returnTime = "return_time",
      isScheduled = "is_scheduled",
      specialLocationTag = "special_location_tag",
      writtenAt = "date",
      createdAt = "created_at"
    }

$(TH.mkClickhouseInstances ''SearchRequestT 'NO_SELECT_MODIFIER)

data SearchRequestDetails = SearchRequestDetails
  { fromLocationId :: Maybe (Id DL.Location),
    toLocationId :: Maybe (Id DL.Location),
    tollCharges :: Maybe Double,
    tollNames :: Maybe Text,
    tripCategory :: Maybe Text,
    roundTrip :: Maybe Text,
    returnTime :: Maybe UTCTime,
    isScheduled :: Maybe Text,
    specialLocationTag :: Maybe Text
  }

-- | These search requests, created since `since`, which only prunes old partitions.
findSearchRequestsByIds ::
  CH.HasClickhouseEnv CH.APP_SERVICE_CLICKHOUSE m =>
  UTCTime ->
  [Id DSR.SearchRequest] ->
  m (Either Text [(Id DSR.SearchRequest, SearchRequestDetails)])
findSearchRequestsByIds _ [] = pure $ Right []
findSearchRequestsByIds since ids =
  fmap (map toDetails)
    <$> CH.findAllEither
      ( CH.select_
          ( \searchRequest ->
              CH.groupBy searchRequest.id $
                (,CH.argMax searchRequest.fromLocationId searchRequest.writtenAt,CH.argMax searchRequest.toLocationId searchRequest.writtenAt,CH.argMax searchRequest.tollCharges searchRequest.writtenAt,CH.argMax searchRequest.tollNames searchRequest.writtenAt,CH.argMax searchRequest.tripCategory searchRequest.writtenAt,CH.argMax searchRequest.roundTrip searchRequest.writtenAt,CH.argMax searchRequest.returnTime searchRequest.writtenAt,CH.argMax searchRequest.isScheduled searchRequest.writtenAt,CH.argMax searchRequest.specialLocationTag searchRequest.writtenAt)
          )
          $ CH.filter_
            (\searchRequest -> searchRequest.id `CH.in_` ids CH.&&. searchRequest.createdAt >=. since)
            (CH.all_ @CH.APP_SERVICE_CLICKHOUSE searchRequestTTable)
      )
  where
    toDetails (searchRequestId, fromLocationId, toLocationId, tollCharges, tollNames, tripCategory, roundTrip, returnTime, isScheduled, specialLocationTag) =
      (searchRequestId, SearchRequestDetails {..})

data SearchTryT f = SearchTryT
  { id :: C f (Id DST.SearchTry),
    tripCategory :: C f (Maybe Text),
    writtenAt :: C f CH.DateTime,
    createdAt :: C f UTCTime
  }
  deriving (Generic)

searchTryTTable :: SearchTryT (FieldModification SearchTryT)
searchTryTTable =
  SearchTryT
    { id = "id",
      tripCategory = "trip_category",
      writtenAt = "date",
      createdAt = "created_at"
    }

$(TH.mkClickhouseInstances ''SearchTryT 'NO_SELECT_MODIFIER)

-- | The trip category of these search tries, created since `since`, which only prunes old partitions.
-- A search request often has none: the try has the category of the offer the driver was sent.
findTripCategoriesBySearchTryIds ::
  CH.HasClickhouseEnv CH.APP_SERVICE_CLICKHOUSE m =>
  UTCTime ->
  [Id DST.SearchTry] ->
  m (Either Text [(Id DST.SearchTry, Maybe Text)])
findTripCategoriesBySearchTryIds _ [] = pure $ Right []
findTripCategoriesBySearchTryIds since ids =
  CH.findAllEither $
    CH.select_
      ( \searchTry ->
          CH.groupBy searchTry.id (,CH.argMax searchTry.tripCategory searchTry.writtenAt)
      )
      $ CH.filter_
        (\searchTry -> searchTry.id `CH.in_` ids CH.&&. searchTry.createdAt >=. since)
        (CH.all_ @CH.APP_SERVICE_CLICKHOUSE searchTryTTable)
