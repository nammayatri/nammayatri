-- | The parts of a search request shown to a driver. Storage.Clickhouse.SearchRequest reads whole
-- rows for Zone Live, so its record can't hold the expression column used here.
module Storage.Clickhouse.SearchRequestDetails (findValuesByIds) where

import qualified Domain.Types.SearchRequest as DSR
import Kernel.Prelude
import Kernel.Storage.ClickhouseV2 as CH
import qualified Kernel.Storage.ClickhouseV2.UtilsTH as TH
import Kernel.Types.Id
import Storage.Clickhouse.ColumnValues (ColumnValues, columnValues)

data SearchRequestT f = SearchRequestT
  { id :: C f (Id DSR.SearchRequest),
    values :: C f ColumnValues,
    -- when the row was written to ClickHouse: the latest copy of a request wins
    writtenAt :: C f CH.DateTime,
    createdAt :: C f UTCTime
  }
  deriving (Generic)

searchRequestTTable :: SearchRequestT (FieldModification SearchRequestT)
searchRequestTTable =
  SearchRequestT
    { id = "id",
      values =
        columnValues
          [ "from_location_id",
            "to_location_id",
            "toll_charges",
            "toll_names",
            "trip_category",
            "round_trip",
            "return_time",
            "is_scheduled",
            "number_of_luggages",
            "number_of_check_in_bags",
            "number_of_cabin_bags",
            "payment_mode",
            "special_location_tag",
            "special_location_name",
            -- the special zones; pickup_area and drop_area aren't on BT
            "area"
          ],
      writtenAt = "date",
      createdAt = "created_at"
    }

$(TH.mkClickhouseInstances ''SearchRequestT 'NO_SELECT_MODIFIER)

-- | These search requests, created since `since`, which only prunes old partitions.
findValuesByIds ::
  CH.HasClickhouseEnv CH.APP_SERVICE_CLICKHOUSE m =>
  UTCTime ->
  [Id DSR.SearchRequest] ->
  m (Either Text [(Id DSR.SearchRequest, ColumnValues)])
findValuesByIds _ [] = pure $ Right []
findValuesByIds since ids =
  CH.findAllEither $
    CH.select_
      ( \searchRequest ->
          CH.groupBy searchRequest.id (,CH.argMax searchRequest.values searchRequest.writtenAt)
      )
      $ CH.filter_
        (\searchRequest -> searchRequest.id `CH.in_` ids CH.&&. searchRequest.createdAt >=. since)
        (CH.all_ @CH.APP_SERVICE_CLICKHOUSE searchRequestTTable)
