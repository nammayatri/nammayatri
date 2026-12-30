{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Storage.Clickhouse.SearchRequestForDriver where

import qualified Data.HashMap.Strict as HM
import Data.Hashable (Hashable)
import qualified Data.List.NonEmpty as NE
import qualified Data.Text as T
import Data.Time.Calendar (Day)
import Data.Time.Clock (addUTCTime)
import qualified Domain.Types.Common as DI
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Person as DP
import qualified Domain.Types.SearchRequest as DSR
import qualified Domain.Types.SearchRequestForDriver as DSRD
import qualified Domain.Types.SearchTry as DST
import qualified Domain.Types.ServiceTierType as DServiceTierType
import qualified Domain.Types.VehicleCategory as DVC
import Kernel.Prelude
import Kernel.Storage.ClickhouseV2 as CH
import qualified Kernel.Storage.ClickhouseV2.UtilsTH as TH
import qualified Kernel.Types.Common as Common
import Kernel.Types.Id

data SearchRequestForDriverT f = SearchRequestForDriverT
  { id :: C f (Id DSRD.SearchRequestForDriver),
    driverId :: C f (Id DP.Driver),
    fromLocGeohash :: C f (Maybe Text),
    tripEstimatedDistance :: C f (Maybe Common.Meters),
    tripEstimatedDuration :: C f (Maybe Common.Seconds),
    merchantOperatingCityId :: C f (Id DMOC.MerchantOperatingCity),
    mode :: C f (Maybe DI.DriverMode),
    response :: C f (Maybe DI.SearchRequestForDriverResponse),
    vehicleServiceTier :: C f DServiceTierType.ServiceTierType,
    vehicleCategory :: C f (Maybe DVC.VehicleCategory),
    requestId :: C f (Id DSR.SearchRequest),
    searchTryId :: C f (Id DST.SearchTry),
    createdAt :: C f CH.DateTime,
    -- The fields below are expressions, for select_ only.
    -- the driver's answer, empty when there is none, or notShown
    outcome :: C f Text,
    -- 1 when the request was pulled while the driver's app still kept it hidden, 0 otherwise
    pulledWhileHidden :: C f Int,
    -- orders the copies of a request, the latest highest
    copyOrder :: C f Text,
    -- one tuple, because desc on two columns would sort the first one ascending
    sentOrder :: C f Text,
    -- The fields below are read for the ride request list. Some columns are missing on BT: those
    -- are expressions, empty there.
    mbRequestId :: C f (Maybe (Id DSR.SearchRequest)),
    tripDurationSeconds :: C f (Maybe Int),
    actualDistanceToPickup :: C f (Maybe Int),
    displayDistanceToPickup :: C f (Maybe Int),
    -- exact; baseFareRounded is the older, rounded column
    baseFareAmount :: C f (Maybe Double),
    baseFareRounded :: C f (Maybe Double),
    currency :: C f (Maybe Text),
    serviceTier :: C f (Maybe Text),
    vehicleServiceTierName :: C f (Maybe Text),
    middleStopCount :: C f (Maybe Int)
  }
  deriving (Generic)

deriving instance Show SearchRequestForDriver

instance CH.ClickhouseValue Common.Seconds

instance Hashable DVC.VehicleCategory

searchRequestForDriverTTable :: SearchRequestForDriverT (FieldModification SearchRequestForDriverT)
searchRequestForDriverTTable =
  SearchRequestForDriverT
    { id = "id",
      driverId = "driver_id",
      fromLocGeohash = "from_loc_geohash",
      merchantOperatingCityId = "merchant_operating_city_id",
      tripEstimatedDistance = "trip_estimated_distance",
      tripEstimatedDuration = "trip_estimated_duration",
      mode = "mode",
      response = "response",
      vehicleServiceTier = "vehicle_service_tier",
      vehicleCategory = "vehicle_category",
      requestId = "search_request_id",
      searchTryId = "search_try_id",
      createdAt = "created_at",
      outcome = fromString $ "multiIf(" <> answered <> ", ifNull(response, ''), " <> autoAccepted <> ", '" <> T.unpack notShown <> "', '')",
      -- The app shows the popup keep_hidden_for_seconds after the request is sent. Times are in whole
      -- seconds, so a pull up to a second after that counts too: about the time the push takes. A
      -- render time means the app did show it; unset is null or 1970, as timeValue reads it.
      pulledWhileHidden = fromString $ "if(ifNull(response, '') = 'Pulled' AND toYear(parseDateTimeBestEffortOrZero(" <> optionalColumn "rendered_at" <> ")) < 2000 AND updated_at BETWEEN created_at AND created_at + toInt64OrZero(" <> optionalColumn "keep_hidden_for_seconds" <> "), 1, 0)",
      copyOrder = fromString copyOrderExpr,
      sentOrder = "(created_at, id)",
      mbRequestId = "search_request_id",
      tripDurationSeconds = "trip_estimated_duration",
      actualDistanceToPickup = "actual_distance_to_pickup",
      displayDistanceToPickup = fromString $ "toInt64OrNull(" <> optionalValue "display_distance_to_pickup" <> ")",
      baseFareAmount = fromString $ "toFloat64OrNull(" <> optionalValue "base_fare_amount" <> ")",
      baseFareRounded = fromString $ "toFloat64OrNull(" <> optionalValue "base_fare" <> ")",
      currency = fromString $ optionalValue "currency",
      serviceTier = "vehicle_service_tier",
      vehicleServiceTierName = "vehicle_service_tier_name",
      middleStopCount = fromString $ "toInt64OrNull(" <> optionalValue "middle_stop_count" <> ")"
    }
  where
    answered = "ifNull(response, '') != ''"
    autoAccepted = optionalColumn "is_auto_accepted" <> " IN ('true', '1')"
    -- The copies share created_at, so updated_at tells the latest. Within one second, an undone
    -- auto-accept (no answer, Inactive) comes after the accept, and an answer after no answer.
    copyOrderExpr = "(ifNull(updated_at, created_at), multiIf(" <> answered <> ", 1, " <> autoAccepted <> " AND " <> optionalColumn "status" <> " = 'inactive', 2, 0))"

-- | The text of a column that some ClickHouse tables don't have (BT): empty there, and 'null' for NULL.
optionalRaw :: String -> String
optionalRaw column =
  "trim(BOTH '\"' FROM JSONExtractRaw(formatRowNoNewline('JSONEachRow', COLUMNS('^(id|" <> column <> ")$')), '" <> column <> "'))"

-- | Lower-case text of a column that some ClickHouse tables don't have (BT), empty there.
optionalColumn :: String -> String
optionalColumn column = "lower(" <> optionalRaw column <> ")"

-- | A column that some ClickHouse tables don't have (BT), as nullable text: NULL there and for NULL.
optionalValue :: String -> String
optionalValue column = "nullIf(nullIf(" <> optionalRaw column <> ", 'null'), '')"

-- | The outcome of an auto-accept that failed: the driver was never shown the request.
notShown :: Text
notShown = "NotShown"

type SearchRequestForDriver = SearchRequestForDriverT Identity

$(TH.mkClickhouseInstances ''SearchRequestForDriverT 'SELECT_FINAL_MODIFIER)

calulateSupplyDemandByGeohashAndServiceTierAndDistanceBin ::
  CH.HasClickhouseEnv CH.APP_SERVICE_CLICKHOUSE m =>
  UTCTime ->
  UTCTime ->
  m [(Maybe Text, Int, Int, Maybe DVC.VehicleCategory, Text)]
calulateSupplyDemandByGeohashAndServiceTierAndDistanceBin from to = do
  CH.findAll $
    CH.select_
      ( \srfd -> do
          let supplyCount = CH.count_ (CH.distinct srfd.driverId)
          let demandCount = CH.count_ (CH.distinct srfd.searchTryId)
          let tripDistanceBin =
                CH.case_
                  ( (srfd.tripEstimatedDistance CH.>=.. CH.valColumn (Just 0) CH.&&.. srfd.tripEstimatedDistance CH.<.. CH.valColumn (Just 2000), CH.valColumn "0-2")
                      NE.:| [ (srfd.tripEstimatedDistance CH.>=.. CH.valColumn (Just 2000) CH.&&.. srfd.tripEstimatedDistance CH.<.. CH.valColumn (Just 4000), CH.valColumn "2-4"),
                              (srfd.tripEstimatedDistance CH.>=.. CH.valColumn (Just 4000) CH.&&.. srfd.tripEstimatedDistance CH.<.. CH.valColumn (Just 6000), CH.valColumn "4-6"),
                              (srfd.tripEstimatedDistance CH.>=.. CH.valColumn (Just 6000) CH.&&.. srfd.tripEstimatedDistance CH.<.. CH.valColumn (Just 8000), CH.valColumn "6-8"),
                              (srfd.tripEstimatedDistance CH.>=.. CH.valColumn (Just 8000) CH.&&.. srfd.tripEstimatedDistance CH.<.. CH.valColumn (Just 10000), CH.valColumn "8-10"),
                              (srfd.tripEstimatedDistance CH.>=.. CH.valColumn (Just 10000) CH.&&.. srfd.tripEstimatedDistance CH.<.. CH.valColumn (Just 12000), CH.valColumn "10-12"),
                              (srfd.tripEstimatedDistance CH.>=.. CH.valColumn (Just 12000) CH.&&.. srfd.tripEstimatedDistance CH.<.. CH.valColumn (Just 14000), CH.valColumn "12-14"),
                              (srfd.tripEstimatedDistance CH.>=.. CH.valColumn (Just 14000) CH.&&.. srfd.tripEstimatedDistance CH.<.. CH.valColumn (Just 16000), CH.valColumn "14-16"),
                              (srfd.tripEstimatedDistance CH.>=.. CH.valColumn (Just 16000) CH.&&.. srfd.tripEstimatedDistance CH.<.. CH.valColumn (Just 18000), CH.valColumn "16-18"),
                              (srfd.tripEstimatedDistance CH.>=.. CH.valColumn (Just 18000) CH.&&.. srfd.tripEstimatedDistance CH.<.. CH.valColumn (Just 20000), CH.valColumn "18-20"),
                              (srfd.tripEstimatedDistance CH.>=.. CH.valColumn (Just 20000), CH.valColumn "more_than_20")
                            ]
                  )
                  (CH.valColumn "unknown")

          CH.groupBy (srfd.fromLocGeohash, srfd.vehicleCategory, tripDistanceBin) $ \(fromLocGeohash, vehicleCategory, tripDistanceBin') -> do
            (fromLocGeohash, supplyCount, demandCount, vehicleCategory, tripDistanceBin')
      )
      $ CH.filter_
        ( \srfd ->
            srfd.createdAt >=. CH.DateTime from
              CH.&&. srfd.createdAt <=. CH.DateTime to
              CH.&&. srfd.mode CH.==. Just DI.ONLINE
              CH.&&. CH.isNotNull srfd.fromLocGeohash
        )
        (CH.all_ @CH.APP_SERVICE_CLICKHOUSE searchRequestForDriverTTable)

calulateAcceptanceCountByGeohashAndServiceTierAndDistanceBin ::
  CH.HasClickhouseEnv CH.APP_SERVICE_CLICKHOUSE m =>
  UTCTime ->
  UTCTime ->
  m [(Maybe Text, Int, Maybe DVC.VehicleCategory, Text)]
calulateAcceptanceCountByGeohashAndServiceTierAndDistanceBin from to = do
  CH.findAll $
    CH.select_
      ( \srfd -> do
          let acceptanceCount = CH.count_ (CH.distinct srfd.searchTryId)
          let tripDistanceBin =
                CH.case_
                  ( (srfd.tripEstimatedDistance CH.>=.. CH.valColumn (Just 0) CH.&&.. srfd.tripEstimatedDistance CH.<.. CH.valColumn (Just 2000), CH.valColumn "0-2")
                      NE.:| [ (srfd.tripEstimatedDistance CH.>=.. CH.valColumn (Just 2000) CH.&&.. srfd.tripEstimatedDistance CH.<.. CH.valColumn (Just 4000), CH.valColumn "2-4"),
                              (srfd.tripEstimatedDistance CH.>=.. CH.valColumn (Just 4000) CH.&&.. srfd.tripEstimatedDistance CH.<.. CH.valColumn (Just 6000), CH.valColumn "4-6"),
                              (srfd.tripEstimatedDistance CH.>=.. CH.valColumn (Just 6000) CH.&&.. srfd.tripEstimatedDistance CH.<.. CH.valColumn (Just 8000), CH.valColumn "6-8"),
                              (srfd.tripEstimatedDistance CH.>=.. CH.valColumn (Just 8000) CH.&&.. srfd.tripEstimatedDistance CH.<.. CH.valColumn (Just 10000), CH.valColumn "8-10"),
                              (srfd.tripEstimatedDistance CH.>=.. CH.valColumn (Just 10000) CH.&&.. srfd.tripEstimatedDistance CH.<.. CH.valColumn (Just 12000), CH.valColumn "10-12"),
                              (srfd.tripEstimatedDistance CH.>=.. CH.valColumn (Just 12000) CH.&&.. srfd.tripEstimatedDistance CH.<.. CH.valColumn (Just 14000), CH.valColumn "12-14"),
                              (srfd.tripEstimatedDistance CH.>=.. CH.valColumn (Just 14000) CH.&&.. srfd.tripEstimatedDistance CH.<.. CH.valColumn (Just 16000), CH.valColumn "14-16"),
                              (srfd.tripEstimatedDistance CH.>=.. CH.valColumn (Just 16000) CH.&&.. srfd.tripEstimatedDistance CH.<.. CH.valColumn (Just 18000), CH.valColumn "16-18"),
                              (srfd.tripEstimatedDistance CH.>=.. CH.valColumn (Just 18000) CH.&&.. srfd.tripEstimatedDistance CH.<.. CH.valColumn (Just 20000), CH.valColumn "18-20"),
                              (srfd.tripEstimatedDistance CH.>=.. CH.valColumn (Just 20000), CH.valColumn "more_than_20")
                            ]
                  )
                  (CH.valColumn "unknown")

          CH.groupBy (srfd.fromLocGeohash, srfd.vehicleCategory, tripDistanceBin) $ \(fromLocGeohash, vehicleCategory, tripDistanceBin') -> do
            (fromLocGeohash, acceptanceCount, vehicleCategory, tripDistanceBin')
      )
      $ CH.filter_
        ( \srfd ->
            srfd.createdAt >=. CH.DateTime from
              CH.&&. srfd.createdAt <=. CH.DateTime to
              CH.&&. CH.isNotNull srfd.fromLocGeohash
              CH.&&. (srfd.response CH.==. Just DI.Accept)
        )
        (CH.all_ @CH.APP_SERVICE_CLICKHOUSE searchRequestForDriverTTable)

calulateSupplyDemandByGeohashAndServiceTier ::
  CH.HasClickhouseEnv CH.APP_SERVICE_CLICKHOUSE m =>
  UTCTime ->
  UTCTime ->
  m [(Maybe Text, Int, Int, Maybe DVC.VehicleCategory)]
calulateSupplyDemandByGeohashAndServiceTier from to = do
  CH.findAll $
    CH.select_
      ( \srfd -> do
          let supplyCount = CH.count_ (CH.distinct srfd.driverId)
          let demandCount = CH.count_ (CH.distinct srfd.searchTryId)
          CH.groupBy (srfd.fromLocGeohash, srfd.vehicleCategory) $ \(fromLocGeohash, vehicleCategory) -> do
            (fromLocGeohash, supplyCount, demandCount, vehicleCategory)
      )
      $ CH.filter_
        ( \srfd ->
            srfd.createdAt >=. CH.DateTime from
              CH.&&. srfd.createdAt <=. CH.DateTime to
              CH.&&. srfd.mode CH.==. Just DI.ONLINE
              CH.&&. CH.isNotNull srfd.fromLocGeohash
        )
        (CH.all_ @CH.APP_SERVICE_CLICKHOUSE searchRequestForDriverTTable)

calulateAcceptanceCountByGeohashAndServiceTier ::
  CH.HasClickhouseEnv CH.APP_SERVICE_CLICKHOUSE m =>
  UTCTime ->
  UTCTime ->
  m [(Maybe Text, Int, Maybe DVC.VehicleCategory)]
calulateAcceptanceCountByGeohashAndServiceTier from to = do
  CH.findAll $
    CH.select_
      ( \srfd -> do
          let acceptanceCount = CH.count_ (CH.distinct srfd.searchTryId)
          CH.groupBy (srfd.fromLocGeohash, srfd.vehicleCategory) $ \(fromLocGeohash, vehicleCategory) -> do
            (fromLocGeohash, acceptanceCount, vehicleCategory)
      )
      $ CH.filter_
        ( \srfd ->
            srfd.createdAt >=. CH.DateTime from
              CH.&&. srfd.createdAt <=. CH.DateTime to
              CH.&&. CH.isNotNull srfd.fromLocGeohash
              CH.&&. (srfd.response CH.==. Just DI.Accept)
        )
        (CH.all_ @CH.APP_SERVICE_CLICKHOUSE searchRequestForDriverTTable)

calulateDemandByCityAndServiceTier ::
  CH.HasClickhouseEnv CH.APP_SERVICE_CLICKHOUSE m =>
  UTCTime ->
  UTCTime ->
  m [(Id DMOC.MerchantOperatingCity, Int, Maybe DVC.VehicleCategory)]
calulateDemandByCityAndServiceTier from to = do
  CH.findAll $
    CH.select_
      ( \srfd -> do
          let demandCount = CH.count_ (CH.distinct srfd.searchTryId)
          CH.groupBy (srfd.merchantOperatingCityId, srfd.vehicleCategory) $ \(merchantOperatingCityId, vehicleCategory) -> do
            (merchantOperatingCityId, demandCount, vehicleCategory)
      )
      $ CH.filter_
        ( \srfd ->
            srfd.createdAt >=. CH.DateTime from
              CH.&&. srfd.createdAt <=. CH.DateTime to
        )
        (CH.all_ @CH.APP_SERVICE_CLICKHOUSE searchRequestForDriverTTable)

calulateAcceptanceCountByCityAndServiceTier ::
  CH.HasClickhouseEnv CH.APP_SERVICE_CLICKHOUSE m =>
  UTCTime ->
  UTCTime ->
  m [(Id DMOC.MerchantOperatingCity, Int, Maybe DVC.VehicleCategory)]
calulateAcceptanceCountByCityAndServiceTier from to = do
  CH.findAll $
    CH.select_
      ( \srfd -> do
          let acceptanceCount = CH.count_ (CH.distinct srfd.searchTryId)
          CH.groupBy (srfd.merchantOperatingCityId, srfd.vehicleCategory) $ \(merchantOperatingCityId, vehicleCategory) -> do
            (merchantOperatingCityId, acceptanceCount, vehicleCategory)
      )
      $ CH.filter_
        ( \srfd ->
            srfd.createdAt >=. CH.DateTime from
              CH.&&. srfd.createdAt <=. CH.DateTime to
              CH.&&. (srfd.response CH.==. Just DI.Accept)
        )
        (CH.all_ @CH.APP_SERVICE_CLICKHOUSE searchRequestForDriverTTable)

findByDriverId ::
  CH.HasClickhouseEnv CH.APP_SERVICE_CLICKHOUSE m =>
  Id DP.Person ->
  UTCTime ->
  UTCTime ->
  Int ->
  Int ->
  m [(CH.DateTime, Id DSRD.SearchRequestForDriver, Id DSR.SearchRequest, Maybe Common.Meters, Maybe Common.Seconds)]
findByDriverId driverId from to limit offset = do
  CH.findAll $
    CH.select_ (\srfd -> CH.notGrouped (srfd.createdAt, srfd.id, srfd.requestId, srfd.tripEstimatedDistance, srfd.tripEstimatedDuration)) $
      CH.limit_ limit $
        CH.offset_ offset $
          CH.selectModifierOverride CH.NO_SELECT_MODIFIER $
            CH.filter_
              ( \srfd ->
                  srfd.driverId CH.==. driverId
                    CH.&&. srfd.createdAt >=. CH.DateTime from
                    CH.&&. srfd.createdAt <=. CH.DateTime to
              )
              (CH.all_ @CH.APP_SERVICE_CLICKHOUSE searchRequestForDriverTTable)

findSearchRequestStatsByDay ::
  CH.HasClickhouseEnv CH.APP_SERVICE_CLICKHOUSE m =>
  Id DP.Person ->
  UTCTime ->
  UTCTime ->
  m [(Day, Maybe DI.SearchRequestForDriverResponse, Int)]
findSearchRequestStatsByDay driverId from to = do
  CH.findAll $
    CH.select_
      ( \(srfdId, day, response) -> do
          CH.groupBy (day, response) $ \(dayAgg, responseAgg) -> do
            let cnt = CH.count_ (CH.distinct srfdId)
            (dayAgg, responseAgg, cnt)
      )
      $ CH.selectModifierOverride CH.NO_SELECT_MODIFIER $
        CH.emptyFilter $
          CH.subSelect_ $
            CH.select_
              ( \srfd -> do
                  CH.groupBy srfd.id $ \idAgg -> do
                    let dayAgg = flip CH.argMax srfd.createdAt $ CH.toDate srfd.createdAt
                        responseAgg = flip CH.argMax srfd.createdAt srfd.response
                    (idAgg, dayAgg, responseAgg)
              )
              $ CH.filter_
                ( \srfd ->
                    srfd.driverId CH.==. driverId
                      CH.&&. srfd.createdAt >=. CH.DateTime from
                      CH.&&. srfd.createdAt <=. CH.DateTime to
                )
                (CH.all_ @CH.APP_SERVICE_CLICKHOUSE searchRequestForDriverTTable)

-- | The app's ride request stats. Unlike findSearchRequestStatsByDay (dashboard), a ClickHouse failure is returned instead of an empty list.
-- Each request counts once, with the answer in its latest copy, and not at all if it was never
-- shown. The last number is how many of them were pulled while still hidden. The copies are merged
-- before the window is applied, see copyTolerance.
findSearchRequestStatsByDayEither ::
  CH.HasClickhouseEnv CH.APP_SERVICE_CLICKHOUSE m =>
  Id DP.Person ->
  UTCTime ->
  UTCTime ->
  m (Either Text [(Day, Maybe DI.SearchRequestForDriverResponse, Int, Int)])
findSearchRequestStatsByDayEither driverId from to = do
  rows <-
    CH.findAllEither $
      CH.select_
        ( \(srfdId, day, outcome, _, pulledWhileHidden) -> do
            CH.groupBy (day, outcome) $ \(dayAgg, outcomeAgg) -> do
              let cnt = CH.count_ (CH.distinct srfdId)
                  hiddenCnt = CH.sum_ pulledWhileHidden
              (dayAgg, outcomeAgg, cnt, hiddenCnt)
        )
        $ CH.selectModifierOverride CH.NO_SELECT_MODIFIER $
          CH.filter_
            ( \(_, _, outcome, sentAt, _) ->
                sentAt >=. CH.DateTime from
                  CH.&&. sentAt <=. CH.DateTime to
                  CH.&&. outcome CH.!=. notShown
            )
            $ CH.subSelect_ $
              CH.select_
                ( \srfd -> do
                    CH.groupBy srfd.id $ \idAgg -> do
                      let dayAgg = flip CH.argMax srfd.createdAt $ CH.toDate srfd.createdAt
                          outcomeAgg = CH.argMax srfd.outcome srfd.copyOrder
                          sentAtAgg = CH.argMax srfd.createdAt srfd.createdAt
                          -- any copy: a later one can have a newer updated_at than the pull
                          pulledWhileHiddenAgg = CH.argMax srfd.pulledWhileHidden srfd.pulledWhileHidden
                      (idAgg, dayAgg, outcomeAgg, sentAtAgg, pulledWhileHiddenAgg)
                )
                $ CH.selectModifierOverride CH.NO_SELECT_MODIFIER $
                  CH.filter_
                    ( \srfd ->
                        srfd.driverId CH.==. driverId
                          CH.&&. srfd.createdAt >=. CH.DateTime (addUTCTime (negate copyTolerance) from)
                          CH.&&. srfd.createdAt <=. CH.DateTime (addUTCTime copyTolerance to)
                    )
                    (CH.all_ @CH.APP_SERVICE_CLICKHOUSE searchRequestForDriverTTable)
  pure $ fmap (\(day, outcome, cnt, hiddenCnt) -> (day, readMaybe $ T.unpack outcome, cnt, hiddenCnt)) <$> rows

-- | Some copies of a request differ in created_at by a second, so FINAL can't merge them. A query
-- over a window reads this far past its edges, merges the copies and then applies the window: a
-- request is then in one window only, with its answer.
copyTolerance :: NominalDiffTime
copyTolerance = 60

-- | One page of the requests sent to the driver at or after `from` and before `to`, newest first:
-- id, time sent, the answer in its latest copy (empty when none) and pulledWhileHidden. Auto-accepts
-- that failed are left out. The copies are merged before the window is applied, see copyTolerance.
findRideRequestsPage ::
  CH.HasClickhouseEnv CH.APP_SERVICE_CLICKHOUSE m =>
  Id DP.Person ->
  UTCTime ->
  UTCTime ->
  Int ->
  Int ->
  m (Either Text [(Id DSRD.SearchRequestForDriver, CH.DateTime, Text, Int)])
findRideRequestsPage driverId from to limit offset =
  CH.findAllEither $
    CH.select_ (\(srfdId, sentAt, _, outcome, pulledWhileHidden) -> CH.notGrouped (srfdId, sentAt, outcome, pulledWhileHidden)) $
      CH.limit_ limit $
        CH.offset_ offset $
          CH.orderBy_ (\(_, _, sentOrder, _, _) _ -> CH.desc sentOrder) $
            CH.selectModifierOverride CH.NO_SELECT_MODIFIER $
              CH.filter_ (\(_, sentAt, _, outcome, _) -> sentAt >=. CH.DateTime from CH.&&. sentAt CH.<. CH.DateTime to CH.&&. outcome CH.!=. notShown) $
                CH.subSelect_ $
                  CH.select_
                    ( \srfd ->
                        CH.groupBy srfd.id $ \idAgg -> do
                          let sentAtAgg = CH.argMax srfd.createdAt srfd.createdAt
                              sentOrderAgg = CH.argMax srfd.sentOrder srfd.sentOrder
                              outcomeAgg = CH.argMax srfd.outcome srfd.copyOrder
                              -- any copy: a later one can have a newer updated_at than the pull
                              pulledWhileHiddenAgg = CH.argMax srfd.pulledWhileHidden srfd.pulledWhileHidden
                          (idAgg, sentAtAgg, sentOrderAgg, outcomeAgg, pulledWhileHiddenAgg)
                    )
                    $ CH.selectModifierOverride CH.NO_SELECT_MODIFIER $
                      CH.filter_
                        ( \srfd ->
                            srfd.driverId CH.==. driverId
                              CH.&&. srfd.createdAt >=. CH.DateTime (addUTCTime (negate copyTolerance) from)
                              CH.&&. srfd.createdAt CH.<. CH.DateTime (addUTCTime copyTolerance to)
                        )
                        (CH.all_ @CH.APP_SERVICE_CLICKHOUSE searchRequestForDriverTTable)

-- | What the ride request list shows of a request, from its latest copy.
data RideRequestDetails = RideRequestDetails
  { searchRequestId :: Maybe (Id DSR.SearchRequest),
    searchTryId :: Id DST.SearchTry,
    tripDistance :: Maybe Common.Meters,
    tripDuration :: Maybe Int,
    actualDistanceToPickup :: Maybe Int,
    displayDistanceToPickup :: Maybe Int,
    baseFareAmount :: Maybe Double,
    baseFareRounded :: Maybe Double,
    currency :: Maybe Text,
    serviceTier :: Maybe Text,
    vehicleServiceTierName :: Maybe Text,
    middleStopCount :: Maybe Int
  }

-- | The details of these requests of the driver, sent between `from` and `to`. Each value is from the
-- latest copy that has one.
findRideRequestDetails ::
  CH.HasClickhouseEnv CH.APP_SERVICE_CLICKHOUSE m =>
  Id DP.Person ->
  UTCTime ->
  UTCTime ->
  [Id DSRD.SearchRequestForDriver] ->
  m (Either Text [(Id DSRD.SearchRequestForDriver, RideRequestDetails)])
findRideRequestDetails _ _ _ [] = pure $ Right []
findRideRequestDetails driverId from to ids =
  fmap (map toDetails)
    <$> CH.findAllEither
      ( CH.select_
          ( \srfd ->
              CH.groupBy srfd.id $
                (,CH.argMax srfd.mbRequestId srfd.copyOrder,CH.argMax srfd.searchTryId srfd.copyOrder,CH.argMax srfd.tripEstimatedDistance srfd.copyOrder,CH.argMax srfd.tripDurationSeconds srfd.copyOrder,CH.argMax srfd.actualDistanceToPickup srfd.copyOrder,CH.argMax srfd.displayDistanceToPickup srfd.copyOrder,CH.argMax srfd.baseFareAmount srfd.copyOrder,CH.argMax srfd.baseFareRounded srfd.copyOrder,CH.argMax srfd.currency srfd.copyOrder,CH.argMax srfd.serviceTier srfd.copyOrder,CH.argMax srfd.vehicleServiceTierName srfd.copyOrder,CH.argMax srfd.middleStopCount srfd.copyOrder)
          )
          $ CH.selectModifierOverride CH.NO_SELECT_MODIFIER $
            CH.filter_
              ( \srfd ->
                  srfd.driverId CH.==. driverId
                    CH.&&. srfd.id `CH.in_` ids
                    CH.&&. srfd.createdAt >=. CH.DateTime (addUTCTime (negate copyTolerance) from)
                    CH.&&. srfd.createdAt CH.<. CH.DateTime (addUTCTime copyTolerance to)
              )
              (CH.all_ @CH.APP_SERVICE_CLICKHOUSE searchRequestForDriverTTable)
      )
  where
    toDetails (srfdId, searchRequestId, searchTryId, tripDistance, tripDuration, actualDistanceToPickup, displayDistanceToPickup, baseFareAmount, baseFareRounded, currency, serviceTier, vehicleServiceTierName, middleStopCount) =
      (srfdId, RideRequestDetails {..})

findByDriverIdForInfo ::
  CH.HasClickhouseEnv CH.APP_SERVICE_CLICKHOUSE m =>
  Id DP.Person ->
  UTCTime ->
  UTCTime ->
  m (Int, Int, Int, Int)
findByDriverIdForInfo driverId from to = do
  acceptanceCount <- findSreqCountByDriverId driverId from to (Just DI.Accept)
  rejectionCount <- findSreqCountByDriverId driverId from to (Just DI.Reject)
  pulledCount <- findSreqCountByDriverId driverId from to (Just DI.Pulled)
  totalCount <- findSreqCountByDriverId driverId from to Nothing
  pure (acceptanceCount, rejectionCount, pulledCount, totalCount)

findSreqCountByDriverId ::
  CH.HasClickhouseEnv CH.APP_SERVICE_CLICKHOUSE m =>
  Id DP.Person ->
  UTCTime ->
  UTCTime ->
  Maybe DI.SearchRequestForDriverResponse ->
  m Int
findSreqCountByDriverId driverId from to status = do
  res <-
    CH.findAll $
      CH.select_ (\srfd -> CH.aggregate $ CH.count_ srfd.id) $
        -- CH.selectModifierOverride CH.NO_SELECT_MODIFIER $
        CH.filter_
          ( \srfd ->
              srfd.driverId CH.==. driverId
                CH.&&. srfd.createdAt >=. CH.DateTime from
                CH.&&. srfd.createdAt <=. CH.DateTime to
                CH.&&. case status of
                  Just s -> srfd.response CH.==. Just s
                  Nothing -> CH.isNotNull srfd.response
          )
          (CH.all_ @CH.APP_SERVICE_CLICKHOUSE searchRequestForDriverTTable)
  pure $ fromMaybe 0 (listToMaybe res)

concatFun :: [(Maybe Text, Int, Int, Maybe DVC.VehicleCategory)] -> [(Maybe Text, Int, Maybe DVC.VehicleCategory)] -> [(Maybe Text, Int, Int, Int, Maybe DVC.VehicleCategory)]
concatFun [] _ = []
concatFun _ [] = []
concatFun xs ys =
  let acceptanceMap =
        HM.fromListWith
          (+)
          [ ((fromLocGeohash, vehicleCategory), acceptanceCount)
            | (fromLocGeohash, acceptanceCount, vehicleCategory) <- ys
          ]

      result = [(fromLocGeohash, HM.findWithDefault 0 (fromLocGeohash, vehicleCategory) acceptanceMap, supplyCount, demandCount, vehicleCategory) | (fromLocGeohash, supplyCount, demandCount, vehicleCategory) <- xs, HM.member (fromLocGeohash, vehicleCategory) acceptanceMap]
   in result

concatFun' ::
  [(Id DMOC.MerchantOperatingCity, Int, Maybe DVC.VehicleCategory)] ->
  [(Id DMOC.MerchantOperatingCity, Int, Maybe DVC.VehicleCategory)] ->
  [(Id DMOC.MerchantOperatingCity, Int, Int, Maybe DVC.VehicleCategory)]
concatFun' xs ys =
  let demandMap =
        HM.fromListWith
          (+)
          [ ((cityId, vehicleCategory), demandCount)
            | (cityId, demandCount, vehicleCategory) <- ys
          ]

      result =
        [ ( cityId,
            acceptanceCount,
            HM.findWithDefault 0 (cityId, vehicleCategory) demandMap,
            vehicleCategory
          )
          | (cityId, acceptanceCount, vehicleCategory) <- xs,
            HM.member (cityId, vehicleCategory) demandMap
        ]
   in result

concatFun'' :: [(Maybe Text, Int, Int, Maybe DVC.VehicleCategory, Text)] -> [(Maybe Text, Int, Maybe DVC.VehicleCategory, Text)] -> [(Maybe Text, Int, Int, Int, Maybe DVC.VehicleCategory, Text)]
concatFun'' [] _ = []
concatFun'' _ [] = []
concatFun'' xs ys =
  let acceptanceMap =
        HM.fromListWith
          (+)
          [ ((fromLocGeohash, vehicleCategory, distanceBin), acceptanceCount)
            | (fromLocGeohash, acceptanceCount, vehicleCategory, distanceBin) <- ys
          ]

      result = [(fromLocGeohash, HM.findWithDefault 0 (fromLocGeohash, vehicleCategory, distanceBin) acceptanceMap, supplyCount, demandCount, vehicleCategory, distanceBin) | (fromLocGeohash, supplyCount, demandCount, vehicleCategory, distanceBin) <- xs, HM.member (fromLocGeohash, vehicleCategory, distanceBin) acceptanceMap]
   in result
