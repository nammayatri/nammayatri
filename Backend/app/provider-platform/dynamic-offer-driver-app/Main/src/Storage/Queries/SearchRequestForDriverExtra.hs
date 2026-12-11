module Storage.Queries.SearchRequestForDriverExtra where

import Data.List (nub, partition)
import qualified Data.Map as M
import qualified Data.Text.Encoding as TE
import qualified Data.Time as T
import Domain.Types.Common as Domain
import Domain.Types.MerchantOperatingCity
import Domain.Types.Person
import Domain.Types.SearchRequestForDriver as Domain
import Domain.Types.SearchTry
import qualified Domain.Types.TransporterConfig as TC
import Kernel.Beam.Functions
import Kernel.Prelude
import Kernel.Storage.Hedis
import qualified Kernel.Storage.Hedis.Queries as Hedis
import Kernel.Types.Common
import Kernel.Types.Id
import Kernel.Types.Version (DeviceType (..))
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import qualified Sequelize as Se
import qualified Storage.Beam.SearchRequestForDriver as BeamSRFD
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import Storage.Queries.OrphanInstances.SearchRequestForDriver ()
import qualified Storage.Queries.Person as QP
import Tools.Error
import qualified Tools.Fields as Fields

-- Extra code goes here --

searchReqestForDriverkey :: Text -> Text
searchReqestForDriverkey prefix = "searchRequestForDriver_" <> prefix

searchReqestForDriverkeyExpiry :: Integer
searchReqestForDriverkeyExpiry = 5 * 60 -- 5 mins

-- | Insert a SearchRequestForDriver row directly via KV, skipping the driver-existence
-- lookup that 'createMany' performs. Used for the synthetic "drivers exhausted" marker row
-- whose sentinel driverId intentionally has no corresponding Person entry.
createWithoutDriverLookup :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => SearchRequestForDriver -> m ()
createWithoutDriverLookup = createWithKV

createMany :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r, HedisFlow m r) => [SearchRequestForDriver] -> m ()
createMany = createManyWithPersons M.empty

-- | 'createMany' for callers that already hold the drivers' 'Person' rows (keyed by driver id),
-- so the per-row person lookup is skipped. A driver missing from the map is looked up as before.
createManyWithPersons :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r, HedisFlow m r) => M.Map Text Person -> [SearchRequestForDriver] -> m ()
createManyWithPersons persons srds = do
  rows <- withDriverCachedFlag persons srds
  forM_ rows $ \(srd, isDriverValid) -> do
    now <- getCurrentTime
    when (isDriverValid && srd.status == Domain.Active) $ do
      let driverId = getId $ Domain.driverId srd
      clearOldSrfdIds driverId
      void $ Hedis.withCrossAppRedis $ Hedis.zAddExp (searchReqestForDriverkey driverId) (getId $ Domain.id srd) (round $ utcToMilliseconds now) (fromInteger searchReqestForDriverkeyExpiry)
    createWithKV srd
  where

    clearOldSrfdIds :: (MonadFlow m, HedisFlow m r) => Text -> m ()
    clearOldSrfdIds driverId = do
      now <- getCurrentTime
      let startTime = T.addUTCTime (- 1 * fromIntegral (searchReqestForDriverkeyExpiry + 1)) now -- sorted set key would expire beyond this anyways
      let endTime = T.addUTCTime (-60) now -- conservative 1min lookback time to accomodate different configs for SearchRequestForDriver expiry
      void $ Hedis.withCrossAppRedis $ Hedis.zRemRangeByScore (searchReqestForDriverkey driverId) (utcToMilliseconds startTime) (utcToMilliseconds endTime)

setInactiveBySTId :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r, HedisFlow m r) => Maybe [SearchRequestForDriver] -> Text -> m ()
setInactiveBySTId mbSrfds searchTryId = do
  srfds <-
    case mbSrfds of
      Just srfds -> pure srfds
      Nothing -> findAllWithKVAndConditionalDB [Se.And [Se.Is BeamSRFD.searchTryId (Se.Eq searchTryId), Se.Is BeamSRFD.status (Se.Eq Domain.Active)]] Nothing
  now <- getCurrentTime
  fork "updating SRFD cache in BG" $ do
    rows <- withDriverCachedFlag M.empty srfds
    forM_ rows $ \(s, isDriverValid) ->
      when isDriverValid do
        void $ Hedis.withCrossAppRedis $ Hedis.zRem (searchReqestForDriverkey $ getId $ Domain.driverId s) [getId $ Domain.id s] -- this will remove the key from redis
  updateWithKV
    [Se.Set BeamSRFD.status Domain.Inactive, Se.Set BeamSRFD.updatedAt (Just now)]
    [Se.Is BeamSRFD.searchTryId (Se.Eq searchTryId)]

-- | How long after validTill a driver's respond is still honoured (absorbs API latency on a
-- last-second accept). Shared with the respond API so "can still respond" means one thing.
searchRequestRespondGraceSeconds :: NominalDiffTime
searchRequestRespondGraceSeconds = 10

isRespondableAt :: UTCTime -> SearchRequestForDriver -> Bool
isRespondableAt now srfd = now <= addUTCTime searchRequestRespondGraceSeconds srfd.searchRequestValidTill

-- | Split rows being retracted into (still respondable, already expired). Only the first
-- were actually pulled from a driver; the rest ran out unanswered and must keep an empty
-- response, or ignores get recorded as Pulled (and uncounted from the driver's
-- quote-response eligible count).
partitionRespondable :: UTCTime -> [SearchRequestForDriver] -> ([SearchRequestForDriver], [SearchRequestForDriver])
partitionRespondable now = partition (isRespondableAt now)

-- | Retract rows without recording a response: for offers that expired unanswered.
setInactiveByIds :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => [SearchRequestForDriver] -> m ()
setInactiveByIds = retractByIds Nothing

setInactiveAndPulledByIds :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => [SearchRequestForDriver] -> m ()
setInactiveAndPulledByIds = retractByIds (Just Domain.Pulled)

retractByIds :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Maybe SearchRequestForDriverResponse -> [SearchRequestForDriver] -> m ()
retractByIds _ [] = pure ()
retractByIds mbResponse srfds = do
  now <- getCurrentTime
  rows <- withDriverCachedFlag M.empty srfds
  forM_ rows $ \(s, isDriverValid) ->
    when isDriverValid do
      void $ Hedis.withCrossAppRedis $ Hedis.zRem (searchReqestForDriverkey $ getId $ Domain.driverId s) [getId $ Domain.id s] -- this will remove the key from redis
  updateWithKV
    ( [ Se.Set BeamSRFD.status Domain.Inactive,
        Se.Set BeamSRFD.updatedAt (Just now)
      ]
        <> maybe [] (\response -> [Se.Set BeamSRFD.response (Just response)]) mbResponse
    )
    [Se.Is BeamSRFD.id (Se.In $ (.id.getId) <$> srfds)]

findByDriver :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r, HedisFlow m r) => Id Person -> m [SearchRequestForDriver]
findByDriver (Id driverId) = do
  now <- getCurrentTime
  (personOS, merchantOpCityId) <- getDriverMobileType (Id driverId)
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing
  isDriverValid <- isDriverValidToCache (transporterConfig <&> TC.cachedDevicesOSForSearchRequest) personOS
  if isDriverValid
    then do
      let startTime = T.addUTCTime (-60) now -- conservative 1min lookback time to accomodate different configs for SearchRequestForDriver expiry
      srfdIds <- Hedis.runInMultiCloudRedisForList $ Hedis.withCrossAppRedis $ Hedis.zRangeByScore (searchReqestForDriverkey driverId) (utcToMilliseconds startTime) (utcToMilliseconds now)
      findAllWithOptionsKV [Se.And [Se.Is BeamSRFD.id $ Se.In (map TE.decodeUtf8 srfdIds), Se.Is BeamSRFD.status $ Se.Eq Domain.Active, Se.Is BeamSRFD.searchRequestValidTill $ Se.GreaterThan (T.utcToLocalTime T.utc now)]] (Se.Desc BeamSRFD.searchRequestValidTill) Nothing Nothing
    else do
      findAllWithOptionsKV [Se.And [Se.Is BeamSRFD.driverId $ Se.Eq driverId, Se.Is BeamSRFD.status $ Se.Eq Domain.Active, Se.Is BeamSRFD.searchRequestValidTill $ Se.GreaterThan (T.utcToLocalTime T.utc now)]] (Se.Desc BeamSRFD.searchRequestValidTill) Nothing Nothing

findByDriverAndSearchTryId :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Person -> Id SearchTry -> m (Maybe SearchRequestForDriver)
findByDriverAndSearchTryId (Id driverId) (Id searchTryId) =
  findOneWithKV
    [ Se.And
        ( [Se.Is BeamSRFD.searchTryId $ Se.Eq searchTryId]
            <> [Se.Is BeamSRFD.status $ Se.Eq Domain.Active]
            <> [Se.Is BeamSRFD.driverId $ Se.Eq driverId]
        )
    ]

-- | Every row this driver got for the search try, whatever its status. A driver who rejected or
-- passed the popup has only an Inactive row, but the request was still sent to them.
findAllByDriverAndSearchTryId :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Person -> Id SearchTry -> m [SearchRequestForDriver]
findAllByDriverAndSearchTryId (Id driverId) (Id searchTryId) =
  findAllWithKV
    [ Se.And
        [ Se.Is BeamSRFD.searchTryId $ Se.Eq searchTryId,
          Se.Is BeamSRFD.driverId $ Se.Eq driverId
        ]
    ]

deleteByDriverId :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r, HedisFlow m r) => Id Person -> m ()
deleteByDriverId (Id personId) = do
  (personOS, merchantOpCityId) <- getDriverMobileType (Id personId)
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing
  isDriverValid <- isDriverValidToCache (transporterConfig <&> TC.cachedDevicesOSForSearchRequest) personOS
  when isDriverValid $
    void $ Hedis.withCrossAppRedis $ Hedis.del (searchReqestForDriverkey personId)
  deleteWithKV
    [Se.Is BeamSRFD.driverId (Se.Eq personId)]

getDriverMobileType :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Person -> m (Maybe DeviceType, Id MerchantOperatingCity)
getDriverMobileType personId = do
  person <- QP.findById personId >>= fromMaybeM (PersonDoesNotExist personId.getId)
  pure $ driverMobileType person

-- | Pairs each row with whether its driver's requests are kept in the Redis sorted set
-- ('isDriverValidToCache'). The city's TransporterConfig is read once per city, not once per
-- row. A driver found in @persons@ (keyed by driver id) is not looked up again.
withDriverCachedFlag ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r) =>
  M.Map Text Person ->
  [SearchRequestForDriver] ->
  m [(SearchRequestForDriver, Bool)]
withDriverCachedFlag _ [] = pure []
withDriverCachedFlag persons srfds = do
  -- A driver whose person can't be found does not stop the rest of the batch: the failure is
  -- logged and his row is still saved. His device is unknown, so the row is reported as cached
  -- (indexed in the Redis set, and removed from it on retract): 'findByDriver' reads only that set
  -- for a cached device, so a row left out of it would be hidden once the person read recovers.
  -- For a device that is not cached the set is never read and the entry just expires.
  devices <-
    forM srfds $ \srfd ->
      withTryCatch "driverMobileType" (maybe (getDriverMobileType (Domain.driverId srfd)) (pure . driverMobileType) (M.lookup (getId $ Domain.driverId srfd) persons)) >>= \case
        Right device -> pure (Just device)
        Left err -> do
          logWarning $ "Could not resolve device of driver " <> getId (Domain.driverId srfd) <> ", indexing his search request in case his device is cached: " <> show err
          pure Nothing
  cachedOSByCity <-
    fmap M.fromList . forM (nub $ map (getId . snd) $ catMaybes devices) $ \cityId -> do
      mbConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = cityId}) Nothing
      pure (cityId, mbConfig <&> TC.cachedDevicesOSForSearchRequest)
  forM (zip srfds devices) $ \(srfd, mbDevice) -> do
    isDriverValid <- case mbDevice of
      Nothing -> pure True
      Just (personOS, cityId) -> isDriverValidToCache (join $ M.lookup cityId.getId cachedOSByCity) personOS
    pure (srfd, isDriverValid)

driverMobileType :: Person -> (Maybe DeviceType, Id MerchantOperatingCity)
driverMobileType person = (person.clientDevice <&> (.deviceType), person.merchantOperatingCityId)

isDriverValidToCache :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Maybe [DeviceType] -> Maybe DeviceType -> m Bool
isDriverValidToCache validDeviceTypes driverDeviceType = do
  case (validDeviceTypes, driverDeviceType) of
    (Just valDeviceTypes, Just dDeviceType) -> pure $ dDeviceType `elem` valDeviceTypes
    _ -> pure False

findAnyAcceptedBySTId :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id SearchTry -> m (Maybe SearchRequestForDriver)
findAnyAcceptedBySTId (Id searchTryId) = do
  findOneWithKV [Se.And [Se.Is BeamSRFD.searchTryId $ Se.Eq searchTryId, Se.Is BeamSRFD.response $ Se.Eq (Just Domain.Accept)]]

-- | Every row of a search try, whatever its status or response — the per-batch breakdown the
-- pool-stats endpoint reports. Unlike findAllActiveBySTId this keeps the rows already marked
-- Inactive, which is exactly the answered ones we want to count.
findAllBySTId :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id SearchTry -> m [SearchRequestForDriver]
findAllBySTId (Id searchTryId) = findAllWithKV [Se.Is BeamSRFD.searchTryId $ Se.Eq searchTryId]
