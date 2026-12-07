module Storage.Queries.PersonExtra
  ( module Storage.Queries.PersonExtra,
    module Reexport,
  )
where

-- Extra code goes here --

import Control.Applicative ((<|>))
import qualified Dashboard.Common as Common
import Data.Char (isAlphaNum)
import qualified Data.HashMap.Strict as HashMap
import qualified Data.Text as T
import qualified Database.Beam as B
import Database.Beam.Postgres hiding ((++.))
import qualified Database.Beam.Query ()
import qualified Domain.Types.Booking as Booking
import Domain.Types.DriverInformation as DriverInfo
import Domain.Types.DriverLocation as DriverLocation
import qualified Domain.Types.DriverLocation as DDL
import Domain.Types.DriverQuote as DriverQuote
import Domain.Types.Merchant hiding (MerchantAPIEntity)
import qualified Domain.Types.MerchantOperatingCity as DMOC
import Domain.Types.Person as Person
import qualified Domain.Types.Ride as Ride
import Domain.Types.Vehicle
import qualified EulerHS.Language as L
import IssueManagement.Domain.Types.MediaFile
import Kernel.Beam.Functions
import Kernel.External.Encryption
import qualified Kernel.External.Notification.FCM.Types as FCM
import qualified Kernel.External.Types as KET
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Tools.Metrics.CoreMetrics (CoreMetrics)
import Kernel.Types.Error (GenericError (InvalidRequest))
import Kernel.Types.Id
import Kernel.Types.Version
import Kernel.Utils.Common hiding (Value)
import Kernel.Utils.Version
import qualified Lib.Yudhishthira.Tools.Utils as Yudhishthira
import qualified Lib.Yudhishthira.Types as LYT
import qualified Sequelize as Se
import qualified SharedLogic.DriverPool.LTSDataSync as LTSSync
import qualified SharedLogic.External.LocationTrackingService.Flow as LF
import qualified SharedLogic.External.LocationTrackingService.Types as LT
import qualified Storage.Beam.Booking as BeamB
import qualified Storage.Beam.Common as BeamCommon
import qualified Storage.Beam.DriverInformation as BeamDI
import qualified Storage.Beam.DriverLicense as BeamDL
import qualified Storage.Beam.DriverQuote as BeamDQ
import qualified Storage.Beam.DriverRCAssociation as BeamDRCA
import qualified Storage.Beam.Person as BeamP
import qualified Storage.Beam.Ride as BeamR
import qualified Storage.Beam.Vehicle as BeamV
import qualified Storage.Beam.VehicleRegistrationCertificate as BeamVRC
import qualified Storage.CachedQueries.CoinsConfig as CQCoinsConfig
import qualified Storage.CachedQueries.NyOwnedDrivers as CQNyOwnedDrivers
import Storage.Queries.Booking ()
import qualified Storage.Queries.DriverInformation.Internal as Int
import qualified Storage.Queries.DriverLicense ()
import Storage.Queries.DriverQuote ()
import qualified Storage.Queries.DriverRCAssociation ()
import Storage.Queries.OrphanInstances.DriverInformation ()
import Storage.Queries.OrphanInstances.Person ()
import Storage.Queries.Person.GetNearestDrivers as Reexport
import qualified Storage.Queries.Person.Internal as Int
import Storage.Queries.Ride ()
import Storage.Queries.Vehicle ()
import qualified Storage.Queries.Vehicle.Internal as Int
import qualified Storage.Queries.VehicleRegistrationCertificate ()

updateAcceptedPolicies :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Id Person -> Maybe Common.AcceptedPolicies -> m ()
updateAcceptedPolicies (Id personId) acceptedPolicies = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamP.acceptedPolicies acceptedPolicies,
      Se.Set BeamP.updatedAt now
    ]
    [Se.Is BeamP.id (Se.Eq personId)]

getDriversByIdIn :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => [Id Person] -> m [Person]
getDriversByIdIn personIds = findAllWithKV [Se.Is BeamP.id $ Se.In $ getId <$> personIds]

findPersonsByIdsForAnalytics ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r) =>
  [Id Person] ->
  Maybe Text ->
  Maybe DbHash ->
  m [Person]
findPersonsByIdsForAnalytics [] _ _ = pure []
findPersonsByIdsForAnalytics personIds mbNameFilter mbMobileHash = do
  persons <- findAllWithKV [Se.Is BeamP.id $ Se.In (getId <$> personIds)]
  let normalizedName = T.toLower <$> mbNameFilter
  let filteredByName = filter (matchesName normalizedName) persons
      filteredPersons = filter (matchesMobile mbMobileHash) filteredByName
  pure filteredPersons
  where
    matchesName Nothing _ = True
    matchesName (Just query) person =
      let haystacks =
            [ T.toLower person.firstName,
              maybe "" T.toLower person.middleName,
              maybe "" T.toLower person.lastName
            ]
       in any (T.isInfixOf query) haystacks

    matchesMobile Nothing _ = True
    matchesMobile (Just hashVal) person =
      let primary = person.mobileNumber <&> (.hash)
          alternate = person.alternateMobileNumber <&> (.hash)
       in Just hashVal == primary || Just hashVal == alternate

updateMerchantIdAndMakeAdmin :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Person -> Id Merchant -> m ()
updateMerchantIdAndMakeAdmin (Id personId) (Id merchantId) = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamP.merchantId merchantId,
      Se.Set BeamP.role ADMIN,
      Se.Set BeamP.updatedAt now
    ]
    [Se.Is BeamP.id (Se.Eq personId)]

findAdminsByMerchantId :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Merchant -> m [Person]
findAdminsByMerchantId (Id merchantId) = findAllWithDb [Se.And [Se.Is BeamP.merchantId $ Se.Eq merchantId, Se.Is BeamP.role $ Se.Eq Person.ADMIN]]

-- | Find persons by merchant, operating city, and roles. Includes persons with null merchantOperatingCityId when merchant.city matches.
findAllByMerchantIdAndOpCityAndRoles ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r) =>
  Merchant ->
  DMOC.MerchantOperatingCity ->
  [Person.Role] ->
  Int ->
  Int ->
  m [Person]
findAllByMerchantIdAndOpCityAndRoles merchant opCity roles limit offset =
  if null roles
    then pure []
    else do
      dbConf <- getReplicaBeamConfig
      result <- L.runDB dbConf $
        L.findRows $
          B.select $
            B.limit_ (fromIntegral limit) $
              B.offset_ (fromIntegral offset) $
                B.filter_'
                  ( \person ->
                      person.merchantId B.==?. B.val_ (getId merchant.id)
                        B.&&?. ( person.merchantOperatingCityId B.==?. B.val_ (Just $ getId opCity.id)
                                   B.||?. (B.sqlBool_ (B.isNothing_ person.merchantOperatingCityId) B.&&?. B.sqlBool_ (B.val_ (merchant.city == opCity.city)))
                               )
                        B.&&?. B.sqlBool_ (person.role `B.in_` (B.val_ <$> roles))
                  )
                  do
                    B.all_ (BeamCommon.person BeamCommon.atlasDB)
      case result of
        Right persons -> catMaybes <$> mapM fromTType' persons
        Left _ -> pure []

-- | Cursor-based pagination for operators. Returns (Person, createdAt, id) for cursor extraction.
findAllByPersonIds :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => [Text] -> m [Person]
findAllByPersonIds ids = findAllWithDb [Se.Is BeamP.id $ Se.In ids]

findAllByPersonIdsAndMerchantId :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Merchant -> [Text] -> m [Person]
findAllByPersonIdsAndMerchantId (Id merchantId) ids = findAllWithDb [Se.And [Se.Is BeamP.id $ Se.In ids, Se.Is BeamP.merchantId $ Se.Eq merchantId]]

findPersonIdsByPhoneNumber :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r, EncFlow m r) => [Text] -> m [Person]
findPersonIdsByPhoneNumber phoneNumbers = do
  phoneNumbersHashes <- mapM getDbHash phoneNumbers
  let mbhashes = Just <$> phoneNumbersHashes
  findAllWithDb [Se.Is BeamP.mobileNumberHash $ Se.In mbhashes]

findPersonIdsByPhoneNumberAndMerchantId :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r, EncFlow m r) => Id Merchant -> [Text] -> m [Person]
findPersonIdsByPhoneNumberAndMerchantId (Id merchantId) phoneNumbers = do
  phoneNumbersHashes <- mapM getDbHash phoneNumbers
  let mbhashes = Just <$> phoneNumbersHashes
  findAllWithDb [Se.And [Se.Is BeamP.mobileNumberHash $ Se.In mbhashes, Se.Is BeamP.merchantId $ Se.Eq merchantId]]

findByEmail :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Maybe Text -> m (Maybe Person)
findByEmail email = findOneWithKV [Se.Is BeamP.email $ Se.Eq email]

findByEmailAndMerchantIdAndRole :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Maybe Text -> Id Merchant -> Role -> m (Maybe Person)
findByEmailAndMerchantIdAndRole email (Id merchantId) role_ = findOneWithKV [Se.And [Se.Is BeamP.email $ Se.Eq email, Se.Is BeamP.merchantId $ Se.Eq merchantId, Se.Is BeamP.role $ Se.Eq role_]]

getDriversList ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r) =>
  [DriverInformation] ->
  m [Person]
getDriversList driverInfos = findAllWithKV [Se.Is BeamP.id $ Se.In personsKeys]
  where
    personsKeys = getId <$> fetchDriverIDsFromInfo driverInfos

getDriverInformations ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r, CoreMetrics m) =>
  [DriverLocation] ->
  m [DriverInformation]
getDriverInformations driverLocations =
  findAllWithKV
    [ Se.And
        ( [Se.Is BeamDI.active $ Se.Eq True]
            <> [Se.Is BeamDI.driverId $ Se.In personKeys]
        )
    ]
  where
    personKeys = getId <$> fetchDriverIDsFromLocations driverLocations

data FullDriver = FullDriver
  { person :: Person,
    location :: DriverLocation,
    info :: DriverInformation,
    vehicle :: Vehicle
  }
  deriving (Generic)

findAllDriversByIdsFirstNameAsc ::
  (Functor m, MonadFlow m, LT.HasLocationService m r, CoreMetrics m, CacheFlow m r, EsqDBFlow m r, HasShortDurationRetryCfg r c) =>
  Id Merchant ->
  [Id Person] ->
  m [FullDriver]
findAllDriversByIdsFirstNameAsc _merchantId driverIds = do
  driverLocs <- LF.driversLocation driverIds
  driverInfos <- Int.getDriverInfos $ map ((.getId) . DDL.driverId) driverLocs
  vehicle <- Int.getVehicles driverInfos
  drivers <- Int.getDrivers vehicle
  return (linkArrays driverLocs driverInfos vehicle drivers)
  where
    linkArrays driverLocations driverInformations vehicles persons =
      let personHashMap = HashMap.fromList $ (\p -> (p.id, p)) <$> persons
          vehicleHashMap = HashMap.fromList $ (\v -> (v.driverId, v)) <$> vehicles
          driverInfoHashMap = HashMap.fromList $ (\di -> (di.driverId, di)) <$> driverInformations
       in mapMaybe (buildFullDriver personHashMap vehicleHashMap driverInfoHashMap) driverLocations

    buildFullDriver personHashMap vehicleHashMap driverInfoHashMap location = do
      let driverId' = location.driverId
      person <- HashMap.lookup driverId' personHashMap
      vehicle <- HashMap.lookup driverId' vehicleHashMap
      info <- HashMap.lookup driverId' driverInfoHashMap
      Just $ FullDriver person location info vehicle

data DriverInfosAndRideDetails = DriverInfosAndRideDetails
  { driverInfo :: DriverInformation,
    ride :: Ride.Ride
  }

getOnRideStuckDriverIds :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r, Log m) => UTCTime -> m [DriverInfosAndRideDetails]
getOnRideStuckDriverIds dbSyncInterVal = do
  rideDetails <- findAllWithDb [Se.Is BeamR.status $ Se.In [Ride.INPROGRESS, Ride.NEW]]
  let driverIds = Ride.driverId <$> rideDetails
  driverInfos <- findAllWithDb [Se.And [Se.Is BeamDI.onRide $ Se.Eq True, Se.Is BeamDI.updatedAt $ Se.LessThanOrEq dbSyncInterVal, Se.Is BeamDI.driverId $ Se.Not $ Se.In (getId <$> driverIds)]]
  return (linkArrays driverInfos rideDetails driverIds)
  where
    linkArrays driverInfos rideDetails driverIds =
      let driverInfosHashMap = HashMap.fromList $ (\p -> (p.driverId, p)) <$> driverInfos
          rideDetailsHashMap = HashMap.fromList $ (\v -> (v.driverId, v)) <$> rideDetails
       in mapMaybe (buildDriverInfosAndRideDetails driverInfosHashMap rideDetailsHashMap) driverIds

    buildDriverInfosAndRideDetails driverInfosHashMap rideDetailsHashMap driverId = do
      driverInfo <- HashMap.lookup driverId driverInfosHashMap
      rideDetail <- HashMap.lookup driverId rideDetailsHashMap
      Just $ DriverInfosAndRideDetails driverInfo rideDetail

fetchDriverIDsFromDriverQuotes :: [DriverQuote] -> [Id Person]
fetchDriverIDsFromDriverQuotes = map DriverQuote.driverId

fetchQuoteIdFromDriverQuotes :: [DriverQuote] -> [Text]
fetchQuoteIdFromDriverQuotes = map (.id.getId)

fetchDriverIDsFromLocations :: [DriverLocation] -> [Id Person]
fetchDriverIDsFromLocations = map DriverLocation.driverId

fetchDriverIDsFromInfo :: [DriverInformation] -> [Id Person]
fetchDriverIDsFromInfo = map DriverInfo.driverId

findAllDriverInformationWithSeConditions :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r, Log m) => [Se.Clause Postgres BeamDI.DriverInformationT] -> m [DriverInformation]
findAllDriverInformationWithSeConditions = findAllWithKV

findAllVehiclesWithSeConditions :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => [Se.Clause Postgres BeamV.VehicleT] -> m [Vehicle]
findAllVehiclesWithSeConditions = findAllWithKV

findAllBookingsWithSeConditions :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => [Se.Clause Postgres BeamB.BookingT] -> m [Booking.Booking]
findAllBookingsWithSeConditions = findAllWithKV

findAllDriverQuoteWithSeConditions :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => [Se.Clause Postgres BeamDQ.DriverQuoteT] -> m [DriverQuote]
findAllDriverQuoteWithSeConditions = findAllWithKV

findAllPersonWithSeConditionsNameAsc :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => [Se.Clause Postgres BeamP.PersonT] -> m [Person]
findAllPersonWithSeConditionsNameAsc conditions = findAllWithOptionsKV conditions (Se.Asc BeamP.firstName) Nothing Nothing

findAllPersonWithSeConditions :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => [Se.Clause Postgres BeamP.PersonT] -> m [Person]
findAllPersonWithSeConditions = findAllWithKV

data DriverWithRidesCount = DriverWithRidesCount
  { person :: Person,
    info :: DriverInformation,
    vehicle :: Maybe Vehicle,
    ridesCount :: Maybe Int
  }

fetchDriverInfo :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Merchant -> DMOC.MerchantOperatingCity -> Maybe (DbHash, Text) -> Maybe Text -> Maybe DbHash -> Maybe DbHash -> Maybe Text -> Maybe (Id Person) -> Maybe Text -> m (Maybe (Person, DriverInformation, Maybe Vehicle))
fetchDriverInfo merchant moCity mbMobileNumberDbHashWithCode mbVehicleNumber mbDlNumberHash mbRcNumberHash mbEmail mbPersonId mbOperatorBadgeToken = do
  dbConf <- getReplicaBeamConfig
  now <- getCurrentTime
  result <- L.runDB dbConf $
    L.findRows $
      B.select $
        B.filter_'
          ( \(person, _driverInfo, vehicle, driverLicense, _driverRCAssociation, vehicleRegistrationCertificate) ->
              person.merchantId B.==?. B.val_ merchant.id.getId
                B.&&?. (person.merchantOperatingCityId B.==?. B.val_ (Just $ getId moCity.id) B.||?. (B.sqlBool_ (B.isNothing_ person.merchantOperatingCityId) B.&&?. B.sqlBool_ (B.val_ (merchant.city == moCity.city))))
                B.&&?. maybe
                  (person.role B.==?. B.val_ Person.DRIVER)
                  (const $ person.role B.==?. B.val_ Person.BUS_DRIVER B.||?. person.role B.==?. B.val_ Person.BUS_CONDUCTOR)
                  mbOperatorBadgeToken
                B.&&?. maybe
                  (B.sqlBool_ $ B.val_ True)
                  ( \(mobileNumberDbHash, mobileCountryCode) ->
                      person.mobileCountryCode B.==?. B.val_ (Just mobileCountryCode)
                        B.&&?. (person.mobileNumberHash B.==?. B.val_ (Just mobileNumberDbHash) B.||?. person.alternateMobileNumberHash B.==?. B.val_ (Just mobileNumberDbHash))
                  )
                  mbMobileNumberDbHashWithCode
                B.&&?. maybe (B.sqlBool_ $ B.val_ True) (\vehicleNo -> vehicle.registrationNo B.==?. B.val_ (Just vehicleNo)) mbVehicleNumber
                B.&&?. maybe (B.sqlBool_ $ B.val_ True) (\dlNumberHash -> driverLicense.licenseNumberHash B.==?. B.val_ (Just dlNumberHash)) mbDlNumberHash
                B.&&?. maybe (B.sqlBool_ $ B.val_ True) (\rcNumberHash -> vehicleRegistrationCertificate.certificateNumberHash B.==?. B.val_ (Just rcNumberHash)) mbRcNumberHash
                B.&&?. maybe (B.sqlBool_ $ B.val_ True) (\email -> person.email B.==?. B.val_ (Just email)) mbEmail
                B.&&?. maybe (B.sqlBool_ $ B.val_ True) (\personId -> person.id B.==?. B.val_ (getId personId)) mbPersonId
                B.&&?. maybe (B.sqlBool_ $ B.val_ True) (\badgeToken -> person.operatorBadgeToken B.==?. B.val_ (Just badgeToken)) mbOperatorBadgeToken
          )
          do
            person <- B.all_ (BeamCommon.person BeamCommon.atlasDB)
            driverInfo <- B.join_' (BeamCommon.driverInformation BeamCommon.atlasDB) (\info' -> BeamP.id person B.==?. BeamDI.driverId info')
            vehicle <- B.leftJoin_' (B.all_ (BeamCommon.vehicle BeamCommon.atlasDB)) (\veh' -> BeamP.id person B.==?. BeamV.driverId veh')
            driverLicense <- B.leftJoin_' (B.all_ (BeamCommon.driverLicense BeamCommon.atlasDB)) (\dl' -> maybe (B.sqlBool_ $ B.val_ False) (\_ -> BeamP.id person B.==?. BeamDL.driverId dl') mbDlNumberHash)
            driverRCAssociation <- B.leftJoin_' (B.all_ (BeamCommon.driverRCAssociation BeamCommon.atlasDB)) (\drca' -> maybe (B.sqlBool_ $ B.val_ False) (\_ -> BeamP.id person B.==?. BeamDRCA.driverId drca' B.&&?. B.sqlBool_ (B.just_ (B.val_ now) B.<. BeamDRCA.associatedTill drca')) mbRcNumberHash)
            vehicleRegistrationCertificate <- B.leftJoin_' (B.all_ (BeamCommon.vehicleRegistrationCertificate BeamCommon.atlasDB)) (\vrc' -> maybe (B.sqlBool_ $ B.val_ False) (\_ -> BeamDRCA.rcId driverRCAssociation B.==?. B.just_ (BeamVRC.id vrc')) mbRcNumberHash)
            pure (person, driverInfo, vehicle, driverLicense, driverRCAssociation, vehicleRegistrationCertificate)
  res' <- case result of
    Right x -> do
      let persons = fmap fst' x
          driverInfos = fmap snd' x
          vehicles = fmap thd' x
      p <- catMaybes <$> mapM fromTType' persons
      di <- catMaybes <$> mapM fromTType' driverInfos
      v <- mapM (maybe (pure Nothing) fromTType') vehicles
      pure $ zip3 p di v
    Left _ -> pure []
  case (mbOperatorBadgeToken, res') of
    (Just badgeToken, (firstMatch, _, _) : rest)
      | any (\(other, _, _) -> other.id /= firstMatch.id) rest ->
        throwError . InvalidRequest $ "Multiple bus crew share operatorBadgeToken " <> badgeToken
    _ -> pure ()
  pure $ listToMaybe res'
  where
    fst' (x, _, _, _, _, _) = x
    snd' (_, x, _, _, _, _) = x
    thd' (_, _, x, _, _, _) = x

findByRoleAndMobileNumberAndMerchantId :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r, EncFlow m r) => Role -> Text -> Text -> Id Merchant -> m (Maybe Person)
findByRoleAndMobileNumberAndMerchantId role_ countryCode mobileNumber (Id merchantId) = do
  mobileNumberDbHash <- getDbHash mobileNumber
  findOneWithKV
    [ Se.And
        [ Se.Is BeamP.role $ Se.Eq role_,
          Se.Is BeamP.mobileCountryCode $ Se.Eq $ Just countryCode,
          Se.Is BeamP.mobileNumberHash $ Se.Eq $ Just mobileNumberDbHash,
          Se.Is BeamP.merchantId $ Se.Eq merchantId
        ]
    ]

findByMobileNumberAndMerchantId :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Text -> DbHash -> Id Merchant -> m (Maybe Person)
findByMobileNumberAndMerchantId countryCode mobileNumberHash (Id merchantId) =
  findOneWithKV
    [ Se.And
        [ Se.Is BeamP.mobileCountryCode $ Se.Eq $ Just countryCode,
          Se.Is BeamP.mobileNumberHash $ Se.Eq $ Just mobileNumberHash,
          Se.Is BeamP.merchantId $ Se.Eq merchantId
        ]
    ]

findByMobileNumberAndMerchantAndRole :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Text -> DbHash -> Id Merchant -> Role -> m (Maybe Person)
findByMobileNumberAndMerchantAndRole countryCode mobileNumberHash (Id merchantId) mbRole =
  findOneWithKV
    [ Se.And
        [ Se.Is BeamP.mobileCountryCode $ Se.Eq $ Just countryCode,
          Se.Is BeamP.merchantId $ Se.Eq merchantId,
          Se.Or [Se.Is BeamP.mobileNumberHash $ Se.Eq $ Just mobileNumberHash, Se.Is BeamP.alternateMobileNumberHash $ Se.Eq $ Just mobileNumberHash],
          Se.Is BeamP.role $ Se.Eq mbRole
        ]
    ]

findByMobileNumberAndMerchantAndRoles :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Text -> DbHash -> Id Merchant -> [Role] -> m (Maybe Person)
findByMobileNumberAndMerchantAndRoles countryCode mobileNumberHash (Id merchantId) roles =
  findOneWithKV
    [ Se.And
        [ Se.Is BeamP.mobileCountryCode $ Se.Eq $ Just countryCode,
          Se.Is BeamP.merchantId $ Se.Eq merchantId,
          Se.Or [Se.Is BeamP.mobileNumberHash $ Se.Eq $ Just mobileNumberHash, Se.Is BeamP.alternateMobileNumberHash $ Se.Eq $ Just mobileNumberHash],
          Se.Is BeamP.role $ Se.In roles
        ]
    ]

findAllByMobileNumberAndMerchantAndRoles :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Text -> DbHash -> Id Merchant -> [Role] -> m [Person]
findAllByMobileNumberAndMerchantAndRoles countryCode mobileNumberHash (Id merchantId) roles =
  findAllWithKV
    [ Se.And
        [ Se.Is BeamP.mobileCountryCode $ Se.Eq $ Just countryCode,
          Se.Is BeamP.merchantId $ Se.Eq merchantId,
          Se.Or [Se.Is BeamP.mobileNumberHash $ Se.Eq $ Just mobileNumberHash, Se.Is BeamP.alternateMobileNumberHash $ Se.Eq $ Just mobileNumberHash],
          Se.Is BeamP.role $ Se.In roles
        ]
    ]

updatePersonName :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Person -> Maybe Text -> Maybe Text -> m ()
updatePersonName (Id personId) mbFirstName mbLastName = do
  now <- getCurrentTime
  updateOneWithKV
    ( [Se.Set BeamP.updatedAt now]
        <> [Se.Set BeamP.firstName $ (fromJust mbFirstName) | isJust mbFirstName]
        <> [Se.Set BeamP.lastName $ mbLastName | isJust mbLastName]
    )
    [Se.Is BeamP.id (Se.Eq personId)]

updatePersonRole :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Person -> Role -> m ()
updatePersonRole (Id personId) role = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamP.role role,
      Se.Set BeamP.updatedAt now
    ]
    [Se.Is BeamP.id (Se.Eq personId)]

updatePersonRec :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r, Redis.HedisFlow m r, Redis.HedisLTSFlowEnv r) => Id Person -> Person -> m ()
updatePersonRec (Id personId) person = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamP.firstName $ person.firstName,
      Se.Set BeamP.middleName $ person.middleName,
      Se.Set BeamP.lastName $ person.lastName,
      Se.Set BeamP.role $ person.role,
      Se.Set BeamP.gender $ person.gender,
      Se.Set BeamP.email $ person.email,
      Se.Set BeamP.hometown $ person.hometown,
      Se.Set BeamP.languagesSpoken $ person.languagesSpoken,
      Se.Set BeamP.identifier $ person.identifier,
      Se.Set BeamP.language $ person.language,
      Se.Set BeamP.deviceToken $ person.deviceToken,
      Se.Set BeamP.merchantId $ getId person.merchantId,
      Se.Set BeamP.description $ person.description,
      Se.Set BeamP.updatedAt now,
      Se.Set BeamP.clientSdkVersion (versionToText <$> person.clientSdkVersion),
      Se.Set BeamP.reactBundleVersion $ person.reactBundleVersion,
      Se.Set BeamP.clientFeatures person.clientFeatures,
      Se.Set BeamP.clientBundleVersion (versionToText <$> person.clientBundleVersion),
      Se.Set BeamP.clientConfigVersion (versionToText <$> person.clientConfigVersion),
      Se.Set BeamP.clientOsVersion (deviceVersion <$> person.clientDevice),
      Se.Set BeamP.clientOsType (deviceType <$> person.clientDevice),
      Se.Set BeamP.clientModelName (deviceModel <$> person.clientDevice),
      Se.Set BeamP.clientManufacturer (deviceManufacturer =<< person.clientDevice),
      Se.Set BeamP.backendConfigVersion (versionToText <$> person.backendConfigVersion),
      Se.Set BeamP.backendAppVersion (person.backendAppVersion),
      Se.Set BeamP.cloudType person.cloudType
    ]
    [Se.Is BeamP.id (Se.Eq personId)]
  LTSSync.syncDriverPoolDataToLTS (Id personId) $
    LTSSync.emptyUpdate
      { LTSSync.language = LTSSync.Set person.language,
        LTSSync.gender = LTSSync.Set person.gender,
        LTSSync.deviceToken = LTSSync.Set person.deviceToken,
        LTSSync.clientSdkVersion = LTSSync.Set person.clientSdkVersion,
        LTSSync.clientBundleVersion = LTSSync.Set person.clientBundleVersion,
        LTSSync.clientConfigVersion = LTSSync.Set person.clientConfigVersion,
        LTSSync.clientDevice = LTSSync.Set person.clientDevice,
        LTSSync.cloudType = LTSSync.Set person.cloudType
      }

updateLanguage :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Person -> KET.Language -> m ()
updateLanguage personId lang = do
  now <- getCurrentTime
  updateWithKV
    [ Se.Set BeamP.language $ Just lang,
      Se.Set BeamP.updatedAt now
    ]
    [Se.Is BeamP.id $ Se.Eq $ getId personId]

updatePersonVersionsAndMerchantOperatingCity ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r, Redis.HedisFlow m r, Redis.HedisLTSFlowEnv r) =>
  Person ->
  Maybe Version ->
  Maybe Version ->
  Maybe Version ->
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  Id DMOC.MerchantOperatingCity ->
  Maybe CloudType ->
  m ()
updatePersonVersionsAndMerchantOperatingCity person mbBundleVersion mbClientVersion mbConfigVersion mbReactBundleVersion mbClientId mbDevice' mbBackendApp city cloudType = do
  let mbDevice = getDeviceFromText mbDevice'
  let isBundleDataPresent = isJust mbBundleVersion || isJust mbClientVersion || isJust mbDevice' || isJust mbConfigVersion || isJust mbReactBundleVersion || isJust cloudType
  let isAnyMismatchPresent = or [person.clientBundleVersion /= mbBundleVersion, person.clientSdkVersion /= mbClientVersion, person.clientConfigVersion /= mbConfigVersion, person.reactBundleVersion /= mbReactBundleVersion, person.clientDevice /= mbDevice, person.backendAppVersion /= mbBackendApp, person.merchantOperatingCityId /= city, person.cloudType /= cloudType]
  when (isBundleDataPresent && isAnyMismatchPresent) $ do
    now <- getCurrentTime
    let mbBundleVersionText = versionToText <$> (mbBundleVersion <|> person.clientBundleVersion)
        mbClientVersionText = versionToText <$> (mbClientVersion <|> person.clientSdkVersion)
        mbConfigVersionText = versionToText <$> (mbConfigVersion <|> person.clientConfigVersion)
        mbReactBundleVersionText = mbReactBundleVersion <|> person.reactBundleVersion
        mbOsVersion = deviceVersion <$> (mbDevice <|> person.clientDevice)
        mbOsType = deviceType <$> (mbDevice <|> person.clientDevice)
        mbModelName = deviceModel <$> (mbDevice <|> person.clientDevice)
        mbClientId' = mbClientId <|> person.clientId
        mbManufacturer = deviceManufacturer =<< (mbDevice <|> person.clientDevice)
    updateOneWithKV
      [ Se.Set BeamP.clientSdkVersion mbClientVersionText,
        Se.Set BeamP.clientBundleVersion mbBundleVersionText,
        Se.Set BeamP.clientConfigVersion mbConfigVersionText,
        Se.Set BeamP.reactBundleVersion mbReactBundleVersionText,
        Se.Set BeamP.clientOsVersion mbOsVersion,
        Se.Set BeamP.clientOsType mbOsType,
        Se.Set BeamP.clientId mbClientId',
        Se.Set BeamP.clientModelName mbModelName,
        Se.Set BeamP.clientManufacturer mbManufacturer,
        Se.Set BeamP.backendAppVersion mbBackendApp,
        Se.Set BeamP.updatedAt now,
        Se.Set BeamP.merchantOperatingCityId $ Just city.getId,
        Se.Set BeamP.cloudType cloudType
      ]
      [Se.Is BeamP.id (Se.Eq $ getId person.id)]
    LTSSync.syncDriverPoolDataToLTS (cast person.id) $
      LTSSync.emptyUpdate
        { LTSSync.clientSdkVersion = LTSSync.Set (mbClientVersion <|> person.clientSdkVersion),
          LTSSync.clientBundleVersion = LTSSync.Set (mbBundleVersion <|> person.clientBundleVersion),
          LTSSync.clientConfigVersion = LTSSync.Set (mbConfigVersion <|> person.clientConfigVersion),
          LTSSync.clientDevice = LTSSync.Set (mbDevice <|> person.clientDevice),
          LTSSync.cloudType = LTSSync.Set cloudType
        }

updateCloudType :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r, Redis.HedisFlow m r, Redis.HedisLTSFlowEnv r) => Maybe CloudType -> Id Person -> m ()
updateCloudType cloudType (Id personId) = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamP.cloudType cloudType,
      Se.Set BeamP.updatedAt now
    ]
    [Se.Is BeamP.id (Se.Eq personId)]
  LTSSync.syncDriverPoolDataToLTS (Id personId) $
    LTSSync.emptyUpdate {LTSSync.cloudType = LTSSync.Set cloudType}

updateAlternateMobileNumberAndCode :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Person -> m ()
updateAlternateMobileNumberAndCode person = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamP.alternateMobileNumberEncrypted (person.alternateMobileNumber <&> unEncrypted . (.encrypted)),
      Se.Set BeamP.alternateMobileNumberHash (person.alternateMobileNumber <&> (.hash)),
      Se.Set BeamP.updatedAt now
    ]
    [Se.Is BeamP.id (Se.Eq $ getId person.id)]

findAllPersonWithDriverInfos :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => [DriverInformation] -> Id Merchant -> m [Person]
findAllPersonWithDriverInfos dInfos merchantId = findAllWithKV [Se.And [Se.Is BeamP.id $ Se.In (getId . DriverInfo.driverId <$> dInfos), Se.Is BeamP.merchantId $ Se.Eq (getId merchantId)]]

findAllPersonAndDriverInfoWithDriverIds :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => [Id Person] -> m [(Person, DriverInformation)]
findAllPersonAndDriverInfoWithDriverIds driverIds = do
  let allDriverIds = map (\driverId -> driverId.getId) driverIds
  dbConf <- getReplicaBeamConfig
  result <- L.runDB dbConf $
    L.findRows $
      B.select $
        B.filter_'
          ( \(person, _) ->
              B.sqlBool_ $ person.id `B.in_` (B.val_ <$> allDriverIds)
          )
          do
            person <- B.all_ (BeamCommon.person BeamCommon.atlasDB)
            driverInfo <- B.join_' (BeamCommon.driverInformation BeamCommon.atlasDB) (\info' -> BeamP.id person B.==?. BeamDI.driverId info')
            pure (person, driverInfo)
  case result of
    Right x -> do
      let persons = fmap fst x
          driverInfos = fmap snd x
      p <- catMaybes <$> mapM fromTType' persons
      di <- catMaybes <$> mapM fromTType' driverInfos
      pure $ zip p di
    Left _ -> pure []

updateMediaId :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Person -> Maybe (Id MediaFile) -> m ()
updateMediaId (Id driverId) faceImageId = do
  now <- getCurrentTime
  updateOneWithKV [Se.Set BeamP.faceImageId (getId <$> faceImageId), Se.Set BeamP.updatedAt now] [Se.Is BeamP.id $ Se.Eq driverId]

updateQrMediaId :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Person -> Maybe (Id MediaFile) -> m ()
updateQrMediaId (Id driverId) qrImageId = do
  now <- getCurrentTime
  updateOneWithKV [Se.Set BeamP.qrImageId (getId <$> qrImageId), Se.Set BeamP.updatedAt now] [Se.Is BeamP.id $ Se.Eq driverId]

findAllMerchantIdByPhoneNo :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Text -> DbHash -> m [Person]
findAllMerchantIdByPhoneNo countryCode mobileNumberHash =
  findAllWithKV
    [ Se.And
        [ Se.Is BeamP.mobileCountryCode $ Se.Eq $ Just countryCode,
          Se.Or [Se.Is BeamP.mobileNumberHash $ Se.Eq $ Just mobileNumberHash, Se.Is BeamP.alternateMobileNumberHash $ Se.Eq $ Just mobileNumberHash]
        ]
    ]

updateMerchantOperatingCityId :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Person -> Id DMOC.MerchantOperatingCity -> m ()
updateMerchantOperatingCityId (Id driverId) (Id opCityId) = updateWithKV [Se.Set BeamP.merchantOperatingCityId (Just opCityId)] [Se.Is BeamP.id $ Se.Eq driverId]

updateMobileNumberAndCode :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r, EncFlow m r) => Person -> m ()
updateMobileNumberAndCode person = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamP.mobileCountryCode $ person.mobileCountryCode,
      Se.Set BeamP.mobileNumberEncrypted $ person.mobileNumber <&> unEncrypted . (.encrypted),
      Se.Set BeamP.mobileNumberHash $ person.mobileNumber <&> (.hash),
      Se.Set BeamP.updatedAt now
    ]
    [Se.Is BeamP.id (Se.Eq $ getId person.id)]

updatePersonDetails :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r, EncFlow m r, Redis.HedisLTSFlowEnv r) => Person -> m ()
updatePersonDetails person = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamP.firstName $ person.firstName,
      Se.Set BeamP.lastName $ person.lastName,
      Se.Set BeamP.gender $ person.gender,
      Se.Set BeamP.mobileCountryCode $ person.mobileCountryCode,
      Se.Set BeamP.mobileNumberEncrypted $ person.mobileNumber <&> unEncrypted . (.encrypted),
      Se.Set BeamP.email $ person.email,
      Se.Set BeamP.emailVerified $ person.emailVerified,
      Se.Set BeamP.emailSource $ person.emailSource,
      Se.Set BeamP.mobileNumberHash $ person.mobileNumber <&> (.hash),
      Se.Set BeamP.updatedAt now
    ]
    [Se.Is BeamP.id (Se.Eq $ getId person.id)]
  LTSSync.syncDriverPoolDataToLTS (cast person.id) $
    LTSSync.emptyUpdate {LTSSync.gender = LTSSync.Set person.gender}

updateFleetOwnerDetails :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r, EncFlow m r) => Id Person -> Person -> m ()
updateFleetOwnerDetails (Id personId) req = do
  now <- getCurrentTime
  updateOneWithKV
    ( [Se.Set BeamP.updatedAt now]
        <> [Se.Set BeamP.firstName req.firstName]
        <> [Se.Set BeamP.lastName req.lastName | isJust req.lastName]
        <> [Se.Set BeamP.mobileCountryCode req.mobileCountryCode | isJust req.mobileCountryCode]
        <> [Se.Set BeamP.mobileNumberEncrypted $ req.mobileNumber <&> unEncrypted . (.encrypted) | isJust req.mobileNumber]
        <> [Se.Set BeamP.mobileNumberHash (req.mobileNumber <&> (.hash)) | isJust req.mobileNumber]
        <> [Se.Set BeamP.email req.email | isJust req.email]
        <> [Se.Set BeamP.emailVerified req.emailVerified | isJust req.email]
        <> [Se.Set BeamP.emailSource req.emailSource | isJust req.email]
    )
    [Se.Is BeamP.id (Se.Eq personId)]

clearDeviceTokenByPersonId :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r, Redis.HedisFlow m r, Redis.HedisLTSFlowEnv r) => Id Person -> m ()
clearDeviceTokenByPersonId personId = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamP.deviceToken Nothing,
      Se.Set BeamP.updatedAt now
    ]
    [ Se.Is BeamP.id $ Se.Eq $ getId personId
    ]
  LTSSync.syncDriverPoolDataToLTS (cast personId) $
    LTSSync.emptyUpdate {LTSSync.deviceToken = LTSSync.Set Nothing}

updateMobileNumberByPersonId :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Id Person -> EncryptedHashedField 'AsEncrypted Text -> DbHash -> Text -> m ()
updateMobileNumberByPersonId (Id personId) encMobile mobileNumberHash mobileCountryCode = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamP.updatedAt now,
      Se.Set BeamP.mobileNumberEncrypted (Just $ unEncrypted (encMobile.encrypted)),
      Se.Set BeamP.mobileNumberHash (Just mobileNumberHash),
      Se.Set BeamP.mobileCountryCode (Just mobileCountryCode)
    ]
    [Se.Is BeamP.id (Se.Eq personId)]

updateEmailByPersonId :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Id Person -> Text -> m ()
updateEmailByPersonId (Id personId) email = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamP.updatedAt now,
      Se.Set BeamP.email (Just email),
      Se.Set BeamP.emailVerified (Just False),
      Se.Set BeamP.emailSource Nothing
    ]
    [Se.Is BeamP.id (Se.Eq personId)]

updateVerifiedEmail :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Id Person -> Text -> EmailSource -> m ()
updateVerifiedEmail (Id personId) email emailSource = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamP.updatedAt now,
      Se.Set BeamP.email (Just email),
      Se.Set BeamP.emailVerified (Just True),
      Se.Set BeamP.emailSource (Just emailSource)
    ]
    [Se.Is BeamP.id (Se.Eq personId)]

clearEmail :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Id Person -> m ()
clearEmail (Id personId) = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamP.updatedAt now,
      Se.Set BeamP.email Nothing,
      Se.Set BeamP.emailVerified Nothing,
      Se.Set BeamP.emailSource Nothing
    ]
    [Se.Is BeamP.id (Se.Eq personId)]

updatePersonMobileByFleetRole :: (MonadFlow m, EsqDBFlow m r) => Text -> EncryptedHashed Text -> m ()
updatePersonMobileByFleetRole personId encMobileNumber = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamP.mobileNumberEncrypted $ Just $ unEncrypted encMobileNumber.encrypted,
      Se.Set BeamP.mobileNumberHash $ Just encMobileNumber.hash,
      Se.Set BeamP.updatedAt now
    ]
    [ Se.Is BeamP.id $ Se.Eq personId,
      Se.Is BeamP.role $ Se.Eq Person.FLEET_OWNER
    ]

updateMerchantIdAndCityId :: (MonadFlow m, EsqDBFlow m r) => Id Person -> Id Merchant -> Id DMOC.MerchantOperatingCity -> m ()
updateMerchantIdAndCityId personId merchantId merchantOperatingCityId = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamP.merchantId (getId merchantId),
      Se.Set BeamP.merchantOperatingCityId (Just $ getId merchantOperatingCityId),
      Se.Set BeamP.updatedAt now
    ]
    [ Se.Is BeamP.id $ Se.Eq $ getId personId
    ]

findByMobileNumberAndMerchant :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => DbHash -> Id Merchant -> m (Maybe Person)
findByMobileNumberAndMerchant mobileNumberHash (Id merchantId) =
  findOneWithKV
    [ Se.And
        [ Se.Is BeamP.mobileNumberHash $ Se.Eq (Just mobileNumberHash),
          Se.Is BeamP.merchantId $ Se.Eq merchantId
        ]
    ]

findAllByMobileNumberAndMerchant :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => DbHash -> Id Merchant -> m [Person]
findAllByMobileNumberAndMerchant mobileNumberHash (Id merchantId) =
  findAllWithKV
    [ Se.And
        [ Se.Is BeamP.mobileNumberHash $ Se.Eq (Just mobileNumberHash),
          Se.Is BeamP.merchantId $ Se.Eq merchantId
        ]
    ]

findByMobileNumberAndMerchantWithCountryCode :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Text -> DbHash -> Id Merchant -> m (Maybe Person)
findByMobileNumberAndMerchantWithCountryCode mobileCountryCode mobileNumberHash (Id merchantId) =
  findOneWithKV
    [ Se.And
        [ Se.Is BeamP.mobileCountryCode $ Se.Eq (Just mobileCountryCode),
          Se.Is BeamP.mobileNumberHash $ Se.Eq (Just mobileNumberHash),
          Se.Is BeamP.merchantId $ Se.Eq merchantId
        ]
    ]

-- Wrapper for src-read-only function with LTS sync

updateDeviceToken :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r, Redis.HedisFlow m r, Redis.HedisLTSFlowEnv r) => Maybe FCM.FCMRecipientToken -> Id Person -> m ()
updateDeviceToken token personId = do
  now <- getCurrentTime
  updateOneWithKV [Se.Set BeamP.deviceToken token, Se.Set BeamP.updatedAt now] [Se.Is BeamP.id $ Se.Eq (getId personId)]
  LTSSync.syncDriverPoolDataToLTS (cast personId) $
    LTSSync.emptyUpdate {LTSSync.deviceToken = LTSSync.Set token}

updateDriverTag :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r, Redis.HedisFlow m r, Redis.HedisLTSFlowEnv r) => Maybe [LYT.TagNameValueExpiry] -> Id Person -> m ()
updateDriverTag driverTag personId = do
  now <- getCurrentTime
  mbPerson <- findOneWithKV [Se.Is BeamP.id $ Se.Eq (getId personId)]
  updateOneWithKV [Se.Set BeamP.driverTag (Yudhishthira.tagsNameValueExpiryToTType driverTag), Se.Set BeamP.updatedAt now] [Se.Is BeamP.id $ Se.Eq (getId personId)]
  -- keeps the city's NY-fleet set (read by the corporate-shuttle allocator) in step with the tags
  whenJust mbPerson $ \person ->
    when (person.role == Person.DRIVER) $
      CQNyOwnedDrivers.syncDriver person.merchantOperatingCityId personId person.driverTag driverTag
  LTSSync.syncDriverPoolDataToLTS (cast personId) $
    LTSSync.emptyUpdate {LTSSync.driverTag = LTSSync.Set driverTag}
  CQCoinsConfig.clearDriverIncentiveConfigHashForDriver personId

findByOperatorBadgeTokenAndMerchantId ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r) =>
  Maybe Text ->
  Id Merchant ->
  m (Maybe Person)
findByOperatorBadgeTokenAndMerchantId operatorBadgeToken (Id merchantId) =
  findOneWithKV
    [ Se.And
        [ Se.Is BeamP.operatorBadgeToken $ Se.Eq operatorBadgeToken,
          Se.Is BeamP.merchantId $ Se.Eq merchantId
        ]
    ]

-- | A city's drivers carrying a tag of this name (person.driver_tag, any value, expired or not: the caller applies the
-- tag's rules). The corporate shuttle reads its NYOwned fleet here, wherever its drivers are and online or not.
-- The tag name is matched as a LIKE prefix, so only a plain name is accepted.
findAllDriversWithTagNameInCity :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id DMOC.MerchantOperatingCity -> Text -> m [Person]
findAllDriversWithTagNameInCity cityId tagName =
  if T.null tagName || not (T.all isAlphaNum tagName)
    then pure []
    else do
      dbConf <- getReplicaBeamConfig
      result <- L.runDB dbConf $
        L.findRows $
          B.select $
            B.filter_'
              ( \person ->
                  person.merchantOperatingCityId B.==?. B.val_ (Just cityId.getId)
                    B.&&?. person.role B.==?. B.val_ Person.DRIVER
                    B.&&?. B.sqlBool_ (B.customExpr_ (fromString (T.unpack ("EXISTS (SELECT 1 FROM unnest(driver_tag) AS driver_tag_value WHERE driver_tag_value LIKE '" <> tagName <> "#%')"))))
              )
              do
                B.all_ (BeamCommon.person BeamCommon.atlasDB)
      case result of
        Right persons -> catMaybes <$> mapM fromTType' persons
        Left err -> do
          logError $ "findAllDriversWithTagNameInCity " <> tagName <> ": " <> show err
          pure []
