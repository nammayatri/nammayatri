-- | Filter-driven query plans for the dashboard driver grid.
--
--   The old shape always joined person ⋈ driver_information ⟕ vehicle and filtered afterwards, so
--   every request paid for the full three-table join even when the caller had supplied an exact
--   identifier. Here the table carrying the most selective filter drives the query, the other
--   tables that carry a filter are applied as correlated EXISTS (Postgres plans these as
--   semi-joins, so they cost a join without widening the row or multiplying it), and the tables
--   needed only for the response are fetched afterwards by id in one batch each.
--
--   Driving table, by filter set (⋈ DI = driver_information joined by primary key, carrying its
--   filters, because the grid orders by its docsVerificationStatusUpdatedAt):
--
--   > no filter                        DI     : Person, FDA, Vehicle
--   > phoneNumber (exact)              Person ⋈ DI : FDA, Vehicle
--   >   + approval                     Person ⋈ DI : FDA, Vehicle
--   >   + approval + fleetOwnerId      Person ⋈ DI . FDA : Vehicle
--   >   + fleetOwnerId                 Person ⋈ DI . FDA : Vehicle
--   > name (partial)                   Person ⋈ DI : FDA, Vehicle
--   >   + approval                     Person ⋈ DI : FDA, Vehicle
--   > vehicleNumber (exact)            Vehicle ⋈ DI : Person, FDA
--   >   + approval                     Vehicle ⋈ DI : Person, FDA
--   > approval                         DI     : Person, FDA, Vehicle
--   >   + fleetOwnerId                 DI . FDA : Person, Vehicle
--   > fleetOwnerId                     FDA    : Person, DI, Vehicle
--   > consentPending (no fleetOwnerId) DI . FDA : Person, Vehicle
--
--   The merchant / operating-city scope is applied to whichever table drives, which is what lets
--   the per-table (city, ...) indexes be used. Ordering is docsVerificationStatusUpdatedAt (newest first,
--   NULLs last; fleet_driver_association carries a copy), then the driving table's createdAt.
module Storage.Queries.OnboardingList.DriverList
  ( DriverListFilters (..),
    emptyDriverListFilters,
    findDrivers,
  )
where

import qualified Data.HashMap.Strict as HM
import Data.Text (toLower)
import qualified Database.Beam as B
import Database.Beam.Postgres (Postgres)
import Domain.Types.DriverInformation (DriverInformation)
import qualified Domain.Types.DriverInformation as DriverInfo
import Domain.Types.Merchant (Merchant)
import qualified Domain.Types.MerchantOperatingCity as DMOC
import Domain.Types.Person (Person)
import Domain.Types.Vehicle (Vehicle)
import qualified Domain.Types.Vehicle as Fields
import qualified EulerHS.Language as L
import Kernel.Beam.Functions
import Kernel.External.Encryption (DbHash)
import Kernel.Prelude
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified Storage.Beam.Common as BeamCommon
import qualified Storage.Beam.DriverInformation as BeamDI
import qualified Storage.Beam.FleetDriverAssociation as BeamFDA
import qualified Storage.Beam.Person as BeamP
import qualified Storage.Beam.Vehicle as BeamV
import qualified Storage.Queries.DriverInformationExtra as QDIExtra
import qualified Storage.Queries.PersonExtra as QPersonExtra
import qualified Storage.Queries.VehicleExtra as QVehicleExtra
import qualified Tools.Fields as Fields

data DriverListFilters = DriverListFilters
  { dlfVerified :: Maybe Bool,
    dlfEnabled :: Maybe Bool,
    dlfBlocked :: Maybe Bool,
    dlfSubscribed :: Maybe Bool,
    dlfPhoneHash :: Maybe DbHash,
    dlfVehicleNumber :: Maybe Text,
    dlfNameSearch :: Maybe Text,
    dlfEmailSearch :: Maybe Text,
    dlfApproval :: Maybe (Maybe Bool),
    dlfOnboardingAs :: Maybe DriverInfo.OnboardingAs,
    dlfFleetOwnerId :: Maybe Text,
    dlfFleetSeeker :: Maybe Bool,
    -- | Just True: only pending fleet links (unexpired, not yet active); Just False: only active links.
    dlfConsentPending :: Maybe Bool,
    dlfFrom :: Maybe UTCTime,
    dlfTo :: Maybe UTCTime
  }

emptyDriverListFilters :: DriverListFilters
emptyDriverListFilters =
  DriverListFilters
    { dlfVerified = Nothing,
      dlfEnabled = Nothing,
      dlfBlocked = Nothing,
      dlfSubscribed = Nothing,
      dlfPhoneHash = Nothing,
      dlfVehicleNumber = Nothing,
      dlfNameSearch = Nothing,
      dlfEmailSearch = Nothing,
      dlfApproval = Nothing,
      dlfOnboardingAs = Nothing,
      dlfFleetOwnerId = Nothing,
      dlfFleetSeeker = Nothing,
      dlfConsentPending = Nothing,
      dlfFrom = Nothing,
      dlfTo = Nothing
    }

data DrivingTable = DriveVehicle | DrivePerson | DriveDriverInfo | DriveFleetAssoc

isFleetSeeker :: DriverListFilters -> Bool
isFleetSeeker f = f.dlfFleetSeeker == Just True

-- | Filters that need the driver's current fleet association.
hasFleetAssocFilter :: DriverListFilters -> Bool
hasFleetAssocFilter f = isJust f.dlfFleetOwnerId || isJust f.dlfConsentPending

hasDriverInfoFilter :: DriverListFilters -> Bool
hasDriverInfoFilter f =
  any isJust [f.dlfVerified, f.dlfEnabled, f.dlfBlocked, f.dlfSubscribed]
    || isJust f.dlfApproval
    || isJust f.dlfOnboardingAs
    || isFleetSeeker f
    || isJust f.dlfFrom
    || isJust f.dlfTo

hasPersonFilter :: DriverListFilters -> Bool
hasPersonFilter f = isJust f.dlfPhoneHash || isJust f.dlfNameSearch || isJust f.dlfEmailSearch

drivingTable :: DriverListFilters -> DrivingTable
drivingTable f
  | isFleetSeeker f = DriveDriverInfo
  | isJust f.dlfVehicleNumber = DriveVehicle
  | hasPersonFilter f = DrivePerson
  | hasDriverInfoFilter f = DriveDriverInfo
  | isJust f.dlfFleetOwnerId = DriveFleetAssoc
  | otherwise = DriveDriverInfo

personMatches :: Merchant -> DMOC.MerchantOperatingCity -> DriverListFilters -> BeamP.PersonT (B.QGenExpr B.QValueContext Postgres s) -> B.QGenExpr B.QValueContext Postgres s B.SqlBool
personMatches merchant opCity f person =
  person.merchantId B.==?. B.val_ (getId merchant.id)
    B.&&?. person.merchantOperatingCityId B.==?. B.val_ (Just $ getId opCity.id)
    B.&&?. maybe (B.sqlBool_ $ B.val_ True) (\phoneHash -> person.mobileNumberHash B.==?. B.val_ (Just phoneHash)) f.dlfPhoneHash
    B.&&?. maybe
      (B.sqlBool_ $ B.val_ True)
      ( \name ->
          let pat = B.val_ ("%" <> name <> "%")
           in B.sqlBool_ $
                B.like_ person.firstName pat
                  B.||. B.like_ (B.coalesce_ [person.middleName] (B.val_ "")) pat
                  B.||. B.like_ (B.coalesce_ [person.lastName] (B.val_ "")) pat
      )
      f.dlfNameSearch
    B.&&?. maybe
      (B.sqlBool_ $ B.val_ True)
      (\email -> B.sqlBool_ $ B.like_ (B.lower_ (B.coalesce_ [person.email] (B.val_ ""))) (B.val_ ("%" <> toLower email <> "%")))
      f.dlfEmailSearch

driverInfoMatches :: DriverListFilters -> BeamDI.DriverInformationT (B.QGenExpr B.QValueContext Postgres s) -> B.QGenExpr B.QValueContext Postgres s B.SqlBool
driverInfoMatches f driverInfo =
  maybe (B.sqlBool_ $ B.val_ True) (\verified -> driverInfo.verified B.==?. B.val_ verified) f.dlfVerified
    B.&&?. maybe (B.sqlBool_ $ B.val_ True) (\enabled -> driverInfo.enabled B.==?. B.val_ enabled) f.dlfEnabled
    B.&&?. maybe (B.sqlBool_ $ B.val_ True) (\blocked -> driverInfo.blocked B.==?. B.val_ blocked) f.dlfBlocked
    B.&&?. maybe (B.sqlBool_ $ B.val_ True) (\subscribed -> driverInfo.subscribed B.==?. B.val_ subscribed) f.dlfSubscribed
    B.&&?. maybe (B.sqlBool_ $ B.val_ True) (\onboardingAs -> driverInfo.onboardingAs B.==?. B.val_ (Just onboardingAs)) f.dlfOnboardingAs
    B.&&?. (if isFleetSeeker f then driverInfo.onboardingAs B.==?. B.val_ (Just DriverInfo.FLEET_DRIVER) else B.sqlBool_ $ B.val_ True)
    B.&&?. ( case f.dlfApproval of
               Nothing -> B.sqlBool_ $ B.val_ True
               Just Nothing -> B.sqlBool_ (B.isNothing_ driverInfo.approved) B.&&?. driverInfo.verified B.==?. B.val_ True
               Just (Just approved) -> driverInfo.approved B.==?. B.val_ (Just approved)
           )
    B.&&?. maybe (B.sqlBool_ $ B.val_ True) (\fromTime -> B.sqlBool_ $ B.coalesce_ [driverInfo.docsVerificationStatusUpdatedAt] driverInfo.createdAt B.>=. B.val_ fromTime) f.dlfFrom
    B.&&?. maybe (B.sqlBool_ $ B.val_ True) (\toTime -> B.sqlBool_ $ B.coalesce_ [driverInfo.docsVerificationStatusUpdatedAt] driverInfo.createdAt B.<=. B.val_ toTime) f.dlfTo

-- | Scope applied when driver_information drives, so the (city, verified, approved, enabled) index
--   is usable without reaching into person. Rows with no city are not taken as the merchant's default
--   city: that made the list read every merchant's NULL-city rows, and the old rows have their city
--   filled from person.
driverInfoScoped :: Merchant -> DMOC.MerchantOperatingCity -> BeamDI.DriverInformationT (B.QGenExpr B.QValueContext Postgres s) -> B.QGenExpr B.QValueContext Postgres s B.SqlBool
driverInfoScoped merchant opCity driverInfo =
  driverInfo.merchantId B.==?. B.val_ (Just $ getId merchant.id)
    B.&&?. driverInfo.merchantOperatingCityId B.==?. B.val_ (Just $ getId opCity.id)

-- | An association is only current if it has not lapsed: a NULL or past associatedTill compares as
--   NULL / False, so a lapsed row cannot satisfy a fleetOwnerId filter. Links are scoped to the
--   operating city; rows from before the column existed (NULL) are kept.
fleetAssocMatches :: UTCTime -> DMOC.MerchantOperatingCity -> DriverListFilters -> BeamFDA.FleetDriverAssociationT (B.QGenExpr B.QValueContext Postgres s) -> B.QGenExpr B.QValueContext Postgres s B.SqlBool
fleetAssocMatches now opCity f fda =
  B.sqlBool_ (fda.associatedTill B.>. B.val_ (Just now))
    B.&&?. (B.sqlBool_ (B.isNothing_ fda.merchantOperatingCityId) B.||?. fda.merchantOperatingCityId B.==?. B.val_ (Just $ getId opCity.id))
    B.&&?. maybe (B.sqlBool_ $ B.val_ True) (\fleetOwnerId -> fda.fleetOwnerId B.==?. B.val_ fleetOwnerId) f.dlfFleetOwnerId
    -- Every deactivation also expires the row, so an unexpired inactive link is a pending one.
    B.&&?. maybe (B.sqlBool_ $ B.val_ True) (\pending -> fda.isActive B.==?. B.val_ (not pending)) f.dlfConsentPending

vehicleMatches :: Merchant -> DMOC.MerchantOperatingCity -> DriverListFilters -> BeamV.VehicleT (B.QGenExpr B.QValueContext Postgres s) -> B.QGenExpr B.QValueContext Postgres s B.SqlBool
vehicleMatches merchant opCity f vehicle =
  vehicle.merchantId B.==?. B.val_ (getId merchant.id)
    B.&&?. ( vehicle.merchantOperatingCityId B.==?. B.val_ (Just $ getId opCity.id)
               B.||?. (B.sqlBool_ (B.isNothing_ vehicle.merchantOperatingCityId) B.&&?. B.sqlBool_ (B.val_ (merchant.city == opCity.city)))
           )
    -- Registration numbers are stored exactly as supplied, so this is an equality lookup rather
    -- than the old LIKE '%..%' scan.
    B.&&?. maybe (B.sqlBool_ $ B.val_ True) (\vehNum -> vehicle.registrationNo B.==?. B.val_ vehNum) f.dlfVehicleNumber

-- | The driving query, as a stream of driver ids in page order. Everything the response needs
--   beyond the filters is fetched by id afterwards.
driverIdsQuery ::
  UTCTime ->
  Merchant ->
  DMOC.MerchantOperatingCity ->
  DriverListFilters ->
  B.Q Postgres BeamCommon.AtlasDB s (B.QGenExpr B.QValueContext Postgres s Text, B.QGenExpr B.QValueContext Postgres s (Maybe UTCTime), B.QGenExpr B.QValueContext Postgres s UTCTime)
driverIdsQuery now merchant opCity f = case drivingTable f of
  DriveVehicle -> do
    vehicle <- B.filter_' (vehicleMatches merchant opCity f) $ B.all_ (BeamCommon.vehicle BeamCommon.atlasDB)
    driverInfo <- joinDriverInfo vehicle.driverId
    whenFilter (hasFleetAssocFilter f) $ existsFleetAssoc vehicle.driverId
    pure (vehicle.driverId, driverInfo.docsVerificationStatusUpdatedAt, vehicle.createdAt)
  DrivePerson -> do
    person <- B.filter_' (personMatches merchant opCity f) $ B.all_ (BeamCommon.person BeamCommon.atlasDB)
    driverInfo <- joinDriverInfo person.id
    whenFilter (hasFleetAssocFilter f) $ existsFleetAssoc person.id
    whenFilter (isJust f.dlfVehicleNumber) $ existsVehicle person.id
    pure (person.id, driverInfo.docsVerificationStatusUpdatedAt, person.createdAt)
  DriveDriverInfo -> do
    driverInfo <-
      B.filter_' (\di -> driverInfoScoped merchant opCity di B.&&?. driverInfoMatches f di) $
        B.all_ (BeamCommon.driverInformation BeamCommon.atlasDB)
    whenFilter (hasPersonFilter f) $ existsPerson driverInfo.driverId
    whenFilter (hasFleetAssocFilter f) $ existsFleetAssoc driverInfo.driverId
    whenFilter (isJust f.dlfVehicleNumber) $ existsVehicle driverInfo.driverId
    whenFilter (isFleetSeeker f) $ B.not_ (existsActiveFleetAssoc driverInfo.driverId)
    pure (driverInfo.driverId, driverInfo.docsVerificationStatusUpdatedAt, driverInfo.createdAt)
  DriveFleetAssoc -> do
    fda <- B.filter_' (fleetAssocMatches now opCity f) $ B.all_ (BeamCommon.fleetDriverAssociation BeamCommon.atlasDB)
    whenFilter (isJust f.dlfVehicleNumber) $ existsVehicle fda.driverId
    pure (fda.driverId, fda.docsVerificationStatusUpdatedAt, fda.createdAt)
  where
    whenFilter cond q = when cond (B.guard_' (B.sqlBool_ q))
    joinDriverInfo driverId =
      B.join_' (BeamCommon.driverInformation BeamCommon.atlasDB) (\di -> di.driverId B.==?. driverId B.&&?. driverInfoMatches f di)
    existsVehicle driverId =
      B.exists_ $
        B.filter_' (\v -> v.driverId B.==?. driverId B.&&?. vehicleMatches merchant opCity f v) $
          B.all_ (BeamCommon.vehicle BeamCommon.atlasDB)
    existsFleetAssoc driverId =
      B.exists_ $
        B.filter_' (\fda -> fda.driverId B.==?. driverId B.&&?. fleetAssocMatches now opCity f fda) $
          B.all_ (BeamCommon.fleetDriverAssociation BeamCommon.atlasDB)
    existsActiveFleetAssoc driverId =
      B.exists_ $
        B.filter_ (\fda -> fda.driverId B.==. driverId B.&&. fda.associatedTill B.>. B.val_ (Just now)) $
          B.all_ (BeamCommon.fleetDriverAssociation BeamCommon.atlasDB)
    existsPerson driverId =
      B.exists_ $
        B.filter_' (\p -> p.id B.==?. driverId B.&&?. personMatches merchant opCity f p) $
          B.all_ (BeamCommon.person BeamCommon.atlasDB)

findDrivers ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r) =>
  Merchant ->
  DMOC.MerchantOperatingCity ->
  Int ->
  Int ->
  DriverListFilters ->
  m [(Person, DriverInformation, Maybe Vehicle)]
findDrivers merchant opCity limitVal offsetVal f = do
  now <- getCurrentTime
  dbConf <- getReplicaBeamConfig
  result <-
    L.runDB dbConf $
      L.findRows $
        B.select $
          B.limit_ (fromIntegral limitVal) $
            B.offset_ (fromIntegral offsetVal) $
              B.orderBy_ (\(driverId, docsVerificationStatusUpdatedAt, createdAt) -> (B.nullsLast_ (B.desc_ docsVerificationStatusUpdatedAt), B.desc_ createdAt, B.asc_ driverId)) $
                driverIdsQuery now merchant opCity f
  let driverIds = either (const []) (map (\(driverId, _, _) -> driverId)) result
  if null driverIds
    then pure []
    else do
      persons <- QPersonExtra.findAllByPersonIds driverIds
      driverInfos <- QDIExtra.findAllByDriverIds driverIds
      vehicles <- QVehicleExtra.findAllByDriverIds (Id <$> driverIds)
      let personById = HM.fromList $ map (\p -> (p.id.getId, p)) persons
          driverInfoById = HM.fromList $ map (\di -> (di.driverId.getId, di)) driverInfos
          vehicleById = HM.fromList $ map (\v -> (v.driverId.getId, v)) vehicles
      -- Rebuilt in the driving query's order; the point fetches come back unordered.
      pure $
        mapMaybe
          ( \driverId -> do
              person <- HM.lookup driverId personById
              driverInfo <- HM.lookup driverId driverInfoById
              pure (person, driverInfo, HM.lookup driverId vehicleById)
          )
          driverIds
