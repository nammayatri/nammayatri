-- | Which preferences a driver's fleet and campaigns lock, and what the driver's records look like with those locks
-- applied. Dispatch, the driver GET APIs and the SET guard all read locks through here; nothing is written to the driver.
--
-- Kept apart from 'SharedLogic.DriverPreferencePolicy', which the pool-data builder can't import (import cycle).
module SharedLogic.DriverPreferenceLocks
  ( LockFlow,
    DriverPreferenceLocks (..),
    DriverRecords (..),
    LockedDriver (..),
    getDriverPreferenceLocks,
    fleetDriverPolicy,
    applyPreferenceLocks,
    withPreferenceLocks,
    findWithPreferenceLocks,
    findAllWithPreferenceLocks,
    findAllPreferenceLocks,
    driverRecords,
    hasTierSelected,
    lockCashRide,
    lockedToggle,
    servedTiers,
    driverLockers,
    getLockerChanges,
    markLockerChanged,
    applicableLockChanges,
  )
where

import qualified Dashboard.Common as DC
import qualified Data.Aeson as A
import qualified Data.HashMap.Strict as HashMap
import qualified Data.List as DL
import qualified Data.Map.Strict as Map
import Data.Time (UTCTime (..), addDays)
import qualified Data.Vector as V
import Domain.Types.Common (ServiceTierType)
import qualified Domain.Types.DriverInformation as DI
import qualified Domain.Types.DriverPreferenceLock as DPL
import Domain.Types.DriverPreferencePolicy
import qualified Domain.Types.FleetDriverAssociation as DFDA
import Domain.Types.Lockable (lockable, ownValue)
import Domain.Types.MerchantOperatingCity (MerchantOperatingCity)
import qualified Domain.Types.Person as DP
import qualified Domain.Types.TransporterConfig as Fields
import qualified Domain.Types.Vehicle as DV
import qualified Domain.Types.VehicleServiceTier as DVST
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import Lib.Finance (CounterpartyType (..))
import Lib.Finance.Storage.Beam.BeamFlow (BeamFlow)
import Lib.IncentiveJourney.CampaignTag (CampaignMembership (..))
import qualified Lib.IncentiveJourney.MgCampaign as Mg
import qualified Lib.IncentiveJourney.Window as Window
import qualified Lib.Yudhishthira.Tools.Utils as Yudhishthira
import qualified Lib.Yudhishthira.Types as LYT
import qualified SharedLogic.DriverPool.AreaPreference as AreaPref
import SharedLogic.Finance.WalletAccount (getWalletBalanceByOwner)
import SharedLogic.IncentiveJourney.CampaignControlsCache (CampaignControls (..))
import qualified SharedLogic.IncentiveJourney.MgCampaign as MgCampaign
import qualified SharedLogic.VehicleServiceTier as SVST
import Storage.Beam.IncentiveJourney ()
import qualified Storage.CachedQueries.VehicleServiceTier as CQVST
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import qualified Storage.Queries.DriverInformation as QDI
import qualified Storage.Queries.DriverPreferenceLock as QDPL
import qualified Storage.Queries.DriverPreferenceLockExtra as QDPLExtra
import qualified Storage.Queries.FleetDriverAssociationExtra as QFDA
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.Vehicle as QVehicle
import Tools.Error

type LockFlow m r = (MonadFlow m, EsqDBFlow m r, CacheFlow m r, BeamFlow m r)

data DriverPreferenceLocks = DriverPreferenceLocks
  { driverInfo :: Maybe DI.DriverInformation,
    fleetAssociation :: Maybe DFDA.FleetDriverAssociation,
    policy :: PreferencePolicy,
    campaignMember :: Bool,
    -- | When these locks next change on their own (UTC): a campaign lock window the driver is in closes, or one
    -- opens. Nothing when no campaign lock has a window ahead.
    recheckAt :: Maybe UTCTime
  }

-- | The three rows the preferences live in.
data DriverRecords = DriverRecords
  { person :: DP.Person,
    driverInfo :: DI.DriverInformation,
    vehicle :: DV.Vehicle
  }

-- | A driver's preferences as they are right now, locks included. Only 'applyPreferenceLocks' makes one.
data LockedDriver = LockedDriver
  { -- | The rows, with the locked values in place. Never write them back: that would save a lock as the driver's choice.
    records :: DriverRecords,
    driverTag :: Maybe [LYT.TagNameValueExpiry],
    selectedServiceTiers :: [ServiceTierType],
    selectedAutoAcceptTiers :: [ServiceTierType],
    airConditioned :: Maybe Bool,
    canSwitchToRental :: Bool,
    canSwitchToInterCity :: Bool,
    canSwitchToIntraCity :: Bool
  }

lockedDriver :: DriverRecords -> LockedDriver
lockedDriver records =
  LockedDriver
    { records,
      driverTag = records.person.driverTag,
      selectedServiceTiers = ownValue records.vehicle.selectedServiceTiers,
      selectedAutoAcceptTiers = fromMaybe [] (ownValue records.vehicle.selectedAutoAcceptTiers),
      airConditioned = ownValue records.vehicle.airConditioned,
      canSwitchToRental = ownValue records.driverInfo.canSwitchToRental,
      canSwitchToInterCity = ownValue records.driverInfo.canSwitchToInterCity,
      canSwitchToIntraCity = ownValue records.driverInfo.canSwitchToIntraCity
    }

getDriverPreferenceLocks ::
  LockFlow m r =>
  DP.Person ->
  Id MerchantOperatingCity ->
  m DriverPreferenceLocks
getDriverPreferenceLocks driver cityId = do
  mbDriverInfo <- QDI.findById driver.id
  mbAssociation <- activeFleetAssociation driver mbDriverInfo
  campaigns <- resolveCampaignLocks cityId driver.driverTag
  resolveLocks LockInputs {driverInfo = mbDriverInfo, association = mbAssociation, campaigns, findLockRow = QDPL.findByLockerTypeAndLockerId}

-- | What resolving a driver's locks reads besides the driver, so a caller that already has it (or reads it for many
-- drivers at once) does not read it again.
data LockInputs m = LockInputs
  { driverInfo :: Maybe DI.DriverInformation,
    association :: Maybe DFDA.FleetDriverAssociation,
    campaigns :: CampaignLocks,
    findLockRow :: DPL.LockerType -> Text -> m (Maybe DPL.DriverPreferenceLock)
  }

activeFleetAssociation :: LockFlow m r => DP.Person -> Maybe DI.DriverInformation -> m (Maybe DFDA.FleetDriverAssociation)
activeFleetAssociation driver mbDriverInfo
  | (mbDriverInfo >>= (.onboardingAs)) == Just DI.FLEET_DRIVER = QFDA.findByDriverId driver.id True
  | otherwise = pure Nothing

-- | A campaign's lock row is the only record of what it locks; its controls only say when (the lock window).
resolveLocks :: Monad m => LockInputs m -> m DriverPreferenceLocks
resolveLocks inputs = do
  let campaigns = inputs.campaigns
  fleetRow <- fmap join . forM inputs.association $ \assoc -> inputs.findLockRow DPL.Fleet assoc.fleetOwnerId
  openRows <- catMaybes <$> forM (map fst campaigns.openCampaigns) (inputs.findLockRow DPL.Campaign)
  closedRows <- catMaybes <$> forM (map fst campaigns.nextOpenings) (inputs.findLockRow DPL.Campaign)
  let locking rows = [row.lockerId | row <- rows, locksSomething row.policy]
      changes =
        [closesAt | (cjmId, closesAt) <- campaigns.openCampaigns, cjmId `elem` locking openRows]
          <> [opensAt | (cjmId, opensAt) <- campaigns.nextOpenings, cjmId `elem` locking closedRows]
  pure
    DriverPreferenceLocks
      { driverInfo = inputs.driverInfo,
        fleetAssociation = inputs.association,
        policy = mergeLocksByPriority (isJust inputs.association) (maybeToList fleetRow <> openRows),
        campaignMember = campaigns.isMember,
        recheckAt = if null changes then Nothing else Just (minimum changes)
      }

locksSomething :: PreferencePolicy -> Bool
locksSomething policy = not (null policy.rules && null policy.hidden)

-- | What a fleet's drivers are held to: its lock row's policy plus the cash-ride lock every fleet driver has.
fleetDriverPolicy :: Maybe DPL.DriverPreferenceLock -> PreferencePolicy
fleetDriverPolicy = mergeLocksByPriority True . maybeToList

-- | For each preference the highest-priority row's rule wins. A fleet driver always keeps the implicit cash-ride lock
-- (dispatch reads cash ride from the fleet association, so a campaign can never govern it).
mergeLocksByPriority :: Bool -> [DPL.DriverPreferenceLock] -> PreferencePolicy
mergeLocksByPriority inFleet rows = PreferencePolicy {hidden = mergedHidden, rules = winningRules <> cashRideLock}
  where
    policies = map (.policy) (DL.sortOn (\row -> negate row.priority) rows)
    winningRules = DL.nubBy (\a b -> a.preference == b.preference) (concatMap (.rules) policies)
    mergedHidden = DL.nub (concatMap (.hidden) policies)
    cashRideLock =
      [ PreferenceRule {preference = CashRide, mode = Locked, value = Nothing, message = Nothing, showToDriver = False}
        | inFleet,
          CashRide `notElem` map (.preference) winningRules
      ]

data CampaignLocks = CampaignLocks
  { isMember :: Bool,
    -- | The campaigns whose lock window is open now, each with when it closes (UTC).
    openCampaigns :: [(Text, UTCTime)],
    -- | When each of the driver's other campaigns next opens its lock window (UTC), for those that will.
    nextOpenings :: [(Text, UTCTime)]
  }

resolveCampaignLocks ::
  LockFlow m r =>
  Id MerchantOperatingCity ->
  Maybe [LYT.TagNameValueExpiry] ->
  m CampaignLocks
resolveCampaignLocks cityId mbTags
  | not (hasCampaignTag mbTags) = pure CampaignLocks {isMember = False, openCampaigns = [], nextOpenings = []}
  | otherwise = do
    config <- getOneConfig (TransporterConfigDimensions cityId.getId) Nothing
    now <- getCurrentTime
    localNow <- maybe (pure now) (\tc -> getLocalCurrentTime tc.timeDiffFromUtc) config
    campaigns <- MgCampaign.campaignControlsFromTags now (fromMaybe [] mbTags)
    let isOpen campaign =
          campaign.campaignStartDate <= localNow
            && Mg.isControlFeatureActive campaign.preferencePolicyEnableIn localNow campaign.timeBounds
        (open, closed) = DL.partition isOpen campaigns
        nextOpening campaign
          | campaign.campaignStartDate > localNow = Just campaign.campaignStartDate
          | campaign.preferencePolicyEnableIn == Mg.TimeBound = campaign.timeBounds >>= Window.nextPeakStart localNow
          | otherwise = Nothing
        toUtc = addUTCTime (diffUTCTime now localNow)
    pure
      CampaignLocks
        { isMember = not (null campaigns),
          openCampaigns = [(campaign.cjmId, toUtc (snd (campaignWindow localNow campaign))) | campaign <- open],
          nextOpenings = [(campaign.cjmId, toUtc opensAt) | campaign <- closed, Just opensAt <- [nextOpening campaign]]
        }

-- | The peak a locking campaign is in. An all-day one gets the local day, so its locks are looked at again every
-- midnight and end with the campaign.
campaignWindow :: UTCTime -> CampaignControls -> (UTCTime, UTCTime)
campaignWindow localNow campaign = (max start campaign.campaignStartDate, end)
  where
    today = utctDay localNow
    (start, end) = fromMaybe (UTCTime today 0, UTCTime (addDays 1 today) 0) $ do
      guard (campaign.preferencePolicyEnableIn == Mg.TimeBound)
      bounds <- campaign.timeBounds
      Window.currentPeak localNow bounds

hasCampaignTag :: Maybe [LYT.TagNameValueExpiry] -> Bool
hasCampaignTag = maybe False (any MgCampaign.isIjCampaignTag)

lockedToggle :: DriverPreferenceLocks -> DriverPreference -> Maybe Bool
lockedToggle locks p = case lockedValueOf locks p of
  Just (ToggleValue v) -> Just v
  _ -> Nothing

lockedValueOf :: DriverPreferenceLocks -> DriverPreference -> Maybe PreferenceValue
lockedValueOf locks = lockedValueIn locks.policy

lockedValueIn :: PreferencePolicy -> DriverPreference -> Maybe PreferenceValue
lockedValueIn policy p = find (\rule -> rule.preference == p && rule.mode == Locked) policy.rules >>= (.value)

servedTiers ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r) =>
  Id DP.Person ->
  Id MerchantOperatingCity ->
  Maybe DI.DriverInformation ->
  DV.Vehicle ->
  m [(DVST.VehicleServiceTier, Bool)]
servedTiers driverId cityId mbInfo vehicle =
  SVST.fetchVehicleTierForDriverWithUsageRestriction SVST.AllowedVariants mbInfo (Just vehicle) Nothing Nothing driverId cityId

withPreferenceLocks :: LockFlow m r => Id MerchantOperatingCity -> DriverRecords -> m (DriverPreferenceLocks, LockedDriver)
withPreferenceLocks cityId records = do
  mbAssociation <- activeFleetAssociation records.person (Just records.driverInfo)
  campaigns <- resolveCampaignLocks cityId records.person.driverTag
  locks <- resolveLocks LockInputs {driverInfo = Just records.driverInfo, association = mbAssociation, campaigns, findLockRow = QDPL.findByLockerTypeAndLockerId}
  (locks,) <$> applyPreferenceLocks locks records

findWithPreferenceLocks :: LockFlow m r => Id DP.Person -> m (Maybe LockedDriver)
findWithPreferenceLocks driverId = do
  mbPerson <- QPerson.findById driverId
  mbInfo <- QDI.findById driverId
  mbVehicle <- QVehicle.findById driverId
  forM (DriverRecords <$> mbPerson <*> mbInfo <*> mbVehicle) $ \records ->
    snd <$> withPreferenceLocks records.person.merchantOperatingCityId records

-- | For many drivers at once; a driver no lock can apply to costs no extra read.
findAllWithPreferenceLocks :: LockFlow m r => [DriverRecords] -> m [LockedDriver]
findAllWithPreferenceLocks drivers = do
  locksByDriver <- findAllPreferenceLocks drivers
  forM drivers $ \driver -> maybe (pure (lockedDriver driver)) (`applyPreferenceLocks` driver) (HashMap.lookup driver.person.id locksByDriver)

-- | The locks of each driver one may apply to (a fleet or campaign of theirs has a lock); the others are left out.
-- Each read is made once for all the drivers: their fleet links, their lockers' change markers, and the lock rows.
findAllPreferenceLocks :: LockFlow m r => [DriverRecords] -> m (HashMap.HashMap (Id DP.Person) DriverPreferenceLocks)
findAllPreferenceLocks drivers = do
  associations <- if null drivers then pure [] else QFDA.findAllByDriverIds (map (\driver -> driver.person.id) drivers)
  let -- newest link last, so it wins (the same rule as findByDriverId)
      associationMap = HashMap.fromList [(assoc.driverId, assoc) | assoc <- DL.sortOn (.createdAt) associations]
      linkOf (driver :: DriverRecords) = HashMap.lookup driver.person.id associationMap
      lockersOf (driver :: DriverRecords) = driverLockers ((.fleetOwnerId) <$> linkOf driver) driver.person.driverTag
  changes <- getLockerChanges (DL.nub (concatMap lockersOf drivers))
  let lockableDrivers = filter (not . null . applicableLockChanges changes . lockersOf) drivers
  campaignsByDriver <- forM lockableDrivers $ \driver -> (driver,) <$> resolveCampaignLocks driver.person.merchantOperatingCityId driver.person.driverTag
  let -- the fleet's locks bind only a fleet driver (the same rule as activeFleetAssociation)
      fleetLinkOf (driver :: DriverRecords) = if driver.driverInfo.onboardingAs == Just DI.FLEET_DRIVER then linkOf driver else Nothing
      lockerIds =
        DL.nub $
          mapMaybe (fmap (.fleetOwnerId) . fleetLinkOf . fst) campaignsByDriver
            <> concatMap (\(_, campaigns) -> map fst campaigns.openCampaigns <> map fst campaigns.nextOpenings) campaignsByDriver
  rows <- if null lockerIds then pure [] else QDPLExtra.findAllByLockerIds lockerIds
  let rowMap = Map.fromList [((row.lockerType, row.lockerId), row) | row <- rows]
      findLockRow lockerType lockerId = pure (Map.lookup (lockerType, lockerId) rowMap)
  fmap HashMap.fromList . forM campaignsByDriver $ \(driver, campaigns) ->
    (driver.person.id,) <$> resolveLocks LockInputs {driverInfo = Just driver.driverInfo, association = fleetLinkOf driver, campaigns, findLockRow}

-- | Each vehicle's driver with their person and info rows; a driver missing either is left out.
driverRecords :: [DP.Person] -> [DI.DriverInformation] -> [DV.Vehicle] -> [DriverRecords]
driverRecords persons infos vehicles =
  [DriverRecords p i v | v <- vehicles, Just p <- [HashMap.lookup v.driverId personMap], Just i <- [HashMap.lookup v.driverId infoMap]]
  where
    personMap = HashMap.fromList [(p.id, p) | p <- persons]
    infoMap = HashMap.fromList [(i.driverId, i) | i <- infos]

-- | Whether a driver takes rides of this tier, by their own choice or because a lock adds it.
hasTierSelected :: LockFlow m r => DV.Vehicle -> ServiceTierType -> m Bool
hasTierSelected vehicle tier
  | tier `elem` ownValue vehicle.selectedServiceTiers = pure True
  | otherwise = maybe False (\locked -> tier `elem` locked.selectedServiceTiers) <$> findWithPreferenceLocks vehicle.driverId

-- | A fleet driver's association with the fleet's cash-ride lock in place of its own value.
lockCashRide ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r) =>
  DI.DriverInformation ->
  Maybe DFDA.FleetDriverAssociation ->
  m (Maybe DFDA.FleetDriverAssociation)
lockCashRide info mbAssociation
  | info.onboardingAs /= Just DI.FLEET_DRIVER = pure mbAssociation
  | otherwise = forM mbAssociation $ \association -> do
    mbRow <- QDPL.findByLockerTypeAndLockerId DPL.Fleet association.fleetOwnerId
    pure $ case mbRow >>= \row -> lockedValueIn row.policy CashRide of
      Just (ToggleValue allowed) -> association {DFDA.enableCashRide = lockable (Just allowed)}
      _ -> association

-- | The driver's records with the locked values in place of the driver's own. Cash ride is not here: it lives on the
-- fleet association ('lockedToggle').
applyPreferenceLocks :: LockFlow m r => DriverPreferenceLocks -> DriverRecords -> m LockedDriver
applyPreferenceLocks locks records@DriverRecords {person, driverInfo, vehicle}
  | all (isNothing . lockedValueOf locks) (filter (/= CashRide) [minBound .. maxBound]) = pure (lockedDriver records)
  | otherwise = do
    cityTiers <- CQVST.findAllByMerchantOpCityId cityId Nothing
    let acThresholds = [t | tier <- cityTiers, vehicle.variant `elem` tier.allowedVehicleVariant, Just t <- [tier.airConditionedThreshold]]
        -- No AC threshold for the variant means it has no AC tier (non-AC hatchback, auto): never turn AC on.
        acRestricted =
          driverInfo.acUsageRestrictionType /= DI.NoRestriction
            || not (any (fromMaybe 0 driverInfo.airConditionScore <=) acThresholds)
        isAcOn = ownValue vehicle.airConditioned /= Just False
        -- Only a campaign's AC lock turns AC on; a fleet's only turns it off.
        canSetAc acOn = acOn /= isAcOn && (not acOn || (locks.campaignMember && not acRestricted))
    acVehicle <- case mfilter canSetAc (toggle AirConditioned) of
      Nothing -> pure vehicle
      Just acOn -> do
        let switched = vehicle {DV.airConditioned = lockable (Just acOn)}
        tiers <- SVST.recomputedServiceTiers (Just driverInfo) (Just switched) Nothing (Just cityTiers) person.id cityId
        pure switched {DV.selectedServiceTiers = lockable tiers}
    served <- servedTiers person.id cityId (Just driverInfo) acVehicle
    (lockedVehicle, tierTags) <-
      if lockedValueOf locks ServiceTier == Just AutoAssignTiers
        then autoAssignTiers served acVehicle
        else pure (acVehicle, tags)
    let areaTags = case toggle AreaPreference of
          Just enabled -> withTag AreaPref.areaPreferenceEnabledTagName (LYT.TextValue (AreaPref.mkEnabledTagValue enabled)) tierTags
          Nothing -> tierTags
        (lockedInfo, tripTypeLockIgnored) = lockTripTypes served
    when tripTypeLockIgnored $
      logInfo $ "Preference locks would turn every trip type off for driver " <> person.id.getId <> "; keeping their own trip types"
    pure $
      lockedDriver
        DriverRecords
          { person = if areaTags == tags then person else person {DP.driverTag = Just areaTags},
            driverInfo = lockedInfo,
            vehicle = lockedVehicle
          }
  where
    cityId = person.merchantOperatingCityId
    tags = fromMaybe [] person.driverTag
    toggle = lockedToggle locks
    withTag name value existing =
      Yudhishthira.removeTagName (Just existing) (LYT.TagNameValue name)
        <> [Yudhishthira.mkTagNameValueExpiryAt (LYT.TagName name) value Nothing]
    taggedTiers = case Yudhishthira.accessTagKey (LYT.TagName "AutoAssign") (Yudhishthira.convertTags tags) of
      Just (A.String v) -> [v]
      Just (A.Array vs) -> [v | A.String v <- V.toList vs]
      _ -> []
    -- Auto-assign on every tier the vehicle serves: dispatch needs both the vehicle's tiers and the AutoAssign tag.
    autoAssignTiers served acVehicle = do
      config <- getOneConfig (TransporterConfigDimensions cityId.getId) Nothing >>= fromMaybeM (TransporterConfigNotFound cityId.getId)
      let walletGated = fromMaybe False config.driverWalletConfig.enableWalletGatedTierCheck
          autoAcceptTiers = [tier | (tier, False) <- served, maybe False (.enabled) tier.autoAcceptanceConfig]
          tierTypes = map (.serviceTierType) autoAcceptTiers
      walletOk <- forM autoAcceptTiers $ \tier -> case tier.autoAcceptanceConfig >>= (.minWalletBalance) of
        Just minimumBalance | walletGated -> maybe True (>= minimumBalance) <$> getWalletBalanceByOwner DRIVER person.id.getId
        _ -> pure True
      let allowed = [tier.serviceTierType | (tier, True) <- zip autoAcceptTiers walletOk]
          autoAcceptOnly = [tier.serviceTierType | tier <- autoAcceptTiers, fmap (.mode) tier.autoAcceptanceConfig == Just DC.AutoAcceptOnly]
          selectable = filter (\t -> t `elem` allowed || t `notElem` autoAcceptOnly) tierTypes
          autoAssignTags = withTag "AutoAssign" (LYT.ArrayValue (DL.nub (taggedTiers <> map show tierTypes))) tags
      pure
        ( acVehicle
            { DV.selectedServiceTiers = lockable (DL.nub (ownValue acVehicle.selectedServiceTiers <> selectable)),
              DV.selectedAutoAcceptTiers = lockable (Just (DL.nub (fromMaybe [] (ownValue acVehicle.selectedAutoAcceptTiers) <> allowed)))
            },
          if null tierTypes then tags else autoAssignTags
        )
    -- The trip types with the locks applied, and whether the locks were dropped. They are dropped, keeping the driver's
    -- own values, when they would leave the driver no trip type at all: the same guard the trip-type save has. A policy
    -- can't lock all three off (validatePreferencePolicy), but a lock can still leave a driver with none, e.g. IntraCity
    -- off for a driver who serves only intra-city rides.
    lockTripTypes served
      | all (isNothing . toggle) [Rental, InterCity, IntraCity] = (driverInfo, False)
      | not rental && not interCity && not intraCity = (driverInfo, True)
      | otherwise =
        ( driverInfo
            { DI.canSwitchToRental = lockable rental,
              DI.canSwitchToInterCity = lockable interCity,
              DI.canSwitchToIntraCity = lockable intraCity
            },
          False
        )
      where
        (newRental, newInterCity, newIntraCity) =
          SVST.resultingTripTypeSwitches driverInfo served (toggle Rental) (toggle InterCity) (toggle IntraCity)
        isLockedAsIs p = any (\rule -> rule.preference == p && rule.mode == Locked && isNothing rule.value) locks.policy.rules
        rental = if isLockedAsIs Rental then ownValue driverInfo.canSwitchToRental else newRental
        interCity = if isLockedAsIs InterCity then ownValue driverInfo.canSwitchToInterCity else newInterCity
        intraCity = if isLockedAsIs IntraCity then ownValue driverInfo.canSwitchToIntraCity else newIntraCity

-- | When a locker's (a fleet's or a campaign's) lock last changed; Nothing when it locks nothing.
newtype LockerChange = LockerChange {changedAt :: Maybe UTCTime}
  deriving (Generic, Show, ToJSON, FromJSON)

-- | Who may lock a driver: their fleet owner and their campaigns.
driverLockers :: Maybe Text -> Maybe [LYT.TagNameValueExpiry] -> [Text]
driverLockers mbFleetOwnerId mbTags = maybeToList mbFleetOwnerId <> map (.cjmId) (MgCampaign.membershipsFromTags (fromMaybe [] mbTags))

-- | When each of these lockers' lock last changed, for those that lock something, in one Redis read. A locker missing
-- there is read from its rows (by lockerId, so a save not yet in Postgres counts) and cached. The short expiry also
-- brings in a change saved through another cloud's Redis.
getLockerChanges :: LockFlow m r => [Text] -> m (HashMap.HashMap Text UTCTime)
getLockerChanges [] = pure HashMap.empty
getLockerChanges lockerIds = do
  cached <- HashMap.fromList <$> Redis.withCrossAppRedis (Redis.mGetClusterWithKeys @LockerChange (map lockerChangeKey lockerIds))
  let missing = filter (\lockerId -> not (HashMap.member (lockerChangeKey lockerId) cached)) lockerIds
  rows <- if null missing then pure [] else QDPLExtra.findAllByLockerIds missing
  let fromRows = HashMap.fromListWith max [(row.lockerId, row.updatedAt) | row <- rows, locksSomething row.policy]
  forM_ missing $ \lockerId -> setLockerChange lockerId (LockerChange (HashMap.lookup lockerId fromRows))
  pure $
    HashMap.fromList [(lockerId, changedAt) | lockerId <- lockerIds, Just (LockerChange (Just changedAt)) <- [HashMap.lookup (lockerChangeKey lockerId) cached]]
      <> fromRows

-- | After a save: the locker's drivers look at their locks again on their next read, and only theirs.
markLockerChanged :: (MonadFlow m, CacheFlow m r) => Text -> m ()
markLockerChanged lockerId = getCurrentTime >>= setLockerChange lockerId . LockerChange . Just

setLockerChange :: (MonadFlow m, CacheFlow m r) => Text -> LockerChange -> m ()
setLockerChange lockerId change = Redis.withCrossAppRedis $ Redis.setExp (lockerChangeKey lockerId) change 300

lockerChangeKey :: Text -> Text
lockerChangeKey lockerId = "DriverPreferenceLocks:Locker-" <> lockerId

-- | When the locks of these lockers last changed; empty for a driver no lock can apply to.
applicableLockChanges :: HashMap.HashMap Text UTCTime -> [Text] -> [UTCTime]
applicableLockChanges changes = mapMaybe (`HashMap.lookup` changes)
