-- | Which preferences a driver's fleet and campaigns lock, and what the driver's records look like with those locks
-- applied. Dispatch, the driver GET APIs and the SET guard all read locks through here; nothing is written to the driver.
--
-- Kept apart from 'SharedLogic.DriverPreferencePolicy', which the pool-data builder can't import (import cycle).
module SharedLogic.DriverPreferenceLocks
  ( LockFlow,
    DriverPreferenceLocks (..),
    DriverRecords (..),
    LockedDriver (..),
    CityLocks (..),
    getDriverPreferenceLocks,
    fleetDriverPolicy,
    applyPreferenceLocks,
    withPreferenceLocks,
    findWithPreferenceLocks,
    findAllWithPreferenceLocks,
    hasTierSelected,
    lockCashRide,
    lockedToggle,
    servedTiers,
    currentLockWindow,
    getCityLocks,
    markCityLocksChanged,
    applicableLockChanges,
  )
where

import qualified Dashboard.Common as DC
import qualified Data.Aeson as A
import qualified Data.HashMap.Strict as HashMap
import qualified Data.List as DL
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
    -- | When the driver's campaign locks began and end (UTC); Nothing when no campaign locks anything now.
    window :: Maybe (UTCTime, UTCTime)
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
  let isFleetDriver = (mbDriverInfo >>= (.onboardingAs)) == Just DI.FLEET_DRIVER
  mbAssociation <- if isFleetDriver then QFDA.findByDriverId driver.id True else pure Nothing
  campaigns <- resolveCampaignLocks cityId driver.driverTag
  fleetRow <- fmap join . forM mbAssociation $ \assoc ->
    QDPL.findByLockerTypeAndLockerId DPL.Fleet assoc.fleetOwnerId
  campaignRows <- catMaybes <$> forM campaigns.lockingCampaigns (QDPL.findByLockerTypeAndLockerId DPL.Campaign)
  pure
    DriverPreferenceLocks
      { driverInfo = mbDriverInfo,
        fleetAssociation = mbAssociation,
        policy = mergeLocksByPriority (isJust mbAssociation) (maybeToList fleetRow <> campaignRows),
        campaignMember = campaigns.isMember,
        window = campaigns.window
      }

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
    lockingCampaigns :: [Text],
    window :: Maybe (UTCTime, UTCTime)
  }

resolveCampaignLocks ::
  LockFlow m r =>
  Id MerchantOperatingCity ->
  Maybe [LYT.TagNameValueExpiry] ->
  m CampaignLocks
resolveCampaignLocks cityId mbTags
  | not (hasCampaignTag mbTags) = pure CampaignLocks {isMember = False, lockingCampaigns = [], window = Nothing}
  | otherwise = do
    config <- getOneConfig (TransporterConfigDimensions cityId.getId) Nothing
    now <- getCurrentTime
    localNow <- maybe (pure now) (\tc -> getLocalCurrentTime tc.timeDiffFromUtc) config
    campaigns <- MgCampaign.campaignControlsFromTags now (fromMaybe [] mbTags)
    let isLocking campaign =
          isJust campaign.preferencePolicy
            && campaign.campaignStartDate <= localNow
            && Mg.isControlFeatureActive campaign.preferencePolicyEnableIn localNow campaign.timeBounds
        locking = filter isLocking campaigns
        windows = map (campaignWindow localNow) locking
        toUtc = addUTCTime (diffUTCTime now localNow)
    pure
      CampaignLocks
        { isMember = not (null campaigns),
          lockingCampaigns = map (.cjmId) locking,
          window = if null windows then Nothing else Just (toUtc (maximum (map fst windows)), toUtc (minimum (map snd windows)))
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

currentLockWindow :: LockFlow m r => Id MerchantOperatingCity -> Maybe [LYT.TagNameValueExpiry] -> m (Maybe (UTCTime, UTCTime))
currentLockWindow cityId mbTags = (\campaigns -> campaigns.window) <$> resolveCampaignLocks cityId mbTags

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
  locks <- getDriverPreferenceLocks records.person cityId
  (locks,) <$> applyPreferenceLocks locks records

findWithPreferenceLocks :: LockFlow m r => Id DP.Person -> m (Maybe LockedDriver)
findWithPreferenceLocks driverId = do
  mbPerson <- QPerson.findById driverId
  mbInfo <- QDI.findById driverId
  mbVehicle <- QVehicle.findById driverId
  forM (DriverRecords <$> mbPerson <*> mbInfo <*> mbVehicle) $ \records ->
    snd <$> withPreferenceLocks records.person.merchantOperatingCityId records

-- | For many drivers at once: a driver no lock can apply to costs no DB read beyond their person row.
findAllWithPreferenceLocks :: LockFlow m r => [DI.DriverInformation] -> [DV.Vehicle] -> m [LockedDriver]
findAllWithPreferenceLocks infos vehicles = do
  persons <- QPerson.getDriversByIdIn (map (.driverId) vehicles)
  let personMap = HashMap.fromList [(p.id, p) | p <- persons]
      infoMap = HashMap.fromList [(i.driverId, i) | i <- infos]
      drivers = [DriverRecords p i v | v <- vehicles, Just p <- [HashMap.lookup v.driverId personMap], Just i <- [HashMap.lookup v.driverId infoMap]]
  cityLocksMap <- HashMap.fromList <$> forM (DL.nub (map (\p -> p.merchantOperatingCityId) persons)) (\cityId -> (cityId,) <$> getCityLocks cityId)
  forM drivers $ \driver -> do
    let inFleet = driver.driverInfo.onboardingAs == Just DI.FLEET_DRIVER
        cityId = driver.person.merchantOperatingCityId
        mayBeLocked = maybe False (\cityLocks -> not . null $ applicableLockChanges cityLocks inFleet driver.person.driverTag) (HashMap.lookup cityId cityLocksMap)
    if mayBeLocked then snd <$> withPreferenceLocks cityId driver else pure (lockedDriver driver)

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
    pure $
      lockedDriver
        DriverRecords
          { person = if areaTags == tags then person else person {DP.driverTag = Just areaTags},
            driverInfo = lockTripTypes served,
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
    lockTripTypes served
      | all (isNothing . toggle) [Rental, InterCity, IntraCity] = driverInfo
      | not rental && not interCity && not intraCity = driverInfo
      | otherwise =
        driverInfo
          { DI.canSwitchToRental = lockable rental,
            DI.canSwitchToInterCity = lockable interCity,
            DI.canSwitchToIntraCity = lockable intraCity
          }
      where
        (newRental, newInterCity, newIntraCity) =
          SVST.resultingTripTypeSwitches driverInfo served (toggle Rental) (toggle InterCity) (toggle IntraCity)
        isLockedAsIs p = any (\rule -> rule.preference == p && rule.mode == Locked && isNothing rule.value) locks.policy.rules
        rental = if isLockedAsIs Rental then ownValue driverInfo.canSwitchToRental else newRental
        interCity = if isLockedAsIs InterCity then ownValue driverInfo.canSwitchToInterCity else newInterCity
        intraCity = if isLockedAsIs IntraCity then ownValue driverInfo.canSwitchToIntraCity else newIntraCity

-- | When a city's fleet and campaign locks last changed; Nothing means it has none. Lets dispatch skip every driver in
-- a city without locks.
data CityLocks = CityLocks
  { fleetChangedAt :: Maybe UTCTime,
    campaignChangedAt :: Maybe UTCTime
  }
  deriving (Generic, Show, ToJSON, FromJSON)

-- | From Redis, else from the rows: a lost key must not switch the city's locks off. The short expiry also brings in a
-- change saved through another cloud's Redis.
getCityLocks :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id MerchantOperatingCity -> m CityLocks
getCityLocks cityId =
  Redis.withCrossAppRedis (Redis.safeGet (cityLocksKey cityId)) >>= \case
    Just cityLocks -> pure cityLocks
    Nothing -> do
      rows <- QDPLExtra.findAllByCityId cityId
      let latest lockerType = case [row.updatedAt | row <- rows, row.lockerType == lockerType] of
            [] -> Nothing
            changes -> Just (maximum changes)
          cityLocks = CityLocks {fleetChangedAt = latest DPL.Fleet, campaignChangedAt = latest DPL.Campaign}
      setCityLocks cityId cityLocks
      pure cityLocks

markCityLocksChanged :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id MerchantOperatingCity -> DPL.LockerType -> m ()
markCityLocksChanged cityId lockerType = do
  now <- getCurrentTime
  CityLocks {fleetChangedAt, campaignChangedAt} <- getCityLocks cityId
  setCityLocks cityId $ case lockerType of
    DPL.Fleet -> CityLocks {fleetChangedAt = Just now, campaignChangedAt}
    DPL.Campaign -> CityLocks {fleetChangedAt, campaignChangedAt = Just now}

setCityLocks :: (MonadFlow m, CacheFlow m r) => Id MerchantOperatingCity -> CityLocks -> m ()
setCityLocks cityId cityLocks = Redis.withCrossAppRedis $ Redis.setExp (cityLocksKey cityId) cityLocks 300

cityLocksKey :: Id MerchantOperatingCity -> Text
cityLocksKey cityId = "DriverPreferenceLocks:City-" <> cityId.getId

-- | When the locks that may apply to this driver last changed; empty for a driver no lock can apply to.
applicableLockChanges :: CityLocks -> Bool -> Maybe [LYT.TagNameValueExpiry] -> [UTCTime]
applicableLockChanges cityLocks inFleet mbTags =
  catMaybes
    [ guard inFleet >> cityLocks.fleetChangedAt,
      guard (hasCampaignTag mbTags) >> cityLocks.campaignChangedAt
    ]
