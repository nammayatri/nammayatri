-- | Which preferences a driver's fleet, campaigns and city lock, and what the driver's records look like with those locks
-- applied. Dispatch, the driver GET APIs and the SET guard all read locks through here; nothing is written to the driver.
--
-- Kept apart from 'SharedLogic.DriverPreferencePolicy', which the pool-data builder can't import (import cycle).
module SharedLogic.DriverPreferenceLocks
  ( LockFlow,
    DriverPreferenceLocks (..),
    DriverRecords (..),
    LockedDriver (..),
    getDriverPreferenceLocks,
    resolveDriverLocks,
    fleetDriverPolicy,
    applyPreferenceLocks,
    applyPreferenceLocksWith,
    LockPrefetch (..),
    noPrefetch,
    withPreferenceLocks,
    findWithPreferenceLocks,
    findAllWithPreferenceLocks,
    findAllPreferenceLocks,
    driverRecords,
    hasTierSelected,
    hasCampaignTag,
    tierSelectedWith,
    lockCashRide,
    withLockedCashRide,
    lockedCashRideFlag,
    lockCashRideFlag,
    cityCashRideStart,
    cashRideStartFrom,
    cityMayLock,
    cityCashRideLockFor,
    cityRowCovering,
    cityLocksCovering,
    appliesWhenRead,
    mergeLocksByPriority,
    resolveLocks,
    LockInputs (..),
    CampaignLocks (..),
    noCampaignLocks,
    lockedToggle,
    lockedToggleIn,
    lockedRule,
    acOnAllowed,
    AutoAssigned (..),
    autoAssignedTiers,
    servedTierSettings,
    withTierSettings,
    tripTypesUnderLocks,
    driverLockers,
    findCityLockRow,
    cityLockCacheKey,
    campaignOnlyLocks,
    campaignAutoAssignConfig,
    inHoursAutoAssignConfig,
  )
where

import Control.Applicative ((<|>))
import qualified Dashboard.Common as DC
import qualified Data.Aeson as A
import qualified Data.HashMap.Strict as HashMap
import qualified Data.List as DL
import qualified Data.Map.Strict as Map
import Data.Ord (Down (..))
import Data.Time (UTCTime (..), addDays)
import qualified Data.Vector as V
import Domain.Types.Common (ServiceTierType)
import qualified Domain.Types.DriverInformation as DI
import qualified Domain.Types.DriverPreferenceLock as DPL
import Domain.Types.DriverPreferencePolicy
import qualified Domain.Types.DriverStats as DDriverStats
import qualified Domain.Types.FleetConfig as DFC
import qualified Domain.Types.FleetDriverAssociation as DFDA
import Domain.Types.Lockable (lockable, ownValue)
import Domain.Types.MerchantOperatingCity (MerchantOperatingCity)
import qualified Domain.Types.Person as DP
import qualified Domain.Types.TransporterConfig as Fields
import qualified Domain.Types.Vehicle as DV
import qualified Domain.Types.VehicleServiceTier as DVST
import Kernel.Prelude
import qualified Kernel.Storage.InMem as IM
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import Lib.Finance (CounterpartyType (DRIVER))
import Lib.Finance.Storage.Beam.BeamFlow (BeamFlow)
import Lib.IncentiveJourney.CampaignTag (CampaignMembership (..))
import qualified Lib.IncentiveJourney.MgCampaign as Mg
import qualified Lib.IncentiveJourney.Window as Window
import qualified Lib.Yudhishthira.Tools.Utils as Yudhishthira
import qualified Lib.Yudhishthira.Types as LYT
import qualified SharedLogic.DriverPool.AreaPreference as AreaPref
import SharedLogic.Finance.WalletAccount (getWalletBalanceByOwner)
import SharedLogic.IncentiveJourney.CampaignControlsCache (CampaignControls (..), getCampaignControls)
import qualified SharedLogic.IncentiveJourney.MgCampaign as MgCampaign
import qualified SharedLogic.VehicleServiceTier as SVST
import Storage.Beam.IncentiveJourney ()
import qualified Storage.CachedQueries.VehicleServiceTier as CQVST
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import qualified Storage.Queries.DriverInformation as QDI
import qualified Storage.Queries.DriverPreferenceLock as QDPL
import qualified Storage.Queries.DriverStats as QDriverStats
import qualified Storage.Queries.FleetDriverAssociationExtra as QFDA
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.Vehicle as QVehicle

type LockFlow m r = (MonadFlow m, EsqDBFlow m r, CacheFlow m r, BeamFlow m r)

data DriverPreferenceLocks = DriverPreferenceLocks
  { driverInfo :: Maybe DI.DriverInformation,
    fleetAssociation :: Maybe DFDA.FleetDriverAssociation,
    policy :: PreferencePolicy,
    -- | The preferences whose winning rule is a campaign's (not the fleet's).
    campaignLocked :: [DriverPreference],
    -- | The preferences whose winning rule is the city's (no fleet or campaign rule for them). A fleet driver's cash ride
    -- is never here: it is the fleet's.
    cityLocked :: [DriverPreference],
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
getDriverPreferenceLocks driver cityId = QDI.findById driver.id >>= \mbDriverInfo -> resolveDriverLocks driver mbDriverInfo cityId

-- | One driver's locks, for a caller that already has their driver info: their fleet link, their campaigns, and the
-- lock rows of both, read in one query.
resolveDriverLocks :: LockFlow m r => DP.Person -> Maybe DI.DriverInformation -> Id MerchantOperatingCity -> m DriverPreferenceLocks
resolveDriverLocks driver mbDriverInfo cityId = do
  association <- activeFleetAssociation driver mbDriverInfo
  campaigns <- resolveCampaignLocks cityId driver.driverTag
  rows <- readLockRows (maybeToList ((.fleetOwnerId) <$> association) <> campaignLockerIds campaigns)
  -- Read like the profile's other city lookups: a failure reads as 'no city row' and does not fail the request.
  cityRow <- cityLocksCovering ((.createdAt) <$> mbDriverInfo) <$> findCityLockRowOrNothing cityId
  -- A link whose label isn't set yet is only asked about when a city's cash ride rule could be applied wrongly.
  activeFleetLink <-
    if isNothing association && maybe False (any ((== CashRide) . (.preference)) . (.policy.rules)) cityRow
      then isJust <$> QFDA.findByDriverId driver.id True
      else pure (isJust association)
  pure $ resolveLocks LockInputs {driverInfo = mbDriverInfo, association, activeFleetLink, campaigns, rows, cityRow}

-- | The city's own lock row, when ops set one. Most cities have none, so a missing row is cached too: each pod keeps the
-- answer for 'cityLockInMemTtlSeconds', as it does a campaign's controls. Saving a city row must refresh 'cityLockCacheKey'.
findCityLockRow :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id MerchantOperatingCity -> m (Maybe DPL.DriverPreferenceLock)
findCityLockRow cityId =
  IM.withInMemCache [cityLockCacheKey cityId] cityLockInMemTtlSeconds $
    QDPL.findByLockerTypeAndLockerId DPL.City cityId.getId

-- | 'findCityLockRow' for a request that must not fail because of it (sign-up, a driver's profile, the ride-start tier
-- check): a failed lookup is logged and reads as 'no city row', so the driver gets their own values as before cities had
-- rules. Dispatch's batch read keeps the plain version: its failure is caught there and the drivers are retried.
findCityLockRowOrNothing :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id MerchantOperatingCity -> m (Maybe DPL.DriverPreferenceLock)
findCityLockRowOrNothing cityId =
  withTryCatch "findCityLockRowOrNothing" (findCityLockRow cityId) >>= \case
    Right mbRow -> pure mbRow
    Left err -> Nothing <$ logError ("City lock row not read for " <> cityId.getId <> ": " <> show err)

cityLockCacheKey :: Id MerchantOperatingCity -> Text
cityLockCacheKey cityId = "DriverPreferenceLock:City:" <> cityId.getId

cityLockInMemTtlSeconds :: Seconds
cityLockInMemTtlSeconds = 60

-- | A city's rules cover only the drivers who joined after the city's row was first created: a driver who was already
-- there is never affected. The row's creation time is used, not its last update, so editing the rules later does not
-- reach back to earlier drivers. A driver whose join time is unknown is not covered.
cityRowCovering :: Maybe UTCTime -> Maybe DPL.DriverPreferenceLock -> Maybe DPL.DriverPreferenceLock
cityRowCovering mbJoined mbRow = do
  joined <- mbJoined
  row <- mbRow
  guard (joined >= row.createdAt)
  pure row

-- | The city's row as locks see it: only its locks and hidden preferences. A starting value ('DefaultOnJoin') is written
-- once at sign-up (cash ride, by 'cashRideStartFrom') and is no part of a driver's locks: kept here, it would be written
-- again when the driver joins a fleet or activates an RC, over what the driver chose, and would make every read look for
-- locks. Nothing when the row, so cut down, has no lock and hides nothing.
cityLocksCovering :: Maybe UTCTime -> Maybe DPL.DriverPreferenceLock -> Maybe DPL.DriverPreferenceLock
cityLocksCovering mbJoined mbRow = do
  row <- cityRowCovering mbJoined mbRow
  let policy = PreferencePolicy {hidden = row.policy.hidden, rules = filter ((== Locked) . (.mode)) row.policy.rules}
  guard (appliesWhenRead policy)
  pure row {DPL.policy = policy}

-- | What resolving a driver's locks reads besides the driver, so a caller that already has it (or reads it for many
-- drivers at once) does not read it again.
data LockInputs = LockInputs
  { driverInfo :: Maybe DI.DriverInformation,
    association :: Maybe DFDA.FleetDriverAssociation,
    -- | Whether the driver has an active fleet link at all. 'association' is only the link of a driver labelled a fleet
    -- driver, and the label is set a moment after the link is made: a city's cash ride rule must not apply in between.
    activeFleetLink :: Bool,
    campaigns :: CampaignLocks,
    rows :: Map.Map (DPL.LockerType, Text) DPL.DriverPreferenceLock,
    -- | The lock row of the driver's city, only when it covers this driver ('cityRowCovering': they joined after the row
    -- was created). The lowest priority: a fleet's or a campaign's rule for the same preference wins.
    cityRow :: Maybe DPL.DriverPreferenceLock
  }

readLockRows :: LockFlow m r => [Text] -> m (Map.Map (DPL.LockerType, Text) DPL.DriverPreferenceLock)
readLockRows [] = pure Map.empty
readLockRows lockerIds = rowMap <$> QDPL.findAllByLockerIds (DL.nub lockerIds)

rowMap :: [DPL.DriverPreferenceLock] -> Map.Map (DPL.LockerType, Text) DPL.DriverPreferenceLock
rowMap rows = Map.fromList [((row.lockerType, row.lockerId), row) | row <- rows]

campaignLockerIds :: CampaignLocks -> [Text]
campaignLockerIds campaigns =
  map fst $
    campaigns.openCampaigns <> campaigns.nextOpenings <> campaigns.autoAssignOpen <> campaigns.autoAssignNextOpenings

activeFleetAssociation :: LockFlow m r => DP.Person -> Maybe DI.DriverInformation -> m (Maybe DFDA.FleetDriverAssociation)
activeFleetAssociation driver mbDriverInfo
  | (mbDriverInfo >>= (.onboardingAs)) == Just DI.FLEET_DRIVER = QFDA.findByDriverId driver.id True
  | otherwise = pure Nothing

-- | A campaign's lock row is the only record of what it locks; its controls only say when (the lock window).
resolveLocks :: LockInputs -> DriverPreferenceLocks
resolveLocks inputs =
  let campaigns = inputs.campaigns
      findLockRow lockerType lockerId =
        withoutMovedAutoAssign lockerType <$> Map.lookup (lockerType, lockerId) inputs.rows
      -- A Campaign row cached from before migration 0036 still has the AutoAssignTiers rule its CampaignAutoAssign row
      -- now holds: drop it, or the tier lock would hold in either of the campaign's hours.
      withoutMovedAutoAssign lockerType row
        | lockerType == DPL.Campaign && Map.member (DPL.CampaignAutoAssign, row.lockerId) inputs.rows =
          row {DPL.policy = withoutAutoAssignTiers row.policy}
        | otherwise = row
      fleetRow = inputs.association >>= \assoc -> findLockRow DPL.Fleet assoc.fleetOwnerId
      -- A campaign's Campaign row follows its preference hours and its CampaignAutoAssign row its auto-assign hours
      -- (as silent assign does); each with when it next changes.
      inHours lockerType windows =
        [(row, changesAt) | (cjmId, changesAt) <- windows, Just row <- [findLockRow lockerType cjmId]]
      -- A ServedTiers rule's auto-assign part follows the auto-assign hours too; its tiers on/off don't.
      servedTiersInHours (row, changesAt)
        | row.lockerId `elem` map fst campaigns.autoAssignOpen = (row, changesAt)
        | otherwise = (row {DPL.policy = withoutAutoAssign row.policy}, changesAt)
      -- A campaign's auto-assign row ranks as its campaign does: priority ties go by the campaign row's age.
      asOldAsCampaign (row, changesAt) =
        let ageOf campaignRow = row {DPL.createdAt = campaignRow.createdAt}
         in (maybe row ageOf (findLockRow DPL.Campaign row.lockerId), changesAt)
      openRows =
        map servedTiersInHours (inHours DPL.Campaign campaigns.openCampaigns)
          <> map asOldAsCampaign (inHours DPL.CampaignAutoAssign campaigns.autoAssignOpen)
      closedRows =
        inHours DPL.Campaign campaigns.nextOpenings <> inHours DPL.CampaignAutoAssign campaigns.autoAssignNextOpenings
      -- The city's cash ride rule is left out for a driver with an active fleet link, labelled or not.
      cityRowHere
        | isJust inputs.association || inputs.activeFleetLink = withoutCityCashRide <$> inputs.cityRow
        | otherwise = inputs.cityRow
      rows = maybeToList fleetRow <> map fst openRows <> maybeToList cityRowHere
      servedTiersAutoAssignEdges =
        [ changesAt
          | (row, changesAt) <- inHours DPL.Campaign (campaigns.autoAssignOpen <> campaigns.autoAssignNextOpenings),
            withoutAutoAssign row.policy /= row.policy
        ]
      changes =
        [changesAt | (row, changesAt) <- openRows <> closedRows, locksSomething row.policy]
          <> servedTiersAutoAssignEdges
      byCampaign = \case
        DPL.Fleet -> False
        DPL.Campaign -> True
        DPL.CampaignAutoAssign -> True
        DPL.City -> False
   in DriverPreferenceLocks
        { driverInfo = inputs.driverInfo,
          fleetAssociation = inputs.association,
          policy = mergeLocksByPriority (isJust inputs.association) rows,
          campaignLocked = [rule.preference | (lockerType, rule) <- winningRules rows, byCampaign lockerType],
          cityLocked =
            [rule.preference | (DPL.City, rule) <- winningRules rows]
              <> [p | Just cityRow <- [inputs.cityRow], p <- cityRow.policy.hidden, p `notElem` concatMap (.policy.hidden) (maybeToList fleetRow <> map fst openRows)],
          recheckAt = if null changes then Nothing else Just (minimum changes)
        }
  where
    withoutAutoAssignTiers policy =
      PreferencePolicy policy.hidden (filter ((/= Just AutoAssignTiers) . (.value)) policy.rules)
    withoutAutoAssign policy = PreferencePolicy policy.hidden (map ruleWithoutAutoAssign policy.rules)
    ruleWithoutAutoAssign PreferenceRule {..} = PreferenceRule {value = noAutoAssign <$> value, ..}
    noAutoAssign value = case value of
      ServedTiers {allOn, perTier} -> ServedTiers allOn False [TierSetting s.tier s.isOn False | s <- perTier]
      ToggleValue _ -> value
      AutoAssignTiers -> value

-- | Whether a policy has anything that is applied when a driver is read (a lock, or a hidden preference), as opposed to only
-- starting values, which are written once at sign-up. Saving a policy with nothing of this kind, over one with nothing of
-- this kind, changes no driver's locks.
appliesWhenRead :: PreferencePolicy -> Bool
appliesWhenRead policy = not (null policy.hidden) || any (\rule -> rule.mode == Locked) policy.rules

locksSomething :: PreferencePolicy -> Bool
locksSomething policy = not (null policy.rules && null policy.hidden)

-- | What a fleet's drivers are held to: its lock row's policy plus the cash-ride lock every fleet driver has.
fleetDriverPolicy :: Maybe DPL.DriverPreferenceLock -> PreferencePolicy
fleetDriverPolicy = mergeLocksByPriority True . maybeToList

-- | For each preference the highest-priority row's rule wins. A fleet driver always keeps the implicit cash-ride lock
-- (dispatch reads cash ride from the fleet association, so a campaign can never govern it). Nor can a city: a city's
-- cash ride rule is left out for a fleet driver, or it would take the place of the fleet's implicit lock below.
mergeLocksByPriority :: Bool -> [DPL.DriverPreferenceLock] -> PreferencePolicy
mergeLocksByPriority inFleet allRows = PreferencePolicy {hidden = mergedHidden, rules = winning <> cashRideLock}
  where
    rows = if inFleet then map withoutCityCashRide allRows else allRows
    policies = map (.policy) (byPriority rows)
    mergedHidden = DL.nub (concatMap (.hidden) policies)
    cashRideLock =
      [ PreferenceRule {preference = CashRide, mode = Locked, value = Nothing, message = Nothing, showToDriver = False}
        | inFleet,
          CashRide `notElem` map (.preference) winning
      ]
    winning = map snd (winningRules rows)

-- | A city's row without its cash ride rule: a driver with a fleet link has the fleet's cash ride, never the city's.
withoutCityCashRide :: DPL.DriverPreferenceLock -> DPL.DriverPreferenceLock
withoutCityCashRide row
  | row.lockerType == DPL.City =
    row {DPL.policy = PreferencePolicy {hidden = row.policy.hidden, rules = filter ((/= CashRide) . (.preference)) row.policy.rules}}
  | otherwise = row

-- | For each preference, the rule that wins: a lock before a starting value (a 'DefaultOnJoin' rule locks nothing, so it
-- must not hide a lock below it), and among rules of the same kind the highest-priority row's, with that row's locker type.
winningRules :: [DPL.DriverPreferenceLock] -> [(DPL.LockerType, PreferenceRule)]
winningRules rows =
  DL.nubBy (\(_, a) (_, b) -> a.preference == b.preference) $
    DL.sortOn (\(_, rule) -> rule.mode /= Locked) $
      concatMap (\row -> map (row.lockerType,) row.policy.rules) (byPriority rows)

-- | Highest priority first; between rows of the same priority, the newer one first. A city's row always comes after every
-- fleet's and campaign's, even a campaign whose priority is 0 (which its save allows): city rules rank below them by kind,
-- not only by the number.
byPriority :: [DPL.DriverPreferenceLock] -> [DPL.DriverPreferenceLock]
byPriority = DL.sortOn (\row -> (row.lockerType == DPL.City, Down row.priority, Down row.createdAt))

data CampaignLocks = CampaignLocks
  { -- | The campaigns whose lock window is open now, each with when it closes (UTC).
    openCampaigns :: [(Text, UTCTime)],
    -- | When each of the driver's other campaigns next opens its lock window (UTC), for those that will.
    nextOpenings :: [(Text, UTCTime)],
    -- | The same two for the campaigns' auto-assign hours.
    autoAssignOpen :: [(Text, UTCTime)],
    autoAssignNextOpenings :: [(Text, UTCTime)]
  }

resolveCampaignLocks ::
  LockFlow m r =>
  Id MerchantOperatingCity ->
  Maybe [LYT.TagNameValueExpiry] ->
  m CampaignLocks
resolveCampaignLocks cityId mbTags
  | not (hasCampaignTag mbTags) = pure noCampaignLocks
  | otherwise = do
    clock <- cityClock cityId
    campaigns <- MgCampaign.campaignControlsFromTags clock.now (fromMaybe [] mbTags)
    pure (campaignLocksFrom clock campaigns)

noCampaignLocks :: CampaignLocks
noCampaignLocks = CampaignLocks [] [] [] []

-- | Now, in UTC and in the city's local time (campaign windows are local).
data CityClock = CityClock {now :: UTCTime, localNow :: UTCTime}

cityClock :: LockFlow m r => Id MerchantOperatingCity -> m CityClock
cityClock cityId = do
  config <- getOneConfig (TransporterConfigDimensions cityId.getId) Nothing
  now <- getCurrentTime
  localNow <- maybe (pure now) (\tc -> getLocalCurrentTime tc.timeDiffFromUtc) config
  pure CityClock {now, localNow}

-- | A driver's campaign lock windows, from their enabled campaigns' controls.
campaignLocksFrom :: CityClock -> [CampaignControls] -> CampaignLocks
campaignLocksFrom CityClock {now, localNow} campaigns =
  CampaignLocks
    { openCampaigns = openIn (.preferencePolicyEnableIn),
      nextOpenings = nextIn (.preferencePolicyEnableIn),
      autoAssignOpen = openIn (.autoAssignEnableIn),
      autoAssignNextOpenings = nextIn (.autoAssignEnableIn)
    }
  where
    isOpen enableIn campaign = MgCampaign.inCampaignHours localNow (enableIn campaign) campaign
    openIn enableIn =
      [ (campaign.cjmId, toUtc (snd (campaignWindow (enableIn campaign) localNow campaign)))
        | campaign <- campaigns,
          isOpen enableIn campaign
      ]
    nextIn enableIn =
      [ (campaign.cjmId, toUtc opensAt)
        | campaign <- campaigns,
          not (isOpen enableIn campaign),
          Just opensAt <- [nextOpening enableIn campaign]
      ]
    nextOpening enableIn campaign
      | campaign.campaignStartDate > localNow = Just campaign.campaignStartDate
      | enableIn campaign == Mg.TimeBound = campaign.timeBounds >>= Window.nextPeakStart localNow
      | otherwise = Nothing
    toUtc = addUTCTime (diffUTCTime now localNow)

-- | The peak a locking campaign is in. An all-day one gets the local day, so its locks are looked at again every
-- midnight and end with the campaign.
campaignWindow :: Mg.ControlFeatureEnableIn -> UTCTime -> CampaignControls -> (UTCTime, UTCTime)
campaignWindow enableIn localNow campaign = (max start campaign.campaignStartDate, end)
  where
    today = utctDay localNow
    (start, end) = fromMaybe (UTCTime today 0, UTCTime (addDays 1 today) 0) $ do
      guard (enableIn == Mg.TimeBound)
      bounds <- campaign.timeBounds
      Window.currentPeak localNow bounds

-- | The locks of a driver with no fleet, from campaigns only (no city row), at this UTC and city-local time (pure; for tests).
campaignOnlyLocks :: UTCTime -> UTCTime -> [CampaignControls] -> [DPL.DriverPreferenceLock] -> DriverPreferenceLocks
campaignOnlyLocks now localNow controls rows =
  resolveLocks LockInputs {driverInfo = Nothing, association = Nothing, activeFleetLink = False, campaigns, rows = rowMap rows, cityRow = Nothing}
  where
    campaigns = campaignLocksFrom CityClock {now, localNow} controls

-- | The auto-assign config locking a campaign member's auto-accept switch: only a campaign inside its auto-assign
-- hours (when its CampaignAutoAssign row holds) has one in force.
campaignAutoAssignConfig :: LockFlow m r => Id MerchantOperatingCity -> DP.Person -> m (Maybe DFC.AutoAssignConfig)
campaignAutoAssignConfig cityId driver = do
  clock <- cityClock cityId
  campaigns <- MgCampaign.campaignControlsFromTags clock.now (fromMaybe [] driver.driverTag)
  pure (inHoursAutoAssignConfig clock.localNow campaigns)

-- | The first config of the campaigns inside their auto-assign hours at this city-local time (pure; for tests).
inHoursAutoAssignConfig :: UTCTime -> [CampaignControls] -> Maybe DFC.AutoAssignConfig
inHoursAutoAssignConfig localNow campaigns =
  listToMaybe
    [ config
      | campaign <- campaigns,
        MgCampaign.inCampaignHours localNow campaign.autoAssignEnableIn campaign,
        A.Success config <- A.fromJSON <$> maybeToList campaign.autoAssign
    ]

hasCampaignTag :: Maybe [LYT.TagNameValueExpiry] -> Bool
hasCampaignTag = maybe False (any MgCampaign.isIjCampaignTag)

lockedToggle :: DriverPreferenceLocks -> DriverPreference -> Maybe Bool
lockedToggle locks = lockedToggleIn locks.policy

lockedToggleIn :: PreferencePolicy -> DriverPreference -> Maybe Bool
lockedToggleIn policy p = case lockedValueIn policy p of
  Just (ToggleValue v) -> Just v
  _ -> Nothing

lockedValueOf :: DriverPreferenceLocks -> DriverPreference -> Maybe PreferenceValue
lockedValueOf locks = lockedValueIn locks.policy

lockedValueIn :: PreferencePolicy -> DriverPreference -> Maybe PreferenceValue
lockedValueIn policy p = lockedRule policy p >>= (.value)

-- | The rule that locks this preference, if any.
lockedRule :: PreferencePolicy -> DriverPreference -> Maybe PreferenceRule
lockedRule policy p = find (\rule -> rule.preference == p && rule.mode == Locked) policy.rules

withPreferenceLocks :: LockFlow m r => Id MerchantOperatingCity -> DriverRecords -> m (DriverPreferenceLocks, LockedDriver)
withPreferenceLocks cityId records = do
  locks <- resolveDriverLocks records.person (Just records.driverInfo) cityId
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
  locksByDriver <- findAllPreferenceLocks Nothing drivers
  forM drivers $ \driver -> maybe (pure (lockedDriver driver)) (`applyPreferenceLocks` driver) (HashMap.lookup driver.person.id locksByDriver)

-- | The locks of each driver one may apply to (a fleet, a campaign or their city has a lock); the others are left out.
-- Each read is made once for all the drivers: their fleet links (unless the caller has them), their lockers' lock rows
-- and each city's lock row.
findAllPreferenceLocks :: LockFlow m r => Maybe [DFDA.FleetDriverAssociation] -> [DriverRecords] -> m (HashMap.HashMap (Id DP.Person) DriverPreferenceLocks)
findAllPreferenceLocks mbAssociations drivers = do
  associations <- case mbAssociations of
    Just known -> pure known
    Nothing -> if null drivers then pure [] else QFDA.findAllByDriverIds (map (\driver -> driver.person.id) drivers)
  let -- newest link last, so it wins (the same rule as findByDriverId)
      associationMap = HashMap.fromList [(assoc.driverId, assoc) | assoc <- DL.sortOn (.createdAt) associations]
      linkOf (driver :: DriverRecords) = HashMap.lookup driver.person.id associationMap
      activeLinked = HashMap.fromList [(assoc.driverId, ()) | assoc <- associations, assoc.isActive]
      lockersOf (driver :: DriverRecords) = driverLockers ((.fleetOwnerId) <$> linkOf driver) driver.person.driverTag
  -- Every locker's rows in one read; a driver none of whose lockers locks anything is left out.
  rows <- readLockRows (concatMap lockersOf drivers)
  -- Each city's own lock row, once per city however many drivers it has.
  cityRows <- fmap (HashMap.fromList . catMaybes) . forM (DL.nub (map (\(driver :: DriverRecords) -> driver.person.merchantOperatingCityId) drivers)) $ \cityId ->
    fmap (cityId,) <$> findCityLockRow cityId
  let locking = [row.lockerId | row <- Map.elems rows, locksSomething row.policy]
      cityRowOf (driver :: DriverRecords) = cityLocksCovering (Just driver.driverInfo.createdAt) (HashMap.lookup driver.person.merchantOperatingCityId cityRows)
      -- Dispatch uses a city's locks, not its hidden preferences.
      lockedByCity driver = maybe False (any ((== Locked) . (.mode)) . (.policy.rules)) (cityRowOf driver)
      lockableDrivers = filter (\driver -> any (`elem` locking) (lockersOf driver) || lockedByCity driver) drivers
  -- Each city's clock once, and each campaign's controls once, however many drivers share them.
  let campaignDrivers = filter (\driver -> hasCampaignTag driver.person.driverTag) lockableDrivers
  clocks <- fmap HashMap.fromList . forM (DL.nub (map (\driver -> driver.person.merchantOperatingCityId) campaignDrivers)) $ \cityId -> (cityId,) <$> cityClock cityId
  now <- getCurrentTime
  let campaignIdsOf (driver :: DriverRecords) = MgCampaign.campaignIdsFromTags now (fromMaybe [] driver.person.driverTag)
  controls <- fmap (HashMap.fromList . catMaybes) . forM (DL.nub (concatMap campaignIdsOf campaignDrivers)) $ \cjmId ->
    fmap (cjmId,) <$> getCampaignControls (Id cjmId)
  let campaignsOf (driver :: DriverRecords) = case HashMap.lookup driver.person.merchantOperatingCityId clocks of
        Just clock
          | hasCampaignTag driver.person.driverTag ->
            campaignLocksFrom clock (filter (.enabled) (mapMaybe (`HashMap.lookup` controls) (campaignIdsOf driver)))
        _ -> noCampaignLocks
      campaignsByDriver = map (\driver -> (driver, campaignsOf driver)) lockableDrivers
  let -- the fleet's locks bind only a fleet driver (the same rule as activeFleetAssociation)
      fleetLinkOf (driver :: DriverRecords) = if driver.driverInfo.onboardingAs == Just DI.FLEET_DRIVER then linkOf driver else Nothing
  pure $
    HashMap.fromList
      [ (driver.person.id, resolveLocks LockInputs {driverInfo = Just driver.driverInfo, association = fleetLinkOf driver, activeFleetLink = HashMap.member driver.person.id activeLinked, campaigns, rows, cityRow = cityRowOf driver})
        | (driver, campaigns) <- campaignsByDriver
      ]

-- | Each vehicle's driver with their person and info rows; a driver missing either is left out.
driverRecords :: [DP.Person] -> [DI.DriverInformation] -> [DV.Vehicle] -> [DriverRecords]
driverRecords persons infos vehicles =
  [DriverRecords p i v | v <- vehicles, Just p <- [HashMap.lookup v.driverId personMap], Just i <- [HashMap.lookup v.driverId infoMap]]
  where
    personMap = HashMap.fromList [(p.id, p) | p <- persons]
    infoMap = HashMap.fromList [(i.driverId, i) | i <- infos]

-- | 'hasTierSelected' for a caller that already has the driver's locked preferences: no read.
tierSelectedWith :: DV.Vehicle -> Maybe LockedDriver -> ServiceTierType -> Bool
tierSelectedWith vehicle mbLocked tier = tier `elem` maybe (ownValue vehicle.selectedServiceTiers) (.selectedServiceTiers) mbLocked

-- | Whether a driver takes rides of this tier, with their locks applied: a lock can add a tier or take one away. Pass
-- the person and driver info the caller already has (the rest is read); locks are looked up only for a driver a fleet
-- or campaign may lock.
hasTierSelected :: LockFlow m r => Maybe DP.Person -> Maybe DI.DriverInformation -> DV.Vehicle -> ServiceTierType -> m Bool
hasTierSelected knownPerson knownInfo vehicle tier = do
  mbPerson <- maybe (QPerson.findById vehicle.driverId) (pure . Just) knownPerson
  mbInfo <- maybe (QDI.findById vehicle.driverId) (pure . Just) knownInfo
  case DriverRecords <$> mbPerson <*> mbInfo <*> pure vehicle of
    Just records -> do
      mbCityRow <- findCityLockRowOrNothing records.person.merchantOperatingCityId
      if hasCampaignTag records.person.driverTag || records.driverInfo.onboardingAs == Just DI.FLEET_DRIVER || cityMayLock records.driverInfo.createdAt mbCityRow
        then (\(_, locked) -> tierSelectedWith vehicle (Just locked) tier) <$> withPreferenceLocks records.person.merchantOperatingCityId records
        else pure (tierSelectedWith vehicle Nothing tier)
    Nothing -> pure (tierSelectedWith vehicle Nothing tier)

-- | Whether a city's row can lock a driver who joined at this time: it covers them and has something applied on read.
-- (A city's row is remembered for a minute, so asking is cheap.)
cityMayLock :: UTCTime -> Maybe DPL.DriverPreferenceLock -> Bool
cityMayLock joined mbRow = isJust (cityLocksCovering (Just joined) mbRow)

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
    pure $ maybe association (\row -> withCashRideLock (lockedValueIn row.policy CashRide) association) mbRow

-- | 'lockCashRide' for a caller that already has the driver's locks: no read.
withLockedCashRide :: DriverPreferenceLocks -> DFDA.FleetDriverAssociation -> DFDA.FleetDriverAssociation
withLockedCashRide locks = withCashRideLock (lockedValueOf locks CashRide)

withCashRideLock :: Maybe PreferenceValue -> DFDA.FleetDriverAssociation -> DFDA.FleetDriverAssociation
withCashRideLock lockedValue association = case lockedValue of
  Just (ToggleValue allowed) -> association {DFDA.enableCashRide = lockable (Just allowed)}
  _ -> association

-- | Reads 'applyPreferenceLocksWith' can take from a caller that already made them for many drivers at once
-- (Nothing: read it here, when needed).
newtype LockPrefetch = LockPrefetch
  { driverStats :: Maybe (Maybe DDriverStats.DriverStats)
  }

noPrefetch :: LockPrefetch
noPrefetch = LockPrefetch {driverStats = Nothing}

-- | The driver's records with the locked values in place of the driver's own. A fleet driver's cash ride is not here: it
-- lives on the fleet association ('withLockedCashRide'). An individual driver's is, on their driver information.
applyPreferenceLocks :: LockFlow m r => DriverPreferenceLocks -> DriverRecords -> m LockedDriver
applyPreferenceLocks locks records = fst <$> applyPreferenceLocksWith noPrefetch locks records

-- | 'applyPreferenceLocks', also returning the tiers the vehicle serves when a tier or trip-type lock needed them, so a caller
-- that needs them too does not work them out again.
applyPreferenceLocksWith :: LockFlow m r => LockPrefetch -> DriverPreferenceLocks -> DriverRecords -> m (LockedDriver, Maybe [(DVST.VehicleServiceTier, Bool)])
applyPreferenceLocksWith prefetch locks records = do
  (locked, served) <- applyTripAndTierLocks prefetch locks records
  pure (withCashRideOnDriver locks locked, served)

-- | The cash ride lock that governs a driver with no fleet: a city's. A fleet driver's cash ride is the fleet's, whose
-- implicit lock sits on the fleet association, so none is returned for them.
individualCashRideLock :: DriverPreferenceLocks -> Maybe Bool
individualCashRideLock locks = if isNothing locks.fleetAssociation then lockedToggle locks CashRide else Nothing

-- | A driver's own cash ride flag with the locks in place, for a read that has the locks but not the locked records.
lockedCashRideFlag :: DriverPreferenceLocks -> Maybe Bool -> Maybe Bool
lockedCashRideFlag locks own = maybe own Just (individualCashRideLock locks)

-- | 'lockedCashRideFlag' for a read that has no locks yet: reads the city's lock row (remembered, so cheap). A driver in
-- a fleet is not checked for here: 'Storage.Queries.FleetDriverAssociationExtra.effectiveEnableCashRide' ignores this flag
-- while they have an active fleet link, and their cash ride is governed by the link ('lockCashRide'). Whether a driver is
-- labelled a fleet driver is not asked: ending a link leaves the label, so a driver who left a fleet still gets the city's lock,
-- as they do in dispatch.
lockCashRideFlag ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r) =>
  DI.DriverInformation ->
  Id MerchantOperatingCity ->
  Maybe Bool ->
  m (Maybe Bool)
lockCashRideFlag info cityId own = maybe own Just . cityCashRideLockFor (Just info.createdAt) <$> findCityLockRowOrNothing cityId

-- | The cash ride lock a city's row puts on a driver who joined at this time: its locked on/off value for cash ride, when
-- the row covers the driver.
cityCashRideLockFor :: Maybe UTCTime -> Maybe DPL.DriverPreferenceLock -> Maybe Bool
cityCashRideLockFor mbJoined mbRow = cityRowCovering mbJoined mbRow >>= \row -> lockedToggleIn row.policy CashRide

-- | What a new driver, joining at this time, starts with for cash ride: the value of the city's starting-value rule for
-- them, else on.
cityCashRideStart :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => UTCTime -> Id MerchantOperatingCity -> m Bool
cityCashRideStart joined cityId = cashRideStartFrom joined <$> findCityLockRowOrNothing cityId

-- | 'cityCashRideStart' for a row already read: only a starting-value rule (not a lock) with an on/off value counts, and
-- only if the row covers a driver who joins at this time (a row created after it does not).
cashRideStartFrom :: UTCTime -> Maybe DPL.DriverPreferenceLock -> Bool
cashRideStartFrom joined mbRow = fromMaybe True $ do
  row <- cityRowCovering (Just joined) mbRow
  rule <- find (\rule -> rule.preference == CashRide && rule.mode == DefaultOnJoin) row.policy.rules
  case rule.value of
    Just (ToggleValue startsOn) -> Just startsOn
    _ -> Nothing

-- | The locked driver with an individual driver's locked cash ride on their driver information.
withCashRideOnDriver :: DriverPreferenceLocks -> LockedDriver -> LockedDriver
withCashRideOnDriver locks locked = case individualCashRideLock locks of
  Nothing -> locked
  Just allowed ->
    let DriverRecords person info vehicle = locked.records
     in locked {records = DriverRecords person (info {DI.enableCashRide = lockable (Just allowed)}) vehicle}

-- | Everything 'applyPreferenceLocksWith' applies except cash ride: AC, auto-assign, area preference and trip types.
applyTripAndTierLocks :: LockFlow m r => LockPrefetch -> DriverPreferenceLocks -> DriverRecords -> m (LockedDriver, Maybe [(DVST.VehicleServiceTier, Bool)])
applyTripAndTierLocks prefetch locks records = do
  let person = records.person
      driverInfo = records.driverInfo
      vehicle = records.vehicle
      tags = fromMaybe [] person.driverTag
      acLock = lockedToggle locks AirConditioned
      areaLock = lockedToggle locks AreaPreference
      rentalLock = lockedToggle locks Rental
      interCityLock = lockedToggle locks InterCity
      intraCityLock = lockedToggle locks IntraCity
      tierLock = lockedValueOf locks ServiceTier
      autoAssignLock = tierLock == Just AutoAssignTiers
      servedTiersLock = case tierLock of
        Just ServedTiers {} -> True
        _ -> False
      tripTypesLocked = isJust rentalLock || isJust interCityLock || isJust intraCityLock
  if isNothing acLock && isNothing areaLock && not autoAssignLock && not servedTiersLock && not tripTypesLocked
    then pure (lockedDriver records, Nothing)
    else do
      cityTiers <- CQVST.findAllByMerchantOpCityId person.merchantOperatingCityId Nothing
      now <- getCurrentTime
      -- 1. AC. Off: turn it off. On: only a campaign's lock, and only when the vehicle can have AC.
      --    Nothing when AC stays as it is.
      let isAcOn = ownValue vehicle.airConditioned /= Just False
          byCampaign = AirConditioned `elem` locks.campaignLocked
          newAc = case acLock of
            Just True | not isAcOn && byCampaign && acOnAllowed cityTiers vehicle driverInfo -> Just True
            Just False | isAcOn -> Just False
            _ -> Nothing

      -- Driver stats are needed only to work out tiers: when AC changes, or tiers or a trip type are locked.
      driverStats <-
        if isJust newAc || servedTiersLock || tripTypesLocked
          then maybe (QDriverStats.findById person.id) pure prefetch.driverStats
          else pure Nothing

      -- AC changes which tiers the vehicle can take, so they are worked out again.
      let acVehicle = case newAc of
            Nothing -> vehicle
            Just acOn ->
              let switched = vehicle {DV.airConditioned = lockable (Just acOn)}
                  tiers = SVST.recomputedTiersFrom driverInfo switched cityTiers driverStats person.driverTag Nothing now
               in switched {DV.selectedServiceTiers = lockable tiers}

      -- The tiers the vehicle can take (AC included). Trip types and a served-tiers lock both read them. A served-tiers lock
      -- turns tiers on, so a region-restricted tier needs the driver's permits (read only when the city has one).
      -- No active RC means no permits, not unknown ones: a region-restricted tier stays off.
      permitRegions <- if servedTiersLock then Just . fromMaybe [] <$> SVST.fetchPermitRegionsIfNeeded cityTiers person.id else pure Nothing
      let served = SVST.selectVehicleTierForDriverWithUsageRestriction SVST.AllowedVariants driverInfo acVehicle cityTiers driverStats person.driverTag permitRegions now

      -- 2. Served tiers: each tier the lock sets is on or off whatever the driver chose. Auto-assign on makes it
      --    auto-accept and puts it on the AutoAssign tag; off leaves the driver's own auto-accept.
      let ownSelected = ownValue acVehicle.selectedServiceTiers
          ownAutoAccept = fromMaybe [] (ownValue acVehicle.selectedAutoAcceptTiers)
          servable = [tier.serviceTierType | (tier, False) <- served]
          lockSettings = maybe [] (\value -> servedTierSettings value servable ownSelected) tierLock
          (lockSelected, lockAutoAccept) = withTierSettings lockSettings ownSelected ownAutoAccept
          addedTiers = DL.nub ((lockSelected DL.\\ ownSelected) <> (lockAutoAccept DL.\\ ownAutoAccept))
      -- A lock turns on no tier the low-wallet revoke would take off ('SVST.checkAndAutoDisableWalletGatedTiers').
      walletBlocked <- walletBlockedTiers person cityTiers addedTiers
      let walletSafe setting = case lookup setting.tier walletBlocked of
            Just DC.AutoAcceptOnly | setting.tier `notElem` ownSelected -> Nothing -- can't be on without auto-accept
            Just _ | setting.tier `notElem` ownAutoAccept -> Just (TierSetting setting.tier setting.isOn False)
            _ -> Just setting
          walletSettings = mapMaybe walletSafe lockSettings
          -- Re-checked after the wallet: what it keeps back must not leave the driver no tier on either.
          settings = if null (fst (withTierSettings walletSettings ownSelected ownAutoAccept)) then [] else walletSettings
          (tierSelected, tierAutoAccept) = withTierSettings settings ownSelected ownAutoAccept
          tieredVehicle
            | null settings = acVehicle
            | otherwise =
              acVehicle {DV.selectedServiceTiers = lockable tierSelected, DV.selectedAutoAcceptTiers = lockable (Just tierAutoAccept)}
          tieredTags = retagAutoAssign [s.tier | s <- settings, s.autoAssign] [s.tier | s <- settings, not s.isOn] tags

      -- 3. Auto-assign: the selected tiers auto-accept and go on the AutoAssign tag.
      let assigned = autoAssignedTiers tieredVehicle tieredTags
          lockedVehicle = if autoAssignLock then tieredVehicle {DV.selectedAutoAcceptTiers = lockable (Just assigned.autoAcceptTiers)} else tieredVehicle
          tagsAfterAutoAssign = if autoAssignLock then assigned.tags else tieredTags

      -- 4. Area preference: the locked value goes on its tag.
      let lockedTags = case areaLock of
            Just enabled -> setTag AreaPref.areaPreferenceEnabledTagName (LYT.TextValue (AreaPref.mkEnabledTagValue enabled)) tagsAfterAutoAssign
            Nothing -> tagsAfterAutoAssign

      -- 5. Trip types: a locked one is on only when a tier the vehicle serves allows it. If that would leave no trip
      --    type, the driver keeps their own.
      lockedInfo <-
        if not tripTypesLocked
          then pure driverInfo
          else case tripTypesUnderLocks locks.policy driverInfo served (rentalLock, interCityLock, intraCityLock) of
            Just (rental, interCity, intraCity) ->
              pure
                driverInfo
                  { DI.canSwitchToRental = lockable rental,
                    DI.canSwitchToInterCity = lockable interCity,
                    DI.canSwitchToIntraCity = lockable intraCity
                  }
            Nothing -> do
              logInfo $ "Preference locks would turn every trip type off for driver " <> person.id.getId <> "; keeping their own trip types"
              pure driverInfo

      let lockedPerson = if lockedTags == tags then person else person {DP.driverTag = Just lockedTags}
          servedTiers = if tripTypesLocked || servedTiersLock then Just served else Nothing
      pure (lockedDriver DriverRecords {person = lockedPerson, driverInfo = lockedInfo, vehicle = lockedVehicle}, servedTiers)
  where
    -- Of these tiers, the ones the wallet gate keeps from a driver who can't afford them, with their auto-accept mode (the
    -- low-wallet revoke's rule). Reads the config and wallet only when one of them has a wallet minimum.
    walletBlockedTiers person cityTiers tiers = do
      let gated =
            [ (tier.serviceTierType, cfg.mode, minBalance)
              | tier <- cityTiers,
                tier.serviceTierType `elem` tiers,
                Just cfg <- [tier.autoAcceptanceConfig],
                cfg.enabled,
                Just minBalance <- [cfg.minWalletBalance]
            ]
      if null gated
        then pure []
        else do
          config <- getOneConfig (TransporterConfigDimensions person.merchantOperatingCityId.getId) Nothing
          if maybe False (\tc -> fromMaybe False tc.driverWalletConfig.enableWalletGatedTierCheck) config
            then do
              mbBalance <- getWalletBalanceByOwner DRIVER person.id.getId
              -- A lock grants the tier, so a missing wallet blocks it, as the driver's own opt-in does.
              pure [(tier, mode) | (tier, mode, minBalance) <- gated, maybe True (< minBalance) mbBalance]
            else pure []

-- | Whether AC may be turned on for this vehicle: its variant has an AC tier, the driver's AC use isn't restricted, and
-- their AC score meets a tier's threshold. Joining a fleet and applying a lock both decide with this.
acOnAllowed :: [DVST.VehicleServiceTier] -> DV.Vehicle -> DI.DriverInformation -> Bool
acOnAllowed cityTiers vehicle info =
  not (null thresholds)
    && info.acUsageRestrictionType == DI.NoRestriction
    && any (fromMaybe 0 info.airConditionScore <=) thresholds
  where
    thresholds = [t | tier <- cityTiers, vehicle.variant `elem` tier.allowedVehicleVariant, Just t <- [tier.airConditionedThreshold]]

-- | What an auto-assign lock gives the vehicle: every tier it has selected auto-accepts and goes on the AutoAssign tag
-- (dispatch needs both). Nothing is checked here; dispatch silent-assigns only a tier whose auto-accept config is on.
data AutoAssigned = AutoAssigned
  { autoAcceptTiers :: [ServiceTierType],
    tags :: [LYT.TagNameValueExpiry]
  }

autoAssignedTiers :: DV.Vehicle -> [LYT.TagNameValueExpiry] -> AutoAssigned
autoAssignedTiers vehicle tags =
  AutoAssigned
    { autoAcceptTiers = DL.nub (fromMaybe [] (ownValue vehicle.selectedAutoAcceptTiers) <> selected),
      tags = retagAutoAssign selected [] tags
    }
  where
    selected = ownValue vehicle.selectedServiceTiers

-- | The AutoAssign tag with these tiers added and those removed; the same list when that changes nothing.
retagAutoAssign :: [ServiceTierType] -> [ServiceTierType] -> [LYT.TagNameValueExpiry] -> [LYT.TagNameValueExpiry]
retagAutoAssign added removed tags
  | null onTag && null offTag = tags
  | null newTiers = Yudhishthira.removeTagName (Just tags) (LYT.TagNameValue "AutoAssign")
  | otherwise = setTag "AutoAssign" (LYT.ArrayValue newTiers) tags
  where
    isTagged tier = Yudhishthira.elemTagValue (LYT.TagName "AutoAssign") tier tags
    onTag = filter (not . isTagged) (map show added)
    offTag = filter isTagged (map show removed)
    newTiers = DL.nub (filter (`notElem` offTag) taggedTiers <> onTag)
    taggedTiers = case Yudhishthira.accessTagKey (LYT.TagName "AutoAssign") (Yudhishthira.convertTags tags) of
      Just (A.String v) -> [v]
      Just (A.Array vs) -> [v | A.String v <- V.toList vs]
      _ -> []

-- | What a 'ServedTiers' lock sets each of these tiers (the ones the vehicle can take) to: the tier's own entry in
-- perTier, else allOn/allAutoAssign. A tier it doesn't set keeps the driver's own setting. A lock that would leave the
-- driver (with these tiers selected) no tier on sets nothing, so they keep their own, as trip types do.
servedTierSettings :: PreferenceValue -> [ServiceTierType] -> [ServiceTierType] -> [TierSetting]
servedTierSettings value servable selected = case value of
  ServedTiers {allOn, allAutoAssign, perTier} ->
    let settings =
          [ setting
            | tier <- servable,
              Just setting <- [find ((== tier) . (.tier)) perTier <|> (\turnedOn -> TierSetting tier turnedOn (turnedOn && allAutoAssign)) <$> allOn]
          ]
     in if null (fst (withTierSettings settings selected [])) then [] else settings
  ToggleValue _ -> []
  AutoAssignTiers -> []

-- | The driver's selected and auto-accept tiers with these settings applied: a tier set off leaves both, a tier set on
-- joins the selected ones, and an auto-assigned one joins auto-accept too.
withTierSettings :: [TierSetting] -> [ServiceTierType] -> [ServiceTierType] -> ([ServiceTierType], [ServiceTierType])
withTierSettings settings selected autoAccept =
  ( DL.nub (filter (`notElem` off) selected <> [s.tier | s <- settings, s.isOn]),
    DL.nub (filter (`notElem` off) autoAccept <> [s.tier | s <- settings, s.autoAssign])
  )
  where
    off = [s.tier | s <- settings, not s.isOn]

-- | The trip types with these locks applied, or Nothing when they would leave the driver no trip type at all (then the
-- driver keeps their own: the trip-type save has the same guard). A policy can't lock all three off, but a lock can
-- still leave a driver with none, e.g. IntraCity off for a driver who serves only intra-city rides. A trip type
-- locked with no value keeps the driver's own value.
tripTypesUnderLocks :: PreferencePolicy -> DI.DriverInformation -> [(DVST.VehicleServiceTier, Bool)] -> (Maybe Bool, Maybe Bool, Maybe Bool) -> Maybe (Bool, Bool, Bool)
tripTypesUnderLocks policy info served (rental, interCity, intraCity)
  | not finalRental && not finalInterCity && not finalIntraCity = Nothing
  | otherwise = Just (finalRental, finalInterCity, finalIntraCity)
  where
    (newRental, newInterCity, newIntraCity) = SVST.resultingTripTypeSwitches info served rental interCity intraCity
    lockedAsIs p = maybe False (isNothing . (.value)) (lockedRule policy p)
    finalRental = if lockedAsIs Rental then ownValue info.canSwitchToRental else newRental
    finalInterCity = if lockedAsIs InterCity then ownValue info.canSwitchToInterCity else newInterCity
    finalIntraCity = if lockedAsIs IntraCity then ownValue info.canSwitchToIntraCity else newIntraCity

setTag :: Text -> LYT.TagValue -> [LYT.TagNameValueExpiry] -> [LYT.TagNameValueExpiry]
setTag name value existing =
  Yudhishthira.removeTagName (Just existing) (LYT.TagNameValue name)
    <> [Yudhishthira.mkTagNameValueExpiryAt (LYT.TagName name) value Nothing]

-- | Who may lock a driver: their fleet owner and their campaigns.
driverLockers :: Maybe Text -> Maybe [LYT.TagNameValueExpiry] -> [Text]
driverLockers mbFleetOwnerId mbTags = maybeToList mbFleetOwnerId <> map (.cjmId) (MgCampaign.membershipsFromTags (fromMaybe [] mbTags))
