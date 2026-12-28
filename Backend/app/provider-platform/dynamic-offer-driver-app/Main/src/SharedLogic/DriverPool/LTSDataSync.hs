module SharedLogic.DriverPool.LTSDataSync
  ( syncDriverPoolDataToLTS,
    deleteDriverPoolDataFromLTS,
    DriverPoolDataUpdate (..),
    SetField (..),
    set,
    emptyUpdate,
    driverPoolSyncLockKey,
  )
where

import Data.List (sort, sortOn)
import Data.Ord (Down (..))
import qualified Data.Text as T
import qualified Data.Time.Calendar as Days
import Domain.Types.Common (DriverMode)
import qualified Domain.Types.DriverGoHomeRequest as DDGR
import qualified Domain.Types.DriverInformation as DI
import qualified Domain.Types.Extra.MerchantPaymentMethod as DMPM
import Domain.Types.Extra.Plan (ServiceNames)
import qualified Domain.Types.FleetOwnership as DFO
import Domain.Types.Person (Driver, Gender)
import Domain.Types.ServiceTierType (ServiceTierType)
import Domain.Types.VehicleVariant (VehicleVariant)
import qualified Kernel.External.Maps as Maps
import qualified Kernel.External.Notification.FCM.Types as FCM
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.Id
import Kernel.Types.Version (CloudType (..), Device, Version)
import Kernel.Utils.Common
import qualified Lib.IncentiveJourney.CampaignTag as CampaignTag
import qualified Lib.Yudhishthira.Types as LYT
import qualified SharedLogic.DriverPool.DriverPoolData as DPD
import qualified SharedLogic.DriverSupplyCounter as DSC

-- | Represents an optional field update.
--   Unchanged  = don't touch this field in LTS (default in emptyUpdate)
--   Set value  = write this value to LTS (value can itself be Maybe for nullable fields)
data SetField a = Unchanged | Set a
  deriving (Show, Eq)

-- | Convenience: wrap a value in Set.
set :: a -> SetField a
set = Set

-- | Represents a partial update to the driver's pool data in LTS.
-- Only fields marked 'Set' will be written; 'Unchanged' means "skip this field".
-- This is a MERGE operation — Unchanged fields keep their existing LTS values.
data DriverPoolDataUpdate = DriverPoolDataUpdate
  { -- Class 2 fields (sync, LTS authoritative for dispatch)
    active :: SetField Bool,
    mode :: SetField (Maybe DriverMode),
    onRide :: SetField Bool,
    onRideTripCategory :: SetField (Maybe Text),
    onNudgeRide :: SetField (Maybe Bool),
    hasAdvanceBooking :: SetField (Maybe Bool),
    latestScheduledBooking :: SetField (Maybe UTCTime),
    latestScheduledPickup :: SetField (Maybe Maps.LatLong),
    deviceToken :: SetField (Maybe FCM.FCMRecipientToken),
    goHomeStatus :: SetField (Maybe DDGR.DriverGoHomeRequestStatus),
    variant :: SetField VehicleVariant,
    selectedServiceTiers :: SetField [ServiceTierType],
    selectedAutoAcceptTiers :: SetField (Maybe [ServiceTierType]),
    -- Class 1 fields (sync, driver DB authoritative)
    enabled :: SetField Bool,
    blocked :: SetField Bool,
    isDisabledReasonFlag :: SetField (Maybe Bool),
    subscribed :: SetField Bool,
    rideBillingModel :: SetField (Maybe ServiceNames),
    canSwitchToRental :: SetField Bool,
    canSwitchToInterCity :: SetField Bool,
    canSwitchToIntraCity :: SetField Bool,
    enableForAirport :: SetField (Maybe DI.AirportRestrictionType),
    forwardBatchingEnabled :: SetField Bool,
    isSpecialLocWarrior :: SetField Bool,
    tollRouteBlockedTill :: SetField (Maybe UTCTime),
    softBlockStiers :: SetField (Maybe [ServiceTierType]),
    acUsageRestrictionType :: SetField (Maybe Text),
    acRestrictionLiftCount :: SetField Int,
    tripDistanceMinThreshold :: SetField (Maybe Meters),
    tripDistanceMaxThreshold :: SetField (Maybe Meters),
    maxPickupRadius :: SetField (Maybe Meters),
    isPetModeEnabled :: SetField Bool,
    enableCashRide :: SetField (Maybe Bool),
    chargesEnabled :: SetField Bool,
    bankAccountPaymentMode :: SetField (Maybe DMPM.PaymentMode),
    language :: SetField (Maybe Maps.Language),
    gender :: SetField Gender,
    driverTag :: SetField (Maybe [LYT.TagNameValueExpiry]),
    clientDevice :: SetField (Maybe Device),
    clientSdkVersion :: SetField (Maybe Version),
    clientBundleVersion :: SetField (Maybe Version),
    clientConfigVersion :: SetField (Maybe Version),
    vehicleTags :: SetField (Maybe [Text]),
    mYManufacturing :: SetField (Maybe Days.Day),
    fleetOwnerId :: SetField (Maybe Text),
    companyOwnership :: SetField (Maybe DFO.CompanyOwnership),
    -- On-ride / forward batching fields
    driverTripEndLocation :: SetField (Maybe Maps.LatLong),
    hasRideStarted :: SetField (Maybe Bool),
    lastRideEndedAt :: SetField (Maybe UTCTime),
    -- Vehicle attributes for service tier usage restriction
    airConditionScore :: SetField (Maybe Double),
    airConditioned :: SetField (Maybe Bool),
    luggageCapacity :: SetField (Maybe Int),
    vehicleRating :: SetField (Maybe Double),
    registrationNo :: SetField Text,
    cloudType :: SetField (Maybe CloudType),
    walletBalance :: SetField (Maybe HighPrecMoney),
    locksOutdated :: SetField (Maybe Bool)
  }

emptyUpdate :: DriverPoolDataUpdate
emptyUpdate =
  DriverPoolDataUpdate
    { active = Unchanged,
      mode = Unchanged,
      onRide = Unchanged,
      onRideTripCategory = Unchanged,
      onNudgeRide = Unchanged,
      hasAdvanceBooking = Unchanged,
      latestScheduledBooking = Unchanged,
      latestScheduledPickup = Unchanged,
      deviceToken = Unchanged,
      goHomeStatus = Unchanged,
      variant = Unchanged,
      selectedServiceTiers = Unchanged,
      selectedAutoAcceptTiers = Unchanged,
      enabled = Unchanged,
      blocked = Unchanged,
      isDisabledReasonFlag = Unchanged,
      subscribed = Unchanged,
      rideBillingModel = Unchanged,
      canSwitchToRental = Unchanged,
      canSwitchToInterCity = Unchanged,
      canSwitchToIntraCity = Unchanged,
      enableForAirport = Unchanged,
      forwardBatchingEnabled = Unchanged,
      isSpecialLocWarrior = Unchanged,
      tollRouteBlockedTill = Unchanged,
      softBlockStiers = Unchanged,
      acUsageRestrictionType = Unchanged,
      acRestrictionLiftCount = Unchanged,
      tripDistanceMinThreshold = Unchanged,
      tripDistanceMaxThreshold = Unchanged,
      maxPickupRadius = Unchanged,
      isPetModeEnabled = Unchanged,
      enableCashRide = Unchanged,
      chargesEnabled = Unchanged,
      bankAccountPaymentMode = Unchanged,
      language = Unchanged,
      gender = Unchanged,
      driverTag = Unchanged,
      clientDevice = Unchanged,
      clientSdkVersion = Unchanged,
      clientBundleVersion = Unchanged,
      clientConfigVersion = Unchanged,
      vehicleTags = Unchanged,
      mYManufacturing = Unchanged,
      fleetOwnerId = Unchanged,
      companyOwnership = Unchanged,
      driverTripEndLocation = Unchanged,
      hasRideStarted = Unchanged,
      lastRideEndedAt = Unchanged,
      airConditionScore = Unchanged,
      airConditioned = Unchanged,
      luggageCapacity = Unchanged,
      vehicleRating = Unchanged,
      registrationNo = Unchanged,
      cloudType = Unchanged,
      walletBalance = Unchanged,
      locksOutdated = Unchanged
    }

-- | Synchronously update driver pool data in Redis/LTS.
-- MERGE semantics: only fields marked 'Set' are written; 'Unchanged' fields
-- keep their existing values.
-- Writes are routed to the correct cloud based on the driver's cloudType:
-- if it matches the deployment's cloudType → primary, otherwise → secondary.
-- If no LTS entry exists yet, the update is skipped — cold-start initialisation
-- is the responsibility of getOrBuildDriverPoolDataBatch (called at pool-query
-- time), which builds the full entry from DB and populates LTS. Any field
-- changes that arrive before the first pool query will be captured by that
-- rebuild, so no data is permanently lost.
syncDriverPoolDataToLTS ::
  ( MonadFlow m,
    CacheFlow m r,
    Log m,
    Redis.HedisLTSFlowEnv r
  ) =>
  Id Driver ->
  DriverPoolDataUpdate ->
  m ()
syncDriverPoolDataToLTS driverId update = do
  deploymentCloudType <- asks (.cloudType)
  now <- getClockTimeInMs
  Redis.withWaitAndLockRedisWithTimeout (driverPoolSyncLockKey driverId) 3 10 50000 $ do
    mbExisting <- Redis.withLTSRedis $ Redis.safeGet (DPD.driverPoolDataKey driverId) -- Primary LTS to avoid replica lag issues.
    case mbExisting of
      Just existing -> do
        let merged = applyUpdate now update existing
        cleanupOldCloudKey deploymentCloudType existing merged
        DPD.setDriverPoolDataByCloud deploymentCloudType merged
        recordSupplyChange existing merged
      Nothing -> do
        peerExisting <- Redis.runOnAllPeerLTSRedis $ Redis.safeGet (DPD.driverPoolDataKey driverId)
        let mbExisting' = listToMaybe $ sortOn (Down . (.lastUpdatedAt)) $ catMaybes peerExisting
        case mbExisting' of
          Just existing' -> do
            let merged = applyUpdate now update existing'
            cleanupOldCloudKey deploymentCloudType existing' merged
            DPD.setDriverPoolDataByCloud deploymentCloudType merged
            recordSupplyChange existing' merged
          Nothing ->
            logError $ "syncDriverPoolDataToLTS: no LTS entry for driver in any cloud" <> driverId.getId <> " yet — skipping until getOrBuildDriverPoolDataBatch initialises it"

deleteDriverPoolDataFromLTS ::
  ( MonadFlow m,
    CacheFlow m r,
    Redis.HedisLTSFlowEnv r
  ) =>
  Id Driver ->
  m ()
deleteDriverPoolDataFromLTS driverId =
  Redis.withWaitAndLockRedisWithTimeout (driverPoolSyncLockKey driverId) 3 10 50000 $ do
    let key = DPD.driverPoolDataKey driverId
    primaryCopy <- Redis.withLTSRedis $ Redis.safeGet key
    peerCopies <- Redis.runOnAllPeerLTSRedis $ Redis.safeGet key
    let mbExisting = listToMaybe $ sortOn (Down . (.lastUpdatedAt)) $ catMaybes (primaryCopy : peerCopies)
    Redis.withLTSRedis $ Redis.del key
    void $ Redis.runOnAllPeerLTSRedis $ Redis.del key
    whenJust mbExisting $ \existing ->
      recordSupplyChange existing existing {DPD.mode = Nothing}

-- | Every writer of driver_information.mode passes through here, and the pre-update
-- entry is already in hand, so the online counter is maintained from the merge rather
-- than from each caller. A mode-less update (a ride starting, a preference change)
-- leaves mode unchanged and is a no-op.
recordSupplyChange ::
  ( Redis.HedisFlow m r,
    MonadFlow m
  ) =>
  DPD.DriverPoolData ->
  DPD.DriverPoolData ->
  m ()
recordSupplyChange old new =
  DSC.recordDriverModeChange new.merchantOperatingCityId old.mode new.mode

-- | When a driver's cloudType changes, the key in the old cloud becomes orphaned.
-- Delete it so reads don't return stale data.
cleanupOldCloudKey ::
  ( Redis.HedisFlow m r,
    MonadFlow m,
    Redis.HedisLTSFlowEnv r
  ) =>
  Maybe CloudType ->
  DPD.DriverPoolData ->
  DPD.DriverPoolData ->
  m ()
cleanupOldCloudKey deploymentCloudType old new =
  when (old.cloudType /= new.cloudType) $ do
    let key = DPD.driverPoolDataKey old.driverId
    if deploymentCloudType == Just (fromMaybe GCP old.cloudType)
      then Redis.withLTSRedis $ Redis.del key
      else Redis.withPeerLTSRedis (Just (fromMaybe GCP old.cloudType)) $ Redis.del key

driverPoolSyncLockKey :: Id Driver -> Text
driverPoolSyncLockKey driverId = "driver-pool-sync-lock:" <> driverId.getId

-- | Apply a partial update to an existing DriverPoolData record.
-- Only fields marked 'Set' are overwritten; 'Unchanged' fields keep current values.
-- 'lastUpdatedAt' is always bumped to @now@ so reads can pick the freshest copy
-- when the driver key exists in both primary and secondary LTS.
applyUpdate :: Milliseconds -> DriverPoolDataUpdate -> DPD.DriverPoolData -> DPD.DriverPoolData
applyUpdate now u d =
  d
    { DPD.lastUpdatedAt = Just now,
      DPD.locksOutdated = case u.locksOutdated of
        Set outdated -> outdated
        Unchanged
          | lockersChanged u d || (isJust d.locksCheckedAt && touchesLockableField u) -> Just True
          | otherwise -> d.locksOutdated,
      DPD.active = applyField u.active d.active,
      DPD.mode = applyField u.mode d.mode,
      DPD.onRide = applyField u.onRide d.onRide,
      DPD.onRideTripCategory = applyField u.onRideTripCategory d.onRideTripCategory,
      DPD.onNudgeRide = applyField u.onNudgeRide d.onNudgeRide,
      DPD.hasAdvanceBooking = applyField u.hasAdvanceBooking d.hasAdvanceBooking,
      DPD.latestScheduledBooking = applyField u.latestScheduledBooking d.latestScheduledBooking,
      DPD.latestScheduledPickup = applyField u.latestScheduledPickup d.latestScheduledPickup,
      DPD.deviceToken = applyField u.deviceToken d.deviceToken,
      DPD.goHomeStatus = applyField u.goHomeStatus d.goHomeStatus,
      DPD.variant = applyField u.variant d.variant,
      DPD.selectedServiceTiers = applyField u.selectedServiceTiers d.selectedServiceTiers,
      DPD.selectedAutoAcceptTiers = applyField u.selectedAutoAcceptTiers d.selectedAutoAcceptTiers,
      DPD.enabled = applyField u.enabled d.enabled,
      DPD.blocked = applyField u.blocked d.blocked,
      DPD.isDisabledReasonFlag = applyField u.isDisabledReasonFlag d.isDisabledReasonFlag,
      DPD.subscribed = applyField u.subscribed d.subscribed,
      DPD.rideBillingModel = applyField u.rideBillingModel d.rideBillingModel,
      DPD.canSwitchToRental = applyField u.canSwitchToRental d.canSwitchToRental,
      DPD.canSwitchToInterCity = applyField u.canSwitchToInterCity d.canSwitchToInterCity,
      DPD.canSwitchToIntraCity = applyField u.canSwitchToIntraCity d.canSwitchToIntraCity,
      DPD.enableForAirport = applyField u.enableForAirport d.enableForAirport,
      DPD.forwardBatchingEnabled = applyField u.forwardBatchingEnabled d.forwardBatchingEnabled,
      DPD.isSpecialLocWarrior = applyField u.isSpecialLocWarrior d.isSpecialLocWarrior,
      DPD.tollRouteBlockedTill = applyField u.tollRouteBlockedTill d.tollRouteBlockedTill,
      DPD.softBlockStiers = applyField u.softBlockStiers d.softBlockStiers,
      DPD.acUsageRestrictionType = applyField u.acUsageRestrictionType d.acUsageRestrictionType,
      DPD.acRestrictionLiftCount = applyField u.acRestrictionLiftCount d.acRestrictionLiftCount,
      DPD.tripDistanceMinThreshold = applyField u.tripDistanceMinThreshold d.tripDistanceMinThreshold,
      DPD.tripDistanceMaxThreshold = applyField u.tripDistanceMaxThreshold d.tripDistanceMaxThreshold,
      DPD.maxPickupRadius = applyField u.maxPickupRadius d.maxPickupRadius,
      DPD.isPetModeEnabled = applyField u.isPetModeEnabled d.isPetModeEnabled,
      DPD.enableCashRide = applyField u.enableCashRide d.enableCashRide,
      DPD.chargesEnabled = applyField u.chargesEnabled d.chargesEnabled,
      DPD.bankAccountPaymentMode = applyField u.bankAccountPaymentMode d.bankAccountPaymentMode,
      DPD.language = applyField u.language d.language,
      DPD.gender = applyField u.gender d.gender,
      DPD.driverTag = applyField u.driverTag d.driverTag,
      DPD.clientDevice = applyField u.clientDevice d.clientDevice,
      DPD.clientSdkVersion = applyField u.clientSdkVersion d.clientSdkVersion,
      DPD.clientBundleVersion = applyField u.clientBundleVersion d.clientBundleVersion,
      DPD.clientConfigVersion = applyField u.clientConfigVersion d.clientConfigVersion,
      DPD.vehicleTags = applyField u.vehicleTags d.vehicleTags,
      DPD.mYManufacturing = applyField u.mYManufacturing d.mYManufacturing,
      DPD.fleetOwnerId = applyField u.fleetOwnerId d.fleetOwnerId,
      DPD.companyOwnership = applyField u.companyOwnership d.companyOwnership,
      DPD.driverTripEndLocation = applyField u.driverTripEndLocation d.driverTripEndLocation,
      DPD.hasRideStarted = applyField u.hasRideStarted d.hasRideStarted,
      DPD.lastRideEndedAt = applyField u.lastRideEndedAt d.lastRideEndedAt,
      DPD.airConditionScore = applyField u.airConditionScore d.airConditionScore,
      DPD.airConditioned = applyField u.airConditioned d.airConditioned,
      DPD.luggageCapacity = applyField u.luggageCapacity d.luggageCapacity,
      DPD.vehicleRating = applyField u.vehicleRating d.vehicleRating,
      DPD.registrationNo = applyField u.registrationNo d.registrationNo,
      DPD.cloudType = applyField u.cloudType d.cloudType,
      DPD.walletBalance = applyField u.walletBalance d.walletBalance
    }

-- | Whether an update changes who may lock the driver: their fleet, or the campaigns in their tags. Their locks are
-- worked out again then, even when none applied before.
lockersChanged :: DriverPoolDataUpdate -> DPD.DriverPoolData -> Bool
lockersChanged u d =
  applyField u.fleetOwnerId d.fleetOwnerId /= d.fleetOwnerId
    || campaignIds (applyField u.driverTag d.driverTag) /= campaignIds d.driverTag
  where
    campaignIds tags =
      sort
        [ membership.cjmId
          | tag <- fromMaybe [] tags,
            (name : value : _) <- [T.splitOn "#" (LYT.getTagNameValueExpiry tag)],
            CampaignTag.isIjCampaignTagName name,
            membership <- CampaignTag.decodeMembershipsFromTag name value
        ]

-- | Whether an update writes a field the preference locks may govern, or one that decides which locks apply.
touchesLockableField :: DriverPoolDataUpdate -> Bool
touchesLockableField u =
  or
    [ isSet u.selectedServiceTiers,
      isSet u.selectedAutoAcceptTiers,
      isSet u.canSwitchToRental,
      isSet u.canSwitchToInterCity,
      isSet u.canSwitchToIntraCity,
      isSet u.airConditioned,
      isSet u.driverTag,
      isSet u.enableCashRide,
      isSet u.fleetOwnerId,
      isSet u.variant
    ]
  where
    isSet :: SetField a -> Bool
    isSet Unchanged = False
    isSet (Set _) = True

-- | Apply a single field update: Set overwrites, Unchanged keeps current.
applyField :: SetField a -> a -> a
applyField Unchanged current = current
applyField (Set newVal) _ = newVal
