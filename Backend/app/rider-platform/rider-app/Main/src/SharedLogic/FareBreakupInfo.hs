module SharedLogic.FareBreakupInfo
  ( getFareBreakupInfo,
    findFareBreakupsFromInfo,
    getFareBreakupsWithFallback,
    fareBreakupToItem,
    setFareBreakupInfoFromFareBreakups,
    setFareBreakupInfoFromFareBreakupsTimed,
    upsertFareBreakupInfoTimed,
    addFareBreakupInfoItems,
    upsertFareBreakupInfo,
    createFareBreakupInfoRow,
    fareBreakupsFromItems,
    tipFareBreakupTitle,
  )
where

import qualified BecknV2.OnDemand.Enums as BecknEnums
import qualified Data.Map.Strict as Map
import qualified Domain.Types.FareBreakup as DFareBreakup
import Domain.Types.FareBreakupInfo
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import qualified Kernel.Types.Common
import Kernel.Types.Id
import Kernel.Utils.Common
import SharedLogic.OneShotAssignTimer (StepTimer, noStepTimer)
import qualified Storage.Queries.FareBreakupInfo as QFareBreakupInfo

-- | Canonical description for the rider's tip line in a RIDE fare breakup. This is exactly the
-- title the BPP emits over Beckn for a tip (BUYER_ADDITIONAL_AMOUNT), so the line the driver sends
-- flows straight through to what the rider app stores and matches on — one source, no translation.
-- Tied to the enum so it can never drift from the wire value.
tipFareBreakupTitle :: Text
tipFareBreakupTitle = show BecknEnums.BUYER_ADDITIONAL_AMOUNT

getFareBreakupInfo ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Text ->
  DFareBreakup.FareBreakupEntityType ->
  m (Maybe FareBreakupInfo)
getFareBreakupInfo = QFareBreakupInfo.findByEntityIdAndEntityType

findFareBreakupItems ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Text ->
  DFareBreakup.FareBreakupEntityType ->
  m (Maybe [FareBreakupInfoItem])
findFareBreakupItems entityId entityType = fmap (.fareBreakups) <$> getFareBreakupInfo entityId entityType

findFareBreakupsFromInfo ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Text ->
  DFareBreakup.FareBreakupEntityType ->
  m (Maybe [DFareBreakup.FareBreakup])
findFareBreakupsFromInfo entityId entityType =
  fmap (map (itemToFareBreakup entityId entityType)) <$> findFareBreakupItems entityId entityType

getFareBreakupsWithFallback ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Text ->
  DFareBreakup.FareBreakupEntityType ->
  m [DFareBreakup.FareBreakup] ->
  m [DFareBreakup.FareBreakup]
getFareBreakupsWithFallback entityId entityType oldQuery = do
  mbFromInfo <- findFareBreakupsFromInfo entityId entityType
  maybe oldQuery pure mbFromInfo

fareBreakupToItem :: DFareBreakup.FareBreakup -> FareBreakupInfoItem
fareBreakupToItem fb =
  FareBreakupInfoItem
    { description = fb.description,
      amount = fb.amount.amount,
      currency = fb.amount.currency
    }

itemToFareBreakup :: Text -> DFareBreakup.FareBreakupEntityType -> FareBreakupInfoItem -> DFareBreakup.FareBreakup
itemToFareBreakup entityId entityType item =
  DFareBreakup.FareBreakup
    { id = Id entityId,
      entityId = entityId,
      entityType = entityType,
      description = item.description,
      amount = Kernel.Types.Common.mkPrice (Just item.currency) item.amount
    }

-- | What 'getFareBreakupsWithFallback' with a @pure []@ fallback returns for an entity whose row was just
-- created from these items by 'createFareBreakupInfoRow' (Nothing: no row was created).
fareBreakupsFromItems :: Text -> DFareBreakup.FareBreakupEntityType -> Maybe [FareBreakupInfoItem] -> [DFareBreakup.FareBreakup]
fareBreakupsFromItems entityId entityType = maybe [] (map (itemToFareBreakup entityId entityType))

setFareBreakupInfoFromFareBreakups ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Maybe (Id DM.Merchant) ->
  Maybe (Id DMOC.MerchantOperatingCity) ->
  [DFareBreakup.FareBreakup] ->
  m ()
setFareBreakupInfoFromFareBreakups = setFareBreakupInfoFromFareBreakupsTimed noStepTimer

setFareBreakupInfoFromFareBreakupsTimed ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  StepTimer m ->
  Maybe (Id DM.Merchant) ->
  Maybe (Id DMOC.MerchantOperatingCity) ->
  [DFareBreakup.FareBreakup] ->
  m ()
setFareBreakupInfoFromFareBreakupsTimed timer mbMerchantId mbMocId fareBreakups = do
  let grouped = Map.toList $ Map.fromListWith (\new old -> old ++ new) [((fb.entityId, fb.entityType), [fareBreakupToItem fb]) | fb <- fareBreakups]
  forM_ grouped $ \((entityId, entityType), items) -> do
    let name = show entityType :: Text
    timer name $ upsertFareBreakupInfoTimed (\step -> timer (name <> "." <> step)) entityId entityType items mbMerchantId mbMocId

upsertFareBreakupInfo ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Text ->
  DFareBreakup.FareBreakupEntityType ->
  [FareBreakupInfoItem] ->
  Maybe (Id DM.Merchant) ->
  Maybe (Id DMOC.MerchantOperatingCity) ->
  m ()
upsertFareBreakupInfo = upsertFareBreakupInfoTimed noStepTimer

-- | The cost of taking and releasing the lock is the caller's time for the whole upsert minus "locked".
upsertFareBreakupInfoTimed ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  StepTimer m ->
  Text ->
  DFareBreakup.FareBreakupEntityType ->
  [FareBreakupInfoItem] ->
  Maybe (Id DM.Merchant) ->
  Maybe (Id DMOC.MerchantOperatingCity) ->
  m ()
upsertFareBreakupInfoTimed timer entityId entityType items mbMerchantId mbMocId =
  Redis.withWaitAndLockMasterCloudCrossAppRedis "fareBreakupInfo" "waitForUpsertLock" (upsertLockKey entityId entityType) 10 100 . timer "locked" $ do
    mbExisting <- timer "locked.find" $ QFareBreakupInfo.findByEntityIdAndEntityType entityId entityType
    timer "locked.write" $ case mbExisting of
      Just _ -> QFareBreakupInfo.updateFareBreakupsByEntityIdAndEntityType items entityId entityType
      Nothing -> createFareBreakupInfoRow entityId entityType items mbMerchantId mbMocId

addFareBreakupInfoItems ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Text ->
  DFareBreakup.FareBreakupEntityType ->
  [FareBreakupInfoItem] ->
  Maybe (Id DM.Merchant) ->
  Maybe (Id DMOC.MerchantOperatingCity) ->
  m ()
addFareBreakupInfoItems entityId entityType newItems mbMerchantId mbMocId =
  Redis.withWaitAndLockMasterCloudCrossAppRedis "fareBreakupInfo" "waitForUpsertLock" (upsertLockKey entityId entityType) 10 100 $ do
    mbExisting <- QFareBreakupInfo.findByEntityIdAndEntityType entityId entityType
    case mbExisting of
      Just existing -> QFareBreakupInfo.updateFareBreakupsByEntityIdAndEntityType (mergeItemsByDescription existing.fareBreakups newItems) entityId entityType
      Nothing -> createFareBreakupInfoRow entityId entityType newItems mbMerchantId mbMocId

createFareBreakupInfoRow ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Text ->
  DFareBreakup.FareBreakupEntityType ->
  [FareBreakupInfoItem] ->
  Maybe (Id DM.Merchant) ->
  Maybe (Id DMOC.MerchantOperatingCity) ->
  m ()
createFareBreakupInfoRow entityId entityType items mbMerchantId mbMocId = do
  now <- getCurrentTime
  newId <- generateGUID
  QFareBreakupInfo.create
    FareBreakupInfo
      { id = Id newId,
        entityId = entityId,
        entityType = entityType,
        fareBreakups = items,
        merchantId = mbMerchantId,
        merchantOperatingCityId = mbMocId,
        createdAt = now,
        updatedAt = now
      }

mergeItemsByDescription :: [FareBreakupInfoItem] -> [FareBreakupInfoItem] -> [FareBreakupInfoItem]
mergeItemsByDescription existing newItems =
  let newDescriptions = map (.description) newItems
   in filter (\item -> item.description `notElem` newDescriptions) existing ++ newItems

upsertLockKey :: Text -> DFareBreakup.FareBreakupEntityType -> Text
upsertLockKey entityId entityType = "FareBreakupInfo:Upsert:" <> entityId <> ":" <> show entityType
