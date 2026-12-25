module Storage.Queries.SubscriptionPurchaseExtra where

import Data.List (partition, sortBy)
import Data.Ord (comparing)
import qualified Data.Set as Set
import qualified Database.Beam as B
import Domain.Types.Extra.Plan (ServiceNames)
import qualified Domain.Types.MerchantOperatingCity as DMOC
import Domain.Types.SubscriptionPurchase
import qualified Domain.Types.VehicleCategory as DVC
import qualified EulerHS.Language as L
import Kernel.Beam.Functions
import Kernel.Prelude
import Kernel.Types.CacheFlow
import Kernel.Types.Common
import Kernel.Types.Id
import Kernel.Utils.Common (throwError)
import qualified Lib.Finance.Core.Types as Finance
import qualified Lib.Finance.Domain.Types.IndirectTaxTransaction as ITTDomain
import qualified Lib.Finance.Domain.Types.Invoice
import qualified Lib.Finance.Storage.Beam.IndirectTaxTransaction as Fields
import qualified Sequelize as Se
import qualified Storage.Beam.Common as BeamCommon
import qualified Storage.Beam.SubscriptionPurchase as Beam
import Storage.Queries.OrphanInstances.SubscriptionPurchase ()
import Tools.Error (SAPSettlementFetchError (..))

countActiveSubscriptionsForOwner ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Text ->
  SubscriptionOwnerType ->
  m Int
countActiveSubscriptionsForOwner ownerId ownerType = do
  subs <-
    findAllWithKV
      [ Se.And
          [ Se.Is Beam.ownerId $ Se.Eq ownerId,
            Se.Is Beam.ownerType $ Se.Eq ownerType,
            Se.Is Beam.status $ Se.Eq ACTIVE
          ]
      ]
  pure $ length subs

findActiveDistinctOwnersByOwnerIds ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  [Text] ->
  SubscriptionOwnerType ->
  m Int
findActiveDistinctOwnersByOwnerIds ownerIds ownerType = do
  if null ownerIds
    then pure 0
    else do
      subs <-
        findAllWithKV
          [Se.And [Se.Is Beam.ownerId $ Se.In ownerIds, Se.Is Beam.ownerType $ Se.Eq ownerType, Se.Is Beam.status $ Se.Eq ACTIVE]]
      pure $ Set.size $ Set.fromList $ map (.ownerId) subs

-- | Distinct owners that have at least one purchase in the given statuses
-- (used for "completed/active first subscription" — typically ACTIVE/EXPIRED/EXHAUSTED).
findDistinctOwnersWithStatuses ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  [Text] ->
  SubscriptionOwnerType ->
  [SubscriptionPurchaseStatus] ->
  m Int
findDistinctOwnersWithStatuses ownerIds ownerType statuses = do
  if null ownerIds || null statuses
    then pure 0
    else do
      subs <-
        findAllWithKV
          [ Se.And
              [ Se.Is Beam.ownerId $ Se.In ownerIds,
                Se.Is Beam.ownerType $ Se.Eq ownerType,
                Se.Is Beam.status $ Se.In statuses
              ]
          ]
      pure $ Set.size $ Set.fromList $ map (.ownerId) subs

findActiveOwnerIdsByOwnerIds ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  [Text] ->
  SubscriptionOwnerType ->
  m [Text]
findActiveOwnerIdsByOwnerIds ownerIds ownerType =
  if null ownerIds
    then pure []
    else do
      subs <-
        findAllWithKV
          [Se.And [Se.Is Beam.ownerId $ Se.In ownerIds, Se.Is Beam.ownerType $ Se.Eq ownerType, Se.Is Beam.status $ Se.Eq ACTIVE]]
      pure $ map (.ownerId) subs

findAllActiveByOwnersAndServiceName ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  [Text] ->
  ServiceNames ->
  m [SubscriptionPurchase]
findAllActiveByOwnersAndServiceName ownerIds serviceName =
  if null ownerIds
    then pure []
    else
      findAllWithKV
        [ Se.And
            [ Se.Is Beam.ownerId $ Se.In ownerIds,
              Se.Is Beam.status $ Se.Eq ACTIVE,
              Se.Is Beam.serviceName $ Se.Eq serviceName
            ]
        ]

-- | Find all ACTIVE subscriptions for an owner, sorted by purchaseTimestamp ASC (FIFO order).
-- When mbVehicleCategory is Just, restricts results to that category only (wallet isolation).
findAllActiveByOwnerAndServiceName ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Text ->
  SubscriptionOwnerType ->
  ServiceNames ->
  Maybe DVC.VehicleCategory ->
  m [SubscriptionPurchase]
findAllActiveByOwnerAndServiceName ownerId ownerType serviceName mbVehicleCategory =
  findAllWithOptionsKV
    [ Se.And $
        [ Se.Is Beam.ownerId $ Se.Eq ownerId,
          Se.Is Beam.ownerType $ Se.Eq ownerType,
          Se.Is Beam.status $ Se.Eq ACTIVE,
          Se.Is Beam.serviceName $ Se.Eq serviceName
        ]
          <> [Se.Is Beam.vehicleCategory $ Se.Eq (Just vc) | Just vc <- [mbVehicleCategory]]
    ]
    (Se.Asc Beam.purchaseTimestamp)
    Nothing
    Nothing

-- | Find the latest still-active subscription, running the expiry handler on any
-- past-due ones first (fallback for failed scheduler jobs).
--
-- handleExpiry may *defer* an expiry (e.g. a ride is in flight): such a purchase
-- stays ACTIVE and is still in force. So when any past-due purchases were handled,
-- re-read ACTIVE rows — truly-expired ones are now EXPIRED and drop out, while
-- deferred ones remain visible to callers like planList / subscription-status.
findLatestActiveByOwnerAndServiceName ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  (SubscriptionPurchase -> m ()) ->
  Text ->
  SubscriptionOwnerType ->
  ServiceNames ->
  Maybe DVC.VehicleCategory ->
  m (Maybe SubscriptionPurchase)
findLatestActiveByOwnerAndServiceName handleExpiry ownerId ownerType serviceName mbVehicleCategory = do
  now <- getCurrentTime
  allActive <- findAllActiveByOwnerAndServiceName ownerId ownerType serviceName mbVehicleCategory
  let (expired, valid) = partition (isExpired now) allActive
  if null expired
    then pure $ listToMaybe $ reverse valid
    else do
      mapM_ handleExpiry expired
      stillActive <- findAllActiveByOwnerAndServiceName ownerId ownerType serviceName mbVehicleCategory
      pure $ listToMaybe $ reverse stillActive
  where
    isExpired now purchase = case purchase.expiryDate of
      Just expiry -> expiry <= now
      Nothing -> False

findAllByOwnerAndServiceNameWithPagination ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Text ->
  SubscriptionOwnerType ->
  ServiceNames ->
  Maybe SubscriptionPurchaseStatus ->
  Maybe DVC.VehicleCategory ->
  Maybe Int ->
  Maybe Int ->
  m [SubscriptionPurchase]
findAllByOwnerAndServiceNameWithPagination ownerId ownerType serviceName mbStatus mbVehicleCategory limit offset =
  findAllWithOptionsKV
    [ Se.And
        ( [ Se.Is Beam.ownerId $ Se.Eq ownerId,
            Se.Is Beam.ownerType $ Se.Eq ownerType,
            Se.Is Beam.serviceName $ Se.Eq serviceName
          ]
            <> [Se.Is Beam.status $ Se.Eq status | Just status <- [mbStatus]]
            <> [Se.Is Beam.vehicleCategory $ Se.Eq (Just vc) | Just vc <- [mbVehicleCategory]]
        )
    ]
    (Se.Desc Beam.createdAt)
    limit
    offset

-- | Find subscriptions by owner with merchant operating city filter (for dashboard APIs)
findAllByOwnerAndServiceNameWithPagination' ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Id DMOC.MerchantOperatingCity ->
  Text ->
  SubscriptionOwnerType ->
  ServiceNames ->
  Maybe SubscriptionPurchaseStatus ->
  Maybe UTCTime ->
  Maybe UTCTime ->
  Maybe HighPrecMoney ->
  Maybe HighPrecMoney ->
  Maybe Int ->
  Maybe Int ->
  m [SubscriptionPurchase]
findAllByOwnerAndServiceNameWithPagination' merchantOpCityId ownerId ownerType serviceName mbStatus mbFrom mbTo mbAmountMin mbAmountMax limit offset =
  findAllWithOptionsKV
    [ Se.And
        ( [ Se.Is Beam.merchantOperatingCityId $ Se.Eq merchantOpCityId.getId,
            Se.Is Beam.ownerId $ Se.Eq ownerId,
            Se.Is Beam.ownerType $ Se.Eq ownerType,
            Se.Is Beam.serviceName $ Se.Eq serviceName
          ]
            <> [Se.Is Beam.status $ Se.Eq status | Just status <- [mbStatus]]
            <> [Se.Is Beam.purchaseTimestamp $ Se.GreaterThanOrEq t | Just t <- [mbFrom]]
            <> [Se.Is Beam.purchaseTimestamp $ Se.LessThanOrEq t | Just t <- [mbTo]]
            <> [Se.Is Beam.planFee $ Se.GreaterThanOrEq amt | Just amt <- [mbAmountMin]]
            <> [Se.Is Beam.planFee $ Se.LessThanOrEq amt | Just amt <- [mbAmountMax]]
        )
    ]
    (Se.Desc Beam.createdAt)
    limit
    offset

findAllByOwnerWithFilters ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Id DMOC.MerchantOperatingCity ->
  Text ->
  SubscriptionOwnerType ->
  Maybe SubscriptionPurchaseStatus ->
  Maybe UTCTime ->
  Maybe UTCTime ->
  Maybe Int ->
  Maybe Int ->
  m [SubscriptionPurchase]
findAllByOwnerWithFilters merchantOpCityId ownerId ownerType mbStatus mbFrom mbTo mbLimit mbOffset =
  findAllWithOptionsKV
    [ Se.And $
        [ Se.Is Beam.merchantOperatingCityId $ Se.Eq merchantOpCityId.getId,
          Se.Is Beam.ownerId $ Se.Eq ownerId,
          Se.Is Beam.ownerType $ Se.Eq ownerType
        ]
          <> [Se.Is Beam.status $ Se.Eq status | Just status <- [mbStatus]]
          <> [Se.Is Beam.purchaseTimestamp $ Se.GreaterThanOrEq fromTime | Just fromTime <- [mbFrom]]
          <> [Se.Is Beam.purchaseTimestamp $ Se.LessThanOrEq toTime | Just toTime <- [mbTo]]
    ]
    (Se.Desc Beam.purchaseTimestamp)
    mbLimit
    mbOffset

-- | Find subscription purchases by merchant operating city and service name (for dashboard list-all)
findAllByMerchantOpCityIdAndServiceNameWithPagination ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Id DMOC.MerchantOperatingCity ->
  ServiceNames ->
  Maybe Int ->
  Maybe Int ->
  m [SubscriptionPurchase]
findAllByMerchantOpCityIdAndServiceNameWithPagination merchantOpCityId serviceName limit offset =
  findAllWithOptionsKV
    [ Se.And
        [ Se.Is Beam.merchantOperatingCityId $ Se.Eq merchantOpCityId.getId,
          Se.Is Beam.serviceName $ Se.Eq serviceName
        ]
    ]
    (Se.Desc Beam.createdAt)
    limit
    offset

-- | Find subscription purchases by merchant operating city with optional filters (for finance dashboard).
-- When mbServiceName is Nothing, returns all service types. When mbFrom/mbTo are provided, filters by purchaseTimestamp.
-- When mbStatus is provided, filters by subscription status (PENDING, ACTIVE, EXPIRED, FAILED, EXHAUSTED).
findAllByMerchantOpCityIdWithFilters ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Id DMOC.MerchantOperatingCity ->
  Maybe ServiceNames ->
  Maybe SubscriptionPurchaseStatus ->
  Maybe UTCTime ->
  Maybe UTCTime ->
  Maybe HighPrecMoney ->
  Maybe HighPrecMoney ->
  Maybe Int ->
  Maybe Int ->
  m [SubscriptionPurchase]
findAllByMerchantOpCityIdWithFilters merchantOpCityId mbServiceName mbStatus mbFrom mbTo mbAmountMin mbAmountMax mbLimit mbOffset = do
  let limit = min maxLimit . fromMaybe defaultLimit $ mbLimit
      offset = fromMaybe 0 mbOffset
  findAllWithOptionsKV
    [ Se.And $
        [ Se.Is Beam.merchantOperatingCityId $ Se.Eq merchantOpCityId.getId
        ]
          <> [Se.Is Beam.serviceName $ Se.Eq sn | Just sn <- [mbServiceName]]
          <> [Se.Is Beam.status $ Se.Eq st | Just st <- [mbStatus]]
          <> [Se.Is Beam.purchaseTimestamp $ Se.GreaterThanOrEq t | Just t <- [mbFrom]]
          <> [Se.Is Beam.purchaseTimestamp $ Se.LessThanOrEq t | Just t <- [mbTo]]
          <> [Se.Is Beam.planFee $ Se.GreaterThanOrEq amt | Just amt <- [mbAmountMin]]
          <> [Se.Is Beam.planFee $ Se.LessThanOrEq amt | Just amt <- [mbAmountMax]]
    ]
    (Se.Desc Beam.purchaseTimestamp)
    (Just limit)
    (Just offset)
  where
    maxLimit = 20
    defaultLimit = 10

-- | Paid subscription purchases (ACTIVE / EXPIRED / EXHAUSTED) whose purchaseTimestamp falls in the date range.
findPurchasedByDateRange ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Id DMOC.MerchantOperatingCity ->
  UTCTime ->
  UTCTime ->
  m [SubscriptionPurchase]
findPurchasedByDateRange merchantOpCityId startTime endTime =
  sortBy (comparing (.purchaseTimestamp))
    <$> findAllWithKV
      [ Se.And
          [ Se.Is Beam.merchantOperatingCityId $ Se.Eq merchantOpCityId.getId,
            Se.Is Beam.status $ Se.In [ACTIVE, EXPIRED, EXHAUSTED],
            Se.Is Beam.purchaseTimestamp $ Se.GreaterThanOrEq startTime,
            Se.Is Beam.purchaseTimestamp $ Se.LessThanOrEq endTime
          ]
      ]

-- | Every subscription purchase in the date range regardless of status.
--   The reconciliation runner needs to see PENDING and FAILED rows too, so
--   they can be classified as AWAITING_SETTLEMENT / MATCHED-zero rather
--   than silently dropped by a status filter.
findAllStatusByDateRange ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Id DMOC.MerchantOperatingCity ->
  UTCTime ->
  UTCTime ->
  m [SubscriptionPurchase]
findAllStatusByDateRange merchantOpCityId startTime endTime =
  sortBy (comparing (.purchaseTimestamp))
    <$> findAllWithKV
      [ Se.And
          [ Se.Is Beam.merchantOperatingCityId $ Se.Eq merchantOpCityId.getId,
            Se.Is Beam.purchaseTimestamp $ Se.GreaterThanOrEq startTime,
            Se.Is Beam.purchaseTimestamp $ Se.LessThanOrEq endTime
          ]
      ]

-- | Every ACTIVE subscription in a merchant operating city for the given
--   service name. Used by the consumption recon
--   ('PrepaidSubscriptionPurchaseVsTransaction') as the source list — the
--   whole ACTIVE population is re-reconciled each chunk regardless of
--   whether any given sub had ledger activity, so a sub that silently
--   stops transacting can still be caught.
findAllActiveInMerchantOpCityAndServiceName ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Id DMOC.MerchantOperatingCity ->
  ServiceNames ->
  m [SubscriptionPurchase]
findAllActiveInMerchantOpCityAndServiceName merchantOpCityId serviceName =
  findAllWithKV
    [ Se.And
        [ Se.Is Beam.merchantOperatingCityId $ Se.Eq merchantOpCityId.getId,
          Se.Is Beam.status $ Se.Eq ACTIVE,
          Se.Is Beam.serviceName $ Se.Eq serviceName
        ]
    ]

-- | Paid (ACTIVE / EXHAUSTED / EXPIRED) subscription purchases for a merchant operating
--   city whose purchaseTimestamp falls in the date range, whatever happened to them
--   since: one used up or expired before the recon runs still needs its credit checked.
findPaidByDateRange ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Id DMOC.MerchantOperatingCity ->
  UTCTime ->
  UTCTime ->
  m [SubscriptionPurchase]
findPaidByDateRange merchantOpCityId startTime endTime =
  sortBy (comparing (.purchaseTimestamp))
    <$> findAllWithKV
      [ Se.And
          [ Se.Is Beam.merchantOperatingCityId $ Se.Eq merchantOpCityId.getId,
            Se.Is Beam.status $ Se.In [ACTIVE, EXHAUSTED, EXPIRED],
            Se.Is Beam.purchaseTimestamp $ Se.GreaterThanOrEq startTime,
            Se.Is Beam.purchaseTimestamp $ Se.LessThanOrEq endTime
          ]
      ]

-- | Update the expiryDate and startDate for a specific subscription purchase.
-- Used when activating a queued purchase's expiry timer (deferred FIFO logic).
-- Called via SharedLogic.Finance.SubscriptionPurchase.activateSubscriptionPurchaseExpiry (audit)
updateExpiryAndStartDateById ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Maybe UTCTime ->
  Maybe UTCTime ->
  Finance.ActorInfo ->
  Id SubscriptionPurchase ->
  m ()
updateExpiryAndStartDateById newExpiryDate newStartDate actorInfo purchaseId = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set Beam.expiryDate newExpiryDate,
      Se.Set Beam.startDate newStartDate,
      Se.Set Beam.updatedBy (Just actorInfo.actorType),
      Se.Set Beam.updatedById actorInfo.actorId,
      Se.Set Beam.updatedAt now
    ]
    [Se.Is Beam.id $ Se.Eq (getId purchaseId)]

-- | Find a subscription purchase by its linked finance invoice ID.
-- Used to look up totalCredit (planRideCredit) for a SubscriptionPurchase invoice.
findByFinanceInvoiceId ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Kernel.Types.Id.Id Lib.Finance.Domain.Types.Invoice.Invoice ->
  m (Maybe SubscriptionPurchase)
findByFinanceInvoiceId invoiceId =
  findOneWithKV [Se.Is Beam.financeInvoiceId $ Se.Eq (Just (Kernel.Types.Id.getId invoiceId))]

findSubscriptionTotalsByDateRange ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Id DMOC.MerchantOperatingCity ->
  UTCTime ->
  UTCTime ->
  m [(Text, HighPrecMoney, HighPrecMoney, HighPrecMoney, HighPrecMoney, HighPrecMoney, SubscriptionPurchaseStatus)]
findSubscriptionTotalsByDateRange merchantOpCityId startTime endTime = do
  dbConf <- getReplicaBeamConfig
  res <-
    L.runDB dbConf $
      L.findRows $
        B.select $
          fmap
            ( \(sp, itt) ->
                ( sp.id,
                  sp.planFee,
                  itt.cgstAmount,
                  itt.sgstAmount,
                  itt.igstAmount,
                  itt.taxableValue,
                  sp.status
                )
            )
            $ B.filter_'
              ( \(sp, _) ->
                  sp.merchantOperatingCityId B.==?. B.val_ merchantOpCityId.getId
                    B.&&?. B.sqlBool_ (sp.status B./=. B.val_ PENDING)
                    B.&&?. B.sqlBool_ (sp.status B./=. B.val_ FAILED)
                    B.&&?. B.sqlBool_ (sp.purchaseTimestamp B.>=. B.val_ startTime)
                    B.&&?. B.sqlBool_ (sp.purchaseTimestamp B.<=. B.val_ endTime)
              )
              do
                sp <- B.all_ (BeamCommon.subscriptionPurchase BeamCommon.atlasDB)
                itt <-
                  B.join_
                    (BeamCommon.indirectTaxTransaction BeamCommon.atlasDB)
                    (\itt -> itt.referenceId B.==. sp.id B.&&. itt.transactionType B.==. B.val_ ITTDomain.Subscription)
                pure (sp, itt)
  case res of
    Right rows -> pure rows
    Left err -> do
      L.logError ("findSubscriptionTotalsByDateRange" :: Text) $ "failed for mocId=" <> merchantOpCityId.getId <> " error=" <> show err
      throwError $ SubscriptionTotalsFetchFailed (show err)

-- | Bulk shape used by the reconciliation framework: fetch every
--   subscription_purchase whose id is in the given set. Replaces per-id
--   findByPrimaryKey loops in the recipe fetchers.
findByIds :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => [Text] -> m [SubscriptionPurchase]
findByIds [] = pure []
findByIds subIds = findAllWithKV [Se.Is Beam.id $ Se.In subIds]
