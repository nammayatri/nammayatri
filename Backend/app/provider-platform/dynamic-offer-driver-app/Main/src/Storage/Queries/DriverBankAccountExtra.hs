module Storage.Queries.DriverBankAccountExtra where

import qualified Data.Aeson as A
import Data.List (sortOn)
import Data.List.Split (chunksOf)
import qualified Data.Map as M
import Domain.Types.DriverBankAccount
import qualified Domain.Types.FleetDriverAssociation as DFDA
import qualified Domain.Types.FleetOwnerInformation as Fields
import qualified Domain.Types.FleetOwnership as DFO
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.MerchantPaymentMethod as DMPM
import Domain.Types.Person
import qualified Domain.Types.Person as DP
import Domain.Utils (mapConcurrently)
import Kernel.Beam.Functions
import qualified Kernel.External.Payment.Interface.Types as Payment
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.Id
import Kernel.Utils.Common
import Sequelize as Se
import qualified SharedLogic.DriverPool.LTSDataSync as LTSSync
import qualified Storage.Beam.DriverBankAccount as Beam
import qualified Storage.Beam.FleetDriverAssociation as BeamFDA
import qualified Storage.Queries.FleetOwnerInformation as QFOI
import Storage.Queries.OrphanInstances.DriverBankAccount ()
import Storage.Queries.OrphanInstances.FleetDriverAssociation ()

-- Extra code goes here --
getDriverBankAccounts :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => ([Kernel.Types.Id.Id Domain.Types.Person.Person] -> m [Domain.Types.DriverBankAccount.DriverBankAccount])
getDriverBankAccounts driverIds = do findAllWithKV [Se.And [Se.Is Beam.driverId $ Se.In (Kernel.Types.Id.getId <$> driverIds)]]

findActiveConnectAccountsByCity :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Id DMOC.MerchantOperatingCity -> Int -> Int -> m [DriverBankAccount]
findActiveConnectAccountsByCity cityId limit offset =
  findAllWithOptionsKV
    [Se.And [Se.Is Beam.merchantOperatingCityId $ Se.Eq (Just cityId.getId), Se.Is Beam.chargesEnabled $ Se.Eq True]]
    (Se.Asc Beam.driverId)
    (Just limit)
    (Just offset)

-- | The account number is replaced only when given (re-verification); the HDFC CBX rail pays to it.
updateBankVerificationDetails ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  Id DP.Person ->
  m ()
updateBankVerificationDetails mbAccountNumber ifscCode nameAtBank driverId = do
  now <- getCurrentTime
  updateOneWithKV
    ( [ Se.Set Beam.ifscCode ifscCode,
        Se.Set Beam.nameAtBank nameAtBank,
        Se.Set Beam.updatedAt now
      ]
        <> [Se.Set Beam.accountId accountNumber | Just accountNumber <- [mbAccountNumber]]
    )
    [Se.Is Beam.driverId $ Se.Eq (getId driverId)]

-- Wrapper for src-read-only function with LTS sync

updateAccountStatus ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r, Redis.HedisFlow m r, Redis.HedisLTSFlowEnv r) =>
  Bool ->
  Bool ->
  Bool ->
  Maybe Payment.RequirementsInfo ->
  Maybe Payment.RequirementsInfo ->
  Maybe Text ->
  Maybe Text ->
  Id DP.Person ->
  m ()
updateAccountStatus chargesEnabled payoutsEnabled detailsSubmitted requirements futureRequirements bankName bankAccountLast4 driverId = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set Beam.chargesEnabled chargesEnabled,
      Se.Set Beam.payoutsEnabled (Just payoutsEnabled),
      Se.Set Beam.detailsSubmitted detailsSubmitted,
      Se.Set Beam.requirements (A.toJSON <$> requirements),
      Se.Set Beam.futureRequirements (A.toJSON <$> futureRequirements),
      Se.Set Beam.bankName bankName,
      Se.Set Beam.bankAccountLast4 bankAccountLast4,
      Se.Set Beam.lastSyncedAt (Just now),
      Se.Set Beam.updatedAt now
    ]
    [Se.Is Beam.driverId $ Se.Eq (getId driverId)]
  syncBankAccountToPool driverId chargesEnabled Nothing

updateFromWebhook ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r, Redis.HedisFlow m r, Redis.HedisLTSFlowEnv r) =>
  Bool ->
  Bool ->
  Bool ->
  Maybe Payment.RequirementsInfo ->
  Maybe Payment.RequirementsInfo ->
  Id DP.Person ->
  m ()
updateFromWebhook chargesEnabled payoutsEnabled detailsSubmitted requirements futureRequirements driverId = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set Beam.chargesEnabled chargesEnabled,
      Se.Set Beam.payoutsEnabled (Just payoutsEnabled),
      Se.Set Beam.detailsSubmitted detailsSubmitted,
      Se.Set Beam.requirements (A.toJSON <$> requirements),
      Se.Set Beam.futureRequirements (A.toJSON <$> futureRequirements),
      Se.Set Beam.lastSyncedAt (Just now),
      Se.Set Beam.updatedAt now
    ]
    [Se.Is Beam.driverId $ Se.Eq (getId driverId)]
  syncBankAccountToPool driverId chargesEnabled Nothing

syncBankAccountToPool ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r, Redis.HedisLTSFlowEnv r) =>
  Id DP.Person ->
  Bool ->
  Maybe DMPM.PaymentMode ->
  m ()
syncBankAccountToPool ownerId chargesEnabled mbPaymentMode = do
  now <- getCurrentTime
  let activeLink = [Se.Is BeamFDA.isActive $ Se.Eq True, Se.Is BeamFDA.associatedTill (Se.GreaterThan $ Just now)]
  (ownerFleetLinks :: [DFDA.FleetDriverAssociation]) <- findAllWithKV [Se.And (Se.Is BeamFDA.driverId (Se.Eq ownerId.getId) : activeLink)]
  (fleetDriverLinks :: [DFDA.FleetDriverAssociation]) <- findAllWithKV [Se.And (Se.Is BeamFDA.fleetOwnerId (Se.Eq ownerId.getId) : activeLink)]
  (fleetDriversAllLinks :: [DFDA.FleetDriverAssociation]) <-
    if null fleetDriverLinks
      then pure []
      else findAllWithKV [Se.And (Se.Is BeamFDA.driverId (Se.In (map (\l -> l.driverId.getId) fleetDriverLinks)) : activeLink)]
  fleetOwnerInfos <- QFOI.findAllByPrimaryKeys (map (Id . (.fleetOwnerId)) (ownerFleetLinks <> fleetDriversAllLinks))
  let fleetOwnerInfoById = M.fromList [(foi.fleetOwnerPersonId.getId, foi) | foi <- fleetOwnerInfos]
      isFleetFinanced l = DFO.fleetCompanyOwnershipOf ((.fleetType) <$> M.lookup l.fleetOwnerId fleetOwnerInfoById) /= DFO.DriverOwned
      newestFleetOwnerOf = M.fromList [(l.driverId, (l.fleetOwnerId, isFleetFinanced l)) | l <- sortOn (.createdAt) fleetDriversAllLinks]
      fleetDriverIds = [l.driverId | l <- fleetDriverLinks, M.lookup l.driverId newestFleetOwnerOf == Just (ownerId.getId, True)]
      ownerFinancedByFleet = maybe False isFleetFinanced (listToMaybe (reverse (sortOn (.createdAt) ownerFleetLinks)))
      driverIds = [ownerId | not ownerFinancedByFleet] <> fleetDriverIds
      update =
        LTSSync.emptyUpdate
          { LTSSync.chargesEnabled = LTSSync.Set chargesEnabled,
            LTSSync.bankAccountPaymentMode = maybe LTSSync.Unchanged (LTSSync.Set . Just) mbPaymentMode
          }
  forM_ (chunksOf 100 driverIds) $ \chunk ->
    void $ mapConcurrently (\driverId -> LTSSync.syncDriverPoolDataToLTS (cast driverId) update) chunk

findAllByCity :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Id DMOC.MerchantOperatingCity -> Maybe Text -> Int -> Int -> m [DriverBankAccount]
findAllByCity cityId mbAccountId limit offset =
  findAllWithOptionsKV
    [Se.And ([Se.Is Beam.merchantOperatingCityId $ Se.Eq (Just cityId.getId)] <> [Se.Is Beam.accountId $ Se.Eq accountId | Just accountId <- [mbAccountId]])]
    (Se.Desc Beam.createdAt)
    (Just limit)
    (Just offset)
