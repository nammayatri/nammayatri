module Storage.Queries.FleetOwnerInformationExtra where

import qualified Domain.Types.DriverInformation as DI
import qualified Domain.Types.FleetOwnerInformation
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Person as DP
import Kernel.Beam.Functions
import Kernel.Prelude
import qualified Kernel.Types.Common
import Kernel.Types.Id
import Kernel.Utils.Common (CacheFlow, EsqDBFlow, MonadFlow, getCurrentTime)
import qualified Sequelize as Se
import qualified Storage.Beam.FleetOwnerInformation as Beam
import Storage.Queries.OrphanInstances.FleetOwnerInformation ()
import Storage.Queries.OrphanInstances.Person ()
import qualified Tools.Error

updateEnableCashRideForFleetOwners :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Maybe Bool -> [Id DP.Person] -> m ()
updateEnableCashRideForFleetOwners _ [] = pure ()
updateEnableCashRideForFleetOwners enableCashRide fleetOwnerPersonIds = do
  now <- getCurrentTime
  updateWithKV
    [Se.Set Beam.enableCashRide enableCashRide, Se.Set Beam.updatedAt now]
    [Se.Is Beam.fleetOwnerPersonId $ Se.In (getId <$> fleetOwnerPersonIds)]

updateFleetOwnerBlockedStatus :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Bool -> Kernel.Prelude.Maybe Tools.Error.BlockReasonFlag -> Id DP.Person -> m ()
updateFleetOwnerBlockedStatus blocked blockReasonFlag fleetOwnerPersonId = do
  now <- getCurrentTime
  updateOneWithKV
    [Se.Set Beam.blocked blocked, Se.Set Beam.blockReasonFlag blockReasonFlag, Se.Set Beam.docsVerificationStatusUpdatedAt (Just now), Se.Set Beam.updatedAt now]
    [Se.Is Beam.fleetOwnerPersonId $ Se.Eq (getId fleetOwnerPersonId)]

findAllByFleetOwnerPersonIds :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => [Text] -> m [Domain.Types.FleetOwnerInformation.FleetOwnerInformation]
findAllByFleetOwnerPersonIds [] = pure []
findAllByFleetOwnerPersonIds personIds = findAllWithKV [Se.Is Beam.fleetOwnerPersonId $ Se.In personIds]

findByVerifiedAndEnabled ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r) =>
  Id DMOC.MerchantOperatingCity ->
  Bool ->
  Bool ->
  Maybe UTCTime ->
  Maybe UTCTime ->
  Int ->
  Int ->
  Maybe [Text] ->
  m [Domain.Types.FleetOwnerInformation.FleetOwnerInformation]
findByVerifiedAndEnabled merchantOpCityId isVerified isEnabled mbFrom mbTo limit offset finalPersonIds = do
  case finalPersonIds of
    Just [] -> pure []
    _ -> do
      let clauses =
            [ Se.Is Beam.merchantOperatingCityId (Se.Eq (Just $ getId merchantOpCityId)),
              Se.Is Beam.verified (Se.Eq isVerified),
              Se.Is Beam.enabled (if isEnabled then Se.Eq True else Se.Not (Se.Eq True))
            ]
              <> maybe [] (\from -> [Se.Is Beam.updatedAt (Se.GreaterThanOrEq from)]) mbFrom
              <> maybe [] (\to -> [Se.Is Beam.updatedAt (Se.LessThanOrEq to)]) mbTo
              <> maybe [] (\pIds -> [Se.Is Beam.fleetOwnerPersonId (Se.In pIds)]) finalPersonIds

      findAllWithOptionsKV [Se.And clauses] (Se.Desc Beam.updatedAt) (Just limit) (Just offset)

findByPersonIdAndEnabledAndVerified ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Maybe Bool ->
  Maybe Bool ->
  Kernel.Types.Id.Id DP.Person ->
  m (Maybe Domain.Types.FleetOwnerInformation.FleetOwnerInformation)
findByPersonIdAndEnabledAndVerified mbEnabled mbVerified fleetOwnerPersonId = do
  findOneWithKV
    [ Se.And $
        [Se.Is Beam.fleetOwnerPersonId $ Se.Eq (Kernel.Types.Id.getId fleetOwnerPersonId)]
          <> [Se.Is Beam.enabled $ Se.Eq (fromJust mbEnabled) | isJust mbEnabled]
          <> [Se.Is Beam.verified $ Se.Eq (fromJust mbVerified) | isJust mbVerified]
    ]

updateFleetName ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Maybe Text ->
  Kernel.Types.Id.Id DP.Person ->
  m ()
updateFleetName fleetName fleetOwnerPersonId = do
  _now <- getCurrentTime
  updateOneWithKV
    [ Se.Set Beam.fleetName fleetName,
      Se.Set Beam.updatedAt _now
    ]
    [Se.Is Beam.fleetOwnerPersonId $ Se.Eq (Kernel.Types.Id.getId fleetOwnerPersonId)]

findEligibleFleetOwnersForScheduledPayout ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r) =>
  Id DMOC.MerchantOperatingCity ->
  Int ->
  Maybe (Id DP.Person) ->
  Bool ->
  m [Domain.Types.FleetOwnerInformation.FleetOwnerInformation]
findEligibleFleetOwnersForScheduledPayout merchantOpCityId batchSize mbLastPersonId isPayoutVpaRequired =
  findAllWithOptionsKV
    [ Se.And $
        [ Se.Is Beam.merchantOperatingCityId $ Se.Eq (Just merchantOpCityId.getId),
          Se.Is Beam.enabled $ Se.Eq True,
          Se.Is Beam.blocked $ Se.Eq False,
          -- NULL-safe: a plain `Se.Not (Se.Eq (Just True))` renders as `<> true`, which silently
          -- drops rows where is_blocked_for_scheduled_payout IS NULL (the default) via SQL 3-valued logic.
          Se.Or
            [ Se.Is Beam.isBlockedForScheduledPayout $ Se.Eq Nothing,
              Se.Is Beam.isBlockedForScheduledPayout $ Se.Eq (Just False)
            ]
        ]
          <> (if isPayoutVpaRequired then [Se.Is Beam.payoutVpa $ Se.Not (Se.Eq Nothing)] else [])
          <> maybe [] (\lastId -> [Se.Is Beam.fleetOwnerPersonId $ Se.GreaterThan (getId lastId)]) mbLastPersonId
    ]
    (Se.Asc Beam.fleetOwnerPersonId)
    (Just batchSize)
    Nothing

updatePayoutVpaAndStatus ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Maybe Text ->
  Maybe Domain.Types.FleetOwnerInformation.PayoutVpaStatus ->
  Kernel.Types.Id.Id DP.Person ->
  m ()
updatePayoutVpaAndStatus payoutVpa payoutVpaStatus fleetOwnerPersonId = do
  _now <- getCurrentTime
  updateOneWithKV
    [ Se.Set Beam.payoutVpa payoutVpa,
      Se.Set Beam.payoutVpaStatus payoutVpaStatus,
      Se.Set Beam.updatedAt _now
    ]
    [Se.Is Beam.fleetOwnerPersonId $ Se.Eq (Kernel.Types.Id.getId fleetOwnerPersonId)]

updatePayoutRegAmountRefunded ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Maybe Kernel.Types.Common.HighPrecMoney ->
  Kernel.Types.Id.Id DP.Person ->
  m ()
updatePayoutRegAmountRefunded payoutRegAmountRefunded fleetOwnerPersonId = do
  _now <- getCurrentTime
  updateOneWithKV
    [ Se.Set Beam.payoutRegAmountRefunded payoutRegAmountRefunded,
      Se.Set Beam.updatedAt _now
    ]
    [Se.Is Beam.fleetOwnerPersonId $ Se.Eq (Kernel.Types.Id.getId fleetOwnerPersonId)]

getFleetOwnerByTicketPlaceId ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Maybe Text ->
  m [Domain.Types.FleetOwnerInformation.FleetOwnerInformation]
getFleetOwnerByTicketPlaceId mbTicketPlaceId = do
  findAllWithKV
    [ Se.And $
        [Se.Is Beam.enabled $ Se.Eq True]
          <> [Se.Is Beam.verified $ Se.Eq True]
          <> [Se.Is Beam.ticketPlaceId $ Se.Eq mbTicketPlaceId]
    ]

updateVatNumberById ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Maybe Text ->
  Kernel.Types.Id.Id DP.Person ->
  m ()
updateVatNumberById vatNumber fleetOwnerPersonId = do
  _now <- getCurrentTime
  updateOneWithKV
    [ Se.Set Beam.vatNumber vatNumber,
      Se.Set Beam.updatedAt _now
    ]
    [Se.Is Beam.fleetOwnerPersonId $ Se.Eq (Kernel.Types.Id.getId fleetOwnerPersonId)]

updateFleetOwnerEnabledAndVerifiedStatus ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Bool ->
  Bool ->
  Kernel.Types.Id.Id DP.Person ->
  m ()
updateFleetOwnerEnabledAndVerifiedStatus enabled verified fleetOwnerPersonId = do
  _now <- getCurrentTime
  updateOneWithKV
    [ Se.Set Beam.enabled enabled,
      Se.Set Beam.verified verified,
      Se.Set Beam.updatedAt _now
    ]
    [Se.Is Beam.fleetOwnerPersonId $ Se.Eq (Kernel.Types.Id.getId fleetOwnerPersonId)]

-- | Set `verified` and `approved` in a single write (`approved` only when given). Leaves `enabled` untouched.
--   Mirrors the driver-side @updateVerifiedAndApprovedState@.
--   Stamps `docsVerificationStatusUpdatedAt` (the onboarding lists' sort key) like every onboarding-flag write.
updateFleetOwnerVerifiedAndApprovedStatus ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Bool ->
  Maybe Bool ->
  Kernel.Types.Id.Id DP.Person ->
  m ()
updateFleetOwnerVerifiedAndApprovedStatus verified approved fleetOwnerPersonId = do
  _now <- getCurrentTime
  updateOneWithKV
    ( [ Se.Set Beam.verified verified,
        Se.Set Beam.updatedAt _now,
        Se.Set Beam.approved approved,
        Se.Set Beam.docsVerificationStatusUpdatedAt (Just _now)
      ]
    )
    [Se.Is Beam.fleetOwnerPersonId $ Se.Eq (Kernel.Types.Id.getId fleetOwnerPersonId)]

-- | Set `verified`, `approved` and `enabled` in a single write (the BOT review's approve and reject).
--   Stamps `docsVerificationStatusUpdatedAt` (the onboarding lists' sort key) like every onboarding-flag write.
updateFleetOwnerVerifiedApprovedAndEnabledStatus ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Bool ->
  Maybe Bool ->
  Bool ->
  Kernel.Types.Id.Id DP.Person ->
  m ()
updateFleetOwnerVerifiedApprovedAndEnabledStatus verified approved enabled fleetOwnerPersonId = do
  _now <- getCurrentTime
  updateOneWithKV
    [ Se.Set Beam.verified verified,
      Se.Set Beam.approved approved,
      Se.Set Beam.enabled enabled,
      Se.Set Beam.updatedAt _now,
      Se.Set Beam.docsVerificationStatusUpdatedAt (Just _now)
    ]
    [Se.Is Beam.fleetOwnerPersonId $ Se.Eq (Kernel.Types.Id.getId fleetOwnerPersonId)]

-- | Set `enabled`, stamping `docsVerificationStatusUpdatedAt` (the onboarding lists' sort key) like every
--   onboarding-flag write.
updateFleetOwnerEnabledStatus :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Bool -> Kernel.Types.Id.Id DP.Person -> m ()
updateFleetOwnerEnabledStatus enabled fleetOwnerPersonId = do
  _now <- getCurrentTime
  updateOneWithKV
    [Se.Set Beam.enabled enabled, Se.Set Beam.docsVerificationStatusUpdatedAt (Just _now), Se.Set Beam.updatedAt _now]
    [Se.Is Beam.fleetOwnerPersonId $ Se.Eq (Kernel.Types.Id.getId fleetOwnerPersonId)]

-- | Set `disabledReasonFlag`, stamping `docsVerificationStatusUpdatedAt` (the onboarding lists' sort key) like every
--   onboarding-flag write.
updateFleetOwnerDisabledReasonFlag :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Maybe DI.DisabledReasonFlag -> Kernel.Types.Id.Id DP.Person -> m ()
updateFleetOwnerDisabledReasonFlag disabledReasonFlag fleetOwnerPersonId = do
  _now <- getCurrentTime
  updateOneWithKV
    [Se.Set Beam.disabledReasonFlag disabledReasonFlag, Se.Set Beam.docsVerificationStatusUpdatedAt (Just _now), Se.Set Beam.updatedAt _now]
    [Se.Is Beam.fleetOwnerPersonId $ Se.Eq (Kernel.Types.Id.getId fleetOwnerPersonId)]

updateFleetOwnerEnabledReasonFlag :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Maybe DI.EnabledReasonFlag -> Kernel.Types.Id.Id DP.Person -> m ()
updateFleetOwnerEnabledReasonFlag enabledReasonFlag fleetOwnerPersonId = do
  _now <- getCurrentTime
  updateOneWithKV
    [Se.Set Beam.enabledReasonFlag enabledReasonFlag, Se.Set Beam.updatedAt _now]
    [Se.Is Beam.fleetOwnerPersonId $ Se.Eq (Kernel.Types.Id.getId fleetOwnerPersonId)]

-- | Downgrade-only: set `enabled`/`verified` to False only when the corresponding flag is True,
--   leaving the other field untouched. (For doc-invalidation; never re-enables/re-verifies.)
--   Only reached under enableBotFlow, so downgrading either flag also revokes `approved` (re-approval required).
updateFleetOwnerDowngradeStatus ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Bool ->
  Bool ->
  Kernel.Types.Id.Id DP.Person ->
  m ()
updateFleetOwnerDowngradeStatus disableEnabled disableVerified fleetOwnerPersonId = do
  _now <- getCurrentTime
  updateOneWithKV
    ( [Se.Set Beam.updatedAt _now]
        <> [Se.Set Beam.enabled False | disableEnabled]
        <> [Se.Set Beam.verified False | disableVerified]
        <> [Se.Set Beam.approved (Just False) | disableEnabled || disableVerified]
    )
    [Se.Is Beam.fleetOwnerPersonId $ Se.Eq (Kernel.Types.Id.getId fleetOwnerPersonId)]

-- | A page of a merchant's fleet owners in a stable order, read straight from the database rather
-- than the key-value store. The fleet scope backfill pages through them with this.
findAllByMerchantIdPaged ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r) =>
  Id DM.Merchant ->
  Int ->
  Int ->
  m [Domain.Types.FleetOwnerInformation.FleetOwnerInformation]
findAllByMerchantIdPaged merchantId limit offset =
  findAllWithOptionsDb [Se.Is Beam.merchantId (Se.Eq (getId merchantId))] (Se.Asc Beam.fleetOwnerPersonId) (Just limit) (Just offset)
