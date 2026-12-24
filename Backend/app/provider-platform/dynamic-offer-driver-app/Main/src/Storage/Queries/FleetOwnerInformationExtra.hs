module Storage.Queries.FleetOwnerInformationExtra where

import qualified Domain.Types.DriverInformation as DI
import qualified Domain.Types.FleetOwnerInformation
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Person as DP
import Kernel.Beam.Functions
import Kernel.External.Encryption
import Kernel.Prelude
import qualified Kernel.Types.Common
import Kernel.Types.Id
import Kernel.Utils.Common (CacheFlow, EsqDBFlow, MonadFlow, getCurrentTime)
import qualified Sequelize as Se
import qualified Storage.Beam.FleetOwnerInformation as Beam
import Storage.Queries.OrphanInstances.FleetOwnerInformation ()
import Storage.Queries.OrphanInstances.Person ()
import qualified Storage.Queries.Transformers.FleetOwnerInformation
import Tools.Encryption (encryptWithDefault)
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

updateAadhaarImage ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Maybe (EncryptedHashed Text) ->
  Maybe Text ->
  Maybe Text ->
  Kernel.Types.Id.Id DP.Person ->
  m ()
updateAadhaarImage aadhaarNumber aadhaarFrontImageId aadhaarBackImageId fleetOwnerPersonId = do
  _now <- getCurrentTime
  updateOneWithKV
    [ Se.Set Beam.aadhaarNumber Nothing,
      Se.Set Beam.aadhaarNumberEncrypted (Storage.Queries.Transformers.FleetOwnerInformation.mkFieldEncrypted aadhaarNumber),
      Se.Set Beam.aadhaarNumberHash (Storage.Queries.Transformers.FleetOwnerInformation.mkFieldHash aadhaarNumber),
      Se.Set Beam.aadhaarFrontImageId aadhaarFrontImageId,
      Se.Set Beam.aadhaarBackImageId aadhaarBackImageId,
      Se.Set Beam.updatedAt _now
    ]
    [Se.Is Beam.fleetOwnerPersonId $ Se.Eq (Kernel.Types.Id.getId fleetOwnerPersonId)]

updateBusinessLicenseImageAndNumber ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Maybe Text ->
  Maybe (EncryptedHashed Text) ->
  Kernel.Types.Id.Id DP.Person ->
  m ()
updateBusinessLicenseImageAndNumber businessLicenseImageId businessLicenseNumber fleetOwnerPersonId = do
  _now <- getCurrentTime
  updateOneWithKV
    [ Se.Set Beam.businessLicenseImageId businessLicenseImageId,
      Se.Set Beam.businessLicenseNumber Nothing,
      Se.Set Beam.businessLicenseNumberEncrypted (Storage.Queries.Transformers.FleetOwnerInformation.mkFieldEncrypted businessLicenseNumber),
      Se.Set Beam.businessLicenseNumberHash (Storage.Queries.Transformers.FleetOwnerInformation.mkFieldHash businessLicenseNumber),
      Se.Set Beam.updatedAt _now
    ]
    [Se.Is Beam.fleetOwnerPersonId $ Se.Eq (Kernel.Types.Id.getId fleetOwnerPersonId)]

updateFleetOwnerGstNumberAndEnabledStatus ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Maybe (EncryptedHashed Text) ->
  Bool ->
  Kernel.Types.Id.Id DP.Person ->
  m ()
updateFleetOwnerGstNumberAndEnabledStatus gstNumber enabled fleetOwnerPersonId = do
  _now <- getCurrentTime
  updateOneWithKV
    [ Se.Set Beam.gstNumber Nothing,
      Se.Set Beam.gstNumberEncrypted (Storage.Queries.Transformers.FleetOwnerInformation.mkFieldEncrypted gstNumber),
      Se.Set Beam.gstNumberHash (Storage.Queries.Transformers.FleetOwnerInformation.mkFieldHash gstNumber),
      Se.Set Beam.enabled enabled,
      Se.Set Beam.updatedAt _now
    ]
    [Se.Is Beam.fleetOwnerPersonId $ Se.Eq (Kernel.Types.Id.getId fleetOwnerPersonId)]

updateGstImage ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Maybe (EncryptedHashed Text) ->
  Maybe Text ->
  Kernel.Types.Id.Id DP.Person ->
  m ()
updateGstImage gstNumber gstImageId fleetOwnerPersonId = do
  _now <- getCurrentTime
  updateOneWithKV
    [ Se.Set Beam.gstNumber Nothing,
      Se.Set Beam.gstNumberEncrypted (Storage.Queries.Transformers.FleetOwnerInformation.mkFieldEncrypted gstNumber),
      Se.Set Beam.gstNumberHash (Storage.Queries.Transformers.FleetOwnerInformation.mkFieldHash gstNumber),
      Se.Set Beam.gstImageId gstImageId,
      Se.Set Beam.updatedAt _now
    ]
    [Se.Is Beam.fleetOwnerPersonId $ Se.Eq (Kernel.Types.Id.getId fleetOwnerPersonId)]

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

updatePanImage ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Maybe (EncryptedHashed Text) ->
  Maybe Text ->
  Kernel.Types.Id.Id DP.Person ->
  m ()
updatePanImage panNumber panImageId fleetOwnerPersonId = do
  _now <- getCurrentTime
  updateOneWithKV
    [ Se.Set Beam.panNumber Nothing,
      Se.Set Beam.panNumberEncrypted (Storage.Queries.Transformers.FleetOwnerInformation.mkFieldEncrypted panNumber),
      Se.Set Beam.panNumberHash (Storage.Queries.Transformers.FleetOwnerInformation.mkFieldHash panNumber),
      Se.Set Beam.panImageId panImageId,
      Se.Set Beam.updatedAt _now
    ]
    [Se.Is Beam.fleetOwnerPersonId $ Se.Eq (Kernel.Types.Id.getId fleetOwnerPersonId)]

updateFleetOwnerInfo ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Domain.Types.FleetOwnerInformation.FleetOwnerInformation ->
  m ()
updateFleetOwnerInfo fleetOwnerInfo = do
  _now <- getCurrentTime
  updateOneWithKV
    [ Se.Set Beam.stripeIdNumberEncrypted (Storage.Queries.Transformers.FleetOwnerInformation.mkFieldEncrypted fleetOwnerInfo.stripeIdNumber),
      Se.Set Beam.stripeIdNumberHash (Storage.Queries.Transformers.FleetOwnerInformation.mkFieldHash fleetOwnerInfo.stripeIdNumber),
      Se.Set Beam.stripeAddress (fmap toJSON fleetOwnerInfo.stripeAddress),
      Se.Set Beam.fleetDob fleetOwnerInfo.fleetDob,
      Se.Set Beam.fleetName fleetOwnerInfo.fleetName,
      Se.Set Beam.fleetType fleetOwnerInfo.fleetType,
      Se.Set Beam.businessLicenseNumberEncrypted (Storage.Queries.Transformers.FleetOwnerInformation.mkFieldEncrypted fleetOwnerInfo.businessLicenseNumber),
      Se.Set Beam.businessLicenseNumberHash (Storage.Queries.Transformers.FleetOwnerInformation.mkFieldHash fleetOwnerInfo.businessLicenseNumber),
      Se.Set Beam.businessLicenseNumber Nothing,
      Se.Set Beam.vatNumber fleetOwnerInfo.vatNumber,
      Se.Set Beam.address fleetOwnerInfo.address,
      Se.Set Beam.addressState fleetOwnerInfo.addressState,
      Se.Set Beam.addressDocumentType fleetOwnerInfo.addressDocumentType,
      Se.Set Beam.contactMobileCountryCode fleetOwnerInfo.contactMobileCountryCode,
      Se.Set Beam.contactMobileNumberEncrypted (Storage.Queries.Transformers.FleetOwnerInformation.mkFieldEncrypted fleetOwnerInfo.contactMobileNumber),
      Se.Set Beam.contactMobileNumberHash (Storage.Queries.Transformers.FleetOwnerInformation.mkFieldHash fleetOwnerInfo.contactMobileNumber),
      Se.Set Beam.contactEmailEncrypted (Storage.Queries.Transformers.FleetOwnerInformation.mkFieldEncrypted fleetOwnerInfo.contactEmail),
      Se.Set Beam.contactEmailHash (Storage.Queries.Transformers.FleetOwnerInformation.mkFieldHash fleetOwnerInfo.contactEmail),
      Se.Set Beam.updatedAt _now
    ]
    [Se.Is Beam.fleetOwnerPersonId $ Se.Eq (Kernel.Types.Id.getId fleetOwnerInfo.fleetOwnerPersonId)]

updateByPrimaryKey ::
  (EncFlow m r, EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Domain.Types.FleetOwnerInformation.FleetOwnerInformation ->
  m ()
updateByPrimaryKey fleetOwnerInfo = do
  gstNumber' <- encryptWithDefault fleetOwnerInfo.gstNumber fleetOwnerInfo.gstNumberDec
  panNumber' <- encryptWithDefault fleetOwnerInfo.panNumber fleetOwnerInfo.panNumberDec
  aadhaarNumber' <- encryptWithDefault fleetOwnerInfo.aadhaarNumber fleetOwnerInfo.aadhaarNumberDec
  businessLicenseNumber' <- encryptWithDefault fleetOwnerInfo.businessLicenseNumber fleetOwnerInfo.businessLicenseNumberDec
  updateByPrimaryKey'
    fleetOwnerInfo{Domain.Types.FleetOwnerInformation.gstNumber = gstNumber',
                   Domain.Types.FleetOwnerInformation.panNumber = panNumber',
                   Domain.Types.FleetOwnerInformation.aadhaarNumber = aadhaarNumber',
                   Domain.Types.FleetOwnerInformation.businessLicenseNumber = businessLicenseNumber'
                  }
  where
    -- don't use directly without backfilling
    updateByPrimaryKey' :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Domain.Types.FleetOwnerInformation.FleetOwnerInformation -> m ()
    updateByPrimaryKey' (Domain.Types.FleetOwnerInformation.FleetOwnerInformation {..}) = do
      _now <- getCurrentTime
      updateWithKV
        [ Se.Set Beam.aadhaarBackImageId aadhaarBackImageId,
          Se.Set Beam.aadhaarFrontImageId aadhaarFrontImageId,
          Se.Set Beam.aadhaarNumberEncrypted (Storage.Queries.Transformers.FleetOwnerInformation.mkFieldEncrypted aadhaarNumber),
          Se.Set Beam.aadhaarNumberHash (Storage.Queries.Transformers.FleetOwnerInformation.mkFieldHash aadhaarNumber),
          Se.Set Beam.aadhaarNumber Nothing,
          Se.Set Beam.blocked blocked,
          Se.Set Beam.businessLicenseImageId businessLicenseImageId,
          Se.Set Beam.businessLicenseNumberEncrypted (Storage.Queries.Transformers.FleetOwnerInformation.mkFieldEncrypted businessLicenseNumber),
          Se.Set Beam.businessLicenseNumberHash (Storage.Queries.Transformers.FleetOwnerInformation.mkFieldHash businessLicenseNumber),
          Se.Set Beam.businessLicenseNumber Nothing,
          Se.Set Beam.enabled enabled,
          Se.Set Beam.fleetType fleetType,
          Se.Set Beam.gstImageId gstImageId,
          Se.Set Beam.gstNumberEncrypted (Storage.Queries.Transformers.FleetOwnerInformation.mkFieldEncrypted gstNumber),
          Se.Set Beam.gstNumberHash (Storage.Queries.Transformers.FleetOwnerInformation.mkFieldHash gstNumber),
          Se.Set Beam.gstNumber Nothing,
          Se.Set Beam.vatNumber vatNumber,
          Se.Set Beam.merchantId (Kernel.Types.Id.getId merchantId),
          Se.Set Beam.panImageId panImageId,
          Se.Set Beam.panNumberEncrypted (Storage.Queries.Transformers.FleetOwnerInformation.mkFieldEncrypted panNumber),
          Se.Set Beam.panNumberHash (Storage.Queries.Transformers.FleetOwnerInformation.mkFieldHash panNumber),
          Se.Set Beam.panNumber Nothing,
          Se.Set Beam.tdsRate tdsRate,
          Se.Set Beam.referredByOperatorId referredByOperatorId,
          Se.Set Beam.registeredAt registeredAt,
          Se.Set Beam.verified verified,
          Se.Set Beam.createdAt createdAt,
          Se.Set Beam.updatedAt _now,
          Se.Set Beam.fleetName fleetName,
          Se.Set Beam.address address,
          Se.Set Beam.addressState addressState,
          Se.Set Beam.addressDocumentType addressDocumentType
        ]
        [Se.And [Se.Is Beam.fleetOwnerPersonId $ Se.Eq (Kernel.Types.Id.getId fleetOwnerPersonId)]]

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

updateBusinessLicenseNumberById ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r, EncFlow m r) =>
  Maybe (EncryptedHashed Text) ->
  Kernel.Types.Id.Id DP.Person ->
  m ()
updateBusinessLicenseNumberById businessLicenseNumber fleetOwnerPersonId = do
  _now <- getCurrentTime
  updateOneWithKV
    [ Se.Set Beam.businessLicenseNumberEncrypted (Storage.Queries.Transformers.FleetOwnerInformation.mkFieldEncrypted businessLicenseNumber),
      Se.Set Beam.businessLicenseNumberHash (Storage.Queries.Transformers.FleetOwnerInformation.mkFieldHash businessLicenseNumber),
      Se.Set Beam.businessLicenseNumber Nothing,
      Se.Set Beam.updatedAt _now
    ]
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

-- | A merchant's fleets that have this phone number as their own contact. Several fleets can share one.
findAllByMerchantIdAndContactMobileNumber ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r) =>
  Id DM.Merchant ->
  DbHash ->
  m [Domain.Types.FleetOwnerInformation.FleetOwnerInformation]
findAllByMerchantIdAndContactMobileNumber merchantId mobileNumberHash =
  findAllWithKV [Se.And [Se.Is Beam.merchantId $ Se.Eq (getId merchantId), Se.Is Beam.contactMobileNumberHash $ Se.Eq (Just mobileNumberHash)]]

-- | Set the contact a fleet is reached on and nothing else. A handover uses it to move the contact to the
-- new admin when they ask for that.
updateContact ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Maybe Text ->
  Maybe (EncryptedHashed Text) ->
  Maybe (EncryptedHashed Text) ->
  Kernel.Types.Id.Id DP.Person ->
  m ()
updateContact contactMobileCountryCode contactMobileNumber contactEmail fleetOwnerPersonId = do
  _now <- getCurrentTime
  updateOneWithKV
    [ Se.Set Beam.contactMobileCountryCode contactMobileCountryCode,
      Se.Set Beam.contactMobileNumberEncrypted (Storage.Queries.Transformers.FleetOwnerInformation.mkFieldEncrypted contactMobileNumber),
      Se.Set Beam.contactMobileNumberHash (Storage.Queries.Transformers.FleetOwnerInformation.mkFieldHash contactMobileNumber),
      Se.Set Beam.contactEmailEncrypted (Storage.Queries.Transformers.FleetOwnerInformation.mkFieldEncrypted contactEmail),
      Se.Set Beam.contactEmailHash (Storage.Queries.Transformers.FleetOwnerInformation.mkFieldHash contactEmail),
      Se.Set Beam.updatedAt _now
    ]
    [Se.Is Beam.fleetOwnerPersonId $ Se.Eq (Kernel.Types.Id.getId fleetOwnerPersonId)]

-- | Name a fleet and set the contact it is reached on, which is what payments, payouts and alerts read
-- ('SharedLogic.FleetContact'). The phone and the e-mail are optional; an empty one falls back to the
-- owner's own.
updateFleetNameAndContact ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Maybe Text ->
  Maybe Text ->
  Maybe (EncryptedHashed Text) ->
  Maybe (EncryptedHashed Text) ->
  Kernel.Types.Id.Id DP.Person ->
  m ()
updateFleetNameAndContact fleetName contactMobileCountryCode contactMobileNumber contactEmail fleetOwnerPersonId = do
  _now <- getCurrentTime
  updateOneWithKV
    [ Se.Set Beam.fleetName fleetName,
      Se.Set Beam.contactMobileCountryCode contactMobileCountryCode,
      Se.Set Beam.contactMobileNumberEncrypted (Storage.Queries.Transformers.FleetOwnerInformation.mkFieldEncrypted contactMobileNumber),
      Se.Set Beam.contactMobileNumberHash (Storage.Queries.Transformers.FleetOwnerInformation.mkFieldHash contactMobileNumber),
      Se.Set Beam.contactEmailEncrypted (Storage.Queries.Transformers.FleetOwnerInformation.mkFieldEncrypted contactEmail),
      Se.Set Beam.contactEmailHash (Storage.Queries.Transformers.FleetOwnerInformation.mkFieldHash contactEmail),
      Se.Set Beam.updatedAt _now
    ]
    [Se.Is Beam.fleetOwnerPersonId $ Se.Eq (Kernel.Types.Id.getId fleetOwnerPersonId)]
