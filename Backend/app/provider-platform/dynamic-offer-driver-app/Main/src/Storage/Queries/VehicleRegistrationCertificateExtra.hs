module Storage.Queries.VehicleRegistrationCertificateExtra where

import Data.Text (toLower)
import qualified Database.Beam as B
import Domain.Types.Image hiding (id)
import qualified Domain.Types.Merchant as Merchant
import qualified Domain.Types.MerchantOperatingCity as DMOC
import Domain.Types.TripTransaction as DTT
import Domain.Types.VehicleRegistrationCertificate hiding (id)
import qualified Domain.Types.VehicleRegistrationCertificate as Fields
import Domain.Types.VehicleVariant as Vehicle
import qualified EulerHS.Language as L
import Kernel.Beam.Functions
import Kernel.External.Encryption
import Kernel.Prelude
import Kernel.Types.Common
import qualified Kernel.Types.Documents as Documents
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified Sequelize as Se
import qualified Storage.Beam.Common as BeamCommon
import qualified Storage.Beam.DriverRCAssociation as BeamDRA
import qualified Storage.Beam.Person as BeamPerson
import qualified Storage.Beam.TripTransaction as BeamTripTransaction
import qualified Storage.Beam.VehicleRegistrationCertificate as BeamVRC
import Storage.Queries.OrphanInstances.VehicleRegistrationCertificate ()

-- Extra code goes here --

findVerifiedAndApproved ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r) =>
  Id DMOC.MerchantOperatingCity ->
  Bool ->
  Bool ->
  Maybe UTCTime ->
  Maybe UTCTime ->
  Int ->
  Int ->
  Maybe Text ->
  Maybe Text ->
  m [VehicleRegistrationCertificate]
findVerifiedAndApproved merchantOpCityId isVerified isApproved mbFrom mbTo limit offset mbRcNo mbRcId = do
  let clauses =
        [ Se.Is BeamVRC.merchantOperatingCityId (Se.Eq (Just $ getId merchantOpCityId)),
          Se.Is BeamVRC.verified (Se.Eq (Just isVerified))
        ]
          <> ( if isApproved
                 then [Se.Is BeamVRC.approved (Se.Eq (Just True))]
                 else
                   [ Se.Or
                       [ Se.Is BeamVRC.approved (Se.Eq (Just False)),
                         Se.Is BeamVRC.approved Se.Null
                       ]
                   ]
             )
          <> maybe [] (\from -> [Se.Is BeamVRC.updatedAt (Se.GreaterThanOrEq from)]) mbFrom
          <> maybe [] (\to -> [Se.Is BeamVRC.updatedAt (Se.LessThanOrEq to)]) mbTo
          <> maybe [] (\rcNo -> [Se.Is BeamVRC.unencryptedCertificateNumber (Se.Eq (Just rcNo))]) mbRcNo
          <> maybe [] (\rcId -> [Se.Is BeamVRC.id (Se.Eq rcId)]) mbRcId

  findAllWithOptionsKV
    [Se.And clauses]
    (Se.Desc BeamVRC.updatedAt)
    (Just limit)
    (Just offset)

upsert :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => VehicleRegistrationCertificate -> m ()
upsert a@VehicleRegistrationCertificate {..} = do
  res <- findOneWithKV [Se.Is BeamVRC.certificateNumberHash $ Se.Eq (a.certificateNumber & (.hash))]
  if isJust res
    then
      updateWithKV
        [ Se.Set BeamVRC.permitExpiry permitExpiry,
          Se.Set BeamVRC.merchantId (merchantId & fmap (.getId)),
          Se.Set BeamVRC.merchantOperatingCityId (merchantOperatingCityId & fmap (.getId)),
          Se.Set BeamVRC.pucExpiry pucExpiry,
          Se.Set BeamVRC.insuranceValidity insuranceValidity,
          Se.Set BeamVRC.vehicleClass vehicleClass,
          Se.Set BeamVRC.vehicleVariant vehicleVariant,
          Se.Set BeamVRC.vehicleManufacturer vehicleManufacturer,
          Se.Set BeamVRC.manufacturerModel manufacturerModel,
          Se.Set BeamVRC.vehicleCapacity vehicleCapacity,
          Se.Set BeamVRC.vehicleModel vehicleModel,
          Se.Set BeamVRC.vehicleColor vehicleColor,
          Se.Set BeamVRC.vehicleEnergyType vehicleEnergyType,
          Se.Set BeamVRC.verificationStatus verificationStatus,
          Se.Set BeamVRC.approved approved,
          Se.Set BeamVRC.verified verified,
          Se.Set BeamVRC.reviewedAt reviewedAt,
          Se.Set BeamVRC.failedRules failedRules,
          Se.Set BeamVRC.fleetOwnerId fleetOwnerId,
          Se.Set BeamVRC.fitnessExpiry fitnessExpiry,
          Se.Set BeamVRC.reviewRequired reviewRequired,
          Se.Set BeamVRC.airConditioned airConditioned,
          Se.Set BeamVRC.luggageCapacity luggageCapacity,
          Se.Set BeamVRC.userPassedVehicleCategory userPassedVehicleCategory,
          Se.Set BeamVRC.mYManufacturing mYManufacturing,
          Se.Set BeamVRC.documentImageId (documentImageId & (.getId)),
          Se.Set BeamVRC.documentImageId2 (documentImageId2 & fmap (.getId)),
          Se.Set BeamVRC.vehicleModelYear vehicleModelYear,
          Se.Set BeamVRC.dateOfRegistration dateOfRegistration,
          Se.Set BeamVRC.vehicleDoors vehicleDoors,
          Se.Set BeamVRC.vehicleSeatBelts vehicleSeatBelts,
          Se.Set BeamVRC.oxygen oxygen,
          Se.Set BeamVRC.ventilator ventilator,
          Se.Set BeamVRC.updatedAt updatedAt,
          Se.Set BeamVRC.unencryptedCertificateNumber a.unencryptedCertificateNumber
        ]
        [Se.Is BeamVRC.certificateNumberHash $ Se.Eq (a.certificateNumber & (.hash))]
    else createWithKV a

upsertedDataColumnDiff :: VehicleRegistrationCertificate -> VehicleRegistrationCertificate -> [Text]
upsertedDataColumnDiff existing incoming =
  catMaybes
    [ cmp "permitExpiry" (.permitExpiry),
      cmp "merchantId" (.merchantId),
      cmp "merchantOperatingCityId" (.merchantOperatingCityId),
      cmp "pucExpiry" (.pucExpiry),
      cmp "insuranceValidity" (.insuranceValidity),
      cmp "vehicleClass" (.vehicleClass),
      cmp "vehicleVariant" (.vehicleVariant),
      cmp "vehicleManufacturer" (.vehicleManufacturer),
      cmp "manufacturerModel" (.manufacturerModel),
      cmp "vehicleCapacity" (.vehicleCapacity),
      cmp "vehicleModel" (.vehicleModel),
      cmp "vehicleColor" (.vehicleColor),
      cmp "vehicleEnergyType" (.vehicleEnergyType),
      cmp "fleetOwnerId" (.fleetOwnerId),
      cmp "fitnessExpiry" (.fitnessExpiry),
      cmp "airConditioned" (.airConditioned),
      cmp "userPassedVehicleCategory" (.userPassedVehicleCategory),
      cmp "mYManufacturing" (.mYManufacturing),
      cmp "vehicleModelYear" (.vehicleModelYear),
      cmp "dateOfRegistration" (.dateOfRegistration),
      cmp "vehicleDoors" (.vehicleDoors),
      cmp "vehicleSeatBelts" (.vehicleSeatBelts),
      cmp "oxygen" (.oxygen),
      cmp "ventilator" (.ventilator)
    ]
  where
    cmp :: Eq a => Text -> (VehicleRegistrationCertificate -> a) -> Maybe Text
    cmp name field = if field existing == field incoming then Nothing else Just name

findLastVehicleRC :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => DbHash -> m (Maybe VehicleRegistrationCertificate)
findLastVehicleRC certNumberHash = do
  findAllWithOptionsKV [Se.Is BeamVRC.certificateNumberHash $ Se.Eq certNumberHash] (Se.Desc BeamVRC.fitnessExpiry) (Just 1) (Just 0) <&> listToMaybe

findLastVehicleRCWithApproved :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => DbHash -> Maybe Bool -> m (Maybe VehicleRegistrationCertificate)
findLastVehicleRCWithApproved certNumberHash mbApproved = do
  findAllWithOptionsKV [Se.And [Se.Is BeamVRC.certificateNumberHash $ Se.Eq certNumberHash, Se.Is BeamVRC.approved $ Se.Eq mbApproved]] (Se.Desc BeamVRC.fitnessExpiry) Nothing Nothing <&> listToMaybe

updateVehicleVariant :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id VehicleRegistrationCertificate -> Maybe Vehicle.VehicleVariant -> Maybe Bool -> Maybe Bool -> m ()
updateVehicleVariant (Id vehicleRegistrationCertificateId) variant reviewDone reviewRequired = do
  now <- getCurrentTime
  updateOneWithKV
    ( [Se.Set BeamVRC.updatedAt now]
        <> [Se.Set BeamVRC.reviewedAt (Just now) | isJust reviewDone]
        <> [Se.Set BeamVRC.reviewRequired reviewRequired | isJust reviewRequired]
        <> [Se.Set BeamVRC.vehicleVariant variant | isJust variant]
        <> [Se.Set BeamVRC.verificationStatus Documents.VALID | isJust variant]
    )
    [Se.Is BeamVRC.id (Se.Eq vehicleRegistrationCertificateId)]

updateVehicleVariantWithoutVerificationStatus :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id VehicleRegistrationCertificate -> Maybe Vehicle.VehicleVariant -> Maybe Bool -> Maybe Bool -> m ()
updateVehicleVariantWithoutVerificationStatus (Id vehicleRegistrationCertificateId) variant reviewDone reviewRequired = do
  now <- getCurrentTime
  updateOneWithKV
    ( [Se.Set BeamVRC.updatedAt now]
        <> [Se.Set BeamVRC.reviewedAt (Just now) | isJust reviewDone]
        <> [Se.Set BeamVRC.reviewRequired reviewRequired | isJust reviewRequired]
        <> [Se.Set BeamVRC.vehicleVariant variant | isJust variant]
    )
    [Se.Is BeamVRC.id (Se.Eq vehicleRegistrationCertificateId)]

findByRC :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => EncryptedHashedField 'AsEncrypted Text -> m (Maybe VehicleRegistrationCertificate)
findByRC certNumber = do
  let certNumberHash = certNumber & (.hash)
  findOneWithKV [Se.Is BeamVRC.certificateNumberHash $ Se.Eq certNumberHash]

findByRCAndExpiry :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => EncryptedHashedField 'AsEncrypted Text -> UTCTime -> m (Maybe VehicleRegistrationCertificate)
findByRCAndExpiry certNumber expiry = do
  let certNumberHash = certNumber & (.hash)
  findOneWithKV [Se.And [Se.Is BeamVRC.certificateNumberHash $ Se.Eq certNumberHash, Se.Is BeamVRC.fitnessExpiry $ Se.Eq expiry]]

findAllById :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => [Id VehicleRegistrationCertificate] -> m [VehicleRegistrationCertificate]
findAllById rcIds = findAllWithKV [Se.Is BeamVRC.id $ Se.In $ map (.getId) rcIds]

-- | Only verified RC ids (avoids loading full rows then filtering in memory).
findVerifiedIdsByIds ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r) =>
  [Id VehicleRegistrationCertificate] ->
  m [Id VehicleRegistrationCertificate]
findVerifiedIdsByIds rcIds =
  if null rcIds
    then pure []
    else
      map (.id)
        <$> findAllWithKV
          [ Se.And
              [ Se.Is BeamVRC.id $ Se.In $ map (.getId) rcIds,
                Se.Is BeamVRC.verified $ Se.Eq (Just True)
              ]
          ]

findAllByImageId :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => [Id Image] -> m [VehicleRegistrationCertificate]
findAllByImageId imageIds = findAllWithKV [Se.Is BeamVRC.documentImageId $ Se.In $ map (.getId) imageIds]

-- | The RC holding this image as either its front or its back.
findByAnyImageId :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Image -> m (Maybe VehicleRegistrationCertificate)
findByAnyImageId (Id imageId) = findOneWithKV [Se.Or [Se.Is BeamVRC.documentImageId $ Se.Eq imageId, Se.Is BeamVRC.documentImageId2 $ Se.Eq (Just imageId)]]

findLastVehicleRCWrapper :: (MonadFlow m, EncFlow m r, EsqDBFlow m r, CacheFlow m r) => Text -> m (Maybe VehicleRegistrationCertificate)
findLastVehicleRCWrapper certNumber = do
  certNumberHash <- getDbHash certNumber
  runInReplica $ findLastVehicleRC certNumberHash

findLastVehicleRCWrapperWithApproved :: (MonadFlow m, EncFlow m r, EsqDBFlow m r, CacheFlow m r) => Text -> Maybe Bool -> m (Maybe VehicleRegistrationCertificate)
findLastVehicleRCWrapperWithApproved certNumber mbApproved = do
  certNumberHash <- getDbHash certNumber
  runInReplica $ findLastVehicleRCWithApproved certNumberHash mbApproved

findLastVehicleRCFleet :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => DbHash -> Text -> m (Maybe VehicleRegistrationCertificate)
findLastVehicleRCFleet certNumberHash fleetOwnerId = do
  findAllWithOptionsKV [Se.And [Se.Is BeamVRC.certificateNumberHash $ Se.Eq certNumberHash, Se.Is BeamVRC.fleetOwnerId $ Se.Eq $ Just fleetOwnerId]] (Se.Desc BeamVRC.updatedAt) Nothing Nothing <&> listToMaybe

findLastVehicleRCFleet' :: (MonadFlow m, EncFlow m r, CacheFlow m r, EsqDBFlow m r) => Text -> Text -> m (Maybe VehicleRegistrationCertificate)
findLastVehicleRCFleet' certNumber fleetOwnerId = do
  certNumberHash <- getDbHash certNumber
  runInReplica $ findLastVehicleRCFleet certNumberHash fleetOwnerId

partialFindLastVehicleRCFleet :: (MonadFlow m, EncFlow m r, CacheFlow m r, EsqDBFlow m r) => Text -> Text -> Integer -> Integer -> m [VehicleRegistrationCertificate]
partialFindLastVehicleRCFleet certNumber fleetOwnerId limit offset = do
  dbConf <- getReplicaBeamConfig
  certNumberHash <- getDbHash certNumber
  res <-
    L.runDB dbConf $
      L.findRows $
        B.select $
          B.limit_ limit $
            B.offset_ offset $
              B.orderBy_ (\rc' -> B.desc_ rc'.updatedAt) $
                B.filter_'
                  ( \rc ->
                      rc.fleetOwnerId B.==?. B.val_ (Just fleetOwnerId)
                        B.&&?. ( B.sqlBool_ (B.like_ (B.lower_ (B.coalesce_ [rc.unencryptedCertificateNumber] (B.val_ ""))) (B.val_ ("%" <> toLower certNumber <> "%")))
                                   B.||?. (rc.certificateNumberHash B.==?. B.val_ certNumberHash)
                               )
                  )
                  $ B.all_ (BeamCommon.vehicleRegistrationCertificate BeamCommon.atlasDB)
  case res of
    Right res' -> do
      catMaybes <$> mapM fromTType' res'
    Left _ -> pure []

-- | Set RC `verified` by cert-number hash; skips no-op writes (the `IS NULL` OR keeps the first write null-safe).
--   Downgrading `verified` to False also revokes `approved` (re-approval required), mirroring the driver side.
--   Stamps `docsVerificationStatusUpdatedAt` (the onboarding lists' sort key) like every onboarding-flag write.
updateVerifiedByCertificateNumberHash ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Maybe Bool ->
  DbHash ->
  m ()
updateVerifiedByCertificateNumberHash verified certificateHash = do
  now <- getCurrentTime
  updateWithKV
    ( [ Se.Set BeamVRC.verified verified,
        Se.Set BeamVRC.updatedAt now,
        Se.Set BeamVRC.docsVerificationStatusUpdatedAt (Just now)
      ]
        <> [Se.Set BeamVRC.approved (Just False) | verified == Just False]
    )
    [ Se.And
        [ Se.Is BeamVRC.certificateNumberHash $ Se.Eq certificateHash,
          Se.Or
            [ Se.Is BeamVRC.verified $ Se.Eq Nothing, -- first write (NULL) — cover it; NULL <> x is NULL
              Se.Is BeamVRC.verified $ Se.Not (Se.Eq verified)
            ]
        ]
    ]

-- | Targeted `approved` + `verified` update by RC id. Patches only those two fields (not a full-row
--   updateByPrimaryKey), so it doesn't clobber concurrent writes to other fields.
--   Stamps `docsVerificationStatusUpdatedAt` (the onboarding lists' sort key) like every onboarding-flag write.
updateApprovedAndVerifiedById ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Maybe Bool ->
  Maybe Bool ->
  Id VehicleRegistrationCertificate ->
  m ()
updateApprovedAndVerifiedById approved verified (Id rcId) = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamVRC.approved approved,
      Se.Set BeamVRC.verified verified,
      Se.Set BeamVRC.updatedAt now,
      Se.Set BeamVRC.docsVerificationStatusUpdatedAt (Just now)
    ]
    [Se.Is BeamVRC.id $ Se.Eq rcId]

findAllRCByStatusForFleet :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r, EncFlow m r) => Text -> Maybe Documents.VerificationStatus -> Integer -> Integer -> Id Merchant.Merchant -> Maybe Text -> m [VehicleRegistrationCertificate]
findAllRCByStatusForFleet fleetOwnerId status limitVal offsetVal (Id merchantId') statusAwareVehicleNo = do
  dbConf <- getReplicaBeamConfig
  statusAwareVehicleNoHash <- mapM getDbHash statusAwareVehicleNo
  res <-
    L.runDB dbConf $
      L.findRows $
        B.select $
          B.limit_ limitVal $
            B.offset_ offsetVal $
              B.orderBy_ (\rc' -> B.desc_ rc'.createdAt) $
                B.filter_'
                  ( \rc ->
                      rc.merchantId B.==?. B.val_ (Just merchantId')
                        B.&&?. rc.fleetOwnerId B.==?. B.val_ (Just fleetOwnerId)
                        B.&&?. maybe (B.sqlBool_ $ B.val_ True) (\s -> rc.verificationStatus B.==?. B.val_ s) status
                        B.&&?. ( maybe (B.sqlBool_ $ B.val_ True) (\cNum -> B.sqlBool_ $ B.like_ (B.lower_ (B.coalesce_ [rc.unencryptedCertificateNumber] (B.val_ ""))) (B.val_ ("%" <> toLower cNum <> "%"))) statusAwareVehicleNo
                                   B.||?. maybe (B.sqlBool_ $ B.val_ True) (\cNum -> rc.certificateNumberHash B.==?. B.val_ cNum) statusAwareVehicleNoHash
                               )
                  )
                  do
                    rc <- B.all_ (BeamCommon.vehicleRegistrationCertificate BeamCommon.atlasDB)
                    pure rc
  case res of
    Right res' -> do
      catMaybes <$> mapM fromTType' res'
    Left _ -> pure []

findAllInactiveRCForFleet :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r, EncFlow m r) => Text -> Integer -> Integer -> Id Merchant.Merchant -> Maybe Text -> m [VehicleRegistrationCertificate]
findAllInactiveRCForFleet fleetOwnerId limitVal offsetVal merchantId statusAwareVehicleNo = do
  dbConf <- getReplicaBeamConfig
  allActiveRCs <- findAllActiveRCForFleet fleetOwnerId merchantId
  let allActiveRCIds = map (.id.getId) allActiveRCs
  statusAwareVehicleNoHash <- mapM getDbHash statusAwareVehicleNo
  res <-
    L.runDB dbConf $
      L.findRows $
        B.select $
          B.limit_ limitVal $
            B.offset_ offsetVal $
              B.orderBy_ (\rc -> B.desc_ rc.createdAt) $
                B.filter_'
                  ( \rc ->
                      rc.merchantId B.==?. B.val_ (Just merchantId.getId)
                        B.&&?. rc.fleetOwnerId B.==?. B.val_ (Just fleetOwnerId)
                        B.&&?. B.sqlBool_ (B.not_ (rc.id `B.in_` (B.val_ <$> allActiveRCIds)))
                        B.&&?. ( maybe (B.sqlBool_ $ B.val_ True) (\cNum -> B.sqlBool_ $ B.like_ (B.lower_ (B.coalesce_ [rc.unencryptedCertificateNumber] (B.val_ ""))) (B.val_ ("%" <> toLower cNum <> "%"))) statusAwareVehicleNo
                                   B.||?. maybe (B.sqlBool_ $ B.val_ True) (\cNum -> rc.certificateNumberHash B.==?. B.val_ cNum) statusAwareVehicleNoHash
                               )
                  )
                  do
                    rc <- B.all_ (BeamCommon.vehicleRegistrationCertificate BeamCommon.atlasDB)
                    pure rc
  case res of
    Right res' -> do
      catMaybes <$> mapM fromTType' res'
    Left _ -> pure []

findAllActiveRCForFleet :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Text -> Id Merchant.Merchant -> m [VehicleRegistrationCertificate]
findAllActiveRCForFleet fleetOwnerId (Id merchantId') = do
  now <- getCurrentTime
  dbConf <- getReplicaBeamConfig
  res <-
    L.runDB dbConf $
      L.findRows $
        B.select $
          B.orderBy_ (\(rc', _) -> B.desc_ rc'.createdAt) $
            B.filter_'
              ( \(rc, driverRcAssociation) ->
                  rc.merchantId B.==?. B.val_ (Just merchantId')
                    B.&&?. rc.fleetOwnerId B.==?. B.val_ (Just fleetOwnerId)
                    B.&&?. rc.verificationStatus B.==?. B.val_ Documents.VALID
                    B.&&?. driverRcAssociation.isRcActive B.==?. B.val_ True
                    B.&&?. B.sqlBool_ (driverRcAssociation.associatedTill B.>=. B.val_ (Just now))
              )
              do
                rc <- B.all_ (BeamCommon.vehicleRegistrationCertificate BeamCommon.atlasDB)
                driverRcAssociation <- B.join_ (BeamCommon.driverRCAssociation BeamCommon.atlasDB) (\driverRcAssociation -> BeamVRC.id rc B.==. BeamDRA.rcId driverRcAssociation)
                pure (rc, driverRcAssociation)
  case res of
    Right res' -> do
      let rcList = (\(rc, _) -> rc) <$> res'
      catMaybes <$> mapM fromTType' rcList
    Left _ -> pure []

findAllActiveRCForFleetByLimitOffset :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r, EncFlow m r) => Text -> Id Merchant.Merchant -> Integer -> Integer -> Maybe Text -> Maybe Text -> m [VehicleRegistrationCertificate]
findAllActiveRCForFleetByLimitOffset fleetOwnerId (Id merchantId') limitVal offsetVal mbSearchString statusAwareVehicleNo = do
  now <- getCurrentTime
  dbConf <- getReplicaBeamConfig
  mbSearchHash <- mapM getDbHash mbSearchString
  case mbSearchString of
    Just searchString -> do
      res <-
        L.runDB dbConf $
          L.findRows $
            B.select $
              B.limit_ limitVal $
                B.offset_ offsetVal $
                  B.orderBy_ (\(rc', _, _) -> B.desc_ rc'.createdAt) $
                    B.filter_'
                      ( \(rc, driverRcAssociation, driver) ->
                          rc.merchantId B.==?. B.val_ (Just merchantId')
                            B.&&?. rc.fleetOwnerId B.==?. B.val_ (Just fleetOwnerId)
                            B.&&?. rc.verificationStatus B.==?. B.val_ Documents.VALID
                            B.&&?. driverRcAssociation.isRcActive B.==?. B.val_ True
                            B.&&?. maybe (B.sqlBool_ $ B.val_ True) (\cNum -> B.sqlBool_ $ B.like_ (B.lower_ (B.coalesce_ [rc.unencryptedCertificateNumber] (B.val_ ""))) (B.val_ ("%" <> toLower cNum <> "%"))) statusAwareVehicleNo
                            B.&&?. B.sqlBool_ (driverRcAssociation.associatedTill B.>=. B.val_ (Just now))
                            B.&&?. ( B.sqlBool_ (B.like_ (B.lower_ driver.firstName) (B.val_ ("%" <> toLower searchString <> "%")))
                                       B.||?. B.sqlBool_ (B.like_ (B.coalesce_ [driver.maskedMobileDigits] (B.val_ "")) (B.val_ ("%" <> searchString <> "%")))
                                       B.||?. maybe (B.sqlBool_ $ B.val_ True) (\hash -> driver.mobileNumberHash B.==?. B.val_ (Just hash)) mbSearchHash
                                   )
                      )
                      do
                        rc <- B.all_ (BeamCommon.vehicleRegistrationCertificate BeamCommon.atlasDB)
                        driverRcAssociation <- B.join_ (BeamCommon.driverRCAssociation BeamCommon.atlasDB) (\driverRcAssociation -> BeamVRC.id rc B.==. BeamDRA.rcId driverRcAssociation)
                        driver <- B.join_ (BeamCommon.person BeamCommon.atlasDB) (\person -> BeamPerson.id person B.==. BeamDRA.driverId driverRcAssociation)
                        pure (rc, driverRcAssociation, driver)
      case res of
        Right res' -> do
          let rcList = (\(rc, _, _) -> rc) <$> res'
          catMaybes <$> mapM fromTType' rcList
        Left _ -> pure []
    Nothing -> do
      res <-
        L.runDB dbConf $
          L.findRows $
            B.select $
              B.limit_ limitVal $
                B.offset_ offsetVal $
                  B.orderBy_ (\(rc', _) -> B.desc_ rc'.createdAt) $
                    B.filter_'
                      ( \(rc, driverRcAssociation) ->
                          rc.merchantId B.==?. B.val_ (Just merchantId')
                            B.&&?. rc.fleetOwnerId B.==?. B.val_ (Just fleetOwnerId)
                            B.&&?. rc.verificationStatus B.==?. B.val_ Documents.VALID
                            B.&&?. driverRcAssociation.isRcActive B.==?. B.val_ True
                            B.&&?. B.sqlBool_ (driverRcAssociation.associatedTill B.>=. B.val_ (Just now))
                            B.&&?. maybe (B.sqlBool_ $ B.val_ True) (\cNum -> B.sqlBool_ $ B.like_ (B.lower_ (B.coalesce_ [rc.unencryptedCertificateNumber] (B.val_ ""))) (B.val_ ("%" <> toLower cNum <> "%"))) statusAwareVehicleNo
                      )
                      do
                        rc <- B.all_ (BeamCommon.vehicleRegistrationCertificate BeamCommon.atlasDB)
                        driverRcAssociation <- B.join_ (BeamCommon.driverRCAssociation BeamCommon.atlasDB) (\driverRcAssociation -> BeamVRC.id rc B.==. BeamDRA.rcId driverRcAssociation)
                        pure (rc, driverRcAssociation)
      case res of
        Right res' -> do
          let rcList = (\(rc, _) -> rc) <$> res'
          catMaybes <$> mapM fromTType' rcList
        Left _ -> pure []

countAllActiveRCForFleet :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Text -> Id Merchant.Merchant -> m Int
countAllActiveRCForFleet fleetOwnerId (Id merchantId') = do
  now <- getCurrentTime
  dbConf <- getReplicaBeamConfig
  res <-
    L.runDB dbConf $
      L.findRows $
        B.select $
          B.aggregate_ (\_ -> B.as_ @Int B.countAll_) $
            B.filter_'
              ( \(rc, driverRcAssociation) ->
                  rc.merchantId B.==?. B.val_ (Just merchantId')
                    B.&&?. rc.fleetOwnerId B.==?. B.val_ (Just fleetOwnerId)
                    B.&&?. driverRcAssociation.isRcActive B.==?. B.val_ True
                    B.&&?. B.sqlBool_ (driverRcAssociation.associatedTill B.>=. B.val_ (Just now))
              )
              do
                rc <- B.all_ (BeamCommon.vehicleRegistrationCertificate BeamCommon.atlasDB)
                driverRcAssociation <- B.join_ (BeamCommon.driverRCAssociation BeamCommon.atlasDB) (\driverRcAssociation -> BeamVRC.id rc B.==. BeamDRA.rcId driverRcAssociation)
                pure (rc, driverRcAssociation)
  pure $ either (const 0) (fromMaybe 0 . listToMaybe) res

-- | Per fleet, RCs it owns that a driver has active: what the fleet ACTIVE_VEHICLE_COUNT key counts.
-- A fleet with none is absent from the list. Nothing on a DB error, so no caller writes a made-up 0.
findActiveRCCountsByFleetOwnerIds :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => [Text] -> m (Maybe [(Text, Int)])
findActiveRCCountsByFleetOwnerIds [] = pure (Just [])
findActiveRCCountsByFleetOwnerIds fleetOwnerIds = do
  now <- getCurrentTime
  dbConf <- getReplicaBeamConfig
  res <-
    L.runDB dbConf $
      L.findRows $
        B.select $
          B.aggregate_ (\(rc, _) -> (B.group_ rc.fleetOwnerId, B.as_ @Int B.countAll_)) $
            B.filter_'
              ( \(rc, driverRcAssociation) ->
                  B.sqlBool_ (rc.fleetOwnerId `B.in_` (B.val_ . Just <$> fleetOwnerIds))
                    B.&&?. driverRcAssociation.isRcActive B.==?. B.val_ True
                    B.&&?. B.sqlBool_ (driverRcAssociation.associatedTill B.>=. B.val_ (Just now))
              )
              do
                rc <- B.all_ (BeamCommon.vehicleRegistrationCertificate BeamCommon.atlasDB)
                driverRcAssociation <- B.join_ (BeamCommon.driverRCAssociation BeamCommon.atlasDB) (\driverRcAssociation -> BeamVRC.id rc B.==. BeamDRA.rcId driverRcAssociation)
                pure (rc, driverRcAssociation)
  case res of
    Right rows -> pure (Just [(fleetOwnerId, n) | (Just fleetOwnerId, n) <- rows])
    Left err -> do
      logError $ "findActiveRCCountsByFleetOwnerIds failed for " <> show (length fleetOwnerIds) <> " fleets: " <> show err
      pure Nothing

countAllRCForFleet :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Text -> Id Merchant.Merchant -> m Int
countAllRCForFleet fleetOwnerId (Id merchantId') = do
  dbConf <- getReplicaBeamConfig
  res <-
    L.runDB dbConf $
      L.findRows $
        B.select $
          B.aggregate_ (\_ -> B.as_ @Int B.countAll_) $
            B.filter_'
              ( \rc ->
                  rc.merchantId B.==?. B.val_ (Just merchantId')
                    B.&&?. rc.fleetOwnerId B.==?. B.val_ (Just fleetOwnerId)
              )
              do
                B.all_ (BeamCommon.vehicleRegistrationCertificate BeamCommon.atlasDB)
  pure $ either (const 0) (fromMaybe 0 . listToMaybe) res

updateVerificationStatusAndRejectReason ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  (Documents.VerificationStatus -> Text -> Maybe Text -> Kernel.Types.Id.Id Domain.Types.Image.Image -> m ())
updateVerificationStatusAndRejectReason verificationStatus rejectReason rejectReasonKey (Kernel.Types.Id.Id imageId) = do
  _now <- getCurrentTime
  updateOneWithKV [Se.Set BeamVRC.verificationStatus verificationStatus, Se.Set BeamVRC.rejectReason (Just rejectReason), Se.Set BeamVRC.rejectReasonKey rejectReasonKey, Se.Set BeamVRC.updatedAt _now] [Se.Is BeamVRC.documentImageId $ Se.Eq imageId]

findAllValidRcByFleetOwnerIdAndSearchString :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Integer -> Integer -> Id Merchant.Merchant -> Text -> Maybe Text -> Maybe DbHash -> m [VehicleRegistrationCertificate]
findAllValidRcByFleetOwnerIdAndSearchString limit offset (Id merchantId') fleetOwnerId mbSearchString mbSearchStringHash = do
  dbConf <- getReplicaBeamConfig
  res <-
    L.runDB dbConf $
      L.findRows $
        B.select $
          B.limit_ limit $
            B.offset_ offset $
              B.orderBy_ (\rc' -> B.desc_ rc'.updatedAt) $
                B.filter_'
                  ( \rc ->
                      rc.merchantId B.==?. B.val_ (Just merchantId')
                        B.&&?. rc.fleetOwnerId B.==?. B.val_ (Just fleetOwnerId)
                        B.&&?. rc.verificationStatus B.==?. B.val_ Documents.VALID
                        B.&&?. ( maybe
                                   (B.sqlBool_ $ B.val_ True)
                                   (\cNum -> B.sqlBool_ (B.like_ (B.lower_ (B.coalesce_ [rc.unencryptedCertificateNumber] (B.val_ ""))) (B.val_ ("%" <> toLower cNum <> "%"))))
                                   mbSearchString
                                   B.||?. maybe
                                     (B.sqlBool_ $ B.val_ True)
                                     (\searchStrDBHash -> rc.certificateNumberHash B.==?. B.val_ searchStrDBHash)
                                     mbSearchStringHash
                               )
                  )
                  $ B.all_ (BeamCommon.vehicleRegistrationCertificate BeamCommon.atlasDB)
  case res of
    Right res' -> do
      catMaybes <$> mapM fromTType' res'
    Left _ -> pure []

findAllVehicleByStatusForFleetByLimitOffset :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r, EncFlow m r) => Text -> Id Merchant.Merchant -> Integer -> Integer -> Maybe Text -> Maybe Text -> DTT.TripStatus -> m [VehicleRegistrationCertificate]
findAllVehicleByStatusForFleetByLimitOffset fleetOwnerId (Id merchantId') limitVal offsetVal mbSearchString statusAwareVehicleNo tripStatus = do
  now <- getCurrentTime
  dbConf <- getReplicaBeamConfig
  mbSearchHash <- mapM getDbHash mbSearchString
  case mbSearchString of
    Just searchString -> do
      res <-
        L.runDB dbConf $
          L.findRows $
            B.select $
              B.limit_ limitVal $
                B.offset_ offsetVal $
                  B.orderBy_ (\(rc', _, _, _) -> B.desc_ rc'.createdAt) $
                    B.filter_'
                      ( \(rc, driverRcAssociation, driver, tripTransaction) ->
                          rc.merchantId B.==?. B.val_ (Just merchantId')
                            B.&&?. rc.fleetOwnerId B.==?. B.val_ (Just fleetOwnerId)
                            B.&&?. rc.verificationStatus B.==?. B.val_ Documents.VALID
                            B.&&?. driverRcAssociation.isRcActive B.==?. B.val_ True
                            B.&&?. tripTransaction.status B.==?. B.val_ tripStatus
                            B.&&?. maybe (B.sqlBool_ $ B.val_ True) (\cNum -> B.sqlBool_ $ B.like_ (B.lower_ (B.coalesce_ [rc.unencryptedCertificateNumber] (B.val_ ""))) (B.val_ ("%" <> toLower cNum <> "%"))) statusAwareVehicleNo
                            B.&&?. B.sqlBool_ (driverRcAssociation.associatedTill B.>=. B.val_ (Just now))
                            B.&&?. ( B.sqlBool_ (B.like_ (B.lower_ driver.firstName) (B.val_ ("%" <> toLower searchString <> "%")))
                                       B.||?. B.sqlBool_ (B.like_ (B.coalesce_ [driver.maskedMobileDigits] (B.val_ "")) (B.val_ ("%" <> searchString <> "%")))
                                       B.||?. maybe (B.sqlBool_ $ B.val_ True) (\hash -> driver.mobileNumberHash B.==?. B.val_ (Just hash)) mbSearchHash
                                   )
                      )
                      do
                        rc <- B.all_ (BeamCommon.vehicleRegistrationCertificate BeamCommon.atlasDB)
                        driverRcAssociation <- B.join_ (BeamCommon.driverRCAssociation BeamCommon.atlasDB) (\driverRcAssociation -> BeamVRC.id rc B.==. BeamDRA.rcId driverRcAssociation)
                        driver <- B.join_ (BeamCommon.person BeamCommon.atlasDB) (\person -> BeamPerson.id person B.==. BeamDRA.driverId driverRcAssociation)
                        tripTransaction <- B.join_ (BeamCommon.tripTransaction BeamCommon.atlasDB) (\tripTransaction -> BeamDRA.driverId driverRcAssociation B.==. BeamTripTransaction.driverId tripTransaction)
                        pure (rc, driverRcAssociation, driver, tripTransaction)
      case res of
        Right res' -> do
          let rcList = (\(rc, _, _, _) -> rc) <$> res'
          catMaybes <$> mapM fromTType' rcList
        Left _ -> pure []
    Nothing -> do
      res <-
        L.runDB dbConf $
          L.findRows $
            B.select $
              B.limit_ limitVal $
                B.offset_ offsetVal $
                  B.orderBy_ (\(rc', _, _) -> B.desc_ rc'.createdAt) $
                    B.filter_'
                      ( \(rc, driverRcAssociation, tripTransaction) ->
                          rc.merchantId B.==?. B.val_ (Just merchantId')
                            B.&&?. rc.fleetOwnerId B.==?. B.val_ (Just fleetOwnerId)
                            B.&&?. rc.verificationStatus B.==?. B.val_ Documents.VALID
                            B.&&?. driverRcAssociation.isRcActive B.==?. B.val_ True
                            B.&&?. tripTransaction.status B.==?. B.val_ tripStatus
                            B.&&?. B.sqlBool_ (driverRcAssociation.associatedTill B.>=. B.val_ (Just now))
                            B.&&?. maybe (B.sqlBool_ $ B.val_ True) (\cNum -> B.sqlBool_ $ B.like_ (B.lower_ (B.coalesce_ [rc.unencryptedCertificateNumber] (B.val_ ""))) (B.val_ ("%" <> toLower cNum <> "%"))) statusAwareVehicleNo
                      )
                      do
                        rc <- B.all_ (BeamCommon.vehicleRegistrationCertificate BeamCommon.atlasDB)
                        driverRcAssociation <- B.join_ (BeamCommon.driverRCAssociation BeamCommon.atlasDB) (\driverRcAssociation -> BeamVRC.id rc B.==. BeamDRA.rcId driverRcAssociation)
                        tripTransaction <- B.join_ (BeamCommon.tripTransaction BeamCommon.atlasDB) (\tripTransaction -> BeamDRA.driverId driverRcAssociation B.==. BeamTripTransaction.driverId tripTransaction)
                        pure (rc, driverRcAssociation, tripTransaction)
      case res of
        Right res' -> do
          let rcList = (\(rc, _, _) -> rc) <$> res'
          catMaybes <$> mapM fromTType' rcList
        Left _ -> pure []

-------------------------------------------- Queries for multi fleet owner ids --------------------------------------------

findAllValidRcByFleetOwnerIdsAndSearchString :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Integer -> Integer -> Id Merchant.Merchant -> Text -> [Text] -> Maybe Text -> Maybe DbHash -> Maybe Bool -> Maybe (Maybe Bool) -> m [VehicleRegistrationCertificate]
findAllValidRcByFleetOwnerIdsAndSearchString limit offset (Id merchantId') merchantOperatingCityId fleetOwnerIds mbSearchString mbSearchStringHash mbVerified mbApprovalFilter = do
  dbConf <- getReplicaBeamConfig
  res <-
    L.runDB dbConf $
      L.findRows $
        B.select $
          B.limit_ limit $
            B.offset_ offset $
              B.orderBy_ (\rc' -> B.desc_ rc'.updatedAt) $
                B.filter_'
                  ( \rc ->
                      rc.merchantId B.==?. B.val_ (Just merchantId')
                        B.&&?. rc.merchantOperatingCityId B.==?. B.val_ (Just merchantOperatingCityId)
                        B.&&?. (if null fleetOwnerIds then B.sqlBool_ (B.not_ (B.isNothing_ rc.fleetOwnerId)) else B.sqlBool_ (rc.fleetOwnerId `B.in_` (B.val_ . Just <$> fleetOwnerIds)))
                        B.&&?. rc.verificationStatus B.==?. B.val_ Documents.VALID
                        B.&&?. maybe (B.sqlBool_ $ B.val_ True) (\verified -> rc.verified B.==?. B.val_ (Just verified)) mbVerified
                        B.&&?. case mbApprovalFilter of
                          Nothing -> B.sqlBool_ $ B.val_ True
                          Just Nothing -> B.sqlBool_ (B.isNothing_ rc.approved)
                          Just (Just approved) -> rc.approved B.==?. B.val_ (Just approved)
                        B.&&?. ( maybe
                                   (B.sqlBool_ $ B.val_ True)
                                   (\cNum -> B.sqlBool_ (B.like_ (B.lower_ (B.coalesce_ [rc.unencryptedCertificateNumber] (B.val_ ""))) (B.val_ ("%" <> toLower cNum <> "%"))))
                                   mbSearchString
                                   B.||?. maybe
                                     (B.sqlBool_ $ B.val_ True)
                                     (\searchStrDBHash -> rc.certificateNumberHash B.==?. B.val_ searchStrDBHash)
                                     mbSearchStringHash
                               )
                  )
                  $ B.all_ (BeamCommon.vehicleRegistrationCertificate BeamCommon.atlasDB)
  case res of
    Right res' -> do
      catMaybes <$> mapM fromTType' res'
    Left _ -> pure []

findAllValidRcByFleetOwnerIdsAndSearchStringWithoutVerificationStatusMF :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Integer -> Integer -> Id Merchant.Merchant -> Text -> [Text] -> Maybe Text -> Maybe DbHash -> m [VehicleRegistrationCertificate]
findAllValidRcByFleetOwnerIdsAndSearchStringWithoutVerificationStatusMF limit offset (Id merchantId') merchantOperatingCityId fleetOwnerIds mbSearchString mbSearchStringHash = do
  dbConf <- getReplicaBeamConfig
  res <-
    L.runDB dbConf $
      L.findRows $
        B.select $
          B.limit_ limit $
            B.offset_ offset $
              B.orderBy_ (\rc' -> B.desc_ rc'.updatedAt) $
                B.filter_'
                  ( \rc ->
                      rc.merchantId B.==?. B.val_ (Just merchantId')
                        B.&&?. rc.merchantOperatingCityId B.==?. B.val_ (Just merchantOperatingCityId)
                        B.&&?. (if null fleetOwnerIds then B.sqlBool_ (B.not_ (B.isNothing_ rc.fleetOwnerId)) else B.sqlBool_ (rc.fleetOwnerId `B.in_` (B.val_ . Just <$> fleetOwnerIds)))
                        B.&&?. ( maybe
                                   (B.sqlBool_ $ B.val_ True)
                                   (\cNum -> B.sqlBool_ (B.like_ (B.lower_ (B.coalesce_ [rc.unencryptedCertificateNumber] (B.val_ ""))) (B.val_ ("%" <> toLower cNum <> "%"))))
                                   mbSearchString
                                   B.||?. maybe
                                     (B.sqlBool_ $ B.val_ True)
                                     (\searchStrDBHash -> rc.certificateNumberHash B.==?. B.val_ searchStrDBHash)
                                     mbSearchStringHash
                               )
                  )
                  $ B.all_ (BeamCommon.vehicleRegistrationCertificate BeamCommon.atlasDB)
  case res of
    Right res' -> do
      catMaybes <$> mapM fromTType' res'
    Left _ -> pure []

findAllRCByStatusForFleetMF :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r, EncFlow m r) => [Text] -> Maybe Documents.VerificationStatus -> Integer -> Integer -> Id Merchant.Merchant -> Text -> Maybe Text -> Maybe Bool -> Maybe UTCTime -> Maybe UTCTime -> m [VehicleRegistrationCertificate]
findAllRCByStatusForFleetMF fleetOwnerIds status limitVal offsetVal (Id merchantId') merchantOperatingCityId statusAwareVehicleNo mbApproved mbFrom mbTo = do
  dbConf <- getReplicaBeamConfig
  statusAwareVehicleNoHash <- mapM getDbHash statusAwareVehicleNo
  res <-
    L.runDB dbConf $
      L.findRows $
        B.select $
          B.limit_ limitVal $
            B.offset_ offsetVal $
              B.orderBy_ (\rc' -> B.desc_ rc'.createdAt) $
                B.filter_'
                  ( \rc ->
                      rc.merchantId B.==?. B.val_ (Just merchantId')
                        B.&&?. rc.merchantOperatingCityId B.==?. B.val_ (Just merchantOperatingCityId)
                        B.&&?. (if null fleetOwnerIds then B.sqlBool_ (B.not_ (B.isNothing_ rc.fleetOwnerId)) else B.sqlBool_ (rc.fleetOwnerId `B.in_` (B.val_ . Just <$> fleetOwnerIds)))
                        B.&&?. maybe (B.sqlBool_ $ B.val_ True) (\s -> rc.verificationStatus B.==?. B.val_ s) status
                        B.&&?. maybe (B.sqlBool_ $ B.val_ True) (\approved -> rc.approved B.==?. B.val_ (Just approved)) mbApproved
                        B.&&?. ( maybe (B.sqlBool_ $ B.val_ True) (\cNum -> B.sqlBool_ $ B.like_ (B.lower_ (B.coalesce_ [rc.unencryptedCertificateNumber] (B.val_ ""))) (B.val_ ("%" <> toLower cNum <> "%"))) statusAwareVehicleNo
                                   B.||?. maybe (B.sqlBool_ $ B.val_ True) (\cNum -> rc.certificateNumberHash B.==?. B.val_ cNum) statusAwareVehicleNoHash
                               )
                        B.&&?. maybe (B.sqlBool_ $ B.val_ True) (\from -> B.sqlBool_ (rc.createdAt B.>=. B.val_ from)) mbFrom
                        B.&&?. maybe (B.sqlBool_ $ B.val_ True) (\to -> B.sqlBool_ (rc.createdAt B.<=. B.val_ to)) mbTo
                  )
                  do
                    rc <- B.all_ (BeamCommon.vehicleRegistrationCertificate BeamCommon.atlasDB)
                    pure rc
  case res of
    Right res' -> do
      catMaybes <$> mapM fromTType' res'
    Left _ -> pure []

findAllVehicleByStatusForFleetByLimitOffsetMF :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r, EncFlow m r) => [Text] -> Id Merchant.Merchant -> Text -> Integer -> Integer -> Maybe Text -> Maybe Text -> DTT.TripStatus -> Maybe Bool -> m [VehicleRegistrationCertificate]
findAllVehicleByStatusForFleetByLimitOffsetMF fleetOwnerIds (Id merchantId') merchantOperatingCityId limitVal offsetVal mbSearchString statusAwareVehicleNo tripStatus mbApproved = do
  now <- getCurrentTime
  dbConf <- getReplicaBeamConfig
  mbSearchHash <- mapM getDbHash mbSearchString
  case mbSearchString of
    Just searchString -> do
      res <-
        L.runDB dbConf $
          L.findRows $
            B.select $
              B.limit_ limitVal $
                B.offset_ offsetVal $
                  B.orderBy_ (\(rc', _, _, _) -> B.desc_ rc'.createdAt) $
                    B.filter_'
                      ( \(rc, driverRcAssociation, driver, tripTransaction) ->
                          rc.merchantId B.==?. B.val_ (Just merchantId')
                            B.&&?. rc.merchantOperatingCityId B.==?. B.val_ (Just merchantOperatingCityId)
                            B.&&?. (if null fleetOwnerIds then B.sqlBool_ (B.not_ (B.isNothing_ rc.fleetOwnerId)) else B.sqlBool_ (rc.fleetOwnerId `B.in_` (B.val_ . Just <$> fleetOwnerIds)))
                            B.&&?. rc.verificationStatus B.==?. B.val_ Documents.VALID
                            B.&&?. maybe (B.sqlBool_ $ B.val_ True) (\approved -> rc.approved B.==?. B.val_ (Just approved)) mbApproved
                            B.&&?. driverRcAssociation.isRcActive B.==?. B.val_ True
                            B.&&?. tripTransaction.status B.==?. B.val_ tripStatus
                            B.&&?. maybe (B.sqlBool_ $ B.val_ True) (\cNum -> B.sqlBool_ $ B.like_ (B.lower_ (B.coalesce_ [rc.unencryptedCertificateNumber] (B.val_ ""))) (B.val_ ("%" <> toLower cNum <> "%"))) statusAwareVehicleNo
                            B.&&?. B.sqlBool_ (driverRcAssociation.associatedTill B.>=. B.val_ (Just now))
                            B.&&?. ( B.sqlBool_ (B.like_ (B.lower_ driver.firstName) (B.val_ ("%" <> toLower searchString <> "%")))
                                       B.||?. B.sqlBool_ (B.like_ (B.coalesce_ [driver.maskedMobileDigits] (B.val_ "")) (B.val_ ("%" <> searchString <> "%")))
                                       B.||?. maybe (B.sqlBool_ $ B.val_ True) (\hash -> driver.mobileNumberHash B.==?. B.val_ (Just hash)) mbSearchHash
                                   )
                      )
                      do
                        rc <- B.all_ (BeamCommon.vehicleRegistrationCertificate BeamCommon.atlasDB)
                        driverRcAssociation <- B.join_ (BeamCommon.driverRCAssociation BeamCommon.atlasDB) (\driverRcAssociation -> BeamVRC.id rc B.==. BeamDRA.rcId driverRcAssociation)
                        driver <- B.join_ (BeamCommon.person BeamCommon.atlasDB) (\person -> BeamPerson.id person B.==. BeamDRA.driverId driverRcAssociation)
                        tripTransaction <- B.join_ (BeamCommon.tripTransaction BeamCommon.atlasDB) (\tripTransaction -> BeamDRA.driverId driverRcAssociation B.==. BeamTripTransaction.driverId tripTransaction)
                        pure (rc, driverRcAssociation, driver, tripTransaction)
      case res of
        Right res' -> do
          let rcList = (\(rc, _, _, _) -> rc) <$> res'
          catMaybes <$> mapM fromTType' rcList
        Left _ -> pure []
    Nothing -> do
      res <-
        L.runDB dbConf $
          L.findRows $
            B.select $
              B.limit_ limitVal $
                B.offset_ offsetVal $
                  B.orderBy_ (\(rc', _, _) -> B.desc_ rc'.createdAt) $
                    B.filter_'
                      ( \(rc, driverRcAssociation, tripTransaction) ->
                          rc.merchantId B.==?. B.val_ (Just merchantId')
                            B.&&?. rc.merchantOperatingCityId B.==?. B.val_ (Just merchantOperatingCityId)
                            B.&&?. (if null fleetOwnerIds then B.sqlBool_ (B.not_ (B.isNothing_ rc.fleetOwnerId)) else B.sqlBool_ (rc.fleetOwnerId `B.in_` (B.val_ . Just <$> fleetOwnerIds)))
                            B.&&?. rc.verificationStatus B.==?. B.val_ Documents.VALID
                            B.&&?. maybe (B.sqlBool_ $ B.val_ True) (\approved -> rc.approved B.==?. B.val_ (Just approved)) mbApproved
                            B.&&?. driverRcAssociation.isRcActive B.==?. B.val_ True
                            B.&&?. tripTransaction.status B.==?. B.val_ tripStatus
                            B.&&?. B.sqlBool_ (driverRcAssociation.associatedTill B.>=. B.val_ (Just now))
                            B.&&?. maybe (B.sqlBool_ $ B.val_ True) (\cNum -> B.sqlBool_ $ B.like_ (B.lower_ (B.coalesce_ [rc.unencryptedCertificateNumber] (B.val_ ""))) (B.val_ ("%" <> toLower cNum <> "%"))) statusAwareVehicleNo
                      )
                      do
                        rc <- B.all_ (BeamCommon.vehicleRegistrationCertificate BeamCommon.atlasDB)
                        driverRcAssociation <- B.join_ (BeamCommon.driverRCAssociation BeamCommon.atlasDB) (\driverRcAssociation -> BeamVRC.id rc B.==. BeamDRA.rcId driverRcAssociation)
                        tripTransaction <- B.join_ (BeamCommon.tripTransaction BeamCommon.atlasDB) (\tripTransaction -> BeamDRA.driverId driverRcAssociation B.==. BeamTripTransaction.driverId tripTransaction)
                        pure (rc, driverRcAssociation, tripTransaction)
      case res of
        Right res' -> do
          let rcList = (\(rc, _, _) -> rc) <$> res'
          catMaybes <$> mapM fromTType' rcList
        Left _ -> pure []

findAllActiveRCForFleetMF :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => [Text] -> Id Merchant.Merchant -> Text -> Maybe Bool -> m [VehicleRegistrationCertificate]
findAllActiveRCForFleetMF fleetOwnerIds (Id merchantId') merchantOperatingCityId mbApproved = do
  now <- getCurrentTime
  dbConf <- getReplicaBeamConfig
  res <-
    L.runDB dbConf $
      L.findRows $
        B.select $
          B.orderBy_ (\(rc', _) -> B.desc_ rc'.createdAt) $
            B.filter_'
              ( \(rc, driverRcAssociation) ->
                  rc.merchantId B.==?. B.val_ (Just merchantId')
                    B.&&?. rc.merchantOperatingCityId B.==?. B.val_ (Just merchantOperatingCityId)
                    B.&&?. (if null fleetOwnerIds then B.sqlBool_ (B.not_ (B.isNothing_ rc.fleetOwnerId)) else B.sqlBool_ (rc.fleetOwnerId `B.in_` (B.val_ . Just <$> fleetOwnerIds)))
                    B.&&?. rc.verificationStatus B.==?. B.val_ Documents.VALID
                    B.&&?. maybe (B.sqlBool_ $ B.val_ True) (\approved -> rc.approved B.==?. B.val_ (Just approved)) mbApproved
                    B.&&?. driverRcAssociation.isRcActive B.==?. B.val_ True
                    B.&&?. B.sqlBool_ (driverRcAssociation.associatedTill B.>=. B.val_ (Just now))
              )
              do
                rc <- B.all_ (BeamCommon.vehicleRegistrationCertificate BeamCommon.atlasDB)
                driverRcAssociation <- B.join_ (BeamCommon.driverRCAssociation BeamCommon.atlasDB) (\driverRcAssociation -> BeamVRC.id rc B.==. BeamDRA.rcId driverRcAssociation)
                pure (rc, driverRcAssociation)
  case res of
    Right res' -> do
      let rcList = (\(rc, _) -> rc) <$> res'
      catMaybes <$> mapM fromTType' rcList
    Left _ -> pure []

findAllInactiveRCForFleetMF :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r, EncFlow m r) => [Text] -> Integer -> Integer -> Id Merchant.Merchant -> Text -> Maybe Text -> Maybe Bool -> m [VehicleRegistrationCertificate]
findAllInactiveRCForFleetMF fleetOwnerIds limitVal offsetVal merchantId merchantOperatingCityId statusAwareVehicleNo mbApproved = do
  dbConf <- getReplicaBeamConfig
  allActiveRCs <- findAllActiveRCForFleetMF fleetOwnerIds merchantId merchantOperatingCityId mbApproved
  let allActiveRCIds = map (.id.getId) allActiveRCs
  statusAwareVehicleNoHash <- mapM getDbHash statusAwareVehicleNo
  res <-
    L.runDB dbConf $
      L.findRows $
        B.select $
          B.limit_ limitVal $
            B.offset_ offsetVal $
              B.orderBy_ (\rc -> B.desc_ rc.createdAt) $
                B.filter_'
                  ( \rc ->
                      rc.merchantId B.==?. B.val_ (Just merchantId.getId)
                        B.&&?. rc.merchantOperatingCityId B.==?. B.val_ (Just merchantOperatingCityId)
                        B.&&?. (if null fleetOwnerIds then B.sqlBool_ (B.not_ (B.isNothing_ rc.fleetOwnerId)) else B.sqlBool_ (rc.fleetOwnerId `B.in_` (B.val_ . Just <$> fleetOwnerIds)))
                        B.&&?. B.sqlBool_ (B.not_ (rc.id `B.in_` (B.val_ <$> allActiveRCIds)))
                        B.&&?. maybe (B.sqlBool_ $ B.val_ True) (\approved -> rc.approved B.==?. B.val_ (Just approved)) mbApproved
                        B.&&?. ( maybe (B.sqlBool_ $ B.val_ True) (\cNum -> B.sqlBool_ $ B.like_ (B.lower_ (B.coalesce_ [rc.unencryptedCertificateNumber] (B.val_ ""))) (B.val_ ("%" <> toLower cNum <> "%"))) statusAwareVehicleNo
                                   B.||?. maybe (B.sqlBool_ $ B.val_ True) (\cNum -> rc.certificateNumberHash B.==?. B.val_ cNum) statusAwareVehicleNoHash
                               )
                  )
                  do
                    rc <- B.all_ (BeamCommon.vehicleRegistrationCertificate BeamCommon.atlasDB)
                    pure rc
  case res of
    Right res' -> do
      catMaybes <$> mapM fromTType' res'
    Left _ -> pure []

findAllActiveRCForFleetByLimitOffsetMF :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r, EncFlow m r) => [Text] -> Id Merchant.Merchant -> Text -> Integer -> Integer -> Maybe Text -> Maybe Text -> Maybe Bool -> m [VehicleRegistrationCertificate]
findAllActiveRCForFleetByLimitOffsetMF fleetOwnerIds (Id merchantId') merchantOperatingCityId limitVal offsetVal mbSearchString statusAwareVehicleNo mbApproved = do
  now <- getCurrentTime
  dbConf <- getReplicaBeamConfig
  mbSearchHash <- mapM getDbHash mbSearchString
  case mbSearchString of
    Just searchString -> do
      res <-
        L.runDB dbConf $
          L.findRows $
            B.select $
              B.limit_ limitVal $
                B.offset_ offsetVal $
                  B.orderBy_ (\(rc', _, _) -> B.desc_ rc'.createdAt) $
                    B.filter_'
                      ( \(rc, driverRcAssociation, driver) ->
                          rc.merchantId B.==?. B.val_ (Just merchantId')
                            B.&&?. rc.merchantOperatingCityId B.==?. B.val_ (Just merchantOperatingCityId)
                            B.&&?. (if null fleetOwnerIds then B.sqlBool_ (B.not_ (B.isNothing_ rc.fleetOwnerId)) else B.sqlBool_ (rc.fleetOwnerId `B.in_` (B.val_ . Just <$> fleetOwnerIds)))
                            B.&&?. rc.verificationStatus B.==?. B.val_ Documents.VALID
                            B.&&?. maybe (B.sqlBool_ $ B.val_ True) (\approved -> rc.approved B.==?. B.val_ (Just approved)) mbApproved
                            B.&&?. driverRcAssociation.isRcActive B.==?. B.val_ True
                            B.&&?. maybe (B.sqlBool_ $ B.val_ True) (\cNum -> B.sqlBool_ $ B.like_ (B.lower_ (B.coalesce_ [rc.unencryptedCertificateNumber] (B.val_ ""))) (B.val_ ("%" <> toLower cNum <> "%"))) statusAwareVehicleNo
                            B.&&?. B.sqlBool_ (driverRcAssociation.associatedTill B.>=. B.val_ (Just now))
                            B.&&?. ( B.sqlBool_ (B.like_ (B.lower_ driver.firstName) (B.val_ ("%" <> toLower searchString <> "%")))
                                       B.||?. B.sqlBool_ (B.like_ (B.coalesce_ [driver.maskedMobileDigits] (B.val_ "")) (B.val_ ("%" <> searchString <> "%")))
                                       B.||?. maybe (B.sqlBool_ $ B.val_ True) (\hash -> driver.mobileNumberHash B.==?. B.val_ (Just hash)) mbSearchHash
                                   )
                      )
                      do
                        rc <- B.all_ (BeamCommon.vehicleRegistrationCertificate BeamCommon.atlasDB)
                        driverRcAssociation <- B.join_ (BeamCommon.driverRCAssociation BeamCommon.atlasDB) (\driverRcAssociation -> BeamVRC.id rc B.==. BeamDRA.rcId driverRcAssociation)
                        driver <- B.join_ (BeamCommon.person BeamCommon.atlasDB) (\person -> BeamPerson.id person B.==. BeamDRA.driverId driverRcAssociation)
                        pure (rc, driverRcAssociation, driver)
      case res of
        Right res' -> do
          let rcList = (\(rc, _, _) -> rc) <$> res'
          catMaybes <$> mapM fromTType' rcList
        Left _ -> pure []
    Nothing -> do
      res <-
        L.runDB dbConf $
          L.findRows $
            B.select $
              B.limit_ limitVal $
                B.offset_ offsetVal $
                  B.orderBy_ (\(rc', _) -> B.desc_ rc'.createdAt) $
                    B.filter_'
                      ( \(rc, driverRcAssociation) ->
                          rc.merchantId B.==?. B.val_ (Just merchantId')
                            B.&&?. rc.merchantOperatingCityId B.==?. B.val_ (Just merchantOperatingCityId)
                            B.&&?. (if null fleetOwnerIds then B.sqlBool_ (B.not_ (B.isNothing_ rc.fleetOwnerId)) else B.sqlBool_ (rc.fleetOwnerId `B.in_` (B.val_ . Just <$> fleetOwnerIds)))
                            B.&&?. rc.verificationStatus B.==?. B.val_ Documents.VALID
                            B.&&?. maybe (B.sqlBool_ $ B.val_ True) (\approved -> rc.approved B.==?. B.val_ (Just approved)) mbApproved
                            B.&&?. driverRcAssociation.isRcActive B.==?. B.val_ True
                            B.&&?. B.sqlBool_ (driverRcAssociation.associatedTill B.>=. B.val_ (Just now))
                            B.&&?. maybe (B.sqlBool_ $ B.val_ True) (\cNum -> B.sqlBool_ $ B.like_ (B.lower_ (B.coalesce_ [rc.unencryptedCertificateNumber] (B.val_ ""))) (B.val_ ("%" <> toLower cNum <> "%"))) statusAwareVehicleNo
                      )
                      do
                        rc <- B.all_ (BeamCommon.vehicleRegistrationCertificate BeamCommon.atlasDB)
                        driverRcAssociation <- B.join_ (BeamCommon.driverRCAssociation BeamCommon.atlasDB) (\driverRcAssociation -> BeamVRC.id rc B.==. BeamDRA.rcId driverRcAssociation)
                        pure (rc, driverRcAssociation)
      case res of
        Right res' -> do
          let rcList = (\(rc, _) -> rc) <$> res'
          catMaybes <$> mapM fromTType' rcList
        Left _ -> pure []

partialFindLastVehicleRCFleetMF :: (MonadFlow m, EncFlow m r, CacheFlow m r, EsqDBFlow m r) => Text -> Id Merchant.Merchant -> Text -> [Text] -> Integer -> Integer -> Maybe Bool -> m [VehicleRegistrationCertificate]
partialFindLastVehicleRCFleetMF certNumber (Id merchantId') merchantOperatingCityId fleetOwnerIds limit offset mbApproved = do
  dbConf <- getReplicaBeamConfig
  certNumberHash <- getDbHash certNumber
  res <-
    L.runDB dbConf $
      L.findRows $
        B.select $
          B.limit_ limit $
            B.offset_ offset $
              B.orderBy_ (\rc' -> B.desc_ rc'.updatedAt) $
                B.filter_'
                  ( \rc ->
                      rc.merchantId B.==?. B.val_ (Just merchantId')
                        B.&&?. rc.merchantOperatingCityId B.==?. B.val_ (Just merchantOperatingCityId)
                        B.&&?. (if null fleetOwnerIds then B.sqlBool_ (B.not_ (B.isNothing_ rc.fleetOwnerId)) else B.sqlBool_ (rc.fleetOwnerId `B.in_` (B.val_ . Just <$> fleetOwnerIds)))
                        B.&&?. maybe (B.sqlBool_ $ B.val_ True) (\approved -> rc.approved B.==?. B.val_ (Just approved)) mbApproved
                        B.&&?. ( B.sqlBool_ (B.like_ (B.lower_ (B.coalesce_ [rc.unencryptedCertificateNumber] (B.val_ ""))) (B.val_ ("%" <> toLower certNumber <> "%")))
                                   B.||?. (rc.certificateNumberHash B.==?. B.val_ certNumberHash)
                               )
                  )
                  $ B.all_ (BeamCommon.vehicleRegistrationCertificate BeamCommon.atlasDB)
  case res of
    Right res' -> do
      catMaybes <$> mapM fromTType' res'
    Left _ -> pure []

deleteByFleetOwnerId :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Text -> m ()
deleteByFleetOwnerId fleetOwnerId = deleteWithKV [Se.Is BeamVRC.fleetOwnerId (Se.Eq $ Just fleetOwnerId)]

deleteById :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id VehicleRegistrationCertificate -> m ()
deleteById rcId = deleteWithKV [Se.Is BeamVRC.id (Se.Eq $ getId rcId)]

-- | Update documentImageId, verificationStatus, and rejectReason keyed on the
-- RC's own id. Used in the reject path when the row's documentImageId is stale
-- (re-upload case) so the image pointer is re-pointed atomically.
updateDocImageAndStatusById ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Id VehicleRegistrationCertificate ->
  Id Image ->
  Documents.VerificationStatus ->
  Text ->
  m ()
updateDocImageAndStatusById (Id rcId) (Id newImageId) status rejectReason = do
  _now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamVRC.documentImageId newImageId,
      Se.Set BeamVRC.verificationStatus status,
      Se.Set BeamVRC.rejectReason (Just rejectReason),
      Se.Set BeamVRC.updatedAt _now
    ]
    [Se.Is BeamVRC.id $ Se.Eq rcId]

-- | Point the RC at it's other approved versionImages(these images are already VALID) when current is rejected and sets the row VALID.
updateDocImagesAndMarkValidById ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Id VehicleRegistrationCertificate ->
  Id Image ->
  Maybe (Id Image) ->
  m ()
updateDocImagesAndMarkValidById (Id rcId) (Id imageId) mbImageId2 = do
  _now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamVRC.documentImageId imageId,
      Se.Set BeamVRC.documentImageId2 (getId <$> mbImageId2),
      Se.Set BeamVRC.verificationStatus Documents.VALID,
      Se.Set BeamVRC.rejectReason Nothing,
      Se.Set BeamVRC.updatedAt _now
    ]
    [Se.Is BeamVRC.id $ Se.Eq rcId]

findAllByFleetOwnerIdAndSearchString :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Maybe Int -> Maybe Int -> Maybe Text -> Maybe Text -> Maybe DbHash -> m [VehicleRegistrationCertificate]
findAllByFleetOwnerIdAndSearchString mbLimit mbOffset fleetOwnerId mbSearchString mbSearchStringHash = do
  dbConf <- getReplicaBeamConfig
  let limitVal = fromIntegral $ fromMaybe 10 mbLimit
      offsetVal = fromIntegral $ fromMaybe 0 mbOffset
  res <-
    L.runDB dbConf $
      L.findRows $
        B.select $
          B.limit_ limitVal $
            B.offset_ offsetVal $
              B.orderBy_ (\rc' -> B.desc_ rc'.updatedAt) $
                B.filter_'
                  ( \rc ->
                      rc.fleetOwnerId B.==?. B.val_ fleetOwnerId
                        B.&&?. ( maybe
                                   (B.sqlBool_ $ B.val_ True)
                                   (\cNum -> B.sqlBool_ (B.like_ (B.lower_ (B.coalesce_ [rc.unencryptedCertificateNumber] (B.val_ ""))) (B.val_ ("%" <> toLower cNum <> "%"))))
                                   mbSearchString
                                   B.||?. maybe
                                     (B.sqlBool_ $ B.val_ False)
                                     (\searchStrDBHash -> rc.certificateNumberHash B.==?. B.val_ searchStrDBHash)
                                     mbSearchStringHash
                               )
                  )
                  $ B.all_ (BeamCommon.vehicleRegistrationCertificate BeamCommon.atlasDB)
  case res of
    Right res' -> catMaybes <$> mapM fromTType' res'
    Left _ -> pure []

findVehicleInfoByRcIdOrVehicleNo :: (MonadFlow m, EncFlow m r, EsqDBFlow m r, CacheFlow m r) => Maybe Text -> Maybe Text -> m (Maybe VehicleRegistrationCertificate)
findVehicleInfoByRcIdOrVehicleNo mbRcId mbVehicleNo = do
  mbVehicleNoHash <- mapM getDbHash mbVehicleNo
  let searchPreds =
        catMaybes
          [ (\rId -> Se.Is BeamVRC.id $ Se.Eq rId) <$> mbRcId,
            (\vNoHash -> Se.Is BeamVRC.certificateNumberHash $ Se.Eq vNoHash) <$> mbVehicleNoHash
          ]
  case searchPreds of
    [] -> pure Nothing
    [p] -> findOneWithKV [p]
    ps -> findOneWithKV [Se.Or ps]
