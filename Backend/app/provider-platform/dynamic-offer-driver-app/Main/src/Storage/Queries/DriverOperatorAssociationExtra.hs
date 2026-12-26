module Storage.Queries.DriverOperatorAssociationExtra where

import Data.Text (toLower)
import qualified Database.Beam as B
import Database.Beam.Postgres (Postgres)
import qualified Domain.Types.Common as DC
import Domain.Types.DriverOperatorAssociation
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Person as DP
import qualified Domain.Types.VehicleCategory as DVeh
import Domain.Utils (defaultAssociationEnd)
import qualified EulerHS.Language as L
import Kernel.Beam.Functions
import Kernel.External.Encryption (getDbHash)
import Kernel.Prelude
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified Sequelize as Se
import qualified Storage.Beam.Common as BeamCommon
import qualified Storage.Beam.DriverInformation as BeamDI
import qualified Storage.Beam.DriverOperatorAssociation as BeamDOA
import qualified Storage.Beam.FleetDriverAssociation as BeamFDA
import qualified Storage.Beam.Person as BeamP
import Storage.Queries.OrphanInstances.DriverInformation ()
import Storage.Queries.OrphanInstances.DriverOperatorAssociation ()
import Storage.Queries.OrphanInstances.Person ()

findAllByOperatorIdWithLimitOffsetSearch ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r, EncFlow m r) =>
  Kernel.Prelude.Text ->
  Kernel.Prelude.Maybe Kernel.Prelude.Bool ->
  Kernel.Prelude.Maybe Kernel.Prelude.Int ->
  Kernel.Prelude.Maybe Kernel.Prelude.Int ->
  Kernel.Prelude.Maybe Kernel.Prelude.Text ->
  Maybe (Id DP.Person) ->
  Maybe DC.DriverMode ->
  m [(Domain.Types.DriverOperatorAssociation.DriverOperatorAssociation, DP.Person, Maybe DC.DriverMode)]
findAllByOperatorIdWithLimitOffsetSearch operatorId mbIsActive mbLimit mbOffset mbSearchString mbDriverId mbMode =
  do
    dbConf <- getReplicaBeamConfig
    now <- getCurrentTime
    encryptedMobileNumberHash <- mapM getDbHash mbSearchString
    let limit = min 10 $ fromMaybe 5 mbLimit
        offset = fromMaybe 0 mbOffset
    res <-
      L.runDB dbConf $
        L.findRows $
          B.select $
            B.limit_ (fromIntegral limit) $
              B.offset_ (fromIntegral offset) $
                B.orderBy_ (\(doa', _, _) -> B.desc_ doa'.associatedOn) $
                  B.filter_'
                    ( \(doa, person, di) ->
                        doa.operatorId B.==?. B.val_ operatorId
                          B.&&?. maybe (B.sqlBool_ $ B.val_ True) (\driverId -> person.id B.==?. B.val_ driverId.getId) mbDriverId
                          B.&&?. maybe (B.sqlBool_ $ B.val_ True) (\isActive -> doa.isActive B.==?. B.val_ isActive) mbIsActive
                          B.&&?. B.sqlBool_ (doa.associatedTill B.>=. B.val_ (Just now))
                          B.&&?. B.sqlBool_ (doa.isActive B.||. B.not_ (pendingInviteSuperseded doa.driverId doa.id (B.coalesce_ [doa.associatedOn] doa.createdAt)))
                          B.&&?. maybe (B.sqlBool_ $ B.val_ True) (\mode -> di.mode B.==?. B.val_ (Just mode)) mbMode
                          B.&&?. ( case mbSearchString of
                                     Nothing -> B.sqlBool_ $ B.val_ True
                                     Just searchString ->
                                       B.sqlBool_
                                         (B.lower_ person.firstName `B.like_` B.lower_ (B.val_ ("%" <> toLower searchString <> "%")))
                                         B.||?. ( B.sqlBool_
                                                    (B.lower_ (B.coalesce_ [person.lastName] (B.val_ "")) `B.like_` B.lower_ (B.val_ ("%" <> toLower searchString <> "%")))
                                                )
                                         B.||?. B.sqlBool_
                                           (B.like_ (B.coalesce_ [person.maskedMobileDigits] (B.val_ "")) (B.val_ ("%" <> searchString <> "%")))
                                         B.||?. maybe
                                           (B.sqlBool_ $ B.val_ False)
                                           (\mobileNumberSearchStringDB -> person.mobileNumberHash B.==?. B.val_ (Just mobileNumberSearchStringDB))
                                           encryptedMobileNumberHash
                                 )
                    )
                    do
                      doa <- B.all_ (BeamCommon.driverOperatorAssociation BeamCommon.atlasDB)
                      person <- B.join_ (BeamCommon.person BeamCommon.atlasDB) (\person -> BeamDOA.driverId doa B.==. BeamP.id person)
                      di <- B.join_ (BeamCommon.driverInformation BeamCommon.atlasDB) (\di -> BeamDI.driverId di B.==. BeamP.id person)
                      pure (doa, person, di)
    case res of
      Right doaList ->
        catMaybes <$> mapM (\(d, p, di) -> fmap (\(doa, person) -> (doa, person, BeamDI.mode di)) <$> (liftA2 (,) <$> fromTType' d <*> fromTType' p)) doaList
      Left _ -> pure []

pendingInviteSuperseded ::
  B.QGenExpr B.QValueContext Postgres s Text ->
  B.QGenExpr B.QValueContext Postgres s Text ->
  B.QGenExpr B.QValueContext Postgres s UTCTime ->
  B.QGenExpr B.QValueContext Postgres s Bool
pendingInviteSuperseded driverId inviteId invitedAt =
  B.exists_
    ( B.filter_
        ( \fda ->
            BeamFDA.driverId fda B.==. driverId
              B.&&. BeamFDA.id fda B./=. inviteId
              B.&&. BeamFDA.isActive fda B.==. B.val_ True
              B.&&. B.coalesce_ [BeamFDA.associatedOn fda] (BeamFDA.createdAt fda) B.>. invitedAt
        )
        (B.all_ (BeamCommon.fleetDriverAssociation BeamCommon.atlasDB))
    )
    B.||. B.exists_
      ( B.filter_
          ( \doa ->
              BeamDOA.driverId doa B.==. driverId
                B.&&. BeamDOA.id doa B./=. inviteId
                B.&&. BeamDOA.isActive doa B.==. B.val_ True
                B.&&. B.coalesce_ [BeamDOA.associatedOn doa] (BeamDOA.createdAt doa) B.>. invitedAt
          )
          (B.all_ (BeamCommon.driverOperatorAssociation BeamCommon.atlasDB))
      )

createDriverOperatorAssociationIfNotExists ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r) =>
  DMOC.MerchantOperatingCity ->
  Id DP.Person ->
  Id DP.Person ->
  DVeh.VehicleCategory ->
  Bool ->
  m ()
createDriverOperatorAssociationIfNotExists moc driverId operatorId onboardingVehicleCategory isActive = do
  now <- getCurrentTime

  mbDriverOperatorAssociation <- findByDriverIdAndOperatorId driverId operatorId isActive
  case mbDriverOperatorAssociation of
    Just driverOperatorAssociation ->
      when (isNothing driverOperatorAssociation.onboardingVehicleCategory) $ do
        updateWithKV
          [ Se.Set BeamDOA.onboardingVehicleCategory (Just onboardingVehicleCategory),
            Se.Set BeamDOA.updatedAt now
          ]
          [Se.And [Se.Is BeamDOA.id $ Se.Eq driverOperatorAssociation.id.getId]]
    Nothing -> do
      id <- generateGUID
      createWithKV $
        DriverOperatorAssociation
          { associatedTill = defaultAssociationEnd,
            driverId = driverId,
            operatorId = operatorId.getId,
            associatedOn = Just now,
            onboardingVehicleCategory = Just onboardingVehicleCategory,
            createdAt = now,
            updatedAt = now,
            merchantId = Just moc.merchantId,
            merchantOperatingCityId = Just moc.id,
            ..
          }

existsByDriverId ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Id DP.Person ->
  Bool ->
  m Bool
existsByDriverId driverId isActive = do
  now <- getCurrentTime
  oneExists
    [ Se.And
        [ Se.Is BeamDOA.driverId $ Se.Eq (driverId.getId),
          Se.Is BeamDOA.isActive $ Se.Eq isActive,
          Se.Is BeamDOA.associatedTill (Se.GreaterThan $ Just now)
        ]
    ]

findByDriverId ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Id DP.Person ->
  Bool ->
  m (Maybe DriverOperatorAssociation)
findByDriverId driverId isActive = do
  now <- getCurrentTime
  listToMaybe
    <$> findAllWithOptionsKV
      [ Se.And
          [ Se.Is BeamDOA.driverId $ Se.Eq (driverId.getId),
            Se.Is BeamDOA.isActive $ Se.Eq isActive,
            Se.Is BeamDOA.associatedTill (Se.GreaterThan $ Just now)
          ]
      ]
      (Se.Desc BeamDOA.createdAt)
      (Just 1)
      Nothing

findAllByDriverIds ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  [Id DP.Person] ->
  m [DriverOperatorAssociation]
findAllByDriverIds driverIds = do
  now <- getCurrentTime
  findAllWithKV [Se.And [Se.Is BeamDOA.driverId $ Se.In (getId <$> driverIds), Se.Is BeamDOA.isActive $ Se.Eq True, Se.Is BeamDOA.associatedTill (Se.GreaterThan $ Just now)]]

findAllByDriverId ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Id DP.Person ->
  Bool ->
  m [DriverOperatorAssociation]
findAllByDriverId driverId isActive = do
  now <- getCurrentTime
  findAllWithOptionsKV
    [ Se.And
        [ Se.Is BeamDOA.driverId $ Se.Eq (driverId.getId),
          Se.Is BeamDOA.isActive $ Se.Eq isActive,
          Se.Is BeamDOA.associatedTill (Se.GreaterThan $ Just now)
        ]
    ]
    (Se.Desc BeamDOA.createdAt)
    Nothing
    Nothing

getActiveDriverIdsByOperatorId ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r) =>
  Text ->
  m [Id DP.Person]
getActiveDriverIdsByOperatorId operatorId = do
  now <- getCurrentTime
  associations <-
    findAllWithKV
      [ Se.And
          [ Se.Is BeamDOA.operatorId $ Se.Eq operatorId,
            Se.Is BeamDOA.isActive $ Se.Eq True,
            Se.Is BeamDOA.associatedTill (Se.GreaterThan $ Just now)
          ]
      ]
  pure $ map (.driverId) associations

findActiveDriverLinksByOperatorIds ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r) =>
  [Text] ->
  m [(Text, Id DP.Person)]
findActiveDriverLinksByOperatorIds operatorIds = do
  now <- getCurrentTime
  if null operatorIds
    then pure []
    else do
      associations <-
        findAllWithKV
          [ Se.And
              [ Se.Is BeamDOA.operatorId $ Se.In operatorIds,
                Se.Is BeamDOA.isActive $ Se.Eq True,
                Se.Is BeamDOA.associatedTill (Se.GreaterThan $ Just now)
              ]
          ]
      pure $ map (\assoc -> (assoc.operatorId, assoc.driverId)) associations

endOperatorDriverAssociation :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Text -> Id DP.Person -> m ()
endOperatorDriverAssociation operatorId (Id driverId) = do
  now <- getCurrentTime
  updateWithKV
    [Se.Set BeamDOA.associatedTill $ Just now, Se.Set BeamDOA.isActive False]
    [ Se.And
        [ Se.Is BeamDOA.operatorId (Se.Eq operatorId),
          Se.Is BeamDOA.associatedTill (Se.GreaterThan $ Just now),
          Se.Is BeamDOA.driverId (Se.Eq driverId)
        ]
    ]

existsByDriverIdAndOperatorId ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Id DP.Person ->
  Id DP.Person ->
  Bool ->
  m Bool
existsByDriverIdAndOperatorId driverId operatorId isActive = do
  now <- getCurrentTime
  oneExists
    [ Se.And
        [ Se.Is BeamDOA.driverId $ Se.Eq (driverId.getId),
          Se.Is BeamDOA.operatorId $ Se.Eq operatorId.getId,
          Se.Is BeamDOA.isActive $ Se.Eq isActive,
          Se.Is BeamDOA.associatedTill (Se.GreaterThan $ Just now)
        ]
    ]

findByDriverIdAndOperatorId ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Id DP.Person ->
  Id DP.Person ->
  Bool ->
  m (Maybe DriverOperatorAssociation)
findByDriverIdAndOperatorId driverId operatorId isActive = do
  now <- getCurrentTime
  listToMaybe
    <$> findAllWithOptionsKV
      [ Se.And
          [ Se.Is BeamDOA.driverId $ Se.Eq (driverId.getId),
            Se.Is BeamDOA.operatorId $ Se.Eq operatorId.getId,
            Se.Is BeamDOA.isActive $ Se.Eq isActive,
            Se.Is BeamDOA.associatedTill (Se.GreaterThan $ Just now)
          ]
      ]
      (Se.Desc BeamDOA.createdAt)
      (Just 1)
      Nothing

deleteByDriverId ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Id DP.Person ->
  m ()
deleteByDriverId driverId = do
  deleteWithKV [Se.And [Se.Is BeamDOA.driverId $ Se.Eq (driverId.getId)]]

existsActiveByOperatorId ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Id DP.Person ->
  m Bool
existsActiveByOperatorId operatorId = do
  now <- getCurrentTime
  oneExists
    [ Se.And
        [ Se.Is BeamDOA.operatorId $ Se.Eq operatorId.getId,
          Se.Is BeamDOA.isActive $ Se.Eq True,
          Se.Is BeamDOA.associatedTill (Se.GreaterThan $ Just now)
        ]
    ]

deleteByOperatorId :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Id DP.Person -> m ()
deleteByOperatorId operatorId = do
  deleteWithKV [Se.Is BeamDOA.operatorId $ Se.Eq (getId operatorId)]

-- Mark the association ended (isActive=false, associatedTill=now). This UPDATE
-- streams to ClickHouse (drainer -> Kafka) as the terminal history event; the
-- caller then hard-deletes the row to keep the live table small. Hard deletes
-- are NOT pushed to Kafka, so the end must be emitted as an update.
endById :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id DriverOperatorAssociation -> m ()
endById rowId = do
  now <- getCurrentTime
  updateWithKV
    [Se.Set BeamDOA.isActive False, Se.Set BeamDOA.associatedTill (Just now), Se.Set BeamDOA.updatedAt now]
    [Se.Is BeamDOA.id $ Se.Eq rowId.getId]

-- Activate a pending association in place. Only the activation fields are written; the vehicle
-- category is overwritten only when one is given, otherwise the row keeps its own.
activateById :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id DriverOperatorAssociation -> Maybe DVeh.VehicleCategory -> m ()
activateById rowId mbOnboardingVehicleCategory = do
  now <- getCurrentTime
  updateWithKV
    ( [Se.Set BeamDOA.isActive True, Se.Set BeamDOA.associatedOn (Just now), Se.Set BeamDOA.updatedAt now]
        <> maybe [] (\category -> [Se.Set BeamDOA.onboardingVehicleCategory (Just category)]) mbOnboardingVehicleCategory
    )
    [Se.Is BeamDOA.id $ Se.Eq rowId.getId]
