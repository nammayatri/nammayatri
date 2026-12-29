{-# OPTIONS_GHC -Wno-orphans #-}

module Lib.Yudhishthira.Storage.Queries.UserDataExtra where

import Data.List.Extra (chunksOf)
import qualified Database.Beam as B
import qualified EulerHS.Language as L
import Kernel.Beam.Functions
import Kernel.Prelude
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Utils.Common (throwError)
import qualified Lib.Yudhishthira.Storage.Beam.BeamFlow as BeamFlow
import qualified Lib.Yudhishthira.Storage.Beam.UserData as Beam
import Lib.Yudhishthira.Storage.Queries.OrphanInstances.UserData ()
import qualified Lib.Yudhishthira.Types
import qualified Lib.Yudhishthira.Types.UserData
import qualified Sequelize as Se

-- Extra code goes here --

-- Saves all rows or none, with one INSERT per 1000 rows instead of one per row.
-- Goes straight to Postgres also where user_data is in KV (rider-app). Reads still find the rows, because KV falls back
-- to Postgres, and deleteByEventIdAndBatchNumber sees all of them, because none is waiting in Redis for the drainer.
-- Unlike createWithKV, this does not send the rows to Kafka.
createManyInBulk :: (BeamFlow.BeamFlow m r) => [Lib.Yudhishthira.Types.UserData.UserData] -> m ()
createManyInBulk userDataList = do
  dbConf <- getMasterBeamConfig
  -- Postgres allows 65535 values in one statement, and a row has 8
  result <- L.runTransaction dbConf $
    forM_ (chunksOf 1000 userDataList) $ \rows ->
      L.insertRows $ B.insert Se.modelTableEntity (B.insertValues (toTType' <$> rows :: [Beam.UserData]))
  case result of
    Left err -> throwError $ InternalError $ "Could not save user data: " <> show err
    Right () -> pure ()

deleteUserDataWithEventId :: (BeamFlow.BeamFlow m r) => Id Lib.Yudhishthira.Types.Event -> m ()
deleteUserDataWithEventId eventId = deleteWithKV [Se.And [Se.Is Beam.eventId $ Se.Eq (Kernel.Types.Id.getId eventId)]]

deleteByEventIdAndBatchNumber :: (BeamFlow.BeamFlow m r) => Id Lib.Yudhishthira.Types.Event -> Int -> m ()
deleteByEventIdAndBatchNumber eventId batchNumber =
  deleteWithKV
    [ Se.And
        [ Se.Is Beam.eventId $ Se.Eq (Kernel.Types.Id.getId eventId),
          Se.Is Beam.batchNumber $ Se.Eq batchNumber
        ]
    ]

findAllByEventIdWithLimitOffset :: (BeamFlow.BeamFlow m r) => Id Lib.Yudhishthira.Types.Event -> Maybe Int -> Maybe Int -> m ([Lib.Yudhishthira.Types.UserData.UserData])
findAllByEventIdWithLimitOffset eventId limit offset = do
  findAllWithOptionsKV
    [Se.And [Se.Is Beam.eventId $ Se.Eq (Kernel.Types.Id.getId eventId)]]
    (Se.Asc Beam.userId)
    limit
    offset

findAllByUserIdsAndEventId :: (BeamFlow.BeamFlow m r) => [Id Lib.Yudhishthira.Types.User] -> Id Lib.Yudhishthira.Types.Event -> m [Lib.Yudhishthira.Types.UserData.UserData]
findAllByUserIdsAndEventId userIds eventId =
  findAllWithKV
    [ Se.And
        [ Se.Is Beam.userId $ Se.In (Kernel.Types.Id.getId <$> userIds),
          Se.Is Beam.eventId $ Se.Eq (Kernel.Types.Id.getId eventId)
        ]
    ]
