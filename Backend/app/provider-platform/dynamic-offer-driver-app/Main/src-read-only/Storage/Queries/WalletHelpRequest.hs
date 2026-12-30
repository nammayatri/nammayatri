{-# OPTIONS_GHC -Wno-dodgy-exports #-}
{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Storage.Queries.WalletHelpRequest where

import qualified Domain.Types.Person
import qualified Domain.Types.WalletHelpRequest
import Kernel.Beam.Functions
import Kernel.External.Encryption
import Kernel.Prelude
import qualified Kernel.Prelude
import Kernel.Types.Error
import qualified Kernel.Types.Id
import Kernel.Utils.Common (CacheFlow, EsqDBFlow, MonadFlow, fromMaybeM, getCurrentTime)
import qualified Sequelize as Se
import qualified Storage.Beam.WalletHelpRequest as Beam

create :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Domain.Types.WalletHelpRequest.WalletHelpRequest -> m ()
create = createWithKV

createMany :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => [Domain.Types.WalletHelpRequest.WalletHelpRequest] -> m ()
createMany = traverse_ create

findAllByDriverId :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Types.Id.Id Domain.Types.Person.Person -> m [Domain.Types.WalletHelpRequest.WalletHelpRequest]
findAllByDriverId driverId = do findAllWithKV [Se.Is Beam.driverId $ Se.Eq (Kernel.Types.Id.getId driverId)]

findAllByDriverIdAndLineRef ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Kernel.Types.Id.Id Domain.Types.Person.Person ->
  Kernel.Prelude.Text ->
  m [Domain.Types.WalletHelpRequest.WalletHelpRequest]
findAllByDriverIdAndLineRef driverId lineRef = do findAllWithKV [Se.And [Se.Is Beam.driverId $ Se.Eq (Kernel.Types.Id.getId driverId), Se.Is Beam.lineRef $ Se.Eq lineRef]]

findByPrimaryKey :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Types.Id.Id Domain.Types.WalletHelpRequest.WalletHelpRequest -> m (Maybe Domain.Types.WalletHelpRequest.WalletHelpRequest)
findByPrimaryKey id = do findOneWithKV [Se.And [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]]

updateByPrimaryKey :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Domain.Types.WalletHelpRequest.WalletHelpRequest -> m ()
updateByPrimaryKey (Domain.Types.WalletHelpRequest.WalletHelpRequest {..}) = do
  _now <- getCurrentTime
  updateWithKV
    [ Se.Set Beam.driverId (Kernel.Types.Id.getId driverId),
      Se.Set Beam.issueReportId issueReportId,
      Se.Set Beam.issueShortId issueShortId,
      Se.Set Beam.lineRef lineRef,
      Se.Set Beam.merchantId (Kernel.Types.Id.getId merchantId),
      Se.Set Beam.merchantOperatingCityId (Kernel.Types.Id.getId merchantOperatingCityId),
      Se.Set Beam.note note,
      Se.Set Beam.problem problem,
      Se.Set Beam.question question,
      Se.Set Beam.replyChannel replyChannel,
      Se.Set Beam.updatedAt _now
    ]
    [Se.And [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]]

instance FromTType' Beam.WalletHelpRequest Domain.Types.WalletHelpRequest.WalletHelpRequest where
  fromTType' (Beam.WalletHelpRequestT {..}) = do
    pure $
      Just
        Domain.Types.WalletHelpRequest.WalletHelpRequest
          { driverId = Kernel.Types.Id.Id driverId,
            id = Kernel.Types.Id.Id id,
            issueReportId = issueReportId,
            issueShortId = issueShortId,
            lineRef = lineRef,
            merchantId = Kernel.Types.Id.Id merchantId,
            merchantOperatingCityId = Kernel.Types.Id.Id merchantOperatingCityId,
            note = note,
            problem = problem,
            question = question,
            replyChannel = replyChannel,
            createdAt = createdAt,
            updatedAt = updatedAt
          }

instance ToTType' Beam.WalletHelpRequest Domain.Types.WalletHelpRequest.WalletHelpRequest where
  toTType' (Domain.Types.WalletHelpRequest.WalletHelpRequest {..}) = do
    Beam.WalletHelpRequestT
      { Beam.driverId = Kernel.Types.Id.getId driverId,
        Beam.id = Kernel.Types.Id.getId id,
        Beam.issueReportId = issueReportId,
        Beam.issueShortId = issueShortId,
        Beam.lineRef = lineRef,
        Beam.merchantId = Kernel.Types.Id.getId merchantId,
        Beam.merchantOperatingCityId = Kernel.Types.Id.getId merchantOperatingCityId,
        Beam.note = note,
        Beam.problem = problem,
        Beam.question = question,
        Beam.replyChannel = replyChannel,
        Beam.createdAt = createdAt,
        Beam.updatedAt = updatedAt
      }
