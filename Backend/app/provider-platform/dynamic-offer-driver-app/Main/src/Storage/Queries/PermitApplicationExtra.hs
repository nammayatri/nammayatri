{-# OPTIONS_GHC -Wno-orphans #-}

module Storage.Queries.PermitApplicationExtra where

import Data.Time (Day, UTCTime (..), addUTCTime)
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.PermitApplication as Domain
import Kernel.Beam.Functions
import Kernel.External.Encryption
import Kernel.Prelude
import Kernel.Types.Id
import Kernel.Utils.Common (CacheFlow, EsqDBFlow, MonadFlow)
import qualified Sequelize as Se
import SharedLogic.Permit.Types (PermitType)
import qualified Storage.Beam.PermitApplication as Beam
import Storage.Queries.OrphanInstances.PermitApplication ()

findByQrTokenHash :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => DbHash -> m (Maybe Domain.PermitApplication)
findByQrTokenHash tokenHash = findOneWithKV [Se.Is Beam.qrTokenHash $ Se.Eq (Just tokenHash)]

-- | One page of the review queue for a city, earliest permit date first.
findAllForReview ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r) =>
  Id DMOC.MerchantOperatingCity ->
  PermitType ->
  [Domain.PermitStatus] ->
  Maybe Day ->
  Int ->
  Int ->
  m [Domain.PermitApplication]
findAllForReview city permitType statuses mbDate limit offset =
  findAllWithOptionsKV
    [ Se.And $
        [ Se.Is Beam.merchantOperatingCityId $ Se.Eq city.getId,
          Se.Is Beam.permitType $ Se.Eq permitType,
          Se.Is Beam.status $ Se.In statuses
        ]
          <> [Se.Is Beam.permitDate $ Se.Eq date | Just date <- [mbDate]]
    ]
    (Se.Asc Beam.permitDate)
    (Just limit)
    (Just offset)

-- | Submitted or approved applications of the merchant, in any city, that share a
-- conflict value and whose days overlap 'firstDay' to 'lastDay'. Another trip overlaps
-- when it starts on or before 'lastDay' and returns on or after 'firstDay' in IST.
findActiveClashes ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r) =>
  Id DM.Merchant ->
  PermitType ->
  Day ->
  Day ->
  Maybe Text ->
  Maybe Text ->
  m [Domain.PermitApplication]
findActiveClashes merchant permitType firstDay lastDay mbPrimary mbSecondary = do
  let conflicts =
        [Se.Is Beam.primaryConflictHash $ Se.Eq (Just primary) | Just primary <- [mbPrimary]]
          <> [Se.Is Beam.secondaryConflictHash $ Se.Eq (Just secondary) | Just secondary <- [mbSecondary]]
      -- Midnight IST at the start of 'firstDay'.
      firstDayStart = addUTCTime (-19800) (UTCTime firstDay 0)
  if null conflicts
    then pure []
    else
      findAllWithKV
        [ Se.And
            [ Se.Is Beam.merchantId $ Se.Eq merchant.getId,
              Se.Is Beam.permitType $ Se.Eq permitType,
              Se.Is Beam.permitDate $ Se.LessThanOrEq lastDay,
              Se.Is Beam.validTill $ Se.GreaterThanOrEq firstDayStart,
              Se.Is Beam.status $ Se.In [Domain.SUBMITTED, Domain.AWAITING_DC, Domain.APPROVED],
              Se.Or conflicts
            ]
        ]
