{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Domain.Action.Dashboard.Management.EntityInfo
  ( getEntityInfoList,
    postEntityInfoUpdate,
  )
where

import qualified API.Types.ProviderPlatform.Management.EntityInfo as Common
import qualified Data.List as DL
import qualified Data.Text as Text
import qualified Domain.Types.DocumentReminderHistory as DRH
import qualified Domain.Types.EntityInfo as DEI
import qualified Domain.Types.Merchant
import qualified Domain.Types.MerchantOperatingCity
import qualified Domain.Types.Person as DP
import qualified Domain.Types.VehicleRegistrationCertificate as DVRC
import qualified Environment
import EulerHS.Prelude hiding (id)
import qualified Kernel.Storage.Hedis as Redis
import qualified Kernel.Types.APISuccess
import qualified Kernel.Types.Beckn.Context
import Kernel.Types.Error (PersonError (PersonDoesNotExist))
import qualified Kernel.Types.Id as ID
import Kernel.Utils.Common
import SharedLogic.MediaFileDocument (finalizeInspectionMedia)
import SharedLogic.Merchant (findMerchantByShortId)
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import Storage.Queries.EntityInfo (create, updateByPrimaryKey)
import qualified Storage.Queries.EntityInfoExtra as QEI
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.VehicleRegistrationCertificate as QVRC
import Tools.Error (DriverOnboardingError (RCDoesNotExist), GenericError (InvalidRequest))

-- Conversion functions between API EntityType and Domain EntityType
convertApiEntityTypeToDomain :: Common.EntityType -> DRH.EntityType
convertApiEntityTypeToDomain Common.DRIVER = DRH.DRIVER
convertApiEntityTypeToDomain Common.RC = DRH.RC

convertDomainEntityTypeToApi :: DRH.EntityType -> Common.EntityType
convertDomainEntityTypeToApi DRH.DRIVER = Common.DRIVER
convertDomainEntityTypeToApi DRH.RC = Common.RC

-- | Ensure that target entity (driver or RC) exists and has correct type.
validateEntityExists ::
  DRH.EntityType ->
  Text ->
  Environment.Flow ()
validateEntityExists DRH.DRIVER entityId = do
  person <- QPerson.findById (ID.Id @DP.Person entityId) >>= fromMaybeM (PersonDoesNotExist entityId)
  unless (person.role == DP.DRIVER) $
    throwError (InvalidRequest "Person should be a driver")
validateEntityExists DRH.RC entityId = do
  void $ QVRC.findById (ID.Id @DVRC.VehicleRegistrationCertificate entityId) >>= fromMaybeM (RCDoesNotExist entityId)

-- | Like 'validateEntityExists', but for writes: the entity must belong to
-- the request merchant/operating city before the caller may mutate its
-- answers or hold the shared EntityInfoUpdate lock for it. entity_info has
-- one row per (entityId, entityType, questionId), shared across
-- merchants/cities, so an unscoped write could occupy another scope's
-- question keys or re-attribute its rows. Legacy RCs with merchant/city
-- unset (Nothing) keep working, matching VehicleInfo update; a driver's
-- merchant/city are always set, so they must match exactly.
validateEntityOwnership ::
  ID.Id Domain.Types.Merchant.Merchant ->
  ID.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity ->
  DRH.EntityType ->
  Text ->
  Environment.Flow Bool
validateEntityOwnership merchantId merchantOpCityId DRH.DRIVER entityId = do
  person <- QPerson.findById (ID.Id @DP.Person entityId) >>= fromMaybeM (PersonDoesNotExist entityId)
  unless (person.role == DP.DRIVER) $
    throwError (InvalidRequest "Person should be a driver")
  unless (person.merchantId == merchantId) $
    throwError (InvalidRequest "Driver does not belong to this merchant")
  unless (person.merchantOperatingCityId == merchantOpCityId) $
    throwError (InvalidRequest "Driver does not belong to this operating city")
  -- Person city is authoritative: rows stamped with a previous city are a
  -- supported city-change handoff, not another city's live records.
  pure True
validateEntityOwnership merchantId merchantOpCityId DRH.RC entityId = do
  rc <- QVRC.findById (ID.Id @DVRC.VehicleRegistrationCertificate entityId) >>= fromMaybeM (RCDoesNotExist entityId)
  whenJust rc.merchantId $ \rcMerchantId ->
    unless (rcMerchantId == merchantId) $
      throwError (InvalidRequest "Vehicle does not belong to this merchant")
  whenJust rc.merchantOperatingCityId $ \rcOpCityId ->
    unless (rcOpCityId == merchantOpCityId) $
      throwError (InvalidRequest "Vehicle does not belong to this operating city")
  -- Authoritative only when merchant and city are both known (and matched
  -- above); legacy RCs keep the strict existing-row city check.
  pure (isJust rc.merchantId && isJust rc.merchantOperatingCityId)

getEntityInfoList ::
  ID.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Text ->
  Text ->
  Environment.Flow Common.EntityExtraInformation
getEntityInfoList merchantShortId opCity entityTypeText entityId = do
  domainEntityType <- readMaybe (Text.unpack entityTypeText) & fromMaybeM (InvalidRequest $ "Invalid entityType: " <> entityTypeText)
  let apiEntityType = convertDomainEntityTypeToApi domainEntityType
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)

  -- Ensure entity exists before returning its extra info
  validateEntityExists domainEntityType entityId

  entityInfo <- map convertEntityInfoToEntityInfoAPIEntity <$> QEI.findAllByEntityIdTypeAndOpCity entityId domainEntityType merchant.id merchantOpCityId
  pure $ Common.EntityExtraInformation {entityType = apiEntityType, entityId = entityId, entityInfo = entityInfo}
  where
    convertEntityInfoToEntityInfoAPIEntity DEI.EntityInfo {questionId, question, answer, mediaFileId} =
      Common.EntityInfoAPIEntity
        { questionId = questionId,
          question = question,
          answer = answer,
          mediaFileId = mediaFileId
        }

postEntityInfoUpdate ::
  ID.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Common.UpdateEntityInfoReq ->
  Environment.Flow Kernel.Types.APISuccess.APISuccess
postEntityInfoUpdate merchantShortId opCity req = do
  let domainEntityType = convertApiEntityTypeToDomain req.entityType
      questionIds = req.newInfo <&> (.questionId)
  unless (length (DL.nub questionIds) == length questionIds) $
    throwError (InvalidRequest "questionId should be unique")
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)

  -- Ensure the target entity exists and belongs to this merchant/city
  -- before updating its extra info or taking its update lock.
  authoritativeCity <- validateEntityOwnership merchant.id merchantOpCityId domainEntityType req.entityId

  -- Serialize concurrent updates for the same entity so replacements
  -- cannot interleave. VehicleInfo update shares this lock for RCs; fail
  -- on contention instead of returning Success without saving
  -- (whenWithLockRedis silently skips its block when the lock is already
  -- held, media finalization included). An empty update stays a no-op
  -- Success and does not need the lock.
  let updateEntityInfo = do
        existingAll <- QEI.findAllByEntityIdAndTypeAllMerchants req.entityId domainEntityType
        -- A submitted question whose key is already held by another
        -- merchant's row cannot be created; reject before writing anything
        -- instead of failing on the primary key partway through.
        when (any (\ei -> ei.merchantId /= merchant.id && ei.questionId `elem` questionIds) existingAll) $
          throwError (InvalidRequest "Entity inspection answers belong to another merchant")
        let existing = filter (\ei -> ei.merchantId == merchant.id) existingAll
        -- Answers stamped with another operating city (e.g. on a legacy
        -- RC) must not be re-attributed or deleted by this city. Rows
        -- with no operating city do not conflict.
        unless authoritativeCity $
          when (any (\ei -> maybe False (/= merchantOpCityId) ei.merchantOperatingCityId) existing) $
            throwError (InvalidRequest "Entity does not belong to this operating city")
        -- Validate + finalize each referenced media before persisting answers (must be confirmed, present, in-size, unchanged); reject the
        -- whole update if any is invalid. A finalized media is COMPLETED so the cleanup job
        -- keeps it; an un-referenced / un-confirmed upload stays PENDING/CONFIRMED and is swept.
        forM_ req.newInfo $ \info ->
          whenJust info.mediaFileId $ \mfId -> finalizeInspectionMedia merchantOpCityId (ID.Id mfId)
        now <- getCurrentTime
        let existingCreatedAt questionId =
              maybe now (.createdAt) $ DL.find (\ei -> ei.questionId == questionId) existing
            isExisting questionId = any (\ei -> ei.questionId == questionId) existing
        -- Write the replacement answers before deleting anything: update
        -- rows that already exist, create the new ones, and only then drop
        -- stale questions. The entity_info writes go through the KV layer,
        -- which has no transaction helper covering them, so this ordering
        -- keeps a failed write from losing the previously stored rows:
        -- on failure the old set is still there and a retry converges.
        forM_ req.newInfo $ \info -> do
          let entityInfo =
                DEI.EntityInfo
                  { entityId = req.entityId,
                    entityType = domainEntityType,
                    questionId = info.questionId,
                    question = info.question,
                    answer = info.answer,
                    mediaFileId = info.mediaFileId,
                    merchantId = merchant.id,
                    merchantOperatingCityId = Just merchantOpCityId,
                    createdAt = existingCreatedAt info.questionId,
                    updatedAt = now
                  }
          if isExisting info.questionId
            then updateByPrimaryKey entityInfo
            else create entityInfo
        forM_ existing $ \ei ->
          unless (ei.questionId `elem` questionIds) $
            QEI.deleteByEntityIdTypeAndQuestionId req.entityId domainEntityType merchant.id ei.questionId
  unless (null req.newInfo) $
    Redis.whenWithLockRedisAndReturnValue ("EntityInfoUpdate:" <> req.entityId) 60 updateEntityInfo
      >>= either
        (\() -> throwError (InvalidRequest "Another entity info update for this entity is already in progress, please retry"))
        pure
  pure Kernel.Types.APISuccess.Success
