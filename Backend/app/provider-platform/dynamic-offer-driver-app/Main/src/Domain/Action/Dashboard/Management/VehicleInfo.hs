module Domain.Action.Dashboard.Management.VehicleInfo
  ( getVehicleInfoList,
    postVehicleInfoUpdate,
  )
where

import qualified API.Types.ProviderPlatform.Management.VehicleInfo as Common
import qualified Data.List as DL
import qualified Domain.Types.DocumentReminderHistory as DRH
import qualified Domain.Types.EntityInfo as DEI
import qualified Domain.Types.Merchant
import qualified Domain.Types.VehicleRegistrationCertificate as Fields
import qualified Environment
import EulerHS.Prelude hiding (id)
import qualified Kernel.Storage.Hedis as Redis
import qualified Kernel.Types.APISuccess
import qualified Kernel.Types.Beckn.Context
import qualified Kernel.Types.Id as ID
import Kernel.Utils.Common
import SharedLogic.Merchant (findMerchantByShortId)
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import Storage.Queries.EntityInfo (create, updateByPrimaryKey)
import qualified Storage.Queries.EntityInfo as QEI
import qualified Storage.Queries.EntityInfoExtra as QEIExtra
import Storage.Queries.VehicleRegistrationCertificateExtra (findLastVehicleRCWrapper)
import Tools.Error

getVehicleInfoList ::
  ID.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Text ->
  Environment.Flow Common.VehicleExtraInformation
getVehicleInfoList merchantShortId _opCity vrcNo = do
  merchant <- findMerchantByShortId merchantShortId
  rc <- findLastVehicleRCWrapper vrcNo >>= fromMaybeM (VehicleDoesNotExist vrcNo)
  entityInfos <- QEI.findAllByEntityIdAndType rc.id.getId DRH.RC merchant.id
  let vehicleInfo = map convertEntityInfoToVehicleInfoAPIEntity entityInfos
      mediaUploaded = any (isJust . (.mediaFileId)) entityInfos
  pure $ Common.VehicleExtraInformation {rcNo = vrcNo, vehicleInfo = vehicleInfo, mediaUploaded = mediaUploaded}
  where
    convertEntityInfoToVehicleInfoAPIEntity ei =
      Common.VehicleInfoAPIEntity
        { questionId = ei.questionId,
          question = ei.question,
          answer = ei.answer,
          mediaFileId = ei.mediaFileId
        }

-- Inspection answers are read from entity_info (entityType RC) by both list
-- endpoints, so updates must be written there too. Writing to the legacy
-- vehicle_info table made this endpoint return Success while the saved
-- answers never showed up in the list (#18577).
postVehicleInfoUpdate ::
  ID.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Common.UpdateVehicleInfoReq ->
  Environment.Flow Kernel.Types.APISuccess.APISuccess
postVehicleInfoUpdate merchantShortId opCity req = do
  let questionIds = req.newInfo <&> (.questionId)
  unless (length (DL.nub questionIds) == length questionIds) $
    throwError (InvalidRequest "questionId should be unique")
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  rc <- findLastVehicleRCWrapper req.rcNo >>= fromMaybeM (VehicleDoesNotExist req.rcNo)
  -- entity_info has one row per (entityId, entityType, questionId), shared
  -- across merchants/cities, and the writes below stamp rows with the
  -- request merchant/city. Reject an RC known to belong to another
  -- merchant or operating city instead of overwriting/re-attributing its
  -- inspection answers (or deleting its omitted questions). Legacy RCs
  -- with merchant/city unset (Nothing) keep working as before this check,
  -- matching the whenJust guard in Management.Vehicle parking exemption.
  whenJust rc.merchantId $ \rcMerchantId ->
    unless (rcMerchantId == merchant.id) $
      throwError (InvalidRequest "Vehicle does not belong to this merchant")
  whenJust rc.merchantOperatingCityId $ \rcOpCityId ->
    unless (rcOpCityId == merchantOpCityId) $
      throwError (InvalidRequest "Vehicle does not belong to this operating city")
  -- Defined with let, after the do-block bindings it closes over (merchant,
  -- merchantOpCityId, rc); a function-level where cannot see them.
  let updateEntityInfo = do
        existingAll <- QEIExtra.findAllByEntityIdAndTypeAllMerchants rc.id.getId DRH.RC
        -- A submitted question whose key is already held by another
        -- merchant's row (e.g. a legacy RC, or one transferred between
        -- merchants) cannot be created; reject before writing anything
        -- instead of failing on the primary key partway through.
        when (any (\ei -> ei.merchantId /= merchant.id && ei.questionId `elem` questionIds) existingAll) $
          throwError (InvalidRequest "Vehicle inspection answers belong to another merchant")
        let existing = filter (\ei -> ei.merchantId == merchant.id) existingAll
        -- Legacy RCs (merchantOperatingCityId = Nothing above) can still
        -- hold answers stamped with another operating city; rewriting or
        -- deleting those would re-attribute/remove that city's records.
        -- Rows with no operating city do not conflict.
        -- If RC merchant+city are both known and matched the request above,
        -- other-city rows are a previous-city handoff: replacement re-stamps
        -- submitted rows and stale-delete retires the rest. Legacy RCs
        -- (either field Nothing) keep the strict check.
        unless (isJust rc.merchantId && isJust rc.merchantOperatingCityId) $
          when (any (\ei -> maybe False (/= merchantOpCityId) ei.merchantOperatingCityId) existing) $
            throwError (InvalidRequest "Vehicle does not belong to this operating city")
        now <- getCurrentTime
        -- The update request carries no mediaFileId; keep the media reference
        -- already stored for each question instead of dropping it.
        let existingMediaFileId questionId =
              join $ (.mediaFileId) <$> DL.find (\ei -> ei.questionId == questionId) existing
            existingCreatedAt questionId =
              maybe now (.createdAt) $ DL.find (\ei -> ei.questionId == questionId) existing
            isExisting questionId = any (\ei -> ei.questionId == questionId) existing
        -- Write the replacement answers before deleting anything: update rows
        -- that already exist, create the new ones, and only then drop stale
        -- questions. The entity_info writes go through the KV layer
        -- (createWithKV/updateWithKV/deleteWithKV), which has no transaction
        -- helper covering them, so this ordering is what keeps a failed write
        -- from losing the previously stored rows and their media references:
        -- on failure the old set is still there and a retry converges.
        forM_ req.newInfo $ \info -> do
          let entityInfo =
                DEI.EntityInfo
                  { entityId = rc.id.getId,
                    entityType = DRH.RC,
                    questionId = info.questionId,
                    question = info.question,
                    answer = info.answer,
                    mediaFileId = existingMediaFileId info.questionId,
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
            QEIExtra.deleteByEntityIdTypeAndQuestionId rc.id.getId DRH.RC merchant.id ei.questionId
  -- Serialize concurrent updates for the same RC so the replace cannot
  -- interleave (same lock discipline as EntityInfo update). If another
  -- update already holds the lock, fail instead of returning Success without
  -- saving: whenWithLockRedis would silently skip the block. An empty update
  -- stays a no-op Success and does not need the lock.
  unless (null req.newInfo) $
    Redis.whenWithLockRedisAndReturnValue ("EntityInfoUpdate:" <> rc.id.getId) 60 updateEntityInfo
      >>= either
        (\() -> throwError (InvalidRequest "Another vehicle info update for this RC is already in progress, please retry"))
        pure
  pure Kernel.Types.APISuccess.Success
