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
import Storage.Queries.EntityInfo (create, deleteAllByEntityIdAndType)
import qualified Storage.Queries.EntityInfo as QEI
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
  now <- getCurrentTime
  -- Serialize concurrent updates for the same RC so the delete-then-recreate
  -- cannot interleave (same lock discipline as EntityInfo update). If another
  -- update already holds the lock, fail instead of returning Success without
  -- saving: whenWithLockRedis would silently skip the block. An empty update
  -- stays a no-op Success and does not need the lock.
  unless (null req.newInfo) $
    Redis.whenWithLockRedisAndReturnValue ("EntityInfoUpdate:" <> rc.id.getId) 60 updateEntityInfo
      >>= either
        (\() -> throwError (InvalidRequest "Another vehicle info update for this RC is already in progress, please retry"))
        pure
  pure Kernel.Types.APISuccess.Success
  where
    updateEntityInfo = do
      existing <- QEI.findAllByEntityIdAndType rc.id.getId DRH.RC merchant.id
      -- The update request carries no mediaFileId; keep the media reference
      -- already stored for each question instead of dropping it.
      let existingMediaFileId questionId =
            join $ (.mediaFileId) <$> DL.find (\ei -> ei.questionId == questionId) existing
      deleteAllByEntityIdAndType rc.id.getId DRH.RC merchant.id
      forM_ req.newInfo $ \info ->
        create $
          DEI.EntityInfo
            { entityId = rc.id.getId,
              entityType = DRH.RC,
              questionId = info.questionId,
              question = info.question,
              answer = info.answer,
              mediaFileId = existingMediaFileId info.questionId,
              merchantId = merchant.id,
              merchantOperatingCityId = Just merchantOpCityId,
              createdAt = now,
              updatedAt = now
            }
