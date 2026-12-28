{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | "DL linked to another account" overlay (with a tray notification) for a driver whose driving license was
--   taken over by another driver, as RCTransferNotice does for RCs. One-time and best effort: nothing is stored,
--   so a push that is not delivered is not retried. The push never identifies the new holder, who is only logged.
module SharedLogic.DLTransferNotice (notifyDLTransfer) where

import Control.Applicative ((<|>))
import qualified Data.Text as T
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Person as DP
import qualified Kernel.External.Notification.FCM.Types as FCMOverlayReq (FCMOverlayReq (..))
import Kernel.External.Types (Language (..))
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import qualified Storage.CachedQueries.Merchant.Overlay as CMP
import qualified Tools.Notifications as Notify

overlayKey :: Text
overlayKey = "DL_TRANSFERRED_TO_ANOTHER_ACCOUNT"

notifyDLTransfer ::
  (MonadFlow m, CacheFlow m r, EsqDBFlow m r, Redis.HedisLTSFlowEnv r) =>
  DP.Person ->
  Id DP.Person ->
  Text ->
  m ()
notifyDLTransfer previousHolder newHolderId dlNumber = do
  let cityId = previousHolder.merchantOperatingCityId
      maskedNumber = maskText dlNumber
  logTagInfo "DL_TRANSFER" $ "notifying previous holder " <> previousHolder.id.getId <> " of license " <> maskedNumber <> " (new holder " <> newHolderId.getId <> ")"
  let lookupInLang lang = CMP.findByMerchantOpCityIdPNKeyLangaugeUdfVehicleCategory cityId overlayKey lang Nothing Nothing Nothing
      language = fromMaybe ENGLISH previousHolder.language
  mbOverlay <- lookupInLang language |<|>| (if language == ENGLISH then pure Nothing else lookupInLang ENGLISH)
  case mbOverlay of
    Nothing -> logWarning $ "merchant_overlay " <> overlayKey <> " not configured for city " <> cityId.getId <> ", skipping DL transfer push for driver " <> previousHolder.id.getId
    Just overlay -> do
      mbCitySupportNumber <- (>>= (.supportNumber)) <$> CQMOC.findById cityId
      -- The full number, as RCTransferNotice sends the RC number: it is the previous holder's own license. Logs stay masked.
      let fillDlNo = T.replace "{#dlNumber#}" dlNumber
          nonEmpty = mfilter (not . T.null . T.strip)
          overlayReq = Notify.mkOverlayReq overlay
          supportNumber = nonEmpty overlayReq.contactSupportNumber <|> nonEmpty mbCitySupportNumber
      Notify.sendOverlay cityId previousHolder $
        overlayReq
          { FCMOverlayReq.title = fillDlNo <$> overlayReq.title,
            FCMOverlayReq.description = fillDlNo <$> overlayReq.description,
            FCMOverlayReq.toastMessage = fillDlNo <$> overlayReq.toastMessage,
            FCMOverlayReq.contactSupportNumber = supportNumber,
            -- Older APKs show any cancel button, and without a number it would do nothing.
            FCMOverlayReq.cancelButtonText = overlayReq.cancelButtonText <* supportNumber
          }
