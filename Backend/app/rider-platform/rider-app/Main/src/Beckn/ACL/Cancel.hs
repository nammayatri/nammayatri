{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}
{-# LANGUAGE OverloadedLabels #-}

module Beckn.ACL.Cancel (buildCancelReqV2, buildSeatLeftReqV2, buildCancelSearchReqV2) where

import qualified BecknV2.OnDemand.Enums as Enums
import qualified BecknV2.OnDemand.Types as Spec
import qualified BecknV2.OnDemand.Utils.Common as Utils (computeTtlISO8601)
import qualified BecknV2.OnDemand.Utils.Context as ContextV2
import qualified Data.Text as T
import qualified Domain.Action.UI.Cancel as DCancel
import qualified Domain.Types.BecknConfig as Fields
import Kernel.Prelude
import qualified Kernel.Types.Beckn.Context as Context
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getConfig)
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import Storage.ConfigPilot.Config.BecknConfig (BecknConfigDimensions (..))
import qualified Storage.Queries.BecknConfig as SQBC
import Tools.Error
import qualified Tools.Fields as Fields

buildCancelReqV2 ::
  (MonadFlow m, HasFlowEnv m r '["nwAddress" ::: BaseUrl], CacheFlow m r, EsqDBFlow m r) =>
  DCancel.CancelRes ->
  Maybe Bool ->
  m Spec.CancelReq
buildCancelReqV2 res reallocate = do
  messageId <- generateGUID
  bapUrl <- asks (.nwAddress) <&> #baseUrlPath %~ (<> "/" <> T.unpack res.merchant.id.getId)
  -- TODO :: Add request city, after multiple city support on gateway.
  moc <- CQMOC.findByMerchantIdAndCity res.merchant.id res.city >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchant-Id-" <> res.merchant.id.getId <> "-city-" <> show res.city)
  bapConfig <- (listToMaybe <$> getConfig (BecknConfigDimensions {merchantOperatingCityId = moc.id.getId, merchantId = res.merchant.id.getId, domain = Just "MOBILITY", vehicleCategory = Nothing, becknProtocol = Nothing}) (Just (SQBC.findByMerchantIdDomainandMerchantOperatingCityId (Just res.merchant.id) "MOBILITY" (Just moc.id)))) >>= fromMaybeM (InvalidRequest $ "BecknConfig not found for merchantId " <> show res.merchant.id.getId <> " merchantOperatingCityId " <> show moc.id.getId)
  ttl <- bapConfig.cancelTTLSec & fromMaybeM (InternalError "Invalid ttl") <&> Utils.computeTtlISO8601
  context <- ContextV2.buildContextV2 Context.CANCEL Context.MOBILITY messageId (Just res.transactionId) res.merchant.bapId bapUrl (Just res.bppId) (Just res.bppUrl) res.city res.merchant.country (Just ttl)
  pure
    Spec.CancelReq
      { cancelReqContext = context,
        cancelReqMessage = mkCancelMessageV2 res reallocate -- soft cancel and confirm cancel
      }

-- | The cancel of a seat that leaves its shared-route run, with the codes of the stops nobody uses without it (a JSON list)
-- as the reason's long description.
buildSeatLeftReqV2 ::
  (MonadFlow m, HasFlowEnv m r '["nwAddress" ::: BaseUrl], CacheFlow m r, EsqDBFlow m r) =>
  DCancel.CancelRes ->
  [Text] ->
  m Spec.CancelReq
buildSeatLeftReqV2 res emptyStops = do
  req <- buildCancelReqV2 res (Just False)
  let message = req.cancelReqMessage
      withStops descriptor = descriptor {Spec.descriptorLongDesc = if null emptyStops then Nothing else Just (encodeToText emptyStops)}
  pure req {Spec.cancelReqMessage = message {Spec.cancelReqMessageDescriptor = withStops <$> message.cancelReqMessageDescriptor}}

mkCancelMessageV2 :: DCancel.CancelRes -> Maybe Bool -> Spec.CancelReqMessage
mkCancelMessageV2 res reallocate =
  Spec.CancelReqMessage
    { cancelReqMessageCancellationReasonId = Just $ mapCancellationReasonId res.cancellationReason,
      cancelReqMessageCancellation = Nothing,
      cancelReqMessageOrderId = res.bppBookingId.getId,
      cancelReqMessageReallocate = reallocate,
      cancelReqMessageDescriptor =
        Just $
          Spec.Descriptor
            { descriptorName = Just "Cancel Ride",
              descriptorLongDesc = Nothing,
              descriptorCode = Just res.cancelStatus,
              descriptorShortDesc = res.cancellationReason
            }
    }
  where
    -- Map rider cancellation reason text to BECKN CancellationReasonId codes (ONDC v2.1.0).
    mapCancellationReasonId :: Maybe Text -> Text
    mapCancellationReasonId (Just reason)
      | norm == "DRIVER_NOT_MOVING" = show Enums.DRIVER_NOT_MOVING
      | norm == "DRIVER_NOT_REACHABLE" = show Enums.DRIVER_NOT_REACHABLE
      | norm == "DRIVER_ASKED_TO_CANCEL" = show Enums.DRIVER_ASKED_TO_CANCEL
      | norm == "INCORRECT_PICKUP_LOCATION" = show Enums.INCORRECT_PICKUP_LOCATION
      | norm == "BOOKED_BY_MISTAKE" = show Enums.BOOKED_BY_MISTAKE
      | norm == "TECHNICAL_CANCELLATION" = show Enums.TECHNICAL_CANCELLATION
      | norm == "OTHER" || norm == "OTHERS" || norm == "OTHER_REASON" = show Enums.OTHERS
      | otherwise = show Enums.OTHERS
      where
        norm = T.replace " " "_" (T.strip (T.toUpper reason))
    mapCancellationReasonId Nothing = show Enums.OTHERS

buildCancelSearchReqV2 ::
  (MonadFlow m, HasFlowEnv m r '["nwAddress" ::: BaseUrl], CacheFlow m r, EsqDBFlow m r) =>
  DCancel.CancelSearch ->
  m Spec.CancelReq
buildCancelSearchReqV2 res = do
  let messageId = res.estimateId.getId
  bapUrl <- asks (.nwAddress) <&> #baseUrlPath %~ (<> "/" <> T.unpack res.merchant.id.getId)
  -- TODO :: Add request city, after multiple city support on gateway.
  moc <- CQMOC.findByMerchantIdAndCity res.merchant.id res.city >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchant-Id-" <> res.merchant.id.getId <> "-city-" <> show res.city)
  bapConfig <- (listToMaybe <$> getConfig (BecknConfigDimensions {merchantOperatingCityId = moc.id.getId, merchantId = res.merchant.id.getId, domain = Just "MOBILITY", vehicleCategory = Nothing, becknProtocol = Nothing}) (Just (SQBC.findByMerchantIdDomainandMerchantOperatingCityId (Just res.merchant.id) "MOBILITY" (Just moc.id)))) >>= fromMaybeM (InvalidRequest $ "BecknConfig not found for merchantId " <> show res.merchant.id.getId <> " merchantOperatingCityId " <> show moc.id.getId)
  ttl <- bapConfig.cancelTTLSec & fromMaybeM (InternalError "Invalid ttl") <&> Utils.computeTtlISO8601
  context <- ContextV2.buildContextV2 Context.CANCEL Context.MOBILITY messageId (Just res.searchReqId.getId) res.merchant.bapId bapUrl (Just res.providerId) (Just res.providerUrl) res.city res.merchant.country (Just ttl)
  pure
    Spec.CancelReq
      { cancelReqContext = context,
        cancelReqMessage = mkCancelSearchMessageV2 res
      }

mkCancelSearchMessageV2 :: DCancel.CancelSearch -> Spec.CancelReqMessage
mkCancelSearchMessageV2 res =
  Spec.CancelReqMessage
    { cancelReqMessageCancellationReasonId = Just (show Enums.CANCELLED_BY_CUSTOMER),
      cancelReqMessageCancellation = Nothing,
      cancelReqMessageReallocate = Nothing,
      cancelReqMessageOrderId = res.searchReqId.getId,
      cancelReqMessageDescriptor = Nothing
    }
