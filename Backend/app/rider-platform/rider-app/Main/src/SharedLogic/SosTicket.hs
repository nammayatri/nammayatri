{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | Helpers for creating a support ticket for a non-ride SOS. Shared by the SOS
-- API ('Domain.Action.UI.Sos') and the retry job ('SharedLogic.Scheduler.Jobs.SosTicketRetry').
module SharedLogic.SosTicket where

import qualified Data.Aeson as A
import qualified Data.List as List
import qualified Data.Text as T
import qualified Domain.Types.Merchant as Merchant
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Person as Person
import qualified Domain.Types.RiderConfig as DRC
import qualified IssueManagement.Common as Fields
import Kernel.External.Encryption (decrypt)
import Kernel.External.Ticket.Interface.Types as Ticket
import Kernel.Prelude
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified Safety.Domain.Types.Sos as SafetyDSos
import qualified Safety.Storage.Queries.Sos as SafetyQSos
import SharedLogic.Scheduler.Jobs.SafetyCSAlert (mkTicket)
import qualified Storage.CachedQueries.Merchant as CQM
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import Tools.Error
import Tools.Ticket as Ticket

buildDashboardMediaUrls :: Maybe Text -> Maybe Text -> Maybe Text -> Text -> Text -> [Text]
buildDashboardMediaUrls mbPattern mbRideId mbSosId merchantShortId cityCode =
  case (mbPattern, mbRideId, mbSosId) of
    (Just patternS, Just rideId, _) ->
      maybeToList $
        mkValidatedDashboardMediaUrl $
          patternS
            & T.replace "<RIDES_OR_SOS>" "rides"
            & T.replace "<ID>" rideId
            & T.replace "<RIDE_ID>" rideId
            & T.replace "<MERCHANT_SHORT_ID>" merchantShortId
            & T.replace "<CITY_CODE>" cityCode
    (Just patternS, Nothing, Just sosId) ->
      maybeToList $
        mkValidatedDashboardMediaUrl $
          patternS
            & T.replace "<RIDES_OR_SOS>" "sos"
            & T.replace "<ID>" sosId
            & T.replace "<RIDE_ID>" sosId
            & T.replace "<MERCHANT_SHORT_ID>" merchantShortId
            & T.replace "<CITY_CODE>" cityCode
    _ -> []

mkValidatedDashboardMediaUrl :: Text -> Maybe Text
mkValidatedDashboardMediaUrl url
  | T.null (T.strip url) = Nothing
  | List.any (`T.isInfixOf` url) unresolvedPlaceholders = Nothing
  | otherwise = Just url
  where
    unresolvedPlaceholders =
      [ "<FILE_PATH>",
        "<RIDES_OR_SOS>",
        "<ID>",
        "<RIDE_ID>",
        "<MERCHANT_SHORT_ID>",
        "<CITY_CODE>"
      ]

fetchDashboardLinkContext ::
  (CacheFlow m r, EsqDBFlow m r, MonadFlow m) =>
  Id Merchant.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  m (Text, Text)
fetchDashboardLinkContext merchantId merchantOperatingCityId = do
  merchantConfig <- CQM.findById merchantId >>= fromMaybeM (MerchantNotFound merchantId.getId)
  merchantOperatingCity <- CQMOC.findById merchantOperatingCityId >>= fromMaybeM (MerchantOperatingCityNotFound merchantOperatingCityId.getId)
  let cityCode =
        case A.toJSON merchantOperatingCity.city of
          A.String code -> code
          _ -> show merchantOperatingCity.city
  pure (merchantConfig.shortId.getShortId, cityCode)

-- | One attempt to create the ticket for a non-ride SOS. Never throws: any failure
-- (including while preparing the ticket details) is logged and gives 'Nothing'.
tryCreateNonRideSupportTicket ::
  (EncFlow m r, CacheFlow m r, EsqDBFlow m r, MonadFlow m) =>
  Text ->
  SafetyDSos.SosType ->
  Person.Person ->
  Id SafetyDSos.Sos ->
  DRC.RiderConfig ->
  m (Maybe Text)
tryCreateNonRideSupportTicket logTag flow person sosId' riderConfig = do
  logInfo $ logTag <> ": creating non-ride ticket for sosId=" <> sosId'.getId <> " personId=" <> person.id.getId
  ticketResponse <-
    withTryCatch logTag $ do
      phoneNumber <- mapM decrypt person.mobileNumber
      (merchantShortId, cityCode) <- fetchDashboardLinkContext person.merchantId person.merchantOperatingCityId
      let dashboardSosUrl =
            buildDashboardMediaUrls
              riderConfig.dashboardMediaFileUrlPattern
              Nothing
              (Just sosId'.getId)
              merchantShortId
              cityCode
          kaptureQueue = fromMaybe riderConfig.kaptureConfig.queue riderConfig.kaptureConfig.sosQueue
      Ticket.createSosTicket person.merchantId person.merchantOperatingCityId sosId'.getId $
        mkTicket person phoneNumber dashboardSosUrl Nothing flow riderConfig.kaptureConfig.disposition kaptureQueue
  case ticketResponse of
    Right resp -> do
      logInfo $ logTag <> ": ticket created successfully ticketId=" <> resp.ticketId
      whenJust resp.requesterId $ \rid ->
        SafetyQSos.updateRequesterId (Just rid) sosId'
      pure $ Just resp.ticketId
    Left err -> do
      logError $ logTag <> ": ticket creation failed err=" <> show err
      pure Nothing
