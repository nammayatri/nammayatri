{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}
{-# LANGUAGE OverloadedLabels #-}

module SharedLogic.CallBAP
  ( sendRideAssignedUpdateToBAP,
    betterDriverCutoffRadius,
    sendRideEnroutePickupStatusToBAP,
    notifyDriverOnScheduledRideAssigned,
    sendRideStartedUpdateToBAP,
    sendStoredInvoiceOnStatus,
    StoredInvoiceOnStatus (..),
    StoredInvoiceOnStatusFlow,
    prepareOnStatusReqV2,
    sendRideCompletedUpdateToBAP,
    sendBookingCancelledUpdateToBAP,
    sendDriverArrivalUpdateToBAP,
    sendStopArrivalUpdateToBAP,
    sendStopsUpdatedToBAP,
    sendDestinationArrivalUpdateToBAP,
    sendRideFareUpdatedToBAP,
    sendDriverNearPickupUpdateToBAP,
    sendReturnTripStartedUpdateToBAP,
    sendEstimateRepetitionUpdateToBAP,
    sendRideEstimatedEndTimeRangeUpdateToBAP,
    sendQuoteRepetitionUpdateToBAP,
    sendReallocationUpdateToBAP,
    sendTollCrossedUpdateToBAP,
    sendUpdateEditDestToBAP,
    sendUpdateEditDestErrToBAP,
    sendNewMessageToBAP,
    sendDriverOffer,
    callOnConfirmV2,
    callOnStatusV2,
    callOnSelectV2ForQuote,
    buildBppUrl,
    sendSafetyAlertToBAP,
    sendPhoneCallRequestUpdateToBAP,
    sendPhoneCallCompletedUpdateToBAP,
    mkTxnIdKey,
    rideAssignedCommon,
    rideAssignedCommonPrefetched,
    RideAssignedPrefetch (..),
    noRideAssignedPrefetch,
    sendOnConfirmToBAP,
    notfyDeliveryImageUploadedToBAP,
    sendChangeServiceTierUpdateToBAP,
    sendAddBaggageUpdateToBAP,
    sendAcUpgradeUpdateToBAP,
    sendAcUpgradeErrToBAP,
    buildVehicleFromRideDetailsSnapshot,
    callBecknAPIUnsigned,
  )
where

import qualified AWS.S3 as S3
import qualified Beckn.ACL.OnCancel as ACL
import qualified Beckn.ACL.OnSelect as ACL
import qualified Beckn.ACL.OnStatus as ACL
import qualified Beckn.ACL.OnSupport as ACL
import qualified Beckn.ACL.OnUpdate as ACL
import qualified Beckn.OnDemand.Transformer.OnUpdate as TFOU
import qualified Beckn.OnDemand.Transformer.OndcScheduledRide.OnStatus as OSROnStatus
import qualified Beckn.OnDemand.Utils.Common as Utils
import qualified Beckn.OnDemand.Utils.OndcScheduledRide.Common as OSRCommon
import qualified Beckn.Types.Core.Taxi.API.OnCancel as API
import qualified Beckn.Types.Core.Taxi.API.OnConfirm as API
import qualified Beckn.Types.Core.Taxi.API.OnSelect as API
import qualified Beckn.Types.Core.Taxi.API.OnStatus as API
import qualified Beckn.Types.Core.Taxi.API.OnSupport as API
import qualified Beckn.Types.Core.Taxi.API.OnUpdate as API
import qualified BecknV2.OnDemand.Enums as Enums
import qualified BecknV2.OnDemand.Tags as Tags
import qualified BecknV2.OnDemand.Types as Spec
import qualified BecknV2.OnDemand.Utils.Common as Utils
import qualified BecknV2.OnDemand.Utils.Context as ContextV2
import qualified Control.Monad.Catch as Catch
import qualified Data.Aeson as A
import Data.Default.Class
import qualified Data.HashMap.Strict as HMS
import qualified Data.List as DL
import qualified Data.List.NonEmpty as NE
import Data.String.Conversions (cs)
import qualified Data.Text as T
import qualified Data.Text as Text
import qualified Data.Text.Lazy as TL
import qualified Data.Text.Lazy.Encoding as TLE
import Data.Time hiding (getCurrentTime)
import qualified Data.UUID as UUID
import Domain.Types.BecknConfig as DBC
import qualified Domain.Types.Booking as DRB
import qualified Domain.Types.BookingCancellationReason as SRBCR
import qualified Domain.Types.BookingUpdateRequest as DBUR
import qualified Domain.Types.CancellationReason as DCR
import qualified Domain.Types.ConditionalCharges as DTCC
import qualified Domain.Types.DocumentVerificationConfig as DIT
import qualified Domain.Types.DriverBankAccount as Fields
import qualified Domain.Types.DriverInformation as DDInfo
import qualified Domain.Types.DriverQuote as DDQ
import qualified Domain.Types.DriverStats as DDriverStats
import qualified Domain.Types.Estimate as DEst
import Domain.Types.Extra.IdfyVerification (docTypeToText)
import qualified Domain.Types.FareParameters as Fare
import qualified Domain.Types.IdfyVerification as Fields
import qualified Domain.Types.Image as DImage
import qualified Domain.Types.Location as DLoc
import Domain.Types.Lockable (lockable)
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.Merchant as Merchant
import qualified Domain.Types.MerchantPaymentMethod as DMPM
import qualified Domain.Types.OnUpdate as DOU
import qualified Domain.Types.Person as DP
import qualified Domain.Types.Quote as DQuote
import qualified Domain.Types.Ride as DRide
import qualified Domain.Types.Ride as SRide
import qualified Domain.Types.RideDetails as DRD
import qualified Domain.Types.SearchRequest as DSR
import qualified Domain.Types.SearchRequestForDriver as DSRFD
import qualified Domain.Types.SearchTry as DST
import qualified Domain.Types.ServiceTierType as DST
import Domain.Types.TranslationKeys (DriverPushKey (..))
import Domain.Types.TransporterConfig (TransporterConfig)
import qualified Domain.Types.TransporterConfig as DTMT
import qualified Domain.Types.Vehicle as DVeh
import qualified Domain.Types.VehicleServiceTier as DVST
import qualified Domain.Types.VehicleVariant as Variant
import qualified EulerHS.Types as Euler
import qualified IssueManagement.Domain.Types.MediaFile as Fields
import qualified IssueManagement.Storage.Queries.MediaFile as MFQuery
import Kernel.Beam.Functions
import Kernel.External.Encryption (decrypt)
import Kernel.External.Maps.Types as Maps
import qualified Kernel.External.Notification as Notification
import Kernel.External.Types (ServiceFlow)
import qualified Kernel.External.Verification.Interface.Idfy as Idfy
import Kernel.Prelude
import Kernel.Storage.Esqueleto.Config (EsqDBReplicaFlow)
import qualified Kernel.Storage.Hedis as Hedis
import Kernel.Streaming.Kafka.Producer.Types (KafkaProducerTools)
import qualified Kernel.Types.Beckn.Ack as Ack
import qualified Kernel.Types.Beckn.Context as Context
import qualified Kernel.Types.Beckn.Domain as BecknDomain
import Kernel.Types.Common
import Kernel.Types.Id
import Kernel.Utils.Common
import Kernel.Utils.Error.BaseError.HTTPError.BecknAPIError (IsBecknAPI)
import qualified Kernel.Utils.Error.BaseError.HTTPError.BecknAPIError as Beckn
import Kernel.Utils.InternalAPICallLogging as ApiCallLogger
import Kernel.Utils.Monitoring.Prometheus.Servant (SanitizedUrl)
import Kernel.Utils.Servant.SignatureAuth
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import qualified Lib.Finance.Domain.Types.Invoice as FinanceInvoice
import qualified Lib.Finance.Storage.Beam.BeamFlow as FinanceBeamFlow
import qualified Lib.Finance.Storage.Queries.Invoice as QFInvoice
import qualified Lib.Types.SpecialLocation as SL
import Network.URI (parseURI, uriQuery)
import Servant (JSON, Post, ReqBody, (:>))
import qualified SharedLogic.AcUpgrade as SAcUpgrade
import qualified SharedLogic.Allocator as Alloc
import qualified SharedLogic.External.LocationTrackingService.Types as LT
import qualified SharedLogic.FarePolicy as SFP
import qualified SharedLogic.Finance.InvoiceDocument as InvoiceDocument
import qualified SharedLogic.FleetEngine as FleetEngine
import qualified SharedLogic.GatewayDispatch as GatewayDispatch
import qualified SharedLogic.MerchantPaymentMethod as DMPM
import qualified SharedLogic.VehicleServiceTier as SVST
import Storage.Beam.IssueManagement ()
import qualified Storage.CachedQueries.BecknConfig as QBC
import qualified Storage.CachedQueries.FareProduct as CQFP
import qualified Storage.CachedQueries.Merchant as CQM
import qualified Storage.CachedQueries.ValueAddNP as CValueAddNP
import qualified Storage.CachedQueries.VehicleServiceTier as CQVST
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import qualified Storage.Queries.Booking as QRB
import qualified Storage.Queries.BookingCancellationReason as QBCR
import qualified Storage.Queries.DriverBankAccount as QDBA
import qualified Storage.Queries.DriverInformation as QDI
import qualified Storage.Queries.DriverStats as QDriverStats
import qualified Storage.Queries.FleetDriverAssociation as QFDA
import qualified Storage.Queries.IdfyVerification as QIV
import qualified Storage.Queries.Image as QImage
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.Ride as QRide
import qualified Storage.Queries.RideDetails as QRideDetails
import qualified Storage.Queries.RiderDetails as QRD
import Storage.Queries.RiderDriverCorrelation as SQR
import qualified Storage.Queries.SearchRequestForDriverExtra as QSRDE
import qualified Storage.Queries.Vehicle as QVeh
import Tools.Error
import qualified Tools.Fields as Fields
import Tools.Metrics (CoreMetrics)
import qualified Tools.Notifications as Notify
import TransactionLogs.PushLogs
import TransactionLogs.Types

callOnSelectV2 ::
  ( HasFlowEnv m r '["nwAddress" ::: BaseUrl],
    HasFlowEnv m r '["internalEndPointHashMap" ::: HMS.HashMap BaseUrl BaseUrl],
    HasFlowEnv m r '["fabricGatewayBaseUrl" ::: BaseUrl],
    CoreMetrics m,
    MonadCatch m,
    CacheFlow m r,
    EsqDBFlow m r,
    HasHttpClientOptions r c,
    HasShortDurationRetryCfg r c,
    HasFlowEnv m r '["ondcTokenHashMap" ::: HMS.HashMap KeyConfig TokenConfig],
    HasFlowEnv m r '["kafkaProducerTools" ::: KafkaProducerTools]
  ) =>
  DM.Merchant ->
  DSR.SearchRequest ->
  DSRFD.SearchRequestForDriver ->
  DST.SearchTry ->
  Spec.OnSelectReqMessage ->
  m ()
callOnSelectV2 transporter searchRequest srfd searchTry content = do
  let bapId = searchRequest.bapId
      bapUri = searchRequest.bapUri
      bppSubscriberId = getShortId $ transporter.subscriberId
  bppUri <- buildBppUrl (transporter.id)
  internalEndPointHashMap <- asks (.internalEndPointHashMap)

  msgId <- getMsgIdByTxnId searchRequest.transactionId
  let vehicleCategory = Utils.mapServiceTierToCategory srfd.vehicleServiceTier
  bppConfig <- QBC.findByMerchantIdDomainAndVehicle transporter.id "MOBILITY" vehicleCategory >>= fromMaybeM (InternalError "Beckn Config not found")
  ttl <- bppConfig.onSelectTTLSec & fromMaybeM (InternalError "Invalid ttl") <&> Utils.computeTtlISO8601
  context <- ContextV2.buildContextV2 Context.ON_SELECT Context.MOBILITY msgId (Just searchRequest.transactionId) bapId bapUri (Just bppSubscriberId) (Just bppUri) (fromMaybe transporter.city searchRequest.bapCity) (fromMaybe Context.India searchRequest.bapCountry) (Just ttl)
  logDebug $ "on_selectV2 request bpp: " <> show content
  let onSelectReq = Spec.OnSelectReq context Nothing (Just content)
  res <-
    GatewayDispatch.dispatchAction
      transporter.id
      BecknDomain.MOBILITY
      "on_select"
      (onSelectReq.onSelectReqContext.contextBapId)
      onSelectReq
      (withShortRetry $ callBecknAPIWithSignature' transporter.id bppSubscriberId (show Context.ON_SELECT) API.onSelectAPIV2 bapUri internalEndPointHashMap onSelectReq)
      (\url mappedAction jsonBody -> withShortRetry $ callBecknAPIUnsigned mappedAction url jsonBody)
  fork ("Logging Internal API Call") $ do
    ApiCallLogger.pushInternalApiCallDataToKafka "callOnSelectV2" "BPP" (Just searchRequest.transactionId) (Just onSelectReq) res
  where
    getMsgIdByTxnId :: CacheFlow m r => Text -> m Text
    getMsgIdByTxnId txnId = do
      Hedis.safeGet (mkTxnIdKey txnId) >>= \case
        Nothing -> pure (fromMaybe searchTry.estimateId srfd.estimateId)
        Just a -> pure a

mkTxnIdKey :: Text -> Text
mkTxnIdKey txnId = "driver-offer:CachedQueries:Select:transactionId-" <> txnId

-- Sends on_select synchronously using the inbound /select's own messageId, no Redis lookup needed, since the Quote-based (static/scheduled) /select flow has no driver bid to wait for, unlike the dynamic-offer flow.
callOnSelectV2ForQuote ::
  ( HasFlowEnv m r '["nwAddress" ::: BaseUrl],
    HasFlowEnv m r '["internalEndPointHashMap" ::: HMS.HashMap BaseUrl BaseUrl],
    CoreMetrics m,
    CacheFlow m r,
    EsqDBFlow m r,
    HasHttpClientOptions r c,
    HasShortDurationRetryCfg r c,
    HasFlowEnv m r '["ondcTokenHashMap" ::: HMS.HashMap KeyConfig TokenConfig],
    HasFlowEnv m r '["kafkaProducerTools" ::: KafkaProducerTools]
  ) =>
  DM.Merchant ->
  DSR.SearchRequest ->
  Text ->
  DQuote.Quote ->
  Spec.OnSelectReqMessage ->
  m ()
callOnSelectV2ForQuote transporter searchRequest msgId quote content = do
  let bapId = searchRequest.bapId
      bapUri = searchRequest.bapUri
      bppSubscriberId = getShortId $ transporter.subscriberId
  bppUri <- buildBppUrl (transporter.id)
  internalEndPointHashMap <- asks (.internalEndPointHashMap)
  let vehicleCategory = Utils.mapServiceTierToCategory quote.vehicleServiceTier
  bppConfig <- QBC.findByMerchantIdDomainAndVehicle transporter.id "MOBILITY" vehicleCategory >>= fromMaybeM (InternalError "Beckn Config not found")
  ttl <- bppConfig.onSelectTTLSec & fromMaybeM (InternalError "Invalid ttl") <&> Utils.computeTtlISO8601
  context <- ContextV2.buildContextV2 Context.ON_SELECT Context.MOBILITY msgId (Just searchRequest.transactionId) bapId bapUri (Just bppSubscriberId) (Just bppUri) (fromMaybe transporter.city searchRequest.bapCity) (fromMaybe Context.India searchRequest.bapCountry) (Just ttl)
  logDebug $ "on_selectV2 (quote) request bpp: " <> show content
  let onSelectReq = Spec.OnSelectReq context Nothing (Just content)
  res <- withShortRetry $ callBecknAPIWithSignature' transporter.id bppSubscriberId (show Context.ON_SELECT) API.onSelectAPIV2 bapUri internalEndPointHashMap onSelectReq
  fork ("Logging Internal API Call") $ do
    ApiCallLogger.pushInternalApiCallDataToKafka "callOnSelectV2ForQuote" "BPP" (Just searchRequest.transactionId) (Just onSelectReq) res

callOnUpdateV2 ::
  ( HasFlowEnv m r '["internalEndPointHashMap" ::: HMS.HashMap BaseUrl BaseUrl],
    HasFlowEnv m r '["fabricGatewayBaseUrl" ::: BaseUrl],
    MonadFlow m,
    MonadCatch m,
    CoreMetrics m,
    HasHttpClientOptions r c,
    CacheFlow m r,
    EsqDBFlow m r,
    HasFlowEnv m r '["kafkaProducerTools" ::: KafkaProducerTools],
    HasFlowEnv m r '["ondcTokenHashMap" ::: HMS.HashMap KeyConfig TokenConfig]
  ) =>
  Spec.OnUpdateReq ->
  RetryCfg ->
  Id Merchant.Merchant ->
  m ()
callOnUpdateV2 req retryConfig merchantId = do
  bapUri' <- req.onUpdateReqContext.contextBapUri & fromMaybeM (InternalError "BAP URI is not present in Ride Assigned request context.")
  bapUri <- parseBaseUrl bapUri'
  bppSubscriberId <- req.onUpdateReqContext.contextBppId & fromMaybeM (InternalError "BPP ID is not present in Ride Assigned request context.")
  internalEndPointHashMap <- asks (.internalEndPointHashMap)
  res <-
    GatewayDispatch.dispatchAction
      merchantId
      BecknDomain.MOBILITY
      "on_update"
      (req.onUpdateReqContext.contextBapId)
      req
      (withRetryConfig retryConfig $ callBecknAPIWithSignature' merchantId bppSubscriberId (show Context.ON_UPDATE) API.onUpdateAPIV2 bapUri internalEndPointHashMap req)
      (\url mappedAction jsonBody -> withRetryConfig retryConfig $ callBecknAPIUnsigned mappedAction url jsonBody)
  fork ("Logging Internal API Call") $ do
    ApiCallLogger.pushInternalApiCallDataToKafka "callOnUpdateV2" "BPP" (req.onUpdateReqContext.contextTransactionId <&> UUID.toText) (Just req) res

callOnSupportV2 ::
  ( HasFlowEnv m r '["internalEndPointHashMap" ::: HMS.HashMap BaseUrl BaseUrl],
    MonadFlow m,
    CoreMetrics m,
    HasHttpClientOptions r c,
    CacheFlow m r,
    EsqDBFlow m r,
    HasFlowEnv m r '["kafkaProducerTools" ::: KafkaProducerTools],
    HasFlowEnv m r '["ondcTokenHashMap" ::: HMS.HashMap KeyConfig TokenConfig]
  ) =>
  Spec.OnSupportReq ->
  RetryCfg ->
  Id Merchant.Merchant ->
  m ()
callOnSupportV2 req retryConfig merchantId = do
  bapUri' <- req.onSupportReqContext.contextBapUri & fromMaybeM (InternalError "BAP URI is not present in Support request context.")
  bapUri <- parseBaseUrl bapUri'
  bppSubscriberId <- req.onSupportReqContext.contextBppId & fromMaybeM (InternalError "BPP ID is not present in Support request context.")
  internalEndPointHashMap <- asks (.internalEndPointHashMap)
  res <- withRetryConfig retryConfig $ callBecknAPIWithSignature' merchantId bppSubscriberId (show Context.ON_SUPPORT) API.onSupportAPIV2 bapUri internalEndPointHashMap req
  fork ("Logging Internal API Call") $ do
    ApiCallLogger.pushInternalApiCallDataToKafka "callOnSupportV2" "BPP" (req.onSupportReqContext.contextTransactionId <&> UUID.toText) (Just req) res

callOnStatusV2 ::
  ( HasFlowEnv m r '["internalEndPointHashMap" ::: HMS.HashMap BaseUrl BaseUrl],
    HasFlowEnv m r '["fabricGatewayBaseUrl" ::: BaseUrl],
    MonadFlow m,
    MonadCatch m,
    CoreMetrics m,
    HasHttpClientOptions r c,
    CacheFlow m r,
    EsqDBFlow m r,
    HasFlowEnv m r '["kafkaProducerTools" ::: KafkaProducerTools],
    HasFlowEnv m r '["ondcTokenHashMap" ::: HMS.HashMap KeyConfig TokenConfig]
  ) =>
  Spec.OnStatusReq ->
  RetryCfg ->
  Id Merchant.Merchant ->
  m ()
callOnStatusV2 req retryConfig merchantId = do
  bapUri' <- req.onStatusReqContext.contextBapUri & fromMaybeM (InternalError "BAP URI is not present in Ride Assigned request context.")
  bapUri <- parseBaseUrl bapUri'
  bppSubscriberId <- req.onStatusReqContext.contextBppId & fromMaybeM (InternalError "BPP ID is not present in Ride Assigned request context.")
  internalEndPointHashMap <- asks (.internalEndPointHashMap)
  res <-
    GatewayDispatch.dispatchAction
      merchantId
      BecknDomain.MOBILITY
      "on_status"
      (req.onStatusReqContext.contextBapId)
      req
      (withRetryConfig retryConfig $ callBecknAPIWithSignature' merchantId bppSubscriberId (show Context.ON_STATUS) API.onStatusAPIV2 bapUri internalEndPointHashMap req)
      (\url mappedAction jsonBody -> withRetryConfig retryConfig $ callBecknAPIUnsigned mappedAction url jsonBody)
  fork ("Logging Internal API Call") $ do
    ApiCallLogger.pushInternalApiCallDataToKafka "callOnStatusV2" "BPP" (req.onStatusReqContext.contextTransactionId <&> UUID.toText) (Just req) res

callOnCancelV2 ::
  ( HasFlowEnv m r '["internalEndPointHashMap" ::: HMS.HashMap BaseUrl BaseUrl],
    HasFlowEnv m r '["fabricGatewayBaseUrl" ::: BaseUrl],
    MonadFlow m,
    MonadCatch m,
    CoreMetrics m,
    HasHttpClientOptions r c,
    CacheFlow m r,
    EsqDBFlow m r,
    HasFlowEnv m r '["kafkaProducerTools" ::: KafkaProducerTools],
    HasFlowEnv m r '["ondcTokenHashMap" ::: HMS.HashMap KeyConfig TokenConfig]
  ) =>
  Spec.OnCancelReq ->
  RetryCfg ->
  Id Merchant.Merchant ->
  m ()
callOnCancelV2 req retryConfig merchantId = do
  bapUri' <- req.onCancelReqContext.contextBapUri & fromMaybeM (InternalError "BAP URI is not present in Ride Assigned request context.")
  bapUri <- parseBaseUrl bapUri'
  bppSubscriberId <- req.onCancelReqContext.contextBppId & fromMaybeM (InternalError "BPP ID is not present in Ride Assigned request context.")
  internalEndPointHashMap <- asks (.internalEndPointHashMap)
  res <-
    GatewayDispatch.dispatchAction
      merchantId
      BecknDomain.MOBILITY
      "on_cancel"
      (req.onCancelReqContext.contextBapId)
      req
      (withRetryConfig retryConfig $ callBecknAPIWithSignature' merchantId bppSubscriberId (show Context.ON_CANCEL) API.onCancelAPIV2 bapUri internalEndPointHashMap req)
      (\url mappedAction jsonBody -> withRetryConfig retryConfig $ callBecknAPIUnsigned mappedAction url jsonBody)
  fork ("Logging Internal API Call") $ do
    ApiCallLogger.pushInternalApiCallDataToKafka "callOnCancelV2" "BPP" (req.onCancelReqContext.contextTransactionId <&> UUID.toText) (Just req) res

callOnConfirmV2 ::
  ( HasFlowEnv m r '["nwAddress" ::: BaseUrl],
    HasFlowEnv m r '["ondcTokenHashMap" ::: HMS.HashMap KeyConfig TokenConfig],
    HasFlowEnv m r '["internalEndPointHashMap" ::: HMS.HashMap BaseUrl BaseUrl],
    HasFlowEnv m r '["fabricGatewayBaseUrl" ::: BaseUrl],
    HasHttpClientOptions r c,
    HasShortDurationRetryCfg r c,
    CoreMetrics m,
    MonadCatch m,
    EsqDBFlow m r,
    CacheFlow m r,
    HasFlowEnv m r '["kafkaProducerTools" ::: KafkaProducerTools]
  ) =>
  DM.Merchant ->
  Spec.Context ->
  Spec.ConfirmReqMessage ->
  DBC.BecknConfig ->
  m ()
callOnConfirmV2 transporter context content bppConfig = do
  let bppSubscriberId = getShortId $ transporter.subscriberId
  bapUri <- Utils.getContextBapUri context
  bapId <- Utils.getContextBapId context
  msgId <- Utils.getMessageId context
  city <- Utils.getContextCity context
  country <- Utils.getContextCountry context
  bppUri <- buildBppUrl transporter.id
  internalEndPointHashMap <- asks (.internalEndPointHashMap)
  txnId <- Utils.getTransactionId context
  ttl <- bppConfig.onConfirmTTLSec & fromMaybeM (InternalError "Invalid ttl") <&> Utils.computeTtlISO8601
  context_ <- ContextV2.buildContextV2 Context.ON_CONFIRM Context.MOBILITY msgId (Just txnId) bapId bapUri (Just bppSubscriberId) (Just bppUri) city country (Just ttl)
  let onConfirmReq = Spec.OnConfirmReq {onConfirmReqContext = context_, onConfirmReqError = Nothing, onConfirmReqMessage = Just content}
  res <-
    GatewayDispatch.dispatchAction
      transporter.id
      BecknDomain.MOBILITY
      "on_confirm"
      (onConfirmReq.onConfirmReqContext.contextBapId)
      onConfirmReq
      (withShortRetry $ callBecknAPIWithSignature' transporter.id bppSubscriberId (show Context.ON_CONFIRM) API.onConfirmAPIV2 bapUri internalEndPointHashMap onConfirmReq)
      (\url mappedAction jsonBody -> withShortRetry $ callBecknAPIUnsigned mappedAction url jsonBody)
  fork ("Logging Internal API Call") $ do
    ApiCallLogger.pushInternalApiCallDataToKafka "callOnConfirmV2" "BPP" (Just txnId) (Just onConfirmReq) res

buildBppUrl ::
  ( HasFlowEnv m r '["nwAddress" ::: BaseUrl]
  ) =>
  Id DM.Merchant ->
  m BaseUrl
buildBppUrl (Id transporterId) =
  asks (.nwAddress)
    <&> #baseUrlPath %~ (<> "/" <> T.unpack transporterId)

defaultDriverImagePresignedUrlExpiry :: Seconds
defaultDriverImagePresignedUrlExpiry = 3600

getQueryParam :: String -> String -> Maybe String
getQueryParam paramName url = do
  uri <- parseURI url
  let query = uriQuery uri
  let params = parseQueryParams query
  DL.lookup paramName params

parseQueryParams :: String -> [(String, String)]
parseQueryParams qs = DL.map parseParam (DL.filter (/= "") (splitOn '&' (DL.drop 1 qs)))
  where
    parseParam p = let (k, v) = DL.break (== '=') p in (k, DL.drop 1 v)

splitOn :: Char -> String -> [String]
splitOn _ "" = [""]
splitOn delim str =
  let (firstV, remainder) = DL.break (== delim) str
   in firstV : case NE.nonEmpty remainder of
        Nothing -> []
        Just remainderNE -> splitOn delim (NE.tail remainderNE)

-- | Pre-loaded context for rideAssignedCommon. The one-shot assign flow already holds
-- all of these from the accept request, so re-reading them here is wasted round trips —
-- and the rideDetails re-read is worse than waste: it is a replica read of a row this
-- same request created milliseconds earlier, i.e. a replica-lag abort waiting to
-- happen. Beckn callers pass noRideAssignedPrefetch and keep today's behavior.
data RideAssignedPrefetch = RideAssignedPrefetch
  { merchant :: Maybe DM.Merchant,
    driverInfo :: Maybe DDInfo.DriverInformation,
    driverStats :: Maybe DDriverStats.DriverStats,
    transporterConfig :: Maybe TransporterConfig,
    rideDetails :: Maybe DRD.RideDetails
  }

noRideAssignedPrefetch :: RideAssignedPrefetch
noRideAssignedPrefetch = RideAssignedPrefetch Nothing Nothing Nothing Nothing Nothing

rideAssignedCommon ::
  ( MonadFlow m,
    EsqDBFlow m r,
    EncFlow m r,
    HasHttpClientOptions r c,
    HasShortDurationRetryCfg r c,
    CacheFlow m r,
    HasField "modelNamesHashMap" r (HMS.HashMap Text Text),
    HasFlowEnv m r '["nwAddress" ::: BaseUrl],
    HasField "s3Env" r (S3.S3Env m),
    LT.HasLocationService m r,
    HasFlowEnv m r '["ondcTokenHashMap" ::: HMS.HashMap KeyConfig TokenConfig],
    HasFlowEnv m r '["fabricGatewayBaseUrl" ::: BaseUrl],
    HasFlowEnv m r '["internalEndPointHashMap" ::: HMS.HashMap BaseUrl BaseUrl],
    HasFlowEnv m r '["kafkaProducerTools" ::: KafkaProducerTools]
  ) =>
  DRB.Booking ->
  SRide.Ride ->
  DP.Person ->
  DVeh.Vehicle ->
  m DOU.OnUpdateBuildReq
rideAssignedCommon = rideAssignedCommonPrefetched noRideAssignedPrefetch

rideAssignedCommonPrefetched ::
  ( MonadFlow m,
    EsqDBFlow m r,
    EncFlow m r,
    HasHttpClientOptions r c,
    HasShortDurationRetryCfg r c,
    CacheFlow m r,
    HasField "modelNamesHashMap" r (HMS.HashMap Text Text),
    HasFlowEnv m r '["nwAddress" ::: BaseUrl],
    HasField "s3Env" r (S3.S3Env m),
    LT.HasLocationService m r,
    HasFlowEnv m r '["ondcTokenHashMap" ::: HMS.HashMap KeyConfig TokenConfig],
    HasFlowEnv m r '["fabricGatewayBaseUrl" ::: BaseUrl],
    HasFlowEnv m r '["internalEndPointHashMap" ::: HMS.HashMap BaseUrl BaseUrl],
    HasFlowEnv m r '["kafkaProducerTools" ::: KafkaProducerTools]
  ) =>
  RideAssignedPrefetch ->
  DRB.Booking ->
  SRide.Ride ->
  DP.Person ->
  DVeh.Vehicle ->
  m DOU.OnUpdateBuildReq
rideAssignedCommonPrefetched prefetch booking ride driver veh = do
  isValueAddNP <- CValueAddNP.isValueAddNP booking.bapId
  let estimateId = booking.estimateId <&> getId
  merchant <-
    maybe
      (CQM.findById booking.providerId >>= fromMaybeM (MerchantNotFound booking.providerId.getId))
      pure
      prefetch.merchant
  driverInfo <- maybe (QDI.findById (cast ride.driverId) >>= fromMaybeM DriverInfoNotFound) pure prefetch.driverInfo
  driverStats <- maybe (QDriverStats.findById ride.driverId >>= fromMaybeM DriverInfoNotFound) pure prefetch.driverStats
  bppConfig <- QBC.findByMerchantIdDomainAndVehicle merchant.id "MOBILITY" (Utils.mapServiceTierToCategory booking.vehicleServiceTier) >>= fromMaybeM (InternalError "Beckn Config not found")
  mbTransporterConfig <-
    maybe
      (getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = booking.merchantOperatingCityId.getId}) Nothing) -- these two lines just for backfilling driver vehicleModel from idfy TODO: remove later
      (pure . Just)
      prefetch.transporterConfig
  paymentMethodInfo <- DMPM.resolveBookingPaymentMethodInfo booking
  let paymentUrl = Nothing
  vehicle <-
    case mbTransporterConfig of
      Just transporterConfig ->
        if transporterConfig.refillVehicleModel
          then do
            reffiledVeh <- refillVehicleModel
            pure $
              case reffiledVeh of
                Right reffiledVeh' -> reffiledVeh'
                Left _ -> veh
          else pure veh
      Nothing -> pure veh
  riderDetails <- maybe (return Nothing) (runInReplica . QRD.findById) booking.riderId
  riderPhone <- fmap (fmap (.mobileNumber)) (traverse decrypt riderDetails)
  rideDetails <-
    maybe
      (runInReplica $ QRideDetails.findById ride.id >>= fromMaybeM (RideNotFound ride.id.getId))
      pure
      prefetch.rideDetails
  let bookingDetails = ACL.BookingDetails {..}
  -- resp <- try @_ @SomeException (fetchAndCacheAadhaarImage driver driverInfo)
  -- A value-add BAP resolves the S3 path of the driver's profile photo through its own media endpoint. Every other BAP gets a
  -- pre-signed S3 url of the latest VALID selfie from the image table, expiring after transporterConfig.driverImagePresignedUrlExpiry.
  image <-
    if isValueAddNP
      then fmap join . forM driver.faceImageId $ \mediaId -> do
        mbMediaEntry <- runInReplica $ MFQuery.findById mediaId
        case mbMediaEntry >>= \mediaEntry -> getQueryParam "filePath" (Text.unpack mediaEntry.url) of
          Just imagePath -> pure $ Just (Text.pack imagePath)
          Nothing -> do
            logError $ "Driver image does not exist for driverId: " <> driver.id.getId <> ", mediaFileId: " <> mediaId.getId
            pure Nothing
      else do
        mbSelfie <- runInReplica $ QImage.findByPersonIdImageTypeAndValidationStatus driver.id DIT.ProfilePhoto DImage.APPROVED
        fmap join . forM mbSelfie $ \selfie -> do
          let urlExpiry = fromMaybe defaultDriverImagePresignedUrlExpiry (mbTransporterConfig >>= (.driverImagePresignedUrlExpiry))
          presignedUrlResult <- withTryCatch "S3:generateDownloadUrl:driverImage" $ S3.generateDownloadUrl (Text.unpack selfie.s3Path) urlExpiry
          case presignedUrlResult of
            Right presignedUrl -> pure $ Just presignedUrl
            Left err -> do
              logError $ "Unable to generate pre-signed driver image url for driverId: " <> driver.id.getId <> ", error: " <> show err
              pure Nothing

  -- let image = join (eitherToMaybe resp)
  isDriverBirthDay <- maybe (return False) (checkIsDriverBirthDay mbTransporterConfig) driverInfo.driverDob
  let isFreeRide = False
  isAlreadyFav <- do
    isAlreadyFav' <- SQR.checkRiderFavDriver (fromMaybe "" booking.riderId) ride.driverId True
    case isAlreadyFav' of
      Just _ -> pure True
      Nothing -> pure False
  let favCount = driverStats.favRiderCount
  let isSafetyPlus = booking.isSafetyPlus
  driverAccountId <-
    if ride.onlinePayment && isValueAddNP
      then do
        mDriverBankAccount <-
          QFDA.resolveFinanceFleetOwner ride.driverId ride.fleetOwnerId >>= \case
            Just fleetOwnerId -> QDBA.findByPrimaryKey fleetOwnerId
            Nothing -> QDBA.findByPrimaryKey ride.driverId
        return $ (.accountId) <$> mDriverBankAccount
      else pure Nothing
  let isTierUpgradeFeatureEnabled = fromMaybe False (mbTransporterConfig >>= (.enableTierUpgradeFeature))
  (isTierUpgrade, assignedServiceTierType, assignedServiceTierName, upgradedToAcTier) <-
    case (isTierUpgradeFeatureEnabled, mbTransporterConfig) of
      (True, Just transporterConfig) -> do
        let bookedTier = booking.vehicleServiceTier
        cityTiers <- CQVST.findAllByMerchantOpCityIdInRideFlow booking.merchantOperatingCityId Nothing
        supportedServiceTiers <- CQFP.findSupportedServiceTiersByMerchantOpCityId booking.merchantOperatingCityId
        now <- getCurrentTime
        let mbBookedCfg = DL.find (\t -> t.serviceTierType == bookedTier) cityTiers
            (_acWorking, mbAssignedCfg, _isVehicleSupported) =
              SVST.getDriverDefaultSupportedServiceTier vehicle driverInfo transporterConfig supportedServiceTiers cityTiers now
            isUpgrade = fromMaybe False $ do
              a <- mbAssignedCfg
              b <- mbBookedCfg
              pure (a.priority < b.priority)
        logInfo $
          "tierUpgradeCheck ride=" <> ride.id.getId
            <> " booking.vehicleServiceTier="
            <> show bookedTier
            <> " vehicle.variant="
            <> show vehicle.variant
            <> " mbBookedCfg="
            <> show ((\t -> (t.serviceTierType, t.name, t.priority)) <$> mbBookedCfg)
            <> " mbAssignedCfg="
            <> show ((\t -> (t.serviceTierType, t.name, t.priority)) <$> mbAssignedCfg)
            <> " isTierUpgrade="
            <> show isUpgrade
        pure
          ( isUpgrade,
            if isUpgrade then (show . (.serviceTierType)) <$> mbAssignedCfg else Nothing,
            if isUpgrade then (.name) <$> mbAssignedCfg else Nothing,
            isUpgrade && (DVST.isAirConditioned =<< mbAssignedCfg) == Just True
          )
      _ -> pure (False, Nothing, Nothing, False)
  betterDriverAbortRadiusMeters <- forM (mbTransporterConfig >>= (.betterDriverSearchMaxRadiusMeters)) $ \searchRadius -> highPrecMetersToMeters <$> betterDriverCutoffRadius searchRadius (mbTransporterConfig >>= (.betterDriverProximityAbortRadiusMeters)) booking ride.driverId
  -- The AC fee, for when the rider may ask for AC: only a value-add NP gets the tags. A free tier upgrade doesn't stop
  -- it, even to an AC tier: that is only a label on the ride, and the booking stays on its non-AC tier.
  acUpgradeOffer <- if isValueAddNP then SAcUpgrade.offerAcUpgrade booking ride else pure Nothing
  whenJust acUpgradeOffer $ \charge ->
    when upgradedToAcTier . logInfo $
      "AC upgrade offered on a ride with a free upgrade to an AC tier: rideId=" <> ride.id.getId
        <> " bookingId="
        <> booking.id.getId
        <> " bookedTier="
        <> show booking.vehicleServiceTier
        <> " assignedTier="
        <> fromMaybe "" assignedServiceTierType
        <> " charge="
        <> show charge
  pure $ (if ride.status == SRide.UPCOMING then ACL.ScheduledRideAssignedBuildReq else ACL.RideAssignedBuildReq) ACL.DRideAssignedReq {vehicleAge = rideDetails.vehicleAge, ..}
  where
    extractRCManufacturerModel :: Idfy.VerificationResponse -> Maybe Text
    extractRCManufacturerModel (Idfy.VerificationResponse idfyResp) = do
      res <- Idfy.result idfyResp
      case res of
        Idfy.RCResult (Idfy.ExtractionOutput rcOut) -> Idfy.manufacturer_model rcOut
        _ -> Nothing

    refillKey = "REFILLED_" <> ride.driverId.getId
    updateVehicle DVeh.Vehicle {..} newModel = DVeh.Vehicle {model = newModel, ..}
    refillVehicleModel = try @_ @SomeException do
      -- TODO: remove later
      mbIsRefilledToday :: Maybe Bool <- Hedis.get refillKey
      case mbIsRefilledToday of
        Just True -> Hedis.expire refillKey 86400 $> veh
        _ -> do
          driverVehicleIdfyResponse <-
            find
              ( \a ->
                  let mbRegNo =
                        do
                          Idfy.VerificationResponse idfyResp <-
                            (A.decode . TLE.encodeUtf8 . TL.fromStrict) =<< a.idfyResponse
                          res <- Idfy.result idfyResp
                          case res of
                            Idfy.RCResult (Idfy.ExtractionOutput Idfy.RCVerificationOutput {Idfy.registration_number = mbReg}) -> mbReg
                            _ -> Nothing
                   in maybe False (== veh.registrationNo) mbRegNo
              )
              <$> QIV.findAllByDriverIdAndDocType ride.driverId (docTypeToText DIT.VehicleRegistrationCertificate)

          newVehicle <-
            (flip $ maybe (pure veh))
              ( do
                  resp <- (A.decode . TLE.encodeUtf8 . TL.fromStrict) =<< (.idfyResponse) =<< driverVehicleIdfyResponse
                  extractRCManufacturerModel resp
              )
              $ \newModel -> do
                modelNamesHashMap <- asks (.modelNamesHashMap)
                let modelValueToUpdate = fromMaybe "" $ HMS.lookup newModel modelNamesHashMap
                if modelValueToUpdate == veh.model
                  then pure veh
                  else QVeh.updateVehicleModel modelValueToUpdate ride.driverId $> updateVehicle veh modelValueToUpdate
          Hedis.setExp refillKey True 86400
          pure newVehicle

    checkIsDriverBirthDay mbTransporterConfig driverBirthDate = do
      case mbTransporterConfig of
        Just tc -> do
          let (_, birthMonth, birthDay) = toGregorian $ utctDay driverBirthDate
          currentLocalTime <- getLocalCurrentTime tc.timeDiffFromUtc
          let (_, curMonth, curDay) = toGregorian $ utctDay currentLocalTime
          return (birthMonth == curMonth && birthDay == curDay)
        Nothing -> return False

buildOnConfirmMessage ::
  ( MonadFlow m,
    EsqDBFlow m r,
    EncFlow m r,
    HasHttpClientOptions r c,
    HasShortDurationRetryCfg r c,
    CacheFlow m r,
    HasField "modelNamesHashMap" r (HMS.HashMap Text Text),
    HasFlowEnv m r '["nwAddress" ::: BaseUrl],
    HasField "s3Env" r (S3.S3Env m),
    LT.HasLocationService m r,
    HasFlowEnv m r '["ondcTokenHashMap" ::: HMS.HashMap KeyConfig TokenConfig],
    HasFlowEnv m r '["fabricGatewayBaseUrl" ::: BaseUrl],
    HasFlowEnv m r '["internalEndPointHashMap" ::: HMS.HashMap BaseUrl BaseUrl],
    HasFlowEnv m r '["kafkaProducerTools" ::: KafkaProducerTools]
  ) =>
  DRB.Booking ->
  SRide.Ride ->
  DP.Person ->
  DVeh.Vehicle ->
  DTMT.TransporterConfig ->
  m Spec.ConfirmReqMessage
buildOnConfirmMessage booking ride driver veh transporterConfig = do
  rideAssignedBuildReq <- rideAssignedCommon booking ride driver veh
  becknConfig <- QBC.findByMerchantIdDomainAndVehicle booking.providerId "MOBILITY" (Utils.mapServiceTierToCategory booking.vehicleServiceTier) >>= fromMaybeM (InternalError "Beckn Config not found")
  farePolicy <- SFP.getFarePolicyByEstOrQuoteIdWithoutFallback booking.quoteId
  onConfirmMessage' <- fromJust <$> TFOU.mkOnUpdateMessageV2 booking rideAssignedBuildReq farePolicy becknConfig
  -- ONDC scheduled-ride pilot: see OSRCommon.applyOndcScheduledRideAssignedOrderOverrides above.
  -- transporterConfig is passed in by the caller (API.Beckn.Confirm), which
  -- already has it -- not re-fetched here.
  let isOndcScheduledRideSupportEnabled = fromMaybe False transporterConfig.enableOndcScheduledRideSupport
  onConfirmMessage <-
    if isOndcScheduledRideSupportEnabled
      then do
        orderWithOverrides <- OSRCommon.applyOndcScheduledRideAssignedOrderOverrides booking.isScheduled booking.quoteId False booking.addOnData (Spec.confirmReqMessageOrder onConfirmMessage')
        pure onConfirmMessage' {Spec.confirmReqMessageOrder = orderWithOverrides}
      else pure onConfirmMessage'
  let generatedMsg = A.encode onConfirmMessage
  logDebug $ "ride assigned on_confirm request bppv2: " <> T.pack (show generatedMsg)
  pure onConfirmMessage

sendOnConfirmToBAP ::
  ( MonadFlow m,
    EsqDBFlow m r,
    EncFlow m r,
    HasHttpClientOptions r c,
    HasShortDurationRetryCfg r c,
    CacheFlow m r,
    HasField "modelNamesHashMap" r (HMS.HashMap Text Text),
    HasFlowEnv m r '["nwAddress" ::: BaseUrl],
    HasField "s3Env" r (S3.S3Env m),
    LT.HasLocationService m r,
    HasFlowEnv m r '["ondcTokenHashMap" ::: HMS.HashMap KeyConfig TokenConfig],
    HasFlowEnv m r '["internalEndPointHashMap" ::: HMS.HashMap BaseUrl BaseUrl],
    HasFlowEnv m r '["fabricGatewayBaseUrl" ::: BaseUrl],
    HasFlowEnv m r '["kafkaProducerTools" ::: KafkaProducerTools],
    HasFlowEnv m r '["enforceSecurityChecks" ::: Bool]
  ) =>
  DRB.Booking ->
  SRide.Ride ->
  DP.Person ->
  DVeh.Vehicle ->
  DM.Merchant ->
  Spec.Context ->
  DTMT.TransporterConfig ->
  m ()
sendOnConfirmToBAP booking ride driver veh transporter context transporterConfig = do
  transactionId <- Utils.getTransactionId context
  let bppId = context.contextBppId
      txnId = Just transactionId
  bapId <- Utils.getContextBapId context
  callbackUrl <- Utils.getRequestCallbackBapUri context >>= (`Utils.getBookingBapUri` booking)
  bppUri <- Utils.getContextBppUri context
  msgId <- Utils.getMessageId context
  city <- Utils.getContextCity context
  country <- Utils.getContextCountry context
  context' <- ContextV2.buildContextV2 Context.CONFIRM Context.MOBILITY msgId txnId bapId callbackUrl bppId bppUri city country (Just "PT2M")
  let vehicleCategory = Utils.mapServiceTierToCategory booking.vehicleServiceTier
  becknConfig <- QBC.findByMerchantIdDomainAndVehicle transporter.id (show Context.MOBILITY) vehicleCategory >>= fromMaybeM (InternalError "Beckn Config not found")
  onConfirmMessage <- buildOnConfirmMessage booking ride driver veh transporterConfig
  void $ callOnConfirmV2 transporter context' onConfirmMessage becknConfig

sendRideAssignedUpdateToBAP ::
  ( MonadFlow m,
    EsqDBFlow m r,
    EncFlow m r,
    HasHttpClientOptions r c,
    HasShortDurationRetryCfg r c,
    CacheFlow m r,
    HasField "modelNamesHashMap" r (HMS.HashMap Text Text),
    HasFlowEnv m r '["nwAddress" ::: BaseUrl],
    HasField "s3Env" r (S3.S3Env m),
    LT.HasLocationService m r,
    HasFlowEnv m r '["ondcTokenHashMap" ::: HMS.HashMap KeyConfig TokenConfig],
    HasFlowEnv m r '["internalEndPointHashMap" ::: HMS.HashMap BaseUrl BaseUrl],
    HasFlowEnv m r '["kafkaProducerTools" ::: KafkaProducerTools],
    HasFlowEnv m r '["maxNotificationShards" ::: Int],
    HasFlowEnv m r '["fabricGatewayBaseUrl" ::: BaseUrl],
    Hedis.HedisLTSFlowEnv r
  ) =>
  DRB.Booking ->
  SRide.Ride ->
  DP.Person ->
  DVeh.Vehicle ->
  m ()
sendRideAssignedUpdateToBAP booking ride driver veh = do
  merchant <-
    CQM.findById booking.providerId
      >>= fromMaybeM (MerchantNotFound booking.providerId.getId)
  retryConfig <- asks (.shortDurationRetryCfg)
  rideAssignedBuildReq <- rideAssignedCommon booking ride driver veh
  rideAssignedMsgV2' <- ACL.buildOnUpdateMessageV2 merchant booking Nothing rideAssignedBuildReq
  -- Applies the ride-assigned ONDC overrides via OSRCommon.applyOndcScheduledRideOrderOverridesIfEnabled, gated on booking.isScheduled, since pilot merchants need them on this push too.
  patchedOnUpdateReqMessage <- OSRCommon.applyOndcScheduledRideOrderOverridesIfEnabled booking.merchantOperatingCityId booking.isScheduled booking.quoteId False booking.addOnData rideAssignedMsgV2'.onUpdateReqMessage
  let rideAssignedMsgV2 = rideAssignedMsgV2' {Spec.onUpdateReqMessage = patchedOnUpdateReqMessage}
  logDebug $ "ride assigned on_update request bppv2: " <> T.pack (show (A.encode rideAssignedMsgV2))
  void $ callOnUpdateV2 rideAssignedMsgV2 retryConfig merchant.id

-- | Activation push for 3P BAPs, which NACK a repeat of the RIDE_ASSIGNED on_update sent at accept. Same order body, only the fulfillment state swapped.
sendRideEnroutePickupStatusToBAP ::
  ( MonadFlow m,
    EsqDBFlow m r,
    EncFlow m r,
    HasHttpClientOptions r c,
    HasShortDurationRetryCfg r c,
    CacheFlow m r,
    HasField "modelNamesHashMap" r (HMS.HashMap Text Text),
    HasFlowEnv m r '["nwAddress" ::: BaseUrl],
    HasField "s3Env" r (S3.S3Env m),
    LT.HasLocationService m r,
    HasFlowEnv m r '["ondcTokenHashMap" ::: HMS.HashMap KeyConfig TokenConfig],
    HasFlowEnv m r '["internalEndPointHashMap" ::: HMS.HashMap BaseUrl BaseUrl],
    HasFlowEnv m r '["kafkaProducerTools" ::: KafkaProducerTools],
    HasFlowEnv m r '["fabricGatewayBaseUrl" ::: BaseUrl],
    Hedis.HedisLTSFlowEnv r
  ) =>
  DRB.Booking ->
  SRide.Ride ->
  DP.Person ->
  DVeh.Vehicle ->
  m ()
sendRideEnroutePickupStatusToBAP booking ride driver veh = do
  merchant <-
    CQM.findById booking.providerId
      >>= fromMaybeM (MerchantNotFound booking.providerId.getId)
  retryConfig <- asks (.shortDurationRetryCfg)
  rideAssignedBuildReq <- rideAssignedCommon booking ride driver veh
  rideAssignedMsgV2 <- ACL.buildOnUpdateMessageV2 merchant booking Nothing rideAssignedBuildReq
  enrouteMsgV2' <- OSROnStatus.ondcScheduledRideOnStatusMessageBuild booking.isScheduled booking.quoteId booking.addOnData rideAssignedMsgV2
  let enrouteMsgV2 = enrouteMsgV2' {Spec.onStatusReqMessage = patchEnrouteState <$> enrouteMsgV2'.onStatusReqMessage}
  logDebug $ "ride enroute pickup on_status request bppv2: " <> T.pack (show (A.encode enrouteMsgV2))
  void $ callOnStatusV2 enrouteMsgV2 retryConfig merchant.id
  where
    patchEnrouteState msg = msg {Spec.confirmReqMessageOrder = OSRCommon.overrideOrderFulfillmentStateCode Enums.RIDE_ENROUTE_PICKUP msg.confirmReqMessageOrder}

-- | Outside both pushes, since the driver must be told whichever one the BAP gets.
notifyDriverOnScheduledRideAssigned ::
  ( ServiceFlow m r,
    CacheFlow m r,
    EsqDBFlow m r,
    HasFlowEnv m r '["maxNotificationShards" ::: Int],
    Hedis.HedisFlow m r,
    Hedis.HedisLTSFlowEnv r
  ) =>
  DRB.Booking ->
  SRide.Ride ->
  DP.Person ->
  m ()
notifyDriverOnScheduledRideAssigned booking ride driver = do
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = booking.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound booking.merchantOperatingCityId.getId)
  content <- Notify.buildMerchantPNContentWithFallback booking.merchantOperatingCityId driver.language DriverPush_Ride_Assigned [("startTime", Notify.showLocalTime transporterConfig.timeDiffFromUtc booking.startTime)] (notificationTitle, message transporterConfig.timeDiffFromUtc booking)
  Notify.notifyDriverWithProviders booking.merchantOperatingCityId notificationType content driver driver.deviceToken (Just ride.id) (Notify.RideAssignedNotificationData {isAutoAccepted = fromMaybe False booking.isAutoAccepted, offerFareSplit = Nothing})
  where
    notificationType = Notification.DRIVER_ASSIGNMENT
    notificationTitle = "Driver has been assigned the ride!"
    message timeDiffFromUtc uBooking =
      cs $
        unwords
          [ "You have been assigned a ride for",
            cs (Notify.showLocalTime timeDiffFromUtc uBooking.startTime) <> ".",
            "Check the app for more details."
          ]

sendRideStartedUpdateToBAP ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    EsqDBReplicaFlow m r,
    EncFlow m r,
    HasHttpClientOptions r c,
    HasLongDurationRetryCfg r c,
    HasFlowEnv m r '["nwAddress" ::: BaseUrl],
    HasFlowEnv m r '["ondcTokenHashMap" ::: HMS.HashMap KeyConfig TokenConfig],
    HasFlowEnv m r '["internalEndPointHashMap" ::: HMS.HashMap BaseUrl BaseUrl],
    HasFlowEnv m r '["kafkaProducerTools" ::: KafkaProducerTools],
    HasFlowEnv m r '["fabricGatewayBaseUrl" ::: BaseUrl],
    Hedis.HedisLTSFlowEnv r,
    Alloc.SchedulerJobFlow r
  ) =>
  DRB.Booking ->
  SRide.Ride ->
  Maybe Maps.LatLong ->
  m ()
sendRideStartedUpdateToBAP booking ride tripStartLocation = do
  isValueAddNP <- CValueAddNP.isValueAddNP booking.bapId
  merchant <-
    CQM.findById booking.providerId
      >>= fromMaybeM (MerchantNotFound booking.providerId.getId)
  bppConfig <- QBC.findByMerchantIdDomainAndVehicle merchant.id "MOBILITY" (Utils.mapServiceTierToCategory booking.vehicleServiceTier) >>= fromMaybeM (InternalError "Beckn Config not found")
  driver <- QPerson.findById ride.driverId >>= fromMaybeM (PersonNotFound ride.driverId.getId)
  driverStats <- QDriverStats.findById ride.driverId >>= fromMaybeM DriverInfoNotFound
  vehicle <- QVeh.findById ride.driverId >>= fromMaybeM (DriverWithoutVehicle ride.driverId.getId)
  paymentMethodInfo <- DMPM.resolveBookingPaymentMethodInfo booking
  riderDetails <- maybe (return Nothing) (runInReplica . QRD.findById) booking.riderId
  riderPhone <- fmap (fmap (.mobileNumber)) (traverse decrypt riderDetails)
  let paymentUrl = Nothing
      bookingDetails = ACL.BookingDetails {..}
      estimateId = booking.estimateId <&> (.getId)
      rideStartedBuildReq = ACL.RideStartedReq ACL.DRideStartedReq {..}
  retryConfig <- asks (.longDurationRetryCfg)
  rideStartedMsgV2' <- ACL.buildOnStatusReqV2 merchant booking rideStartedBuildReq Nothing
  -- Applies the same overrides via OSRCommon.applyOndcScheduledRideOrderOverridesIfEnabled, since this push's order builder has the same ONDC compliance gaps as the ride-assigned push.
  patchedOnStatusReqMessage <- OSRCommon.applyOndcScheduledRideOrderOverridesIfEnabled booking.merchantOperatingCityId booking.isScheduled booking.quoteId True booking.addOnData rideStartedMsgV2'.onStatusReqMessage
  let rideStartedMsgV2 = rideStartedMsgV2' {Spec.onStatusReqMessage = patchedOnStatusReqMessage}
  fork "FleetEngine: trip enroute to dropoff on ride started" $ FleetEngine.notifyRideStarted booking ride
  void $ callOnStatusV2 rideStartedMsgV2 retryConfig merchant.id

-- | on_status body shared by the status reply and the invoice push, including the scheduled-ride override.
prepareOnStatusReqV2 ::
  ( MonadFlow m,
    EsqDBFlow m r,
    EncFlow m r,
    CacheFlow m r,
    HasFlowEnv m r '["nwAddress" ::: BaseUrl]
  ) =>
  DM.Merchant ->
  DRB.Booking ->
  ACL.OnStatusBuildReq ->
  Maybe Text ->
  m Spec.OnStatusReq
prepareOnStatusReqV2 merchant booking info mbMessageId = do
  onStatusReq <- ACL.buildOnStatusReqV2 merchant booking info mbMessageId
  let dStatusRes = ACL.DStatusRes {transporter = merchant, booking, info}
  transporterConfig <-
    getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = booking.merchantOperatingCityId.getId}) Nothing
      >>= fromMaybeM (TransporterConfigDoesNotExist booking.merchantOperatingCityId.getId)
  if fromMaybe False transporterConfig.enableOndcScheduledRideSupport
    then OSROnStatus.ondcScheduledRideStatusReqBuild dStatusRes onStatusReq
    else pure onStatusReq

data StoredInvoiceOnStatus = InvoiceOnStatusSent | InvoiceOnStatusWaiting | InvoiceOnStatusSkipped
  deriving (Eq, Show)

type StoredInvoiceOnStatusFlow m r c =
  ( CacheFlow m r,
    EsqDBFlow m r,
    EsqDBReplicaFlow m r,
    EncFlow m r,
    MonadFlow m,
    MonadTime m,
    MonadCatch m,
    CoreMetrics m,
    HasHttpClientOptions r c,
    HasShortDurationRetryCfg r c,
    HasFlowEnv m r '["nwAddress" ::: BaseUrl],
    HasFlowEnv m r '["ondcTokenHashMap" ::: HMS.HashMap KeyConfig TokenConfig],
    HasFlowEnv m r '["internalEndPointHashMap" ::: HMS.HashMap BaseUrl BaseUrl],
    HasFlowEnv m r '["kafkaProducerTools" ::: KafkaProducerTools],
    HasFlowEnv m r '["fabricGatewayBaseUrl" ::: BaseUrl],
    Hedis.HedisFlow m r,
    FinanceBeamFlow.BeamFlow m r,
    HasField "s3Env" r (S3.S3Env m)
  )

-- | Unsolicited on_status once the invoice PDF is stored, so an external BAP gets the
--   presigned URL without calling status. A value-add BAP (our rider-app) already
--   finished the ride and rejects a late completed or cancelled on_status, so that
--   push is skipped. Waiting while the booking link or the ride row is not visible
--   yet (the PDF job is enqueued just before that link is written).
sendStoredInvoiceOnStatus ::
  forall m r c.
  StoredInvoiceOnStatusFlow m r c =>
  Id FinanceInvoice.Invoice ->
  UTCTime ->
  (DRB.Booking -> DRide.Ride -> Text -> m ACL.OnStatusBuildReq) ->
  (DRB.Booking -> Maybe DRide.Ride -> Text -> m ACL.OnStatusBuildReq) ->
  m StoredInvoiceOnStatus
sendStoredInvoiceOnStatus invoiceId jobCreatedAt onCompleted onCancelled = do
  now <- getCurrentTime
  let stillWaiting = diffUTCTime now jobCreatedAt < invoiceOnStatusWaitCap
      waitOrSkip = if stillWaiting then InvoiceOnStatusWaiting else InvoiceOnStatusSkipped
  mbInv <- QFInvoice.findById invoiceId
  case mbInv >>= (.referenceId) of
    Nothing -> pure InvoiceOnStatusSkipped
    Just bookingIdText -> do
      mbBooking <- QRB.findById (Id bookingIdText)
      case mbBooking of
        Nothing -> pure InvoiceOnStatusSkipped
        Just booking -> do
          -- Our rider-app is a value-add BAP and does not accept this callback.
          valueAddBap <- CValueAddNP.isValueAddNP booking.bapId
          if valueAddBap
            then pure InvoiceOnStatusSkipped
            else -- Not linked yet: either Nothing, or still the earlier cancellation invoice of a
            -- reallocated booking. EndRide writes the link right after enqueueing, so wait
            -- (bounded by the cap) instead of dropping the push.

              if booking.financeInvoiceId /= Just invoiceId.getId
                then pure waitOrSkip
                else do
                  mbUrl <- InvoiceDocument.presignStoredInvoicePdf invoiceId
                  case mbUrl of
                    Nothing -> pure waitOrSkip
                    Just url -> do
                      mbRide <- QRide.findOneByBookingId booking.id
                      case mbRide of
                        Just ride
                          | ride.status == DRide.COMPLETED -> deliver booking =<< onCompleted booking ride url
                          | ride.status == DRide.CANCELLED ->
                            if booking.status `elem` [DRB.REALLOCATED, DRB.RESCHEDULED]
                              then pure InvoiceOnStatusSkipped
                              else deliver booking =<< onCancelled booking (Just ride) url
                          -- Booking is already completed; the ride row has not caught up.
                          | booking.status == DRB.COMPLETED -> pure waitOrSkip
                          -- A newer ride in NEW / UPCOMING / INPROGRESS will never carry this invoice.
                          | otherwise -> pure InvoiceOnStatusSkipped
                        Nothing
                          | booking.status == DRB.CANCELLED -> deliver booking =<< onCancelled booking Nothing url
                          | otherwise -> pure waitOrSkip
  where
    invoiceOnStatusWaitCap :: NominalDiffTime
    invoiceOnStatusWaitCap = 120
    sentKey = "InvoiceOnStatusSent:" <> invoiceId.getId
    inflightKey = "InvoiceOnStatusInflight:" <> invoiceId.getId
    -- Covers callOnStatusV2 on the short retry config (3 retries, 4s + 8s + 16s) plus the
    -- request itself, so a live send is not claimed twice. A dead worker leaves only this
    -- key, and the job waits until it expires.
    inflightTtl = 120
    sentTtl = 24 * 3600
    keyPresent key = isJust <$> (Hedis.get key :: m (Maybe Bool))
    deliver booking info = do
      alreadySent <- keyPresent sentKey
      if alreadySent
        then pure InvoiceOnStatusSent
        else do
          claimed <- Hedis.setNxExpire inflightKey inflightTtl True
          if claimed
            then
              ( do
                  -- The sent marker can land between the first read and this claim.
                  sentWhileClaiming <- keyPresent sentKey
                  if sentWhileClaiming
                    then do
                      void $ Hedis.del inflightKey
                      pure InvoiceOnStatusSent
                    else send
              )
                `Catch.onException` void (Hedis.del inflightKey)
            else do
              -- setNxExpire returns False for an existing key and for a swallowed Redis error.
              inFlight <- keyPresent inflightKey
              if inFlight
                then pure InvoiceOnStatusWaiting
                else do
                  sentNow <- keyPresent sentKey
                  if sentNow
                    then pure InvoiceOnStatusSent
                    else throwError $ InternalError $ "Invoice on_status claim failed for " <> invoiceId.getId
      where
        send = do
          merchant <- CQM.findById booking.providerId >>= fromMaybeM (MerchantNotFound booking.providerId.getId)
          onStatusReq <- prepareOnStatusReqV2 merchant booking info Nothing
          retryConfig <- asks (.shortDurationRetryCfg)
          void $ callOnStatusV2 onStatusReq retryConfig merchant.id
          marked <- Hedis.setNxExpire sentKey sentTtl True
          sent <- if marked then pure True else keyPresent sentKey
          unless sent $ throwError $ InternalError $ "Invoice on_status sent marker failed for " <> invoiceId.getId
          void $ Hedis.del inflightKey
          pure InvoiceOnStatusSent

sendRideEstimatedEndTimeRangeUpdateToBAP ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    EncFlow m r,
    HasHttpClientOptions r c,
    HasLongDurationRetryCfg r c,
    HasFlowEnv m r '["nwAddress" ::: BaseUrl],
    HasFlowEnv m r '["ondcTokenHashMap" ::: HMS.HashMap KeyConfig TokenConfig],
    HasFlowEnv m r '["internalEndPointHashMap" ::: HMS.HashMap BaseUrl BaseUrl],
    HasFlowEnv m r '["kafkaProducerTools" ::: KafkaProducerTools],
    HasFlowEnv m r '["fabricGatewayBaseUrl" ::: BaseUrl],
    Hedis.HedisLTSFlowEnv r
  ) =>
  DRB.Booking ->
  SRide.Ride ->
  m ()
sendRideEstimatedEndTimeRangeUpdateToBAP booking ride = do
  isValueAddNP <- CValueAddNP.isValueAddNP booking.bapId
  merchant <-
    CQM.findById booking.providerId
      >>= fromMaybeM (MerchantNotFound booking.providerId.getId)
  bppConfig <- QBC.findByMerchantIdDomainAndVehicle merchant.id "MOBILITY" (Utils.mapServiceTierToCategory booking.vehicleServiceTier) >>= fromMaybeM (InternalError "Beckn Config not found")
  driver <- QPerson.findById ride.driverId >>= fromMaybeM (PersonNotFound ride.driverId.getId)
  driverStats <- QDriverStats.findById ride.driverId >>= fromMaybeM DriverInfoNotFound
  vehicle <- QVeh.findById ride.driverId >>= fromMaybeM (DriverWithoutVehicle ride.driverId.getId)
  paymentMethodInfo <- DMPM.resolveBookingPaymentMethodInfo booking
  riderDetails <- maybe (return Nothing) (runInReplica . QRD.findById) booking.riderId
  riderPhone <- fmap (fmap (.mobileNumber)) (traverse decrypt riderDetails)
  let paymentUrl = Nothing
      bookingDetails = ACL.BookingDetails {..}
      endEstimateTimeRangeBuildReq = DOU.RideEstimatedEndTimeRangeBuildReq DOU.DRideEstimatedEndTimeRangeReq {..}
  retryConfig <- asks (.longDurationRetryCfg)
  endEstimateTimeRangeMsgV2 <- ACL.buildOnUpdateMessageV2 merchant booking Nothing endEstimateTimeRangeBuildReq
  void $ callOnUpdateV2 endEstimateTimeRangeMsgV2 retryConfig merchant.id

buildVehicleFromRideDetailsSnapshot :: DRB.Booking -> SRide.Ride -> DRD.RideDetails -> DVeh.Vehicle
buildVehicleFromRideDetailsSnapshot booking ride rideDetails =
  DVeh.Vehicle
    { driverId = ride.driverId,
      merchantId = booking.providerId,
      merchantOperatingCityId = Just booking.merchantOperatingCityId,
      registrationNo = rideDetails.vehicleNumber,
      color = fromMaybe "" rideDetails.vehicleColor,
      model = fromMaybe "" rideDetails.vehicleModel,
      vehicleClass = fromMaybe "" rideDetails.vehicleClass,
      variant = fromMaybe (Variant.castServiceTierToVariant booking.vehicleServiceTier) rideDetails.vehicleVariant,
      capacity = ride.vehicleServiceTierSeatingCapacity,
      selectedServiceTiers = lockable [booking.vehicleServiceTier],
      selectedAutoAcceptTiers = lockable Nothing,
      airConditioned = lockable Nothing,
      category = Nothing,
      downgradeReason = Nothing,
      energyType = Nothing,
      luggageCapacity = Nothing,
      mYManufacturing = Nothing,
      make = Nothing,
      oxygen = Nothing,
      registrationCategory = Nothing,
      exemptParkingFee = Nothing,
      ruleBasedUpgradeTiers = Nothing,
      size = Nothing,
      vehicleImageId = Nothing,
      vehicleName = Nothing,
      vehicleRating = Nothing,
      vehicleRatingRemark = Nothing,
      vehicleTags = Nothing,
      ventilator = Nothing,
      createdAt = ride.createdAt,
      updatedAt = ride.updatedAt
    }

sendRideCompletedUpdateToBAP ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    EncFlow m r,
    HasHttpClientOptions r c,
    HasLongDurationRetryCfg r c,
    HasFlowEnv m r '["nwAddress" ::: BaseUrl],
    HasFlowEnv m r '["ondcTokenHashMap" ::: HMS.HashMap KeyConfig TokenConfig],
    HasFlowEnv m r '["internalEndPointHashMap" ::: HMS.HashMap BaseUrl BaseUrl],
    HasFlowEnv m r '["fabricGatewayBaseUrl" ::: BaseUrl],
    HasFlowEnv m r '["kafkaProducerTools" ::: KafkaProducerTools],
    Alloc.SchedulerJobFlow r
  ) =>
  DRB.Booking ->
  SRide.Ride ->
  Fare.FareParameters ->
  Maybe DMPM.PaymentMethodInfo ->
  Maybe Text ->
  Maybe Maps.LatLong ->
  Bool ->
  m ()
sendRideCompletedUpdateToBAP bookingAtEnd ride fareParams paymentMethodInfo paymentUrl tripEndLocation allowSnapshotVehicleFallback = do
  merchant <-
    CQM.findById bookingAtEnd.providerId
      >>= fromMaybeM (MerchantNotFound bookingAtEnd.providerId.getId)
  bppConfig <- QBC.findByMerchantIdDomainAndVehicle merchant.id "MOBILITY" (Utils.mapServiceTierToCategory bookingAtEnd.vehicleServiceTier) >>= fromMaybeM (InternalError "Beckn Config not found")
  -- Everything below (RIDE_ENDED on_update, and later on_status from the stored row) reports the updated status.
  booking <- markBppCollectedPaymentPaid bookingAtEnd paymentMethodInfo bppConfig
  fork "FleetEngine: complete trip on ride completed" $ FleetEngine.notifyRideCompleted booking ride
  isValueAddNP <- CValueAddNP.isValueAddNP booking.bapId
  driver <- QPerson.findById ride.driverId >>= fromMaybeM (PersonNotFound ride.driverId.getId)
  driverStats <- QDriverStats.findById ride.driverId >>= fromMaybeM DriverInfoNotFound
  mbVehicle <- QVeh.findById ride.driverId
  vehicle <- case mbVehicle of
    Just v -> pure v
    Nothing
      | allowSnapshotVehicleFallback -> do
        logWarning $ "Vehicle missing for driver " <> ride.driverId.getId <> " on completed ride " <> ride.id.getId <> "; using ride_details snapshot (ops/cron sync)"
        rideDetails <- runInReplica $ QRideDetails.findById ride.id >>= fromMaybeM (RideNotFound ride.id.getId)
        pure $ buildVehicleFromRideDetailsSnapshot booking ride rideDetails
      | otherwise -> throwError (DriverWithoutVehicle ride.driverId.getId)
  riderDetails <- maybe (return Nothing) (runInReplica . QRD.findById) booking.riderId
  riderPhone <- fmap (fmap (.mobileNumber)) (traverse decrypt riderDetails)
  let bookingDetails = ACL.BookingDetails {..}
      estimateId = booking.estimateId <&> (.getId)
      mbInvoiceDocumentUrl = Nothing -- invoice shared via on_status documents[], not this on_update push
      rideCompletedBuildReq = ACL.RideCompletedBuildReq ACL.DRideCompletedReq {..}
  retryConfig <- asks (.longDurationRetryCfg)
  rideCompletedMsgV2' <- ACL.buildOnUpdateMessageV2 merchant booking Nothing rideCompletedBuildReq
  -- Applies the same overrides via OSRCommon.applyOndcScheduledRideOrderOverridesIfEnabled, since this push's order builder has the same ONDC compliance gaps as the ride-assigned push.
  patchedOnUpdateReqMessage <- OSRCommon.applyOndcScheduledRideOrderOverridesIfEnabled booking.merchantOperatingCityId booking.isScheduled booking.quoteId True booking.addOnData rideCompletedMsgV2'.onUpdateReqMessage
  let rideCompletedMsgV2 = rideCompletedMsgV2' {Spec.onUpdateReqMessage = patchedOnUpdateReqMessage}
  void $ callOnUpdateV2 rideCompletedMsgV2 retryConfig merchant.id

-- | BPP-collected payment (the driver takes the fare at drop): once the ride has ended the fare is
-- settled, so mark the booking PAID and report that in RIDE_ENDED and every callback after it.
-- collected_by is resolved exactly as the on_* payment builders do (payment method, else BecknConfig).
-- BAP-collected bookings are left alone: their status is whatever the BAP sent (init / confirm / update).
markBppCollectedPaymentPaid :: (CacheFlow m r, EsqDBFlow m r) => DRB.Booking -> Maybe DMPM.PaymentMethodInfo -> DBC.BecknConfig -> m DRB.Booking
markBppCollectedPaymentPaid booking paymentMethodInfo bppConfig
  | Utils.resolvePaymentCollectedBy paymentMethodInfo bppConfig == show DBC.BPP && booking.paymentStatus /= Just paidStatus = do
    logTagInfo "markBppCollectedPaymentPaid" ("bookingId " <> booking.id.getId <> ": " <> show booking.paymentStatus <> " -> " <> paidStatus)
    QRB.updatePaymentStatus (Just paidStatus) booking.id
    pure booking {DRB.paymentStatus = Just paidStatus}
  | otherwise = pure booking
  where
    paidStatus = show Enums.PAID

sendBookingCancelledUpdateToBAP ::
  ( EsqDBFlow m r,
    EncFlow m r,
    HasFlowEnv m r '["nwAddress" ::: BaseUrl],
    HasFlowEnv m r '["ondcTokenHashMap" ::: HMS.HashMap KeyConfig TokenConfig],
    HasFlowEnv m r '["internalEndPointHashMap" ::: HMS.HashMap BaseUrl BaseUrl],
    CacheFlow m r,
    HasHttpClientOptions r c,
    HasLongDurationRetryCfg r c,
    CoreMetrics m,
    CacheFlow m r,
    HasFlowEnv m r '["fabricGatewayBaseUrl" ::: BaseUrl],
    HasFlowEnv m r '["kafkaProducerTools" ::: KafkaProducerTools],
    Alloc.SchedulerJobFlow r
  ) =>
  DRB.Booking ->
  DM.Merchant ->
  SRBCR.CancellationSource ->
  Maybe HighPrecMoney ->
  Maybe HighPrecMoney ->
  Maybe DRide.Ride ->
  m ()
sendBookingCancelledUpdateToBAP booking transporter cancellationSource cancellationFeeBase cancellationFeeTax mbRide = do
  mbBookingCancellationReason <- QBCR.findByBookingId booking.id
  let cancellationReasonCode = mbBookingCancellationReason >>= (.reasonCode) <&> (\(DCR.CancellationReasonCode code) -> code)
      -- base + tax kept separate by callers; total built only here for the CancellationTerm
      cancellationFee = cancellationFeeBase <&> \base -> PriceAPIEntity {amount = base + fromMaybe 0 cancellationFeeTax, currency = booking.currency}
  -- Driver-initiated cancel path is polymorphic m, so it can't render the (Flow-typed)
  -- invoice PDF here; the customer hard-cancel path (API.Beckn.Cancel) carries it instead.
  let bookingCancelledBuildReqV2 = ACL.BookingCancelledBuildReqV2 ACL.DBookingCancelledReqV2 {cancellationReasonCode, mbInvoiceDocumentUrl = Nothing, ..}
  retryConfig <- asks (.longDurationRetryCfg)
  bookingCancelledMsgV2 <- ACL.buildOnCancelMessageV2 transporter booking.bapCity booking.bapCountry (show Enums.CANCELLED) bookingCancelledBuildReqV2 Nothing
  whenJust mbRide $ \cancelledRide ->
    fork "FleetEngine: cancel trip on booking cancelled" $ FleetEngine.notifyTripCancelled booking.merchantOperatingCityId cancelledRide.id
  void $ callOnCancelV2 bookingCancelledMsgV2 retryConfig transporter.id

sendDriverOffer ::
  ( HasFlowEnv m r '["nwAddress" ::: BaseUrl],
    HasFlowEnv m r '["internalEndPointHashMap" ::: HMS.HashMap BaseUrl BaseUrl],
    HasHttpClientOptions r c,
    HasShortDurationRetryCfg r c,
    CacheFlow m r,
    EsqDBFlow m r,
    CoreMetrics m,
    HasPrettyLogger m r,
    HasFlowEnv m r '["ondcTokenHashMap" ::: HMS.HashMap KeyConfig TokenConfig],
    HasFlowEnv m r '["fabricGatewayBaseUrl" ::: BaseUrl],
    HasFlowEnv m r '["kafkaProducerTools" ::: KafkaProducerTools]
  ) =>
  DM.Merchant ->
  DSR.SearchRequest ->
  DSRFD.SearchRequestForDriver ->
  DST.SearchTry ->
  DDQ.DriverQuote ->
  m ()
sendDriverOffer transporter searchReq srfd searchTry driverQuote = do
  logDebug $ "on_select ttl request driver:-" <> show driverQuote.validTill
  isValueAddNP <- CValueAddNP.isValueAddNP searchReq.bapId
  bppConfig <- QBC.findByMerchantIdDomainAndVehicle transporter.id "MOBILITY" (Utils.mapServiceTierToCategory driverQuote.vehicleServiceTier) >>= fromMaybeM (InternalError $ "Beckn Config not found for merchantId:-" <> show transporter.id.getId <> ",domain:-MOBILITY,vehicleVariant:-" <> show (Utils.mapServiceTierToCategory driverQuote.vehicleServiceTier))
  farePolicy <- SFP.getFarePolicyByEstOrQuoteIdWithoutFallback driverQuote.id.getId
  vehicleServiceTierItem <- CQVST.findByServiceTierTypeAndCityIdInRideFlow driverQuote.vehicleServiceTier searchTry.merchantOperatingCityId (searchReq.area >>= SL.pickupSpecialZoneIdFromArea) >>= fromMaybeM (VehicleServiceTierNotFound $ show driverQuote.vehicleServiceTier)
  mPaymentInstrument <- Utils.resolveAdvertisedPaymentInstrument searchTry.merchantOperatingCityId (show bppConfig.collectedBy)
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = searchTry.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigDoesNotExist searchTry.merchantOperatingCityId.getId)
  onSelectMsg' <- buildOnSelectReq transporter vehicleServiceTierItem searchReq driverQuote isValueAddNP transporterConfig.scheduleRideBufferTime <&> ACL.mkOnSelectMessageV2 isValueAddNP bppConfig transporter farePolicy mPaymentInstrument
  -- Fixes item.descriptor.code, item.tags and quote.breakup titles to match ONDC v2.1.0, since the dynamic-offer/bidding flow's on_select has no ONDC compliance override applied, unlike the Quote-based flow; also echoes back the selected add-ons.
  let isOndcScheduledRideSupportEnabled = fromMaybe False transporterConfig.enableOndcScheduledRideSupport
  onSelectMsg <-
    if isOndcScheduledRideSupportEnabled
      then OSRCommon.applyDynamicOfferOnSelectOverrides searchTry.addOnData onSelectMsg'
      else pure onSelectMsg'
  callOnSelectV2 transporter searchReq srfd searchTry onSelectMsg
  where
    buildOnSelectReq ::
      (MonadTime m, HasPrettyLogger m r) =>
      DM.Merchant ->
      DVST.VehicleServiceTier ->
      DSR.SearchRequest ->
      DDQ.DriverQuote ->
      Bool ->
      NominalDiffTime ->
      m ACL.DOnSelectReq
    buildOnSelectReq org vehicleServiceTierItem searchRequest quotes isValueAddNP scheduleRideBufferTime = do
      now <- getCurrentTime
      logDebug $ "on_select: searchRequest " <> show searchRequest
      logDebug $ "on_select: quotes " <> show quotes
      let transporterInfo =
            ACL.TransporterInfo
              { merchantShortId = org.shortId,
                name = org.name,
                contacts = fromMaybe "" org.mobileNumber,
                ridesInProgress = 0, -- FIXME
                ridesCompleted = 0, -- FIXME
                ridesConfirmed = 0 -- FIXME
              }
      pure $
        ACL.DOnSelectReq
          { transporterInfo,
            vehicleServiceTierItem,
            driverQuote,
            taggings = getTags isValueAddNP,
            now,
            searchRequest,
            scheduleRideBufferTime
          }

    getTags :: Bool -> Tags.Taggings
    getTags isValueAddNP = do
      let isSafetyPlus = DTCC.SAFETY_PLUS_CHARGES `elem` map (.chargeCategory) driverQuote.fareParams.conditionalCharges
      def{Tags.itemTags =
            [ (Tags.DISTANCE_TO_NEAREST_DRIVER_METER, Just $ show driverQuote.distanceToPickup.getMeters),
              (Tags.ETA_TO_NEAREST_DRIVER_MIN, Just . show $ driverQuote.durationToPickup.getSeconds `div` 60),
              (Tags.UPGRADE_TO_CAB, show <$> srfd.upgradeCabRequest)
            ]
              <> if (isJust driverQuote.specialLocationTag && isValueAddNP)
                then [(Tags.SPECIAL_LOCATION_TAG, driverQuote.specialLocationTag)]
                else
                  []
                    <> if (isSafetyPlus && isValueAddNP) then [(Tags.IS_SAFETY_PLUS, Just $ show isSafetyPlus)] else []
         }

sendDriverArrivalUpdateToBAP ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    EncFlow m r,
    HasHttpClientOptions r c,
    HasShortDurationRetryCfg r c,
    HasFlowEnv m r '["nwAddress" ::: BaseUrl],
    HasFlowEnv m r '["ondcTokenHashMap" ::: HMS.HashMap KeyConfig TokenConfig],
    HasFlowEnv m r '["internalEndPointHashMap" ::: HMS.HashMap BaseUrl BaseUrl],
    HasFlowEnv m r '["fabricGatewayBaseUrl" ::: BaseUrl],
    HasFlowEnv m r '["kafkaProducerTools" ::: KafkaProducerTools],
    Alloc.SchedulerJobFlow r
  ) =>
  DRB.Booking ->
  SRide.Ride ->
  Maybe UTCTime ->
  m ()
sendDriverArrivalUpdateToBAP booking ride arrivalTime = do
  isValueAddNP <- CValueAddNP.isValueAddNP booking.bapId
  merchant <-
    CQM.findById booking.providerId
      >>= fromMaybeM (MerchantNotFound booking.providerId.getId)
  bppConfig <- QBC.findByMerchantIdDomainAndVehicle merchant.id "MOBILITY" (Utils.mapServiceTierToCategory booking.vehicleServiceTier) >>= fromMaybeM (InternalError "Beckn Config not found")
  driver <- QPerson.findById ride.driverId >>= fromMaybeM (PersonNotFound ride.driverId.getId)
  driverStats <- QDriverStats.findById ride.driverId >>= fromMaybeM DriverInfoNotFound
  vehicle <- QVeh.findById ride.driverId >>= fromMaybeM (DriverWithoutVehicle ride.driverId.getId)
  paymentMethodInfo <- DMPM.resolveBookingPaymentMethodInfo booking
  riderDetails <- maybe (return Nothing) (runInReplica . QRD.findById) booking.riderId
  riderPhone <- fmap (fmap (.mobileNumber)) (traverse decrypt riderDetails)
  let paymentUrl = Nothing
      bookingDetails = ACL.BookingDetails {..}
      estimateId = booking.estimateId <&> (.getId)
      driverArrivedBuildReq = ACL.DriverArrivedBuildReq ACL.DDriverArrivedReq {..}
  retryConfig <- asks (.shortDurationRetryCfg)
  driverArrivedMsgV2 <- ACL.buildOnUpdateMessageV2 merchant booking Nothing driverArrivedBuildReq
  -- Re-routes through on_status for pilot cities (everyone else keeps getting it via on_update), since ONDC v2.1.0 categorizes this event under on_status, not on_update, for pilot merchants only.
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = booking.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigDoesNotExist booking.merchantOperatingCityId.getId)
  let isOndcScheduledRideSupportEnabled = fromMaybe False transporterConfig.enableOndcScheduledRideSupport
  fork "FleetEngine: arrived at pickup on driver arrival" $ FleetEngine.notifyDriverArrived booking ride
  if isOndcScheduledRideSupportEnabled
    then do
      onStatusMsg <- OSROnStatus.ondcScheduledRideOnStatusMessageBuild booking.isScheduled booking.quoteId booking.addOnData driverArrivedMsgV2
      void $ callOnStatusV2 onStatusMsg retryConfig merchant.id
    else void $ callOnUpdateV2 driverArrivedMsgV2 retryConfig merchant.id

sendPhoneCallRequestUpdateToBAP ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    EncFlow m r,
    HasHttpClientOptions r c,
    HasShortDurationRetryCfg r c,
    HasFlowEnv m r '["nwAddress" ::: BaseUrl],
    HasFlowEnv m r '["ondcTokenHashMap" ::: HMS.HashMap KeyConfig TokenConfig],
    HasFlowEnv m r '["internalEndPointHashMap" ::: HMS.HashMap BaseUrl BaseUrl],
    HasFlowEnv m r '["fabricGatewayBaseUrl" ::: BaseUrl],
    HasFlowEnv m r '["kafkaProducerTools" ::: KafkaProducerTools]
  ) =>
  DRB.Booking ->
  SRide.Ride ->
  m ()
sendPhoneCallRequestUpdateToBAP booking ride = do
  mbBookingDetails <- buildBookingDetails booking ride
  whenJust mbBookingDetails $ \bookingDetails -> do
    let phoneCallRequestReq = ACL.PhoneCallRequestBuildReq ACL.DPhoneCallRequestReq {..}
    retryConfig <- asks (.shortDurationRetryCfg)
    phoneCallRequestMsgV2 <- ACL.buildOnUpdateMessageV2 bookingDetails.merchant booking Nothing phoneCallRequestReq
    void $ callOnUpdateV2 phoneCallRequestMsgV2 retryConfig bookingDetails.merchant.id

sendPhoneCallCompletedUpdateToBAP ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    EncFlow m r,
    HasHttpClientOptions r c,
    HasShortDurationRetryCfg r c,
    HasFlowEnv m r '["nwAddress" ::: BaseUrl],
    HasFlowEnv m r '["ondcTokenHashMap" ::: HMS.HashMap KeyConfig TokenConfig],
    HasFlowEnv m r '["internalEndPointHashMap" ::: HMS.HashMap BaseUrl BaseUrl],
    HasFlowEnv m r '["fabricGatewayBaseUrl" ::: BaseUrl],
    HasFlowEnv m r '["kafkaProducerTools" ::: KafkaProducerTools]
  ) =>
  DRB.Booking ->
  SRide.Ride ->
  m ()
sendPhoneCallCompletedUpdateToBAP booking ride = do
  mbBookingDetails <- buildBookingDetails booking ride
  whenJust mbBookingDetails $ \bookingDetails -> do
    let phoneCallCompletedReq = ACL.PhoneCallCompletedBuildReq ACL.DPhoneCallCompletedReq {..}
    retryConfig <- asks (.shortDurationRetryCfg)
    phoneCallCompletedMsgV2 <- ACL.buildOnUpdateMessageV2 bookingDetails.merchant booking Nothing phoneCallCompletedReq
    void $ callOnUpdateV2 phoneCallCompletedMsgV2 retryConfig bookingDetails.merchant.id

buildBookingDetails ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    EncFlow m r,
    HasHttpClientOptions r c,
    HasShortDurationRetryCfg r c,
    HasFlowEnv m r '["nwAddress" ::: BaseUrl],
    HasFlowEnv m r '["ondcTokenHashMap" ::: HMS.HashMap KeyConfig TokenConfig],
    HasFlowEnv m r '["internalEndPointHashMap" ::: HMS.HashMap BaseUrl BaseUrl],
    HasFlowEnv m r '["kafkaProducerTools" ::: KafkaProducerTools]
  ) =>
  DRB.Booking ->
  SRide.Ride ->
  m (Maybe ACL.BookingDetails)
buildBookingDetails booking ride = do
  isValueAddNP <- CValueAddNP.isValueAddNP booking.bapId
  if isValueAddNP
    then do
      merchant <-
        CQM.findById booking.providerId
          >>= fromMaybeM (MerchantNotFound booking.providerId.getId)
      driver <- runInReplica $ QPerson.findById ride.driverId >>= fromMaybeM (PersonNotFound ride.driverId.getId)
      driverStats <- runInReplica $ QDriverStats.findById ride.driverId >>= fromMaybeM DriverInfoNotFound
      vehicle <- runInReplica $ QVeh.findById ride.driverId >>= fromMaybeM (VehicleNotFound ride.driverId.getId)
      bppConfig <- QBC.findByMerchantIdDomainAndVehicle merchant.id "MOBILITY" (Utils.mapServiceTierToCategory booking.vehicleServiceTier) >>= fromMaybeM (InternalError "Beckn Config not found")
      paymentMethodInfo <- DMPM.resolveBookingPaymentMethodInfo booking
      let paymentUrl = Nothing
      riderDetails <- maybe (return Nothing) (runInReplica . QRD.findById) booking.riderId
      riderPhone <- fmap (fmap (.mobileNumber)) (traverse decrypt riderDetails)
      return $ Just ACL.BookingDetails {..}
    else return Nothing

sendStopArrivalUpdateToBAP ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    EncFlow m r,
    HasHttpClientOptions r c,
    HasShortDurationRetryCfg r c,
    HasFlowEnv m r '["nwAddress" ::: BaseUrl],
    HasFlowEnv m r '["ondcTokenHashMap" ::: HMS.HashMap KeyConfig TokenConfig],
    HasFlowEnv m r '["internalEndPointHashMap" ::: HMS.HashMap BaseUrl BaseUrl],
    HasFlowEnv m r '["fabricGatewayBaseUrl" ::: BaseUrl],
    HasFlowEnv m r '["kafkaProducerTools" ::: KafkaProducerTools]
  ) =>
  DRB.Booking ->
  SRide.Ride ->
  DP.Person ->
  DVeh.Vehicle ->
  m ()
sendStopArrivalUpdateToBAP booking ride driver vehicle = do
  isValueAddNP <- CValueAddNP.isValueAddNP booking.bapId
  paymentMethodInfo <- DMPM.resolveBookingPaymentMethodInfo booking
  let paymentUrl = Nothing
  when isValueAddNP $ do
    merchant <- CQM.findById booking.providerId >>= fromMaybeM (MerchantNotFound booking.providerId.getId)
    driverStats <- QDriverStats.findById driver.id >>= fromMaybeM DriverInfoNotFound
    bppConfig <- QBC.findByMerchantIdDomainAndVehicle merchant.id "MOBILITY" (Utils.mapServiceTierToCategory booking.vehicleServiceTier) >>= fromMaybeM (InternalError "Beckn Config not found")
    riderDetails <- maybe (return Nothing) (runInReplica . QRD.findById) booking.riderId
    riderPhone <- fmap (fmap (.mobileNumber)) (traverse decrypt riderDetails)
    let bookingDetails = ACL.BookingDetails {..}
        stopArrivedBuildReq = ACL.StopArrivedBuildReq ACL.DStopArrivedBuildReq {..}
    stopArrivedMsgV2 <- ACL.buildOnUpdateMessageV2 merchant booking Nothing stopArrivedBuildReq
    retryConfig <- asks (.shortDurationRetryCfg)
    void $ callOnUpdateV2 stopArrivedMsgV2 retryConfig merchant.id

sendStopsUpdatedToBAP ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    EncFlow m r,
    HasHttpClientOptions r c,
    HasShortDurationRetryCfg r c,
    HasFlowEnv m r '["nwAddress" ::: BaseUrl],
    HasFlowEnv m r '["ondcTokenHashMap" ::: HMS.HashMap KeyConfig TokenConfig],
    HasFlowEnv m r '["internalEndPointHashMap" ::: HMS.HashMap BaseUrl BaseUrl],
    HasFlowEnv m r '["fabricGatewayBaseUrl" ::: BaseUrl],
    HasFlowEnv m r '["kafkaProducerTools" ::: KafkaProducerTools]
  ) =>
  DRB.Booking ->
  SRide.Ride ->
  Int ->
  [DOU.RentalStop] ->
  m ()
sendStopsUpdatedToBAP booking ride stopsVersion stops = do
  mbBookingDetails <- buildBookingDetails booking ride
  whenJust mbBookingDetails $ \bookingDetails -> do
    let stopsUpdatedBuildReq = ACL.StopsUpdatedBuildReq ACL.DStopsUpdatedBuildReq {..}
    stopsUpdatedMsgV2 <- ACL.buildOnUpdateMessageV2 bookingDetails.merchant booking Nothing stopsUpdatedBuildReq
    retryConfig <- asks (.shortDurationRetryCfg)
    void $ callOnUpdateV2 stopsUpdatedMsgV2 retryConfig bookingDetails.merchant.id

sendNewMessageToBAP ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    EncFlow m r,
    HasHttpClientOptions r c,
    HasShortDurationRetryCfg r c,
    HasFlowEnv m r '["nwAddress" ::: BaseUrl],
    HasFlowEnv m r '["internalEndPointHashMap" ::: HMS.HashMap BaseUrl BaseUrl],
    HasFlowEnv m r '["ondcTokenHashMap" ::: HMS.HashMap KeyConfig TokenConfig],
    HasFlowEnv m r '["fabricGatewayBaseUrl" ::: BaseUrl],
    HasFlowEnv m r '["kafkaProducerTools" ::: KafkaProducerTools]
  ) =>
  DRB.Booking ->
  SRide.Ride ->
  T.Text ->
  m ()
sendNewMessageToBAP booking ride message = do
  isValueAddNP <- CValueAddNP.isValueAddNP booking.bapId
  when isValueAddNP $ do
    merchant <-
      CQM.findById booking.providerId
        >>= fromMaybeM (MerchantNotFound booking.providerId.getId)
    bppConfig <- QBC.findByMerchantIdDomainAndVehicle merchant.id "MOBILITY" (Utils.mapServiceTierToCategory booking.vehicleServiceTier) >>= fromMaybeM (InternalError "Beckn Config not found")
    driver <- QPerson.findById ride.driverId >>= fromMaybeM (PersonNotFound ride.driverId.getId)
    driverStats <- QDriverStats.findById ride.driverId >>= fromMaybeM DriverInfoNotFound
    vehicle <- QVeh.findById ride.driverId >>= fromMaybeM (VehicleNotFound ride.driverId.getId)
    paymentMethodInfo <- DMPM.resolveBookingPaymentMethodInfo booking
    let paymentUrl = Nothing
    riderDetails <- maybe (return Nothing) (runInReplica . QRD.findById) booking.riderId
    riderPhone <- fmap (fmap (.mobileNumber)) (traverse decrypt riderDetails)
    let bookingDetails = ACL.BookingDetails {..}
        newMessageBuildReq = ACL.NewMessageBuildReq ACL.DNewMessageReq {..}
    retryConfig <- asks (.shortDurationRetryCfg)
    newMessageMsgV2 <- ACL.buildOnUpdateMessageV2 merchant booking Nothing newMessageBuildReq
    void $ callOnUpdateV2 newMessageMsgV2 retryConfig merchant.id

sendUpdateEditDestToBAP ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    EncFlow m r,
    HasHttpClientOptions r c,
    HasShortDurationRetryCfg r c,
    HasFlowEnv m r '["nwAddress" ::: BaseUrl],
    HasFlowEnv m r '["internalEndPointHashMap" ::: HMS.HashMap BaseUrl BaseUrl],
    HasFlowEnv m r '["ondcTokenHashMap" ::: HMS.HashMap KeyConfig TokenConfig],
    HasFlowEnv m r '["fabricGatewayBaseUrl" ::: BaseUrl],
    HasFlowEnv m r '["kafkaProducerTools" ::: KafkaProducerTools]
  ) =>
  DRB.Booking ->
  Maybe SRide.Ride ->
  DBUR.BookingUpdateRequest ->
  Maybe DLoc.Location ->
  Maybe Maps.LatLong ->
  DOU.UpdateType ->
  m ()
sendUpdateEditDestToBAP booking mbRide bookingUpdateReqDetails newDestination currentLocation updateType = do
  isValueAddNP <- CValueAddNP.isValueAddNP booking.bapId
  when isValueAddNP $ do
    merchant <-
      CQM.findById booking.providerId
        >>= fromMaybeM (MerchantNotFound booking.providerId.getId)
    becknConfig <- QBC.findByMerchantIdDomainAndVehicle merchant.id "MOBILITY" (Utils.mapServiceTierToCategory booking.vehicleServiceTier) >>= fromMaybeM (InternalError "Beckn Config not found")
    bookingDetails <- forM mbRide $ \ride -> do
      let bppConfig = becknConfig
      driver <- QPerson.findById ride.driverId >>= fromMaybeM (PersonNotFound ride.driverId.getId)
      driverStats <- QDriverStats.findById ride.driverId >>= fromMaybeM DriverInfoNotFound
      vehicle <- QVeh.findById ride.driverId >>= fromMaybeM (VehicleNotFound ride.driverId.getId)
      paymentMethodInfo <- DMPM.resolveBookingPaymentMethodInfo booking
      let paymentUrl = Nothing
      riderDetails <- maybe (return Nothing) (runInReplica . QRD.findById) booking.riderId
      riderPhone <- fmap (fmap (.mobileNumber)) (traverse decrypt riderDetails)
      pure ACL.BookingDetails {..}
    let sUpdateEditDestToBAPReq = ACL.EditDestinationUpdate ACL.DEditDestinationUpdateReq {bookingDetails, bookingUpdateReqDetails, newDestination, currentLocation, updateType}
    retryConfig <- asks (.shortDurationRetryCfg)
    sUpdateEditDestToBAP <- ACL.buildOnUpdateMessageV2 merchant booking (Just bookingUpdateReqDetails.bapBookingUpdateRequestId) sUpdateEditDestToBAPReq
    void $ callOnUpdateV2 sUpdateEditDestToBAP retryConfig merchant.id

sendUpdateEditDestErrToBAP ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    EncFlow m r,
    HasHttpClientOptions r c,
    HasShortDurationRetryCfg r c,
    HasFlowEnv m r '["nwAddress" ::: BaseUrl],
    HasFlowEnv m r '["internalEndPointHashMap" ::: HMS.HashMap BaseUrl BaseUrl],
    HasFlowEnv m r '["ondcTokenHashMap" ::: HMS.HashMap KeyConfig TokenConfig],
    HasFlowEnv m r '["fabricGatewayBaseUrl" ::: BaseUrl],
    HasFlowEnv m r '["kafkaProducerTools" ::: KafkaProducerTools]
  ) =>
  DRB.Booking ->
  Text ->
  Enums.EditDestinationError ->
  Text ->
  m ()
sendUpdateEditDestErrToBAP booking bapBookingUpdateRequestId errorReason errorMessage = do
  isValueAddNP <- CValueAddNP.isValueAddNP booking.bapId
  when isValueAddNP $ do
    merchant <-
      CQM.findById booking.providerId
        >>= fromMaybeM (MerchantNotFound booking.providerId.getId)
    let errorObject = DOU.DErrorObject {errorCode = show errorReason, errorMessage}
    retryConfig <- asks (.shortDurationRetryCfg)
    updateEditDestErrToBAP <- ACL.buildOnUpdateError merchant booking (Just bapBookingUpdateRequestId) errorObject
    void $ callOnUpdateV2 updateEditDestErrToBAP retryConfig merchant.id

sendSafetyAlertToBAP ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    EncFlow m r,
    HasHttpClientOptions r c,
    HasShortDurationRetryCfg r c,
    HasFlowEnv m r '["nwAddress" ::: BaseUrl],
    HasFlowEnv m r '["internalEndPointHashMap" ::: HMS.HashMap BaseUrl BaseUrl],
    HasFlowEnv m r '["kafkaProducerTools" ::: KafkaProducerTools],
    HasFlowEnv m r '["fabricGatewayBaseUrl" ::: BaseUrl],
    HasFlowEnv m r '["ondcTokenHashMap" ::: HMS.HashMap KeyConfig TokenConfig]
  ) =>
  DRB.Booking ->
  SRide.Ride ->
  Enums.SafetyReasonCode ->
  DP.Person ->
  DVeh.Vehicle ->
  m ()
sendSafetyAlertToBAP booking ride reason driver vehicle = do
  logDebug $ "sendSafetyAlertToBAP: reason: " <> T.pack (show reason)
  isValueAddNP <- CValueAddNP.isValueAddNP booking.bapId
  -- Re-routes through on_support for pilot cities (everyone else keeps on_update), since ONDC v2.1.0 categorizes this event under on_support, not on_update, for pilot merchants only.
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = booking.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigDoesNotExist booking.merchantOperatingCityId.getId)
  let isOndcScheduledRideSupportEnabled = fromMaybe False transporterConfig.enableOndcScheduledRideSupport
  if isValueAddNP
    then do
      merchant <-
        CQM.findById booking.providerId
          >>= fromMaybeM (MerchantNotFound booking.providerId.getId)
      driverStats <- QDriverStats.findById driver.id >>= fromMaybeM DriverInfoNotFound
      bppConfig <- QBC.findByMerchantIdDomainAndVehicle merchant.id "MOBILITY" (Utils.mapServiceTierToCategory booking.vehicleServiceTier) >>= fromMaybeM (InternalError "Beckn Config not found")
      paymentMethodInfo <- DMPM.resolveBookingPaymentMethodInfo booking
      let paymentUrl = Nothing
      riderDetails <- maybe (return Nothing) (runInReplica . QRD.findById) booking.riderId
      riderPhone <- fmap (fmap (.mobileNumber)) (traverse decrypt riderDetails)
      let bookingDetails = ACL.BookingDetails {..}
          safetyAlertBuildReq = ACL.SafetyAlertBuildReq ACL.DSafetyAlertReq {reason = T.pack (show reason), ..}

      retryConfig <- asks (.shortDurationRetryCfg)
      safetyAlertMsgV2 <- ACL.buildOnUpdateMessageV2 merchant booking Nothing safetyAlertBuildReq
      void $ callOnUpdateV2 safetyAlertMsgV2 retryConfig merchant.id
    else when isOndcScheduledRideSupportEnabled $ do
      merchant <-
        CQM.findById booking.providerId
          >>= fromMaybeM (MerchantNotFound booking.providerId.getId)
      retryConfig <- asks (.shortDurationRetryCfg)
      onSupportMsgV2 <- ACL.buildOnSupportMessageV2 merchant booking Nothing (Just $ safetyReasonDescriptor reason)
      void $ callOnSupportV2 onSupportMsgV2 retryConfig merchant.id

safetyReasonDescriptor :: Enums.SafetyReasonCode -> Spec.Descriptor
safetyReasonDescriptor reason =
  Spec.Descriptor
    { descriptorCode = Just $ case reason of
        Enums.DEVIATION -> "ROUTE_DEV"
        Enums.RIDE_STOPPAGE -> "LONG_HALT",
      descriptorName = Just $ case reason of
        Enums.DEVIATION -> "Route deviation"
        Enums.RIDE_STOPPAGE -> "Long halt",
      descriptorShortDesc = Just $ case reason of
        Enums.DEVIATION -> "Driver has deviated from the planned route."
        Enums.RIDE_STOPPAGE -> "Ride has stopped unexpectedly.",
      descriptorLongDesc = Nothing
    }

sendEstimateRepetitionUpdateToBAP ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    EncFlow m r,
    HasHttpClientOptions r c,
    HasShortDurationRetryCfg r c,
    HasFlowEnv m r '["nwAddress" ::: BaseUrl],
    HasFlowEnv m r '["internalEndPointHashMap" ::: HMS.HashMap BaseUrl BaseUrl],
    HasFlowEnv m r '["kafkaProducerTools" ::: KafkaProducerTools],
    HasFlowEnv m r '["fabricGatewayBaseUrl" ::: BaseUrl],
    HasFlowEnv m r '["ondcTokenHashMap" ::: HMS.HashMap KeyConfig TokenConfig]
  ) =>
  DRB.Booking ->
  SRide.Ride ->
  Id DEst.Estimate ->
  SRBCR.CancellationSource ->
  DP.Person ->
  DVeh.Vehicle ->
  m ()
sendEstimateRepetitionUpdateToBAP booking ride estimateId cancellationSource driver vehicle = do
  isValueAddNP <- CValueAddNP.isValueAddNP booking.bapId
  when isValueAddNP $ do
    merchant <-
      CQM.findById booking.providerId
        >>= fromMaybeM (MerchantNotFound booking.providerId.getId)
    driverStats <- QDriverStats.findById vehicle.driverId >>= fromMaybeM DriverInfoNotFound
    paymentMethodInfo <- DMPM.resolveBookingPaymentMethodInfo booking
    let paymentUrl = Nothing
    bppConfig <- QBC.findByMerchantIdDomainAndVehicle merchant.id "MOBILITY" (Utils.mapServiceTierToCategory booking.vehicleServiceTier) >>= fromMaybeM (InternalError "Beckn Config not found")
    riderDetails <- maybe (return Nothing) (runInReplica . QRD.findById) booking.riderId
    riderPhone <- fmap (fmap (.mobileNumber)) (traverse decrypt riderDetails)
    let bookingDetails = ACL.BookingDetails {..}
        estimateRepetitionBuildReq = ACL.EstimateRepetitionBuildReq ACL.DEstimateRepetitionReq {..}
    retryConfig <- asks (.shortDurationRetryCfg)
    estimateRepMsgV2 <- ACL.buildOnUpdateMessageV2 merchant booking Nothing estimateRepetitionBuildReq
    void $ callOnUpdateV2 estimateRepMsgV2 retryConfig merchant.id

sendQuoteRepetitionUpdateToBAP ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    EncFlow m r,
    HasHttpClientOptions r c,
    HasShortDurationRetryCfg r c,
    HasFlowEnv m r '["nwAddress" ::: BaseUrl],
    HasFlowEnv m r '["internalEndPointHashMap" ::: HMS.HashMap BaseUrl BaseUrl],
    HasFlowEnv m r '["kafkaProducerTools" ::: KafkaProducerTools],
    HasFlowEnv m r '["fabricGatewayBaseUrl" ::: BaseUrl],
    HasFlowEnv m r '["ondcTokenHashMap" ::: HMS.HashMap KeyConfig TokenConfig]
  ) =>
  DRB.Booking ->
  SRide.Ride ->
  Id DRB.Booking ->
  SRBCR.CancellationSource ->
  DP.Person ->
  DVeh.Vehicle ->
  m ()
sendQuoteRepetitionUpdateToBAP booking ride newBookingId cancellationSource driver vehicle = do
  isValueAddNP <- CValueAddNP.isValueAddNP booking.bapId
  when isValueAddNP $ do
    merchant <-
      CQM.findById booking.providerId
        >>= fromMaybeM (MerchantNotFound booking.providerId.getId)
    driverStats <- QDriverStats.findById driver.id >>= fromMaybeM DriverInfoNotFound
    paymentMethodInfo <- DMPM.resolveBookingPaymentMethodInfo booking
    let paymentUrl = Nothing
    bppConfig <- QBC.findByMerchantIdDomainAndVehicle merchant.id "MOBILITY" (Utils.mapServiceTierToCategory booking.vehicleServiceTier) >>= fromMaybeM (InternalError "Beckn Config not found")
    riderDetails <- maybe (return Nothing) (runInReplica . QRD.findById) booking.riderId
    riderPhone <- fmap (fmap (.mobileNumber)) (traverse decrypt riderDetails)
    let bookingDetails = ACL.BookingDetails {..}
        quoteRepetitionBuildReq = ACL.QuoteRepetitionBuildReq ACL.DQuoteRepetitionReq {..}
    retryConfig <- asks (.shortDurationRetryCfg)
    quoteRepMsgV2 <- ACL.buildOnUpdateMessageV2 merchant booking Nothing quoteRepetitionBuildReq
    void $ callOnUpdateV2 quoteRepMsgV2 retryConfig merchant.id

sendReallocationUpdateToBAP ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    EncFlow m r,
    HasHttpClientOptions r c,
    HasShortDurationRetryCfg r c,
    HasFlowEnv m r '["nwAddress" ::: BaseUrl],
    HasFlowEnv m r '["fabricGatewayBaseUrl" ::: BaseUrl],
    HasFlowEnv m r '["internalEndPointHashMap" ::: HMS.HashMap BaseUrl BaseUrl],
    HasFlowEnv m r '["kafkaProducerTools" ::: KafkaProducerTools],
    HasFlowEnv m r '["ondcTokenHashMap" ::: HMS.HashMap KeyConfig TokenConfig]
  ) =>
  DRB.Booking ->
  SRide.Ride ->
  SRBCR.CancellationSource ->
  DP.Person ->
  DVeh.Vehicle ->
  m ()
sendReallocationUpdateToBAP booking ride cancellationSource driver vehicle = do
  merchant <-
    CQM.findById booking.providerId
      >>= fromMaybeM (MerchantNotFound booking.providerId.getId)
  driverStats <- QDriverStats.findById driver.id >>= fromMaybeM DriverInfoNotFound
  paymentMethodInfo <- DMPM.resolveBookingPaymentMethodInfo booking
  let paymentUrl = Nothing
  bppConfig <- QBC.findByMerchantIdDomainAndVehicle merchant.id "MOBILITY" (Utils.mapServiceTierToCategory booking.vehicleServiceTier) >>= fromMaybeM (InternalError "Beckn Config not found")
  riderDetails <- maybe (return Nothing) (runInReplica . QRD.findById) booking.riderId
  riderPhone <- fmap (fmap (.mobileNumber)) (traverse decrypt riderDetails)
  isValueAddNP <- CValueAddNP.isValueAddNP booking.bapId
  let bookingDetails = ACL.BookingDetails {..}
      reallocationBuildReq = ACL.RideBookingReallocationBuildReq ACL.DBookingReallocationReq {..}
  retryConfig <- asks (.shortDurationRetryCfg)
  reallocMsgV2 <- ACL.buildOnUpdateMessageV2 merchant booking Nothing reallocationBuildReq
  void $ callOnUpdateV2 reallocMsgV2 retryConfig merchant.id

sendTollCrossedUpdateToBAP ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    EncFlow m r,
    HasHttpClientOptions r c,
    HasShortDurationRetryCfg r c,
    HasFlowEnv m r '["nwAddress" ::: BaseUrl],
    HasFlowEnv m r '["ondcTokenHashMap" ::: HMS.HashMap KeyConfig TokenConfig],
    HasFlowEnv m r '["internalEndPointHashMap" ::: HMS.HashMap BaseUrl BaseUrl],
    HasFlowEnv m r '["fabricGatewayBaseUrl" ::: BaseUrl],
    HasFlowEnv m r '["kafkaProducerTools" ::: KafkaProducerTools]
  ) =>
  Maybe DRB.Booking ->
  Maybe SRide.Ride ->
  DP.Person ->
  DDriverStats.DriverStats ->
  DVeh.Vehicle ->
  m ()
sendTollCrossedUpdateToBAP (Just booking) (Just ride) driver driverStats vehicle = do
  isValueAddNP <- CValueAddNP.isValueAddNP booking.bapId
  when isValueAddNP $ do
    merchant <-
      CQM.findById booking.providerId
        >>= fromMaybeM (MerchantNotFound booking.providerId.getId)
    paymentMethodInfo <- DMPM.resolveBookingPaymentMethodInfo booking
    let paymentUrl = Nothing
        riderPhone = Nothing
    bppConfig <- QBC.findByMerchantIdDomainAndVehicle merchant.id "MOBILITY" (Utils.mapServiceTierToCategory booking.vehicleServiceTier) >>= fromMaybeM (InternalError "Beckn Config not found")
    let bookingDetails = ACL.BookingDetails {..}
        tollCrossedUpdateBuildReq = ACL.TollCrossedBuildReq ACL.DTollCrossedBuildReq {..}
    tollCrossedMsg <- ACL.buildOnUpdateMessageV2 merchant booking Nothing tollCrossedUpdateBuildReq
    retryConfig <- asks (.shortDurationRetryCfg)
    void $ callOnUpdateV2 tollCrossedMsg retryConfig merchant.id
sendTollCrossedUpdateToBAP _ _ _ _ _ = do
  logTagError "on_update_req" "on_update_err - Could not send toll crossed update to BPP : booking or ride not found"
  pure ()

sendDestinationArrivalUpdateToBAP ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    EncFlow m r,
    HasHttpClientOptions r c,
    HasShortDurationRetryCfg r c,
    HasFlowEnv m r '["nwAddress" ::: BaseUrl],
    HasFlowEnv m r '["ondcTokenHashMap" ::: HMS.HashMap KeyConfig TokenConfig],
    HasFlowEnv m r '["internalEndPointHashMap" ::: HMS.HashMap BaseUrl BaseUrl],
    HasFlowEnv m r '["fabricGatewayBaseUrl" ::: BaseUrl],
    HasFlowEnv m r '["kafkaProducerTools" ::: KafkaProducerTools]
  ) =>
  DRB.Booking ->
  SRide.Ride ->
  Maybe UTCTime ->
  m ()
sendDestinationArrivalUpdateToBAP booking ride destinationArrivalTime = do
  isValueAddNP <- CValueAddNP.isValueAddNP booking.bapId
  merchant <-
    CQM.findById booking.providerId
      >>= fromMaybeM (MerchantNotFound booking.providerId.getId)
  bppConfig <- QBC.findByMerchantIdDomainAndVehicle merchant.id "MOBILITY" (Utils.mapServiceTierToCategory booking.vehicleServiceTier) >>= fromMaybeM (InternalError "Beckn Config not found")
  driver <- QPerson.findById ride.driverId >>= fromMaybeM (PersonNotFound ride.driverId.getId)
  driverStats <- QDriverStats.findById ride.driverId >>= fromMaybeM DriverInfoNotFound
  vehicle <- QVeh.findById ride.driverId >>= fromMaybeM (DriverWithoutVehicle ride.driverId.getId)
  let riderPhone = Nothing
      paymentMethodInfo = Nothing
      paymentUrl = Nothing
      bookingDetails = ACL.BookingDetails {..}
      driverReachedDestBuildReq = ACL.DriverReachedDestinationBuildReq ACL.DDriverReachedDestinationReq {..}
  retryConfig <- asks (.shortDurationRetryCfg)
  driverReachedDestMsgV2 <- ACL.buildOnUpdateMessageV2 merchant booking Nothing driverReachedDestBuildReq
  void $ callOnUpdateV2 driverReachedDestMsgV2 retryConfig merchant.id

-- | Collect payment: tells the BAP the fare the rider would pay if the ride ended now (RIDE_FARE_UPDATED).
-- Custom on-us event, so it is sent only to our own BAP (an external ONDC BAP would reject the unknown
-- event). The ride is not ended; the fare is put on the ride copy only to build the quote.
sendRideFareUpdatedToBAP ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    EncFlow m r,
    HasHttpClientOptions r c,
    HasShortDurationRetryCfg r c,
    HasFlowEnv m r '["nwAddress" ::: BaseUrl],
    HasFlowEnv m r '["ondcTokenHashMap" ::: HMS.HashMap KeyConfig TokenConfig],
    HasFlowEnv m r '["internalEndPointHashMap" ::: HMS.HashMap BaseUrl BaseUrl],
    HasFlowEnv m r '["fabricGatewayBaseUrl" ::: BaseUrl],
    HasFlowEnv m r '["kafkaProducerTools" ::: KafkaProducerTools]
  ) =>
  DRB.Booking ->
  SRide.Ride ->
  HighPrecMoney ->
  Fare.FareParameters ->
  UTCTime ->
  Bool ->
  Maybe HighPrecMoney ->
  m ()
sendRideFareUpdatedToBAP booking ride' fare fareParams computedAt tollPendingConfirmation discountAmount = do
  isValueAddNP <- CValueAddNP.isValueAddNP booking.bapId
  if not isValueAddNP
    then logTagInfo "on_update_req" $ "Skipping RIDE_FARE_UPDATED for non value-add NP " <> booking.bapId <> ", rideId: " <> ride'.id.getId
    else do
      merchant <-
        CQM.findById booking.providerId
          >>= fromMaybeM (MerchantNotFound booking.providerId.getId)
      bppConfig <- QBC.findByMerchantIdDomainAndVehicle merchant.id "MOBILITY" (Utils.mapServiceTierToCategory booking.vehicleServiceTier) >>= fromMaybeM (InternalError "Beckn Config not found")
      driver <- QPerson.findById ride'.driverId >>= fromMaybeM (PersonNotFound ride'.driverId.getId)
      driverStats <- QDriverStats.findById ride'.driverId >>= fromMaybeM DriverInfoNotFound
      vehicle <- QVeh.findById ride'.driverId >>= fromMaybeM (DriverWithoutVehicle ride'.driverId.getId)
      let ride = ride' {SRide.fare = Just fare} -- quote.price is read from ride.fare; not persisted
          riderPhone = Nothing
          paymentMethodInfo = Nothing
          paymentUrl = Nothing
          bookingDetails = ACL.BookingDetails {..}
          rideFareUpdatedBuildReq = ACL.RideFareUpdatedBuildReq ACL.DRideFareUpdatedReq {..}
      retryConfig <- asks (.shortDurationRetryCfg)
      rideFareUpdatedMsgV2 <- ACL.buildOnUpdateMessageV2 merchant booking Nothing rideFareUpdatedBuildReq
      void $ callOnUpdateV2 rideFareUpdatedMsgV2 retryConfig merchant.id

sendDriverNearPickupUpdateToBAP ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    EncFlow m r,
    HasHttpClientOptions r c,
    HasShortDurationRetryCfg r c,
    HasFlowEnv m r '["nwAddress" ::: BaseUrl],
    HasFlowEnv m r '["ondcTokenHashMap" ::: HMS.HashMap KeyConfig TokenConfig],
    HasFlowEnv m r '["internalEndPointHashMap" ::: HMS.HashMap BaseUrl BaseUrl],
    HasFlowEnv m r '["fabricGatewayBaseUrl" ::: BaseUrl],
    HasFlowEnv m r '["kafkaProducerTools" ::: KafkaProducerTools]
  ) =>
  DRB.Booking ->
  SRide.Ride ->
  m ()
sendDriverNearPickupUpdateToBAP booking ride = do
  isValueAddNP <- CValueAddNP.isValueAddNP booking.bapId
  when isValueAddNP $ do
    merchant <-
      CQM.findById booking.providerId
        >>= fromMaybeM (MerchantNotFound booking.providerId.getId)
    bppConfig <- QBC.findByMerchantIdDomainAndVehicle merchant.id "MOBILITY" (Utils.mapServiceTierToCategory booking.vehicleServiceTier) >>= fromMaybeM (InternalError "Beckn Config not found")
    driver <- QPerson.findById ride.driverId >>= fromMaybeM (PersonNotFound ride.driverId.getId)
    driverStats <- QDriverStats.findById ride.driverId >>= fromMaybeM DriverInfoNotFound
    vehicle <- QVeh.findById ride.driverId >>= fromMaybeM (DriverWithoutVehicle ride.driverId.getId)
    let riderPhone = Nothing
        paymentMethodInfo = Nothing
        paymentUrl = Nothing
        bookingDetails = ACL.BookingDetails {..}
        driverNearPickupBuildReq = ACL.DriverNearPickupBuildReq ACL.DDriverNearPickupReq {..}
    retryConfig <- asks (.shortDurationRetryCfg)
    driverNearPickupMsgV2 <- ACL.buildOnUpdateMessageV2 merchant booking Nothing driverNearPickupBuildReq
    void $ callOnUpdateV2 driverNearPickupMsgV2 retryConfig merchant.id

sendReturnTripStartedUpdateToBAP ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    EncFlow m r,
    HasHttpClientOptions r c,
    HasShortDurationRetryCfg r c,
    HasFlowEnv m r '["nwAddress" ::: BaseUrl],
    HasFlowEnv m r '["ondcTokenHashMap" ::: HMS.HashMap KeyConfig TokenConfig],
    HasFlowEnv m r '["internalEndPointHashMap" ::: HMS.HashMap BaseUrl BaseUrl],
    HasFlowEnv m r '["fabricGatewayBaseUrl" ::: BaseUrl],
    HasFlowEnv m r '["kafkaProducerTools" ::: KafkaProducerTools]
  ) =>
  DRB.Booking ->
  SRide.Ride ->
  Maybe UTCTime ->
  m ()
sendReturnTripStartedUpdateToBAP booking ride returnStartedAt = do
  isValueAddNP <- CValueAddNP.isValueAddNP booking.bapId
  merchant <-
    CQM.findById booking.providerId
      >>= fromMaybeM (MerchantNotFound booking.providerId.getId)
  bppConfig <- QBC.findByMerchantIdDomainAndVehicle merchant.id "MOBILITY" (Utils.mapServiceTierToCategory booking.vehicleServiceTier) >>= fromMaybeM (InternalError "Beckn Config not found")
  driver <- QPerson.findById ride.driverId >>= fromMaybeM (PersonNotFound ride.driverId.getId)
  driverStats <- QDriverStats.findById ride.driverId >>= fromMaybeM DriverInfoNotFound
  vehicle <- QVeh.findById ride.driverId >>= fromMaybeM (DriverWithoutVehicle ride.driverId.getId)
  let riderPhone = Nothing
      paymentMethodInfo = Nothing
      paymentUrl = Nothing
      bookingDetails = ACL.BookingDetails {..}
      returnTripStartedBuildReq = ACL.ReturnTripStartedBuildReq ACL.DReturnTripStartedReq {..}
  retryConfig <- asks (.shortDurationRetryCfg)
  returnTripStartedMsgV2 <- ACL.buildOnUpdateMessageV2 merchant booking Nothing returnTripStartedBuildReq
  void $ callOnUpdateV2 returnTripStartedMsgV2 retryConfig merchant.id

notfyDeliveryImageUploadedToBAP ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    EncFlow m r,
    HasHttpClientOptions r c,
    HasShortDurationRetryCfg r c,
    HasFlowEnv m r '["nwAddress" ::: BaseUrl],
    HasFlowEnv m r '["ondcTokenHashMap" ::: HMS.HashMap KeyConfig TokenConfig],
    HasFlowEnv m r '["internalEndPointHashMap" ::: HMS.HashMap BaseUrl BaseUrl],
    HasFlowEnv m r '["fabricGatewayBaseUrl" ::: BaseUrl],
    HasFlowEnv m r '["kafkaProducerTools" ::: KafkaProducerTools]
  ) =>
  DRB.Booking ->
  SRide.Ride ->
  m ()
notfyDeliveryImageUploadedToBAP booking ride = do
  isValueAddNP <- CValueAddNP.isValueAddNP booking.bapId
  merchant <-
    CQM.findById booking.providerId
      >>= fromMaybeM (MerchantNotFound booking.providerId.getId)
  bppConfig <- QBC.findByMerchantIdDomainAndVehicle merchant.id "MOBILITY" (Utils.mapServiceTierToCategory booking.vehicleServiceTier) >>= fromMaybeM (InternalError "Beckn Config not found")
  driver <- QPerson.findById ride.driverId >>= fromMaybeM (PersonNotFound ride.driverId.getId)
  driverStats <- QDriverStats.findById ride.driverId >>= fromMaybeM DriverInfoNotFound
  vehicle <- QVeh.findById ride.driverId >>= fromMaybeM (DriverWithoutVehicle ride.driverId.getId)
  let riderPhone = Nothing
      paymentMethodInfo = Nothing
      paymentUrl = Nothing
      bookingDetails = ACL.BookingDetails {..}
      deliveryImageUploadReq = ACL.ParcelImageUploadedBuildReq ACL.DParcelImageUploadedReq {..}
  retryConfig <- asks (.shortDurationRetryCfg)
  deliveryImageUploadMsgV2 <- ACL.buildOnUpdateMessageV2 merchant booking Nothing deliveryImageUploadReq
  void $ callOnUpdateV2 deliveryImageUploadMsgV2 retryConfig merchant.id

callBecknAPIWithSignature' ::
  ( MonadFlow m,
    CoreMetrics m,
    IsBecknAPI api req res,
    SanitizedUrl api,
    ToJSON req,
    CacheFlow m r,
    HasFlowEnv m r '["kafkaProducerTools" ::: KafkaProducerTools],
    HasFlowEnv m r '["ondcTokenHashMap" ::: HMS.HashMap KeyConfig TokenConfig],
    EsqDBFlow m r
  ) =>
  Id Merchant.Merchant ->
  Text ->
  Text ->
  Proxy api ->
  BaseUrl ->
  HMS.HashMap BaseUrl BaseUrl ->
  req ->
  m res
callBecknAPIWithSignature' merchantId a b c d e req' = do
  fork ("sending " <> show b <> ", pushing ondc logs") do
    void $ pushLogs b (toJSON req') merchantId.getId "MOBILITY"
  Beckn.callBecknAPI (Just $ Euler.ManagerSelector $ getHttpManagerKey a) Nothing b c d e req'

sendChangeServiceTierUpdateToBAP ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    EncFlow m r,
    HasHttpClientOptions r c,
    HasShortDurationRetryCfg r c,
    HasFlowEnv m r '["nwAddress" ::: BaseUrl],
    HasFlowEnv m r '["internalEndPointHashMap" ::: HMS.HashMap BaseUrl BaseUrl],
    HasFlowEnv m r '["ondcTokenHashMap" ::: HMS.HashMap KeyConfig TokenConfig],
    HasFlowEnv m r '["fabricGatewayBaseUrl" ::: BaseUrl],
    HasFlowEnv m r '["kafkaProducerTools" ::: KafkaProducerTools]
  ) =>
  DRB.Booking ->
  DST.ServiceTierType ->
  HighPrecMoney ->
  Text ->
  Fare.FareParameters ->
  Maybe HighPrecMoney ->
  m ()
sendChangeServiceTierUpdateToBAP booking newVehicleServiceTier newEstimatedFare bppQuoteId fareParams discountAmount = do
  isValueAddNP <- CValueAddNP.isValueAddNP booking.bapId
  when isValueAddNP $ do
    merchant <-
      CQM.findById booking.providerId
        >>= fromMaybeM (MerchantNotFound booking.providerId.getId)
    let changeServiceTierReq =
          ACL.ChangeServiceTierBuildReq
            ACL.DChangeServiceTierReq
              { bookingId = booking.id,
                newVehicleServiceTier,
                newEstimatedFare,
                bppQuoteId,
                fareParams,
                discountAmount
              }
    retryConfig <- asks (.shortDurationRetryCfg)
    onUpdateMsg <- ACL.buildOnUpdateMessageV2 merchant booking Nothing changeServiceTierReq
    void $ callOnUpdateV2 onUpdateMsg retryConfig merchant.id

sendAddBaggageUpdateToBAP ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    EncFlow m r,
    HasHttpClientOptions r c,
    HasShortDurationRetryCfg r c,
    HasFlowEnv m r '["nwAddress" ::: BaseUrl],
    HasFlowEnv m r '["internalEndPointHashMap" ::: HMS.HashMap BaseUrl BaseUrl],
    HasFlowEnv m r '["ondcTokenHashMap" ::: HMS.HashMap KeyConfig TokenConfig],
    HasFlowEnv m r '["fabricGatewayBaseUrl" ::: BaseUrl],
    HasFlowEnv m r '["kafkaProducerTools" ::: KafkaProducerTools]
  ) =>
  DRB.Booking ->
  Int ->
  HighPrecMoney ->
  Fare.FareParameters ->
  m ()
sendAddBaggageUpdateToBAP booking numberOfLuggages newEstimatedFare fareParams = do
  isValueAddNP <- CValueAddNP.isValueAddNP booking.bapId
  when isValueAddNP $ do
    merchant <-
      CQM.findById booking.providerId
        >>= fromMaybeM (MerchantNotFound booking.providerId.getId)
    let addBaggageReq =
          ACL.AddBaggageBuildReq
            ACL.DAddBaggageReq
              { bookingId = booking.id,
                numberOfLuggages,
                newEstimatedFare,
                fareParams
              }
    retryConfig <- asks (.shortDurationRetryCfg)
    onUpdateMsg <- ACL.buildOnUpdateMessageV2 merchant booking Nothing addBaggageReq
    void $ callOnUpdateV2 onUpdateMsg retryConfig merchant.id

-- | A rider's AC upgrade: the fee and the fare it makes, as a fare preview (SOFT_UPDATE) or once the driver
-- accepted (CONFIRM_UPDATE). Sent with the rider-side request's id as the message id, like an edit.
sendAcUpgradeUpdateToBAP ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    EncFlow m r,
    HasHttpClientOptions r c,
    HasShortDurationRetryCfg r c,
    HasFlowEnv m r '["nwAddress" ::: BaseUrl],
    HasFlowEnv m r '["internalEndPointHashMap" ::: HMS.HashMap BaseUrl BaseUrl],
    HasFlowEnv m r '["ondcTokenHashMap" ::: HMS.HashMap KeyConfig TokenConfig],
    HasFlowEnv m r '["fabricGatewayBaseUrl" ::: BaseUrl],
    HasFlowEnv m r '["kafkaProducerTools" ::: KafkaProducerTools]
  ) =>
  DRB.Booking ->
  Id SRide.Ride ->
  DBUR.BookingUpdateRequest ->
  Fare.FareParameters ->
  HighPrecMoney ->
  DOU.UpdateType ->
  m ()
sendAcUpgradeUpdateToBAP booking rideId bookingUpdateReq fareParams acUpgradeCharge updateType = do
  isValueAddNP <- CValueAddNP.isValueAddNP booking.bapId
  when isValueAddNP $ do
    merchant <-
      CQM.findById booking.providerId
        >>= fromMaybeM (MerchantNotFound booking.providerId.getId)
    let req = ACL.AcUpgradeBuildReq ACL.DAcUpgradeReq {booking, rideId = rideId.getId, bookingUpdateReq, fareParams, acUpgradeCharge, updateType}
    retryConfig <- asks (.shortDurationRetryCfg)
    onUpdateMsg <- ACL.buildOnUpdateMessageV2 merchant booking (Just bookingUpdateReq.bapBookingUpdateRequestId) req
    void $ callOnUpdateV2 onUpdateMsg retryConfig merchant.id

-- | An AC upgrade that can't go ahead: the code is the reason (an 'SharedLogic.AcUpgrade.AcUpgradeIneligibility'
-- or a driver's answer such as DECLINED_BY_DRIVER), sent as the on_update error for the rider-side request.
sendAcUpgradeErrToBAP ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    EncFlow m r,
    HasHttpClientOptions r c,
    HasShortDurationRetryCfg r c,
    HasFlowEnv m r '["nwAddress" ::: BaseUrl],
    HasFlowEnv m r '["internalEndPointHashMap" ::: HMS.HashMap BaseUrl BaseUrl],
    HasFlowEnv m r '["ondcTokenHashMap" ::: HMS.HashMap KeyConfig TokenConfig],
    HasFlowEnv m r '["fabricGatewayBaseUrl" ::: BaseUrl],
    HasFlowEnv m r '["kafkaProducerTools" ::: KafkaProducerTools]
  ) =>
  DRB.Booking ->
  Text ->
  Text ->
  Text ->
  m ()
sendAcUpgradeErrToBAP booking bapBookingUpdateRequestId errorCode errorMessage = do
  isValueAddNP <- CValueAddNP.isValueAddNP booking.bapId
  when isValueAddNP $ do
    merchant <-
      CQM.findById booking.providerId
        >>= fromMaybeM (MerchantNotFound booking.providerId.getId)
    retryConfig <- asks (.shortDurationRetryCfg)
    errMsg <- ACL.buildOnUpdateError merchant booking (Just bapBookingUpdateRequestId) DOU.DErrorObject {errorCode, errorMessage}
    void $ callOnUpdateV2 errMsg retryConfig merchant.id

type FabricUnsignedAPI = ReqBody '[JSON] A.Value :> Post '[JSON] Ack.AckResponse

fabricUnsignedAPI :: Proxy FabricUnsignedAPI
fabricUnsignedAPI = Proxy

callBecknAPIUnsigned ::
  ( MonadFlow m,
    CoreMetrics m,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HMS.HashMap BaseUrl BaseUrl],
    HasRequestId r
  ) =>
  Text ->
  BaseUrl ->
  A.Value ->
  m Ack.AckResponse
callBecknAPIUnsigned action baseUrl body = do
  internalEndPointHashMap <- asks (.internalEndPointHashMap)
  let urlWithAction = baseUrl {baseUrlPath = baseUrlPath baseUrl <> "/" <> T.unpack action}
  Beckn.callBecknAPI Nothing Nothing action fabricUnsignedAPI urlWithAction internalEndPointHashMap body

betterDriverCutoffRadius :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => HighPrecMeters -> Maybe Double -> DRB.Booking -> Id DP.Person -> m HighPrecMeters
betterDriverCutoffRadius searchRadius mbProgressFraction booking driverId = do
  mbInitialDistance <- case booking.searchTryId of
    Nothing -> pure Nothing
    Just searchTryId -> fmap (metersToHighPrecMeters . (.straightLineDistanceToPickup)) . listToMaybe <$> QSRDE.findAllByDriverAndSearchTryId driverId searchTryId
  pure $ case mbInitialDistance of
    Just initialDistance | initialDistance > searchRadius -> initialDistance - realToFrac progressFraction * (initialDistance - searchRadius)
    _ -> searchRadius
  where
    progressFraction = max 0 . min 1 $ fromMaybe 0.5 mbProgressFraction
