module ExternalBPP.CallAPI.Search where

import qualified API.Types.UI.FRFSTicketService as API
import qualified Beckn.ACL.FRFS.Search as ACL
import qualified BecknV2.FRFS.Enums as Spec
import BecknV2.FRFS.Utils
import qualified Domain.Action.Beckn.FRFS.OnSearch as DOnSearch
import Domain.Types.BecknConfig
import Domain.Types.FRFSQuote as DFRFSQuote
import Domain.Types.FRFSRouteDetails
import Domain.Types.FRFSSearch as DSearch
import Domain.Types.IntegratedBPPConfig
import Domain.Types.Merchant
import Domain.Types.MerchantOperatingCity
import qualified Domain.Types.RouteStopMapping as Fields
import qualified Domain.Types.Station as DStation
import ExternalBPP.CallAPI.Types
import qualified ExternalBPP.Flow as Flow
import Kernel.External.MasterCloudForward (HasMasterCloudForwarder)
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getConfig)
import qualified SharedLogic.CallFRFSBPP as CallFRFSBPP
import SharedLogic.IntegratedBPPConfig (getProviderTag)
import qualified SharedLogic.IntegratedBPPConfig as SIBC
import qualified Storage.CachedQueries.OTPRest.OTPRest as OTPRest
import Storage.ConfigPilot.Config.RiderConfig (RiderConfigDimensions (..))
import Tools.Error
import qualified Tools.Fields as Fields
import qualified Tools.Metrics as Metrics

discoverySearch :: FRFSSearchFlow m r => Merchant -> BecknConfig -> IntegratedBPPConfig -> Bool -> API.FRFSDiscoverySearchAPIReq -> m ()
discoverySearch merchant bapConfig integratedBPPConfig storeGtfs req = do
  transactionId <- generateGUID
  let requestCity = SIBC.resolveOndcCity integratedBPPConfig req.city
  bknSearchReq <- ACL.buildSearchReq transactionId req.vehicleType bapConfig Nothing Nothing requestCity
  let redisCounter = DOnSearch.DiscoveryCounter {merchantId = merchant.id.getId, pageNo = 0, maxPageNo = 9999, integratedBppConfigId = Just integratedBPPConfig.id.getId, storeGtfs = Just storeGtfs}
  Redis.setExp (discoverySearchCounterKey (show transactionId)) redisCounter 3600
  logDebug $ "FRFS Discovery SearchReq " <> encodeToText bknSearchReq
  case integratedBPPConfig.providerConfig of
    ONDC ONDCBecknConfig {networkHostUrl} -> do
      let providerUrl = fromMaybe bapConfig.gatewayUrl networkHostUrl
      void $ CallFRFSBPP.search providerUrl bknSearchReq merchant.id
    _ -> do
      void $ CallFRFSBPP.search bapConfig.gatewayUrl bknSearchReq merchant.id

search :: (FRFSSearchFlow m r, HasShortDurationRetryCfg r c, HasMasterCloudForwarder r) => Merchant -> MerchantOperatingCity -> BecknConfig -> DSearch.FRFSSearch -> Maybe HighPrecMoney -> [[FRFSRouteDetails]] -> IntegratedBPPConfig -> [Spec.ServiceTierType] -> [DFRFSQuote.FRFSQuoteType] -> Bool -> Maybe Text -> Bool -> m ()
search merchant merchantOperatingCity bapConfig searchReq mbFare routeDetails integratedBPPConfig blacklistedServiceTiers blacklistedFareQuoteTypes isSingleMode mbProviderRouteId fromFrfsSearch = do
  Metrics.startMetrics Metrics.SEARCH_FRFS merchant.name searchReq.id.getId merchantOperatingCity.id.getId
  case integratedBPPConfig.providerConfig of
    ONDC ONDCBecknConfig {networkHostUrl, networkId, fareCachingAllowed} -> do
      fork ("FRFS ONDC SearchReq for " <> show bapConfig.vehicleCategory) $ do
        case (fareCachingAllowed, networkHostUrl, networkId, mbFare) of
          (Just True, Just _, Just _, _) ->
            withTryCatch "callExternalBPP:searchFlow" (Flow.search merchant merchantOperatingCity integratedBPPConfig bapConfig networkHostUrl networkId searchReq routeDetails blacklistedServiceTiers blacklistedFareQuoteTypes isSingleMode mbProviderRouteId)
              >>= \case
                Left err -> do
                  logError $ "Error in calling ONDC Search: " <> show err
                  callOndcSearch networkHostUrl
                Right onSearchReq -> do
                  if null onSearchReq.quotes
                    then do
                      logDebug $ "Quotes are null, calling ONDC Search"
                      callOndcSearch networkHostUrl
                    else do
                      fork "FRFS ONDC SearchReq for cache refresh" $ callOndcSearch networkHostUrl
                      processOnSearch onSearchReq
          _ -> callOndcSearch networkHostUrl
    _ -> do
      let countSearch = Metrics.incrementFRFSExternalBppCount merchant.id.getId merchantOperatingCity.id.getId (show searchReq.vehicleType) (getProviderTag integratedBPPConfig) Metrics.FRFSBppSearch
      isCrisViaRoutesEnabled <- checkCrisViaRoutesEnabled fromFrfsSearch integratedBPPConfig searchReq mbProviderRouteId
      if isCrisViaRoutesEnabled
        then do
          -- CRIS returns every route alternative in one response, so no discovery fallback here:
          -- an empty response means there is genuinely no subway route between the two stations.
          -- It is still counted EMPTY rather than SUCCESS: the label describes the response, and
          -- a provider that starts answering empty is exactly what the counter exists to surface.
          eOnSearchReq <- withTryCatch "callExternalBPP:crisViaRoutesSearch" $ Flow.crisViaRoutesSearch merchant merchantOperatingCity integratedBPPConfig bapConfig Nothing Nothing searchReq routeDetails blacklistedServiceTiers blacklistedFareQuoteTypes isSingleMode mbProviderRouteId
          onSearchReq <- case eOnSearchReq of
            Left err -> do
              countSearch Metrics.FRFSBppFailed
              throwM err
            Right res -> pure res
          countSearch $ if null onSearchReq.quotes then Metrics.FRFSBppEmpty else Metrics.FRFSBppSucceeded
          processOnSearch onSearchReq
          --enriching route stations json and stations json in fork for FRFS Subway
          fork "Enriching CRIS route stations" $ DOnSearch.enrichRouteStations searchReq.id integratedBPPConfig
        else do
          eOnSearchReq <- withTryCatch "callExternalBPP:directSearchFlow" $ Flow.search merchant merchantOperatingCity integratedBPPConfig bapConfig Nothing Nothing searchReq routeDetails blacklistedServiceTiers blacklistedFareQuoteTypes isSingleMode mbProviderRouteId
          onSearchReq <- case eOnSearchReq of
            Left err -> do
              countSearch Metrics.FRFSBppFailed
              throwM err
            Right res -> pure res
          if null onSearchReq.quotes
            then do
              logDebug $ "Quotes are null, calling Multimodal Discovery Search"
              countSearch Metrics.FRFSBppEmpty
              onSearchReq' <- Flow.multimodalDiscoverySearch merchant merchantOperatingCity integratedBPPConfig bapConfig Nothing Nothing searchReq routeDetails blacklistedServiceTiers blacklistedFareQuoteTypes isSingleMode mbProviderRouteId
              processOnSearch onSearchReq'
            else do
              countSearch Metrics.FRFSBppSucceeded
              processOnSearch onSearchReq
  where
    processOnSearch :: (FRFSSearchFlow m r, HasShortDurationRetryCfg r c) => DOnSearch.DOnSearch -> m ()
    processOnSearch onSearchReq = do
      validatedDOnSearch <- DOnSearch.validateRequest onSearchReq
      DOnSearch.onSearch onSearchReq validatedDOnSearch

    callOndcSearch :: (FRFSSearchFlow m r, HasShortDurationRetryCfg r c) => Maybe BaseUrl -> m ()
    callOndcSearch networkHostUrl = do
      let providerUrl = fromMaybe bapConfig.gatewayUrl networkHostUrl
          cityForOndc = SIBC.resolveOndcCity integratedBPPConfig merchantOperatingCity.city
      fromStation <- OTPRest.getStationByGtfsIdAndStopCode searchReq.fromStationCode integratedBPPConfig >>= fromMaybeM (StationNotFound searchReq.fromStationCode)
      toStation <- OTPRest.getStationByGtfsIdAndStopCode searchReq.toStationCode integratedBPPConfig >>= fromMaybeM (StationNotFound searchReq.toStationCode)
      routeStopMappingFromStation <- OTPRest.getRouteStopMappingByStopCode searchReq.fromStationCode integratedBPPConfig
      routeStopMappingToStation <- OTPRest.getRouteStopMappingByStopCode searchReq.toStationCode integratedBPPConfig
      let fromStationProviderCode = fromMaybe searchReq.fromStationCode (listToMaybe routeStopMappingFromStation <&> (.providerCode))
          toStationProviderCode = fromMaybe searchReq.toStationCode (listToMaybe routeStopMappingToStation <&> (.providerCode))
      bknSearchReq <- ACL.buildSearchReq searchReq.id.getId searchReq.vehicleType bapConfig (Just $ fromStation {DStation.code = fromStationProviderCode}) (Just $ toStation {DStation.code = toStationProviderCode}) cityForOndc
      logDebug $ "FRFS SearchReq " <> encodeToText bknSearchReq
      void $ CallFRFSBPP.search providerUrl bknSearchReq merchant.id

-- | Scopes the CRIS via routes search to searches that name no route at all, since it answers with
-- every route alternative. A subway leg inside a multimodal journey refreshes the fare of a route it
-- has already chosen, and passes that route down, so it keeps the single route behaviour.
-- Via-routes search is only for the standalone /frfs/search API; multimodal legs, partner org and
-- reschedule searches always take the direct search path.
checkCrisViaRoutesEnabled :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Bool -> IntegratedBPPConfig -> DSearch.FRFSSearch -> Maybe Text -> m Bool
checkCrisViaRoutesEnabled fromFrfsSearch integratedBPPConfig searchReq mbProviderRouteId =
  case (integratedBPPConfig.providerConfig, searchReq.vehicleType) of
    (CRIS _, Spec.SUBWAY) | fromFrfsSearch && isNothing mbProviderRouteId && isNothing searchReq.routeCode -> do
      mbRiderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = searchReq.merchantOperatingCityId.getId}) Nothing
      return $ fromMaybe False (mbRiderConfig >>= (.enableSubwayFrfsSearch))
    _ -> return False
