module Lib.JourneyLeg.Common.FRFS
  ( module Lib.JourneyLeg.Common.FRFS,
    module Reexport,
  )
where

import qualified API.Types.UI.FRFSTicketService as API
import qualified API.Types.UI.MultimodalConfirm as APITypes
import qualified BecknV2.FRFS.Enums as Spec
import BecknV2.FRFS.Utils
import qualified BecknV2.OnDemand.Enums as Enums
import Control.Applicative ((<|>))
import qualified Data.HashMap.Strict as HM
import qualified Data.List.NonEmpty as NE
import qualified Domain.Action.UI.FRFSTicketService as FRFSTicketService
import Domain.Types.FRFSQuote
import qualified Domain.Types.FRFSQuote as DFRFSQuote
import Domain.Types.FRFSQuoteCategoryType
import Domain.Types.FRFSRouteDetails
import Domain.Types.FRFSSearch
import qualified Domain.Types.IntegratedBPPConfig as DIBC
import qualified Domain.Types.JourneyLeg as DJourneyLeg
import qualified Domain.Types.Merchant as DMerchant
import Domain.Types.MerchantOperatingCity
import qualified Domain.Types.Person as DPerson
import qualified Domain.Types.PurchasedPassPayment as DPPP
import qualified Domain.Types.RecentLocation as DRL
import qualified Domain.Types.RouteDetails as RD
import qualified Domain.Types.RouteStopMapping as Fields
import Domain.Types.Trip as DTrip
import Domain.Utils (mapConcurrently)
import ExternalBPP.CallAPI as CallExternalBPP
import ExternalBPP.ExternalAPI.CallAPI as CallAPI
import qualified ExternalBPP.Flow as Flow
import Kernel.External.MasterCloudForward (HasMasterCloudForwarder)
import qualified Kernel.External.MultiModal.Interface.Types as Fields
import Kernel.External.Types (ServiceFlow)
import Kernel.Prelude
import Kernel.Storage.Esqueleto hiding (isNothing)
import qualified Kernel.Storage.Esqueleto as DB
import Kernel.Storage.Hedis as Redis
import qualified Kernel.Storage.Hedis as Hedis
import Kernel.Streaming.Kafka.Producer.Types (HasKafkaProducer)
import Kernel.Tools.Metrics.CoreMetrics
import qualified Kernel.Types.Beckn.Context as Context
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Types.Version (CloudType (..))
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getConfig, getOneConfig)
import Lib.JourneyLeg.Common.FRFSJourneyUtils as Reexport
import qualified Lib.JourneyModule.State.Types as JMStateTypes
import qualified Lib.JourneyModule.State.Utils as JMStateUtils
import qualified Lib.JourneyModule.Types as JT
import qualified Lib.JourneyModule.Utils as JMU
import qualified SharedLogic.External.LocationTrackingService.Types as LT
import qualified SharedLogic.FRFSCancel as FRFSCancel
import qualified SharedLogic.FRFSCancelJourney as FRFSCancelJourney
import SharedLogic.FRFSConfirm
import qualified SharedLogic.FRFSLiveTrip as FRFSLiveTrip
import qualified SharedLogic.FRFSPassOverride as FRFSPassOverride
import SharedLogic.FRFSUtils
import qualified SharedLogic.IntegratedBPPConfig as SIBC
import qualified Storage.CachedQueries.BecknConfig as CQBC
import qualified Storage.CachedQueries.Merchant as CQM
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import qualified Storage.CachedQueries.Merchant.MultiModalBus as CQMMB
import qualified Storage.CachedQueries.OTPRest.OTPRest as OTPRest
import Storage.ConfigPilot.Config.BecknConfig (BecknConfigDimensions (..))
import Storage.ConfigPilot.Config.RiderConfig (RiderConfigDimensions (..))
import qualified Storage.Queries.FRFSQuote as QFRFSQuote
import qualified Storage.Queries.FRFSSearch as QFRFSSearch
import qualified Storage.Queries.FRFSTicketBooking as QTBooking
import qualified Storage.Queries.JourneyLeg as QJourneyLeg
import qualified Tools.ActorInfo as ActorInfo
import Tools.Error
import qualified Tools.Fields as Fields
import qualified Tools.Metrics.BAPMetrics as Metrics

-- getState and other functions from the original file...

getState :: (CacheFlow m r, EncFlow m r, EsqDBFlow m r, MonadFlow m, HasFlowEnv m r '["ltsCfg" ::: LT.LocationTrackingeServiceConfig, "cloudType" ::: Maybe CloudType, "internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl], HasRequestId r, Redis.HedisLTSFlowEnv r, HasShortDurationRetryCfg r c, HasKafkaProducer r, Metrics.HasBAPMetrics m r) => DTrip.MultimodalTravelMode -> Id FRFSSearch -> [APITypes.RiderLocationReq] -> Bool -> Maybe Text -> DJourneyLeg.JourneyLeg -> Maybe Text -> m JT.JourneyLegState
getState mode searchId riderLastPoints movementDetected routeCodeForDetailedTracking journeyLeg mbFleetNo = do
  logDebug $ "CFRFS getState: searchId: " <> searchId.getId <> ", mode: " <> show mode
  mbBooking <- QTBooking.findBySearchId searchId
  now <- getCurrentTime
  let userPosition = (.latLong) <$> listToMaybe riderLastPoints
  case mbBooking of
    Just booking -> do
      integratedBppConfig <- SIBC.findIntegratedBPPConfigFromEntity booking
      (oldStatus, bookingStatus, trackingStatuses) <- JMStateUtils.getFRFSAllStatuses journeyLeg (Just booking)
      case mode of
        DTrip.Bus -> do
          logDebug $ "CFRFS getState: Processing Bus leg for booking with searchId: " <> show searchId.getId
          mbCurrentLegDetails <- QJourneyLeg.findByLegSearchId (Just searchId.getId)

          let bookedForRouteId = routeCodeForDetailedTracking <|> (mbCurrentLegDetails >>= (listToMaybe . (.routeDetails)) >>= (.routeGtfsId) <&> gtfsIdtoDomainCode)

          let routesToUseForTrackVehicles = concat (mapMaybe (.alternateRouteIds) journeyLeg.routeDetails) <> (fromMaybe [] $ bookedForRouteId <&> (: []))

          -- Fetch all bus data for the route using getRoutesBuses
          (allBusDataForRoute, routeStopMappings) <- do
            buses <- concat <$> mapConcurrently (\rc -> (.buses) <$> CQMMB.getRoutesBuses rc integratedBppConfig) routesToUseForTrackVehicles
            routeStopMappings <- HM.fromList <$> mapConcurrently (\rc -> (rc,) <$> HM.fromList . map (\a -> (a.stopCode, a)) <$> OTPRest.getRouteStopMappingByRouteCode rc integratedBppConfig) routesToUseForTrackVehicles
            return (buses, routeStopMappings)

          -- Fetch user's boarding station and leg's end station details
          mbUserBoardingStation <- OTPRest.getStationByGtfsIdAndStopCode booking.fromStationCode integratedBppConfig
          mbLegEndStation <- OTPRest.getStationByGtfsIdAndStopCode booking.toStationCode integratedBppConfig
          logDebug $ "CFRFS getState: Processing Bus leg for booking with mbUserBoardingStation:" <> show mbUserBoardingStation <> "mbLegEndStation: " <> show mbLegEndStation
          let (trackingStatus, trackingStatusLastUpdatedAt) =
                case listToMaybe trackingStatuses of
                  Just (_, ts, tsupAt) -> (ts, tsupAt)
                  Nothing -> (JMStateTypes.InPlan, now)
          let baseStateData =
                JT.JourneyLegStateData
                  { status = oldStatus,
                    bookingStatus,
                    trackingStatus,
                    trackingStatusLastUpdatedAt,
                    userPosition,
                    JT.vehiclePositions = [], -- Will be populated based on status
                    legOrder = journeyLeg.sequenceNumber,
                    subLegOrder = 1,
                    mode,
                    fleetNo = mbCurrentLegDetails >>= (.finalBoardedBusNumber),
                    serviceTierType = mbCurrentLegDetails >>= (.finalBoardedBusServiceTierType),
                    merchantOperatingCityId = booking.merchantOperatingCityId
                  }
          mbQuote <- QFRFSQuote.findById booking.quoteId
          validBuses <-
            case mbQuote of
              Just quote -> do
                let routeStations :: Maybe [API.FRFSRouteStationsAPI] = decodeFromText =<< quote.routeStationsJson
                let mbServiceTier = listToMaybe $ mapMaybe (.vehicleServiceTier) (fromMaybe [] routeStations)
                case mbServiceTier of
                  Just serviceTier -> do
                    riderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = booking.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (RiderConfigDoesNotExist booking.merchantOperatingCityId.getId)
                    let allowedVariants = maybe (defaultBusBoardingRelationshitCfg serviceTier._type) (.canBoardIn) $ find (\serviceRelationShip -> serviceRelationShip.vehicleType == Enums.BUS && serviceRelationShip.serviceTierType == serviceTier._type) =<< riderConfig.serviceTierRelationshipCfg
                    map fst . filter (\(_bs, mbVehicleServiceTier) -> maybe True (\vehicleServiceTier -> vehicleServiceTier `elem` allowedVariants) mbVehicleServiceTier)
                      <$> mapConcurrently
                        ( \busData -> do
                            vd <- OTPRest.getVehicleServiceType integratedBppConfig busData.vehicleNumber Nothing
                            return (busData, vd <&> (.service_type))
                        )
                        allBusDataForRoute
                  Nothing -> pure allBusDataForRoute
              Nothing -> pure allBusDataForRoute
          vehiclePositionsToReturn <-
            processBusLegState
              now
              mbCurrentLegDetails
              bookedForRouteId
              riderLastPoints
              booking.merchantOperatingCityId
              mbUserBoardingStation
              mbLegEndStation
              validBuses
              routeStopMappings
              trackingStatus
              movementDetected
              integratedBppConfig
              mbFleetNo

          let detailedStateData = baseStateData {JT.vehiclePositions = vehiclePositionsToReturn}
          -- Commented out: Automatic fleet number finalization based on rider location
          -- finalStateData <- updateFleetNoIfFinalized integratedBppConfig detailedStateData mbCurrentLegDetails searchId (isJust mbBooking)
          -- return $ JT.Single finalStateData
          return $ JT.Single detailedStateData
        _ -> do
          let journeyLegStates =
                [ JT.JourneyLegStateData
                    { status = JMStateUtils.castTrackingStatusToJourneyLegStatus trackingStatus,
                      bookingStatus,
                      trackingStatus,
                      trackingStatusLastUpdatedAt,
                      userPosition,
                      JT.vehiclePositions = [],
                      legOrder = journeyLeg.sequenceNumber,
                      subLegOrder,
                      mode,
                      fleetNo = Nothing,
                      serviceTierType = Nothing,
                      merchantOperatingCityId = journeyLeg.merchantOperatingCityId
                    }
                  | (subLegOrder, trackingStatus, trackingStatusLastUpdatedAt) <- trackingStatuses
                ]
          return $ JT.Transit journeyLegStates
    Nothing -> do
      searchReq <- QFRFSSearch.findById searchId >>= fromMaybeM (SearchRequestNotFound searchId.getId)
      integratedBppConfig <- SIBC.findIntegratedBPPConfigFromEntity searchReq
      (oldStatus, bookingStatus, trackingStatuses) <- JMStateUtils.getFRFSAllStatuses journeyLeg Nothing
      case mode of
        DTrip.Bus -> do
          mbCurrentLegDetails <- QJourneyLeg.findByLegSearchId (Just searchId.getId)

          let bookedForRouteId = routeCodeForDetailedTracking <|> (mbCurrentLegDetails >>= (listToMaybe . (.routeDetails)) >>= (.routeGtfsId) <&> gtfsIdtoDomainCode)

          let routesToUseForTrackVehicles = concat (mapMaybe (.alternateRouteIds) journeyLeg.routeDetails) <> (fromMaybe [] $ bookedForRouteId <&> (: []))

          -- Fetch all bus data for the route using getRoutesBuses
          (allBusDataForRoute, routeStopMappings) <- do
            buses <- concat <$> mapConcurrently (\rc -> (.buses) <$> CQMMB.getRoutesBuses rc integratedBppConfig) routesToUseForTrackVehicles
            routeStopMappings <- HM.fromList <$> mapConcurrently (\rc -> (rc,) <$> HM.fromList . map (\a -> (a.stopCode, a)) <$> OTPRest.getRouteStopMappingByRouteCode rc integratedBppConfig) routesToUseForTrackVehicles
            return (buses, routeStopMappings)

          -- Fetch user's boarding station and leg's end station details
          mbUserBoardingStation <- OTPRest.getStationByGtfsIdAndStopCode searchReq.fromStationCode integratedBppConfig
          mbLegEndStation <- OTPRest.getStationByGtfsIdAndStopCode searchReq.toStationCode integratedBppConfig
          let (trackingStatus, trackingStatusLastUpdatedAt) =
                case listToMaybe trackingStatuses of
                  Just (_, ts, tsupAt) -> (ts, tsupAt)
                  Nothing -> (JMStateTypes.InPlan, now)
          let baseStateData =
                JT.JourneyLegStateData
                  { status = oldStatus,
                    bookingStatus,
                    trackingStatus,
                    trackingStatusLastUpdatedAt,
                    userPosition,
                    JT.vehiclePositions = [], -- Will be populated based on status
                    legOrder = journeyLeg.sequenceNumber,
                    subLegOrder = 1,
                    mode,
                    fleetNo = mbCurrentLegDetails >>= (.finalBoardedBusNumber),
                    serviceTierType = mbCurrentLegDetails >>= (.finalBoardedBusServiceTierType),
                    merchantOperatingCityId = journeyLeg.merchantOperatingCityId
                  }

          vehiclePositionsToReturn <-
            processBusLegState
              now
              mbCurrentLegDetails
              bookedForRouteId
              riderLastPoints
              searchReq.merchantOperatingCityId
              mbUserBoardingStation
              mbLegEndStation
              allBusDataForRoute
              routeStopMappings
              trackingStatus
              movementDetected
              integratedBppConfig
              mbFleetNo

          let detailedStateData = baseStateData {JT.vehiclePositions = vehiclePositionsToReturn}
          logDebug $ "CFRFS getState: Detailed state data for without booking: " <> show vehiclePositionsToReturn
          -- Commented out: Automatic fleet number finalization based on rider location
          -- finalStateData <- updateFleetNoIfFinalized integratedBppConfig detailedStateData mbCurrentLegDetails searchId (isJust mbBooking)
          -- return $ JT.Single finalStateData
          return $ JT.Single detailedStateData
        _ -> do
          -- Other modes (Metro, Subway, etc.)
          let journeyLegStates =
                [ JT.JourneyLegStateData
                    { status = JMStateUtils.castTrackingStatusToJourneyLegStatus trackingStatus,
                      bookingStatus,
                      trackingStatus,
                      trackingStatusLastUpdatedAt,
                      userPosition,
                      JT.vehiclePositions = [],
                      legOrder = journeyLeg.sequenceNumber,
                      subLegOrder = subLegOrder,
                      mode,
                      fleetNo = Nothing,
                      serviceTierType = Nothing,
                      merchantOperatingCityId = journeyLeg.merchantOperatingCityId
                    }
                  | (subLegOrder, trackingStatus, trackingStatusLastUpdatedAt) <- trackingStatuses
                ]
          return $ JT.Transit journeyLegStates

-- where
--   updateFleetNoIfFinalized ::
--     (CacheFlow m r, EncFlow m r, EsqDBFlow m r, MonadFlow m, HasFlowEnv m r '["ltsCfg" ::: LT.LocationTrackingeServiceConfig], HasField "ltsHedisEnv" r Redis.HedisEnv, HasShortDurationRetryCfg r c, HasKafkaProducer r) =>
--     DIBC.IntegratedBPPConfig ->
--     JT.JourneyLegStateData ->
--     Maybe DJourneyLeg.JourneyLeg ->
--     Id FRFSSearch ->
--     Bool ->
--     m JT.JourneyLegStateData
--   updateFleetNoIfFinalized integratedBppConfig detailedStateData mbCurrentLegDetails searchId' isBooking =
--     if detailedStateData.status `elem` [JPT.Finishing, JPT.Completed]
--       then do
--         case mbCurrentLegDetails of
--           Just legToUpdate -> do
--             case legToUpdate.finalBoardedBusNumber of
--               Nothing -> do
--                 bestCandidateResult <- Hedis.zrevrangeWithscores (topVehicleCandidatesKeyFRFS (legToUpdate.id.getId)) 0 0
--                 case bestCandidateResult of
--                   [] -> pure detailedStateData
--                   ((bestVehicleNumber, _) : _) -> do
--                     mbVehicleRouteInfo <- JMU.getVehicleLiveRouteInfo [integratedBppConfig] bestVehicleNumber
--                     let mbVehicleInfo = mbVehicleRouteInfo <&> snd
--                     QJourneyLeg.updateByPrimaryKey $
--                       legToUpdate
--                         { DJourneyLeg.finalBoardedBusNumber = Just bestVehicleNumber,
--                           DJourneyLeg.finalBoardedBusNumberSource = Just DJourneyLeg.Detected,
--                           DJourneyLeg.finalBoardedDepotNo = mbVehicleInfo >>= (.depot),
--                           DJourneyLeg.finalBoardedWaybillId = mbVehicleInfo >>= (.waybillId),
--                           DJourneyLeg.finalBoardedScheduleNo = mbVehicleInfo >>= (.scheduleNo),
--                           DJourneyLeg.finalBoardedBusServiceTierType = mbVehicleInfo <&> (.serviceType)
--                         }
--                     -- Update in-memory detailedStateData as well
--                     pure (detailedStateData :: JT.JourneyLegStateData) {JT.fleetNo = Just bestVehicleNumber}
--               Just _ -> pure detailedStateData
--           Nothing -> do
--             logError $ "CFRFS getState: Could not find leg to update finalBoardedBusNumber for searchId: " <> searchId'.getId
--             pure detailedStateData
--       else do
--         when isBooking $ logDebug $ "CFRFS getState: Not finalizing state for booking with searchId: " <> searchId'.getId <> "for state: " <> show detailedStateData
--         pure detailedStateData

getFare :: (CoreMetrics m, CacheFlow m r, EncFlow m r, EsqDBFlow m r, DB.EsqDBReplicaFlow m r, HedisLTSFlowEnv r, HasKafkaProducer r, Metrics.HasBAPMetrics m r, HasShortDurationRetryCfg r c, HasMasterCloudForwarder r) => Id DPerson.Person -> DMerchant.Merchant -> MerchantOperatingCity -> Spec.VehicleCategory -> Maybe Spec.ServiceTierType -> [FRFSRouteDetails] -> Maybe UTCTime -> Maybe Text -> Maybe Text -> Maybe Text -> [Spec.ServiceTierType] -> [DFRFSQuote.FRFSQuoteType] -> Bool -> Maybe Spec.ServiceTierType -> m (Bool, Maybe JT.GetFareResponse)
getFare riderId merchant merchantOperatingCity vehicleCategory serviecType routeDetails mbFromArrivalTime agencyGtfsId mbSearchReqId mbProviderRouteId blacklistedServiceTiers blacklistedFareQuoteTypes isSingleMode mbPreferredServiceTier = do
  integratedBPPConfig <- SIBC.findIntegratedBPPConfigFromAgency agencyGtfsId merchantOperatingCity.id (frfsVehicleCategoryToBecknVehicleCategory vehicleCategory) DIBC.MULTIMODAL
  case routeDetails of
    [] -> do
      logError $ "No Route Details Found for Vehicle Category : " <> show vehicleCategory <> "for riderId: " <> show riderId
      return (True, Nothing)
    _ ->
      let fareRoute = mkFareRouteFromFRFSDetails routeDetails mbProviderRouteId
       in JMU.measureLatency (withTryCatch "getFares:getFaresForRouteDetails" $ Flow.getFares riderId merchant.id merchantOperatingCity.id integratedBPPConfig fareRoute vehicleCategory serviecType mbSearchReqId blacklistedServiceTiers blacklistedFareQuoteTypes False isSingleMode) ("getFares" <> show vehicleCategory <> " routeDetails: " <> show fareRoute.segments)
            >>= \case
              Right (isFareMandatory, []) -> do
                logError $ "Getting Empty Fares for Vehicle Category : " <> show vehicleCategory <> "for riderId: " <> show riderId
                return (isFareMandatory, Nothing)
              Right (isFareMandatory, fares) -> do
                now <- getCurrentTime
                let arrivalTime = fromMaybe now mbFromArrivalTime
                -- L.setOptionLocal QRSTT.CalledForFare True
                ((possibleServiceTiers, availableFares), mbPossibleRoutes) <- case serviecType of
                  Just serviceTier -> pure ((Just [serviceTier], fares), Nothing) -- bypassing as in case of serviceType/serviceTier is passed, we only calculate fare for that type
                  Nothing -> JMU.measureLatency (filterAvailableBuses arrivalTime fareRoute.segments integratedBPPConfig fares) ("filterAvailableBuses" <> show vehicleCategory <> " routeDetails: " <> show fareRoute.segments)
                -- L.setOptionLocal QRSTT.CalledForFare False

                (mbMinFarePerRoute, mbMaxFarePerRoute) <- case vehicleCategory of
                  Spec.BUS -> do
                    mbSelectedServiceTierQuote <- JMU.sortAndGetBusFares merchantOperatingCity.id mbPreferredServiceTier availableFares
                    case mbSelectedServiceTierQuote of
                      Just selectedServiceTierQuote -> pure (Just selectedServiceTierQuote, Just selectedServiceTierQuote)
                      Nothing -> pure (selectMinFare availableFares, selectMaxFare availableFares)
                  _ -> pure (selectMinFare availableFares, selectMaxFare availableFares)
                logDebug $ "all fares: " <> show fares <> "min fare: " <> show mbMinFarePerRoute <> "max fare: " <> show mbMaxFarePerRoute <> "possible service tiers: " <> show possibleServiceTiers <> "available fares: " <> show availableFares
                case (mbMinFarePerRoute, mbMaxFarePerRoute) of
                  (Just minFare, Just maxFare) -> do
                    let minAdultFare = maybe (HighPrecMoney 0.0) (.price.amount) (find (\category -> category.category == ADULT) minFare.categories)
                        maxAdultFare = maybe (HighPrecMoney 0.0) (.price.amount) (find (\category -> category.category == ADULT) maxFare.categories)
                    return (isFareMandatory, Just $ JT.GetFareResponse {liveVehicleAvailableServiceTypes = possibleServiceTiers, estimatedMinFare = minAdultFare, estimatedMaxFare = maxAdultFare, possibleRoutes = mbPossibleRoutes})
                  _ -> do
                    logError $ "No Fare Found for Vehicle Category : " <> show vehicleCategory <> "for riderId: " <> show riderId
                    return (isFareMandatory, Nothing)
              Left err -> do
                logError $ "Exception Occured in Get Fare for Vehicle Category : " <> show vehicleCategory <> ", Error : " <> show err
                return (True, Nothing)
  where
    mkFareRouteFromFRFSDetails :: [FRFSRouteDetails] -> Maybe Text -> CallAPI.FareRoute
    mkFareRouteFromFRFSDetails rds mbPrId =
      CallAPI.FareRoute
        { segments = NE.fromList $ mapMaybe (\rd -> (\rc -> CallAPI.BasicRouteDetail {routeCode = rc, startStopCode = rd.startStationCode, endStopCode = rd.endStationCode, color = Nothing}) <$> rd.routeCode) rds,
          mbProviderRouteId = mbPrId
        }

    filterAvailableBuses :: (EsqDBFlow m r, EsqDBReplicaFlow m r, EncFlow m r, MonadFlow m, CacheFlow m r, Hedis.HedisLTSFlowEnv r, HasKafkaProducer r, HasShortDurationRetryCfg r c) => UTCTime -> NE.NonEmpty CallAPI.BasicRouteDetail -> DIBC.IntegratedBPPConfig -> [FRFSFare] -> m ((Maybe [Spec.ServiceTierType], [FRFSFare]), Maybe [RD.AvailableRoutesByTier])
    filterAvailableBuses arrivalTime fareRouteDetails integratedBPPConfig fares = do
      case vehicleCategory of
        Spec.BUS -> do
          -- Above getFares function return fares for all types of buses (e.g. AC, Non-AC, Ordinary, etc.) but instead of showing all types of buses to user,
          -- Check for all possible buses available in next hour and just show fares for those buses to avoid confusion
          let startStationCode = (NE.head fareRouteDetails).startStopCode
          let endStationCode = (NE.last fareRouteDetails).endStopCode
          let selectedFareRouteCodes = mapMaybe (.routeCode) routeDetails
          (possibleServiceTiers, possibleRoutes) <- getAvailableBusServiceTiers integratedBPPConfig merchant.id merchantOperatingCity.id startStationCode endStationCode selectedFareRouteCodes arrivalTime
          if null possibleRoutes
            then do
              logInfo $ "filterAvailableBuses: no bus schedule found from " <> startStationCode <> " to " <> endStationCode <> ", keeping the fares of every tier"
              return ((Nothing, fares), Nothing)
            else do
              logDebug $ "filterAvailableBuses: selectedFareRouteCodes = " <> show selectedFareRouteCodes
              logDebug $ "filterAvailableBuses: possibleRoutes count = " <> show (length possibleRoutes) <> ", details = " <> show (map (\r -> (r.serviceTier, map (.routeCode) r.availableRoutesInfo)) possibleRoutes)
              let routeFilterResults =
                    map
                      ( \route ->
                          let routeCodes = map (.routeCode) route.availableRoutesInfo
                              passesFilter = all (\rd -> rd `elem` routeCodes) selectedFareRouteCodes
                           in (route.serviceTier, routeCodes, passesFilter)
                      )
                      possibleRoutes
              logDebug $ "filterAvailableBuses: route filter analysis = " <> show routeFilterResults
              logDebug $ "filterAvailableBuses: final possibleServiceTiers = " <> show possibleServiceTiers
              let filteredFares = filter (\fare -> fare.vehicleServiceTier.serviceTierType `elem` possibleServiceTiers) fares
              logDebug $ "filterAvailableBuses: returning possibleServiceTiers = " <> show possibleServiceTiers <> ", filteredFares count = " <> show (length filteredFares)
              return ((Just possibleServiceTiers, filteredFares), Just possibleRoutes)
        _ -> return ((Nothing, fares), Nothing)

    selectMinFare :: [FRFSFare] -> Maybe FRFSFare
    selectMinFare [] = Nothing
    selectMinFare fares =
      Just $
        minimumBy
          ( \fare1 fare2 ->
              let fare1Amt = maybe 0.0 (.price.amount.getHighPrecMoney) (find (\category -> category.category == ADULT) fare1.categories)
                  fare2Amt = maybe 0.0 (.price.amount.getHighPrecMoney) (find (\category -> category.category == ADULT) fare2.categories)
               in compare fare1Amt fare2Amt
          )
          fares

    selectMaxFare :: [FRFSFare] -> Maybe FRFSFare
    selectMaxFare [] = Nothing
    selectMaxFare fares =
      Just $
        maximumBy
          ( \fare1 fare2 ->
              let fare1Amt = maybe 0.0 (.price.amount.getHighPrecMoney) (find (\category -> category.category == ADULT) fare1.categories)
                  fare2Amt = maybe 0.0 (.price.amount.getHighPrecMoney) (find (\category -> category.category == ADULT) fare2.categories)
               in compare fare1Amt fare2Amt
          )
          fares

getAvailableBusServiceTiers ::
  (EsqDBFlow m r, EsqDBReplicaFlow m r, EncFlow m r, MonadFlow m, CacheFlow m r, Hedis.HedisLTSFlowEnv r, HasKafkaProducer r, HasShortDurationRetryCfg r c) =>
  DIBC.IntegratedBPPConfig ->
  Id DMerchant.Merchant ->
  Id MerchantOperatingCity ->
  Text ->
  Text ->
  [Text] ->
  UTCTime ->
  m ([Spec.ServiceTierType], [RD.AvailableRoutesByTier])
getAvailableBusServiceTiers integratedBPPConfig merchantId merchantOperatingCityId startStationCode endStationCode routeCodes arrivalTime = do
  (_, possibleRoutes, _) <- JMU.findPossibleRoutes Nothing startStationCode endStationCode arrivalTime integratedBPPConfig merchantId merchantOperatingCityId Enums.BUS True False False False
  let possibleServiceTiers = map (.serviceTier) $ filter (\route -> all (`elem` map (.routeCode) route.availableRoutesInfo) routeCodes) possibleRoutes
  pure (possibleServiceTiers, possibleRoutes)

getBusServiceTiersForLeg ::
  (EsqDBFlow m r, EsqDBReplicaFlow m r, EncFlow m r, MonadFlow m, CacheFlow m r, Hedis.HedisLTSFlowEnv r, HasKafkaProducer r, HasShortDurationRetryCfg r c) =>
  DJourneyLeg.JourneyLeg ->
  m (Maybe [Spec.ServiceTierType], [RD.AvailableRoutesByTier])
getBusServiceTiersForLeg journeyLeg =
  case (listToMaybe journeyLeg.routeDetails, listToMaybe (reverse journeyLeg.routeDetails)) of
    (Just firstRouteDetail, Just lastRouteDetail) ->
      case (firstRouteDetail.fromStopCode <|> (gtfsIdtoDomainCode <$> firstRouteDetail.fromStopGtfsId), lastRouteDetail.toStopCode <|> (gtfsIdtoDomainCode <$> lastRouteDetail.toStopGtfsId)) of
        (Just startStationCode, Just endStationCode) -> do
          now <- getCurrentTime
          let routeCodes = mapMaybe (fmap gtfsIdtoDomainCode . (.routeGtfsId)) journeyLeg.routeDetails
          withTryCatch "getBusServiceTiersForLeg" (lookupServiceTiers startStationCode endStationCode routeCodes (fromMaybe now journeyLeg.fromArrivalTime)) >>= \case
            Right (serviceTiers@(_ : _), possibleRoutes) -> pure (Just serviceTiers, possibleRoutes)
            Right ([], possibleRoutes) -> pure (Nothing, possibleRoutes)
            Left err -> do
              logError $ "Bus service tiers unavailable for journey leg " <> journeyLeg.id.getId <> ": " <> show err
              pure (Nothing, [])
        _ -> pure (Nothing, [])
    _ -> pure (Nothing, [])
  where
    lookupServiceTiers startStationCode endStationCode routeCodes arrivalTime = do
      integratedBPPConfig <- SIBC.findIntegratedBPPConfigFromAgency (journeyLeg.agency >>= (.gtfsId)) journeyLeg.merchantOperatingCityId Enums.BUS DIBC.MULTIMODAL
      getAvailableBusServiceTiers integratedBPPConfig journeyLeg.merchantId journeyLeg.merchantOperatingCityId startStationCode endStationCode routeCodes arrivalTime

getInfo :: (ServiceFlow m r, HasShortDurationRetryCfg r c, Hedis.HedisLTSFlowEnv r, HasField "cloudType" r (Maybe CloudType)) => Id FRFSSearch -> DJourneyLeg.JourneyLeg -> [DJourneyLeg.JourneyLeg] -> Maybe [FRFSPassOverride.PassCandidate] -> m (Maybe JT.LegInfo)
getInfo searchId journeyLeg journeyLegs mbPassCandidates = do
  mbBooking <- QTBooking.findBySearchId searchId
  case mbBooking of
    Just booking -> do
      legInfo <- JT.mkLegInfoFromFrfsBooking booking journeyLeg
      return (Just legInfo)
    Nothing -> do
      searchReq <- QFRFSSearch.findById searchId >>= fromMaybeM (SearchRequestNotFound searchId.getId)
      legInfo <- JT.mkLegInfoFromFrfsSearchRequest searchReq journeyLeg journeyLegs mbPassCandidates
      return (Just legInfo)

search :: (JT.SearchRequestFlow m r c, HasMasterCloudForwarder r) => Spec.VehicleCategory -> Id DPerson.Person -> Id DMerchant.Merchant -> Int -> Context.City -> DJourneyLeg.JourneyLeg -> Maybe (Id DRL.RecentLocation) -> Maybe Text -> Maybe Spec.ServiceTierType -> (Text -> m ()) -> [Spec.ServiceTierType] -> [DFRFSQuote.FRFSQuoteType] -> Bool -> Maybe Bool -> Maybe Bool -> m JT.SearchResponse
search vehicleCategory personId merchantId quantity city journeyLeg recentLocationId multimodalSearchRequestId mbServiceTier upsertJourneyLegAction blacklistedServiceTiers blacklistedFareQuoteTypes isSingleMode mbHasPasses mbEnforceFRFSPass = do
  merchantOpCity <- CQMOC.findByMerchantIdAndCity merchantId city >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchant-Id-" <> merchantId.getId <> "-city-" <> show city)
  integratedBPPConfig <- SIBC.findIntegratedBPPConfigFromAgency ((.name) <$> journeyLeg.agency) merchantOpCity.id (frfsVehicleCategoryToBecknVehicleCategory vehicleCategory) DIBC.MULTIMODAL
  frfsRouteDetails <- getFrfsRouteDetails journeyLeg.routeDetails
  frfsSearchReq <- buildFRFSSearchReq frfsRouteDetails
  let mbFare = journeyLeg.estimatedMinFare <|> journeyLeg.estimatedMaxFare
  res <- FRFSTicketService.postFrfsSearchHandler (personId, merchantId) merchantOpCity integratedBPPConfig vehicleCategory frfsSearchReq [frfsRouteDetails] Nothing Nothing mbFare multimodalSearchRequestId upsertJourneyLegAction blacklistedServiceTiers blacklistedFareQuoteTypes isSingleMode journeyLeg.providerRouteId mbHasPasses mbEnforceFRFSPass False
  return $ JT.SearchResponse {id = res.searchId.getId}
  where
    buildFRFSSearchReq frfsRouteDetails = do
      fromStationCode <- ((journeyLeg.fromStopDetails >>= (.stopCode)) <|> ((journeyLeg.fromStopDetails >>= (.gtfsId)) <&> gtfsIdtoDomainCode)) & fromMaybeM (InvalidRequest "From station gtfsId not found")
      toStationCode <- ((journeyLeg.toStopDetails >>= (.stopCode)) <|> ((journeyLeg.toStopDetails >>= (.gtfsId)) <&> gtfsIdtoDomainCode)) & fromMaybeM (InvalidRequest "To station gtfsId not found")
      let routeCode = listToMaybe frfsRouteDetails >>= (.routeCode)
          serviceTier = listToMaybe frfsRouteDetails >>= (.serviceTier)
          searchAsParentStops = Nothing
          busLocationData = Just journeyLeg.busLocationData
      return $ API.FRFSSearchAPIReq {vehicleNumber = journeyLeg.finalBoardedBusNumber, platformType = Just DIBC.MULTIMODAL, tripTime = journeyLeg.fromDepartureTime, imeiNumber = Nothing, ..}

    getFrfsRouteDetails :: JT.SearchRequestFlow m r c => [RD.RouteDetails] -> m [FRFSRouteDetails]
    getFrfsRouteDetails routeDetails = do
      mapM
        ( \rd -> do
            startStationCode <- (rd.fromStopCode <|> (rd.fromStopGtfsId <&> gtfsIdtoDomainCode)) & fromMaybeM (InvalidRequest "From station gtfsId not found")
            endStationCode <- (rd.toStopCode <|> (rd.toStopGtfsId <&> gtfsIdtoDomainCode)) & fromMaybeM (InvalidRequest "To station gtfsId not found")
            routeCode <- (rd.routeGtfsId <&> gtfsIdtoDomainCode) & fromMaybeM (InvalidRequest "Route gtfsId not found")
            return $ FRFSRouteDetails {routeCode = Just routeCode, serviceTier = mbServiceTier, ..}
        )
        routeDetails

confirm :: JT.ConfirmFlow m r c => Id DPerson.Person -> Id DMerchant.Merchant -> Maybe (Id FRFSQuote) -> Bool -> Bool -> Maybe API.CrisSdkResponse -> Spec.VehicleCategory -> [API.FRFSCategorySelectionReq] -> Maybe Bool -> Maybe Bool -> Maybe Bool -> Maybe Text -> Maybe Text -> Maybe (Id DPPP.PurchasedPassPayment) -> m ()
confirm personId merchantId mbQuoteId bookLater bookingAllowed crisSdkResponse vehicleType categorySelectionReq isSingleMode mbEnableOffer mbIsMockPayment mbTripId mbVehicleNumber mbPurchasedPassPaymentId = ActorInfo.withPersonIdActorInfo personId $ do
  when (not bookLater && bookingAllowed) $ do
    quoteId <- mbQuoteId & fromMaybeM (InvalidRequest "You can't confirm bus before getting the fare")
    quote <- QFRFSQuote.findById quoteId >>= fromMaybeM (QuoteNotFound quoteId.getId)
    integratedBppConfig <- SIBC.findIntegratedBPPConfigFromEntity quote
    case integratedBppConfig.providerConfig of
      DIBC.ONDC _ | vehicleType == Spec.BUS -> do
        merchant <- CQM.findById merchantId >>= fromMaybeM (MerchantDoesNotExist merchantId.getId)
        merchantOperatingCity <- CQMOC.findById quote.merchantOperatingCityId >>= fromMaybeM (MerchantOperatingCityNotFound quote.merchantOperatingCityId.getId)
        bapConfig <- getOneConfig (BecknConfigDimensions {merchantOperatingCityId = merchantOperatingCity.id.getId, merchantId = merchant.id.getId, domain = Just (show Spec.FRFS), vehicleCategory = Just (frfsVehicleCategoryToBecknVehicleCategory vehicleType), becknProtocol = Nothing}) (Just (maybeToList <$> CQBC.findByMerchantIdDomainVehicleAndMerchantOperatingCityIdWithFallback merchantOperatingCity.id merchant.id (show Spec.FRFS) (frfsVehicleCategoryToBecknVehicleCategory vehicleType))) >>= fromMaybeM (InternalError "Beckn Config not found")
        FRFSTicketService.select merchant merchantOperatingCity bapConfig quote categorySelectionReq crisSdkResponse isSingleMode mbEnableOffer
      _ -> do
        void $ postFrfsQuoteV2ConfirmUtil (Just personId, merchantId) quote categorySelectionReq crisSdkResponse isSingleMode mbEnableOffer mbIsMockPayment integratedBppConfig mbTripId Nothing mbVehicleNumber Nothing mbPurchasedPassPaymentId True

cancel :: JT.CancelFlow m r c => Id FRFSSearch -> Spec.CancellationType -> Bool -> m ()
cancel searchId cancellationType isDashboard = do
  mbBooking <- QTBooking.findBySearchId searchId
  whenJust mbBooking $ \booking -> do
    merchant <- CQM.findById booking.merchantId >>= fromMaybeM (MerchantDoesNotExist booking.merchantId.getId)
    merchantOperatingCity <- CQMOC.findById booking.merchantOperatingCityId >>= fromMaybeM (MerchantOperatingCityNotFound booking.merchantOperatingCityId.getId)
    bapConfig <- getOneConfig (BecknConfigDimensions {merchantOperatingCityId = merchantOperatingCity.id.getId, merchantId = merchant.id.getId, domain = Just (show Spec.FRFS), vehicleCategory = Just (frfsVehicleCategoryToBecknVehicleCategory booking.vehicleType), becknProtocol = Nothing}) (Just (maybeToList <$> CQBC.findByMerchantIdDomainVehicleAndMerchantOperatingCityIdWithFallback merchantOperatingCity.id merchant.id (show Spec.FRFS) (frfsVehicleCategoryToBecknVehicleCategory booking.vehicleType))) >>= fromMaybeM (InternalError "Beckn Config not found")
    mbLiveDecision <- FRFSLiveTrip.getLiveTripDecision booking
    mbSideEffectData <- CallExternalBPP.cancel merchant merchantOperatingCity bapConfig cancellationType CallExternalBPP.UserInitiated False isDashboard mbLiveDecision booking
    whenJust mbSideEffectData $ \(mRiderNumber, mRiderMobileCountryCode, mRiderLanguage, fareParameters, updatedBooking) -> do
      FRFSCancel.handleCancelledSideEffects updatedBooking mRiderNumber mRiderMobileCountryCode mRiderLanguage fareParameters isDashboard
      FRFSCancelJourney.cancelJourney updatedBooking
