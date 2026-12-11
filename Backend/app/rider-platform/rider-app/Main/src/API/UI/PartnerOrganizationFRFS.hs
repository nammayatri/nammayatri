{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module API.UI.PartnerOrganizationFRFS
  ( API,
    handler,
  )
where

import qualified API.Types.UI.FRFSTicketService as DFRFSTypes
import qualified BecknV2.FRFS.Enums as Spec
import BecknV2.FRFS.Utils
import qualified Domain.Action.UI.FRFSTicketService as DFRFSTicketService
import qualified Domain.Action.UI.PartnerOrganizationFRFS as DPOFRFS
import qualified Domain.Types.FRFSQuote as Fields
import Domain.Types.FRFSRouteDetails
import qualified Domain.Types.FRFSSearch as DFRFSSearch
import qualified Domain.Types.FRFSTicketBooking as DFTB
import qualified Domain.Types.IntegratedBPPConfig as DIBC
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.PartnerOrgConfig as DPOC
import Domain.Types.PartnerOrganization
import qualified Domain.Types.Person as SP
import qualified Domain.Types.Route as Fields
import Environment
import EulerHS.Prelude hiding (map)
import Kernel.Beam.Functions as B
import qualified Kernel.Storage.Esqueleto as DB
import qualified Kernel.Storage.Hedis as Redis
import qualified Kernel.Types.Beckn.Context as Context
import Kernel.Types.Id
import qualified Kernel.Types.Logging as Log
import Kernel.Utils.Common hiding (withLogTag)
import Kernel.Utils.SlidingWindowLimiter (checkSlidingWindowLimitWithOptions)
import Servant hiding (route, throwError)
import qualified SharedLogic.IntegratedBPPConfig as SIBC
import Storage.Beam.SystemConfigs ()
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import qualified Storage.CachedQueries.OTPRest.OTPRest as OTPRest
import qualified Storage.CachedQueries.PartnerOrgConfig as CQPOC
import qualified Storage.Queries.FRFSQuote as QQuote
import qualified Tools.ActorInfo as ActorInfo
import Tools.Auth
import Tools.Error
import qualified Tools.Fields as Fields

type API =
  "frfs"
    :> ( "partnerOrganization"
           :> PartnerOrganizationAPIKey
           :> ( "upsertPersonAndGetFare"
                  :> TokenAuth
                  :> QueryParam "integratedBppConfigId" (Id DIBC.IntegratedBPPConfig)
                  :> ReqBody '[JSON] DPOFRFS.GetFareReq
                  :> Post '[JSON] DPOFRFS.GetFareResp
                  :<|> "getConfig"
                    :> TokenAuth
                    :> ( "fromStation"
                           :> Capture "fromGMMStationId" Text
                           :> "toStation"
                           :> Capture "toGMMStationId" Text
                           :> QueryParam "integratedBppConfigId" (Id DIBC.IntegratedBPPConfig)
                           :> Get '[JSON] DPOFRFS.GetConfigResp
                       )
                  :<|> "getFareV2"
                    :> TokenAuth
                    :> QueryParam "integratedBppConfigId" (Id DIBC.IntegratedBPPConfig)
                    :> ReqBody '[JSON] DPOFRFS.GetFareReqV2
                    :> Post '[JSON] DPOFRFS.GetFareRespV2
                  :<|> "getFareV2"
                    :> TokenAuth
                    :> Capture "searchId" (Id DFRFSSearch.FRFSSearch)
                    :> "quotes"
                    :> Get '[JSON] DPOFRFS.GetFareRespV2
                  :<|> "upsertPersonAndQuoteConfirm"
                    :> TokenAuth
                    :> Header' '[Required, Strict] "token" RegToken
                    :> ReqBody '[JSON] DPOFRFS.UpsertPersonAndQuoteConfirmReq
                    :> Post '[JSON] DPOFRFS.UpsertPersonAndQuoteConfirmRes
                  :<|> "routes"
                    :> TokenAuth
                    :> QueryParam "city" Context.City
                    :> QueryParam "vehicleType" Spec.VehicleCategory
                    :> Get '[JSON] [DFRFSTypes.FRFSRouteAPI]
                  :<|> "stations"
                    :> TokenAuth
                    :> QueryParam "city" Context.City
                    :> QueryParam "vehicleType" Spec.VehicleCategory
                    :> QueryParam "routeCode" Text
                    :> Get '[JSON] [DFRFSTypes.FRFSStationAPI]
                  :<|> "config"
                    :> TokenAuth
                    :> QueryParam "city" Context.City
                    :> Get '[JSON] DFRFSTypes.FRFSConfigAPIRes
                  :<|> "auth"
                    :> ReqBody '[JSON] DPOFRFS.PartnerOrgAuthReq
                    :> Post '[JSON] DPOFRFS.PartnerOrgAuthRes
              )
           :<|> "shareTicketInfo"
             :> Capture "ticketBookingId" (Id DFTB.FRFSTicketBooking)
             :> Get '[JSON] DPOFRFS.ShareTicketInfoResp
           :<|> "auth"
             :> Capture "ticketBookingId" (Id DFTB.FRFSTicketBooking)
             :> Post '[JSON] DPOFRFS.PartnerOrgAuthRes
           :<|> "authVerify"
             :> ReqBody '[JSON] DPOFRFS.PartnerOrgAuthVerifyReq
             :> Post '[JSON] DPOFRFS.PartnerOrgAuthVerifyRes
       )

handler :: FlowServer API
handler =
  handlerForAPIKey
    :<|> shareTicketInfo
    :<|> partnerOrgAuth
    :<|> partnerOrgAuthVerify
  where
    handlerForAPIKey pOrg =
      upsertPersonAndGetFare pOrg
        :<|> getConfigByStationIds pOrg
        :<|> getFareV2 pOrg
        :<|> getFareV2Quotes pOrg
        :<|> upsertPersonAndQuoteConfirm pOrg
        :<|> getRoutesByCity pOrg
        :<|> getStationsByRouteCode pOrg
        :<|> getConfigByCity pOrg
        :<|> partnerOrgAuthByMobile pOrg

upsertPersonAndGetFare :: PartnerOrganization -> (Id SP.Person, Id DM.Merchant) -> Maybe (Id DIBC.IntegratedBPPConfig) -> DPOFRFS.GetFareReq -> FlowHandler DPOFRFS.GetFareResp
upsertPersonAndGetFare partnerOrg _ mbIntegratedBPPConfigId req = withFlowHandlerAPI . withLogTag $ do
  checkRateLimit partnerOrg.orgId getFareHitsCountKey

  let vehicleType = fromMaybe Spec.METRO req.vehicleType
  merchantOperatingCity <- CQMOC.findById req.cityId >>= fromMaybeM (MerchantOperatingCityNotFound req.cityId.getId)
  integratedBPPConfig <- SIBC.findIntegratedBPPConfig mbIntegratedBPPConfigId merchantOperatingCity.id (frfsVehicleCategoryToBecknVehicleCategory vehicleType) DIBC.PARTNERORG
  fromStation <- B.runInReplica $ OTPRest.getStationByGtfsIdAndStopCode req.fromStationCode integratedBPPConfig >>= fromMaybeM (StationDoesNotExist $ "StationCode:" +|| req.fromStationCode ||+ "integratedBPPConfigId:" +|| integratedBPPConfig.id.getId ||+ "")
  toStation <- B.runInReplica $ OTPRest.getStationByGtfsIdAndStopCode req.toStationCode integratedBPPConfig >>= fromMaybeM (StationDoesNotExist $ "StationCode:" +|| req.toStationCode ||+ "integratedBPPConfigId:" +|| integratedBPPConfig.id.getId ||+ "")
  let merchantId = fromStation.merchantId
  unless (merchantId == partnerOrg.merchantId) $
    throwError . InvalidRequest $ "apiKey of partnerOrgId:" +|| partnerOrg.orgId ||+ " not valid for merchantId:" +|| merchantId ||+ ""
  route <-
    maybe
      (pure Nothing)
      (OTPRest.getRouteByRouteId integratedBPPConfig)
      req.routeCode
  pOrgCfg <- B.runInReplica $ CQPOC.findByIdAndCfgType partnerOrg.orgId DPOC.REGISTRATION >>= fromMaybeM (PartnerOrgConfigNotFound partnerOrg.orgId.getId $ show DPOC.REGISTRATION)
  regPOCfg <- DPOC.getRegistrationConfig pOrgCfg.config

  let mbRegCoordinates = DPOFRFS.mkLatLong fromStation.lat fromStation.lon
  (personId, token) <- DPOFRFS.upsertPersonAndGetToken partnerOrg.orgId regPOCfg req.cityId merchantId mbRegCoordinates req

  Log.withLogTag ("FRFS:GetFare:PersonId:" <> personId.getId) $ do
    let frfsSearchReq = buildFRFSSearchReq fromStation.code toStation.code (route <&> (.code)) req.numberOfPassengers
        frfsVehicleType = fromStation.vehicleType
        frfsRouteDetails =
          [ FRFSRouteDetails
              { routeCode = route <&> (.code),
                startStationCode = fromStation.code,
                endStationCode = toStation.code,
                serviceTier = Nothing -- TODO: pass this for optimization
              }
          ]
    res <- DFRFSTicketService.postFrfsSearchHandler (personId, merchantId) merchantOperatingCity integratedBPPConfig frfsVehicleType frfsSearchReq [frfsRouteDetails] req.partnerOrgTransactionId (Just partnerOrg.orgId) Nothing Nothing (\_ -> pure ()) [] [] True Nothing Nothing Nothing False -- the journey leg upsert function is not required here
    return $ DPOFRFS.GetFareResp {searchId = res.searchId, ..}
  where
    withLogTag = Log.withLogTag ("FRFS:UpsertPersonAndGetFare:PartnerOrgId:" <> getId partnerOrg.orgId)

    getFareHitsCountKey :: Text
    getFareHitsCountKey = "BAP:FRFS:PartnerOrgId:" <> getId partnerOrg.orgId <> ":GetFare:hitsCount"

    buildFRFSSearchReq :: Text -> Text -> Maybe Text -> Int -> DFRFSTypes.FRFSSearchAPIReq
    buildFRFSSearchReq fromStationCode toStationCode routeCode quantity = DFRFSTypes.FRFSSearchAPIReq {recentLocationId = Nothing, searchAsParentStops = Nothing, serviceTier = Nothing, busLocationData = Nothing, vehicleNumber = Nothing, platformType = Nothing, tripTime = Nothing, imeiNumber = Nothing, ..}

getConfigByStationIds :: PartnerOrganization -> (Id SP.Person, Id DM.Merchant) -> Text -> Text -> Maybe (Id DIBC.IntegratedBPPConfig) -> FlowHandler DPOFRFS.GetConfigResp
getConfigByStationIds partnerOrg _ fromGMMStationId toGMMStationId mbIntegratedBPPConfigId =
  withFlowHandlerAPI . withLogTag $
    do
      void $ checkRateLimit partnerOrg.orgId getConfigHitsCountKey

      integratedBPPConfigs <-
        case mbIntegratedBPPConfigId of
          Just integratedBPPConfigId -> (: []) <$> SIBC.findIntegratedBPPConfigById integratedBPPConfigId
          Nothing -> SIBC.findAllIntegratedBPPConfigAcrossCities (frfsVehicleCategoryToBecknVehicleCategory Spec.METRO) DIBC.PARTNERORG

      SIBC.fetchFirstIntegratedBPPConfigRightResult integratedBPPConfigs $ \integratedBPPConfig ->
        DPOFRFS.getConfigByStationIds partnerOrg fromGMMStationId toGMMStationId integratedBPPConfig
      >>= fromMaybeM (InvalidRequest "No Config Found for the given station ids")
  where
    withLogTag = Log.withLogTag ("FRFS:GetConfig:PartnerOrgId:" <> getId partnerOrg.orgId)

    getConfigHitsCountKey :: Text
    getConfigHitsCountKey = "BAP:FRFS:PartnerOrgId:" <> getId partnerOrg.orgId <> ":GetConfig:hitsCount"

getRoutesByCity :: PartnerOrganization -> (Id SP.Person, Id DM.Merchant) -> Maybe Context.City -> Maybe Spec.VehicleCategory -> FlowHandler [DFRFSTypes.FRFSRouteAPI]
getRoutesByCity partnerOrg _ mbCity mbVehicleType = withFlowHandlerAPI . withLogTag $ do
  city <- mbCity & fromMaybeM (InvalidRequest "city query param is required")
  DPOFRFS.getRoutesByCity partnerOrg city (fromMaybe Spec.METRO mbVehicleType)
  where
    withLogTag = Log.withLogTag ("FRFS:GetRoutes:PartnerOrgId:" <> getId partnerOrg.orgId)

getStationsByRouteCode :: PartnerOrganization -> (Id SP.Person, Id DM.Merchant) -> Maybe Context.City -> Maybe Spec.VehicleCategory -> Maybe Text -> FlowHandler [DFRFSTypes.FRFSStationAPI]
getStationsByRouteCode partnerOrg _ mbCity mbVehicleType mbRouteCode = withFlowHandlerAPI . withLogTag $ do
  city <- mbCity & fromMaybeM (InvalidRequest "city query param is required")
  DPOFRFS.getStationsByRouteCode partnerOrg city (fromMaybe Spec.METRO mbVehicleType) mbRouteCode
  where
    withLogTag = Log.withLogTag ("FRFS:GetStations:PartnerOrgId:" <> getId partnerOrg.orgId)

getConfigByCity :: PartnerOrganization -> (Id SP.Person, Id DM.Merchant) -> Maybe Context.City -> FlowHandler DFRFSTypes.FRFSConfigAPIRes
getConfigByCity partnerOrg _ mbCity = withFlowHandlerAPI . withLogTag $ do
  city <- mbCity & fromMaybeM (InvalidRequest "city query param is required")
  DFRFSTicketService.getFrfsConfig (Nothing, partnerOrg.merchantId) city
  where
    withLogTag = Log.withLogTag ("FRFS:GetConfig:PartnerOrgId:" <> getId partnerOrg.orgId)

shareTicketInfo :: Id DFTB.FRFSTicketBooking -> FlowHandler DPOFRFS.ShareTicketInfoResp
shareTicketInfo bookingId = withFlowHandlerAPI . withLogTag $ do
  DPOFRFS.shareTicketInfo bookingId
  where
    withLogTag = Log.withLogTag ("FRFS:ShareTicketInfo:TicketBookingId:" <> bookingId.getId)

checkRateLimit ::
  ( Redis.HedisFlow m r,
    CacheFlow m r,
    EsqDBFlow m r,
    DB.EsqDBReplicaFlow m r
  ) =>
  Id PartnerOrganization ->
  Text ->
  m ()
checkRateLimit partnerOrgId apiHitsCountKey = Log.withLogTag "checkRateLimit" $ do
  pOrgCfg <- B.runInReplica $ CQPOC.findByIdAndCfgType partnerOrgId DPOC.RATE_LIMIT >>= fromMaybeM (PartnerOrgConfigNotFound partnerOrgId.getId $ show DPOC.RATE_LIMIT)
  rateLimitPOCfg <- DPOC.getRateLimitConfig pOrgCfg.config
  checkSlidingWindowLimitWithOptions apiHitsCountKey rateLimitPOCfg.rateLimitOptions

getFareV2 :: PartnerOrganization -> (Id SP.Person, Id DM.Merchant) -> Maybe (Id DIBC.IntegratedBPPConfig) -> DPOFRFS.GetFareReqV2 -> FlowHandler DPOFRFS.GetFareRespV2
getFareV2 partnerOrg _ mbIntegratedBPPConfigId req = withFlowHandlerAPI . withLogTag $ do
  checkRateLimit partnerOrg.orgId getFareV2HitsCountKey

  let vehicleType = fromMaybe Spec.METRO req.vehicleType
  merchantOperatingCity <- CQMOC.findById req.cityId >>= fromMaybeM (MerchantOperatingCityNotFound req.cityId.getId)
  integratedBPPConfig <- SIBC.findIntegratedBPPConfig mbIntegratedBPPConfigId merchantOperatingCity.id (frfsVehicleCategoryToBecknVehicleCategory vehicleType) DIBC.PARTNERORG
  fromStation <- B.runInReplica $ OTPRest.getStationByGtfsIdAndStopCode req.fromStationCode integratedBPPConfig >>= fromMaybeM (StationDoesNotExist $ "StationCode:" +|| req.fromStationCode ||+ "integratedBPPConfigId:" +|| integratedBPPConfig.id.getId ||+ "")
  toStation <- B.runInReplica $ OTPRest.getStationByGtfsIdAndStopCode req.toStationCode integratedBPPConfig >>= fromMaybeM (StationDoesNotExist $ "StationCode:" +|| req.fromStationCode ||+ "integratedBPPConfigId:" +|| integratedBPPConfig.id.getId ||+ "")
  let merchantId = fromStation.merchantId
  unless (merchantId == partnerOrg.merchantId) $
    throwError . InvalidRequest $ "apiKey of partnerOrgId:" +|| partnerOrg.orgId ||+ " not valid for merchantId:" +|| merchantId ||+ ""

  DPOFRFS.getFareV2 merchantOperatingCity partnerOrg fromStation toStation req.partnerOrgTransactionId req.routeCode integratedBPPConfig
  where
    withLogTag = Log.withLogTag ("FRFS:GetFareV2:PartnerOrgId:" <> partnerOrg.orgId.getId)

    getFareV2HitsCountKey :: Text
    getFareV2HitsCountKey = "BAP:FRFS:PartnerOrgId:" <> partnerOrg.orgId.getId <> ":GetFareV2:hitsCount"

getFareV2Quotes :: PartnerOrganization -> (Id SP.Person, Id DM.Merchant) -> Id DFRFSSearch.FRFSSearch -> FlowHandler DPOFRFS.GetFareRespV2
getFareV2Quotes partnerOrg _ searchId = withFlowHandlerAPI . withLogTag $ do
  checkRateLimit partnerOrg.orgId getFareV2QuotesHitsCountKey
  DPOFRFS.getFareV2Quotes searchId
  where
    withLogTag = Log.withLogTag ("FRFS:GetFareV2Quotes:PartnerOrgId:" <> partnerOrg.orgId.getId <> " SearchId:" <> searchId.getId)

    getFareV2QuotesHitsCountKey :: Text
    getFareV2QuotesHitsCountKey = "BAP:FRFS:PartnerOrgId:" <> partnerOrg.orgId.getId <> ":GetFareV2Quotes:" <> searchId.getId <> ":hitsCount"

upsertPersonAndQuoteConfirm :: PartnerOrganization -> (Id SP.Person, Id DM.Merchant) -> RegToken -> DPOFRFS.UpsertPersonAndQuoteConfirmReq -> FlowHandler DPOFRFS.UpsertPersonAndQuoteConfirmRes
upsertPersonAndQuoteConfirm partnerOrg (personId, _) token req = withFlowHandlerAPI . ActorInfo.withRequestIdActorInfo . withLogTag $ do
  checkRateLimit partnerOrg.orgId partnerQuoteConfirmHitsCountKey
  quote <- QQuote.findById req.quoteId >>= fromMaybeM (FRFSQuoteNotFound req.quoteId.getId)
  let merchantId = quote.merchantId
  unless (merchantId == partnerOrg.merchantId) $
    throwError . InvalidRequest $ "apiKey of partnerOrgId:" +|| partnerOrg.orgId ||+ " not valid for merchantId:" +|| merchantId ||+ ""
  DPOFRFS.upsertPersonAndQuoteConfirm partnerOrg (personId, token) req
  where
    withLogTag = Log.withLogTag ("FRFS:UpsertPersonAndQuoteConfirm:PartnerOrgId:" <> partnerOrg.orgId.getId <> " FRFS:UpsertPersonAndQuoteConfirm:SearchId:" <> req.searchId.getId)
    partnerQuoteConfirmHitsCountKey :: Text
    partnerQuoteConfirmHitsCountKey = "BAP:FRFS:PartnerOrgId:" <> partnerOrg.orgId.getId <> ":UpsertPersonAndQuoteConfirm:hitsCount"

partnerOrgAuth :: Id DFTB.FRFSTicketBooking -> FlowHandler DPOFRFS.PartnerOrgAuthRes
partnerOrgAuth bookingId = withFlowHandlerAPI . withLogTag $ do
  DPOFRFS.partnerOrgAuth bookingId
  where
    withLogTag = Log.withLogTag ("FRFS:AuthPartnerOrg:TicketBookingId:" <> bookingId.getId)

partnerOrgAuthByMobile :: PartnerOrganization -> DPOFRFS.PartnerOrgAuthReq -> FlowHandler DPOFRFS.PartnerOrgAuthRes
partnerOrgAuthByMobile partnerOrg req = withFlowHandlerAPI . withLogTag $ do
  checkRateLimit partnerOrg.orgId authByMobileHitsCountKey
  DPOFRFS.partnerOrgAuthByMobile partnerOrg req
  where
    withLogTag = Log.withLogTag ("FRFS:AuthByMobile:PartnerOrgId:" <> partnerOrg.orgId.getId)
    authByMobileHitsCountKey :: Text
    authByMobileHitsCountKey = "BAP:FRFS:PartnerOrgId:" <> partnerOrg.orgId.getId <> ":AuthByMobile:hitsCount"

partnerOrgAuthVerify :: DPOFRFS.PartnerOrgAuthVerifyReq -> FlowHandler DPOFRFS.PartnerOrgAuthVerifyRes
partnerOrgAuthVerify req = withFlowHandlerAPI . withLogTag $ do
  DPOFRFS.partnerOrgAuthVerify req
  where
    withLogTag = Log.withLogTag ("FRFS:AuthVerifyPartnerOrg:Registration TokenId:" <> req.tokenId.getId)
