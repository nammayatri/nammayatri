{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module ExternalBPP.ExternalAPI.Subway.CRIS.RouteFare where

import Data.Aeson
import qualified Data.ByteString.Lazy as LBS
import Data.List (nub)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Domain.Types.Extra.IntegratedBPPConfig (CRISConfig (..))
import qualified Domain.Types.FRFSQuote as DQuote
import qualified Domain.Types.FRFSQuote as Quote
import Domain.Types.FRFSQuoteCategoryType
import qualified Domain.Types.FRFSVehicleServiceTier as Fields
import Domain.Types.MerchantOperatingCity
import EulerHS.Prelude hiding (concatMap, find, length, map, null, readMaybe, whenJust)
import qualified EulerHS.Types as ET
import ExternalBPP.ExternalAPI.Subway.CRIS.Auth (callCRISAPI)
import ExternalBPP.ExternalAPI.Subway.CRIS.Encryption (decryptResponseData, encryptPayload)
import ExternalBPP.ExternalAPI.Subway.CRIS.Error (CRISError (..))
import ExternalBPP.ExternalAPI.Subway.CRIS.Types
import Kernel.External.Encryption
import Kernel.Prelude
import Kernel.Tools.Metrics.CoreMetrics (CoreMetrics)
import Kernel.Types.App
import Kernel.Types.Id
import Kernel.Utils.Common
import Servant.API
import qualified SharedLogic.FRFSUtils as FRFSUtils
import qualified Storage.Queries.FRFSVehicleServiceTier as QFRFSVehicleServiceTier
import Tools.Metrics.BAPMetrics.Types (HasBAPMetrics)
import Tools.MultiModal (measureLatency)

-- API type with updated endpoint
type RouteFareAPI =
  "t" :> "uts.cris.in" :> "VCU" :> "1" :> "get_route_fare_details_v4"
    :> Header "Authorization" Text
    :> Header "Content-Type" Text
    :> Header "appCode" Text
    :> ReqBody '[PlainText] Text
    :> Post '[JSON] EncryptedResponse

getRouteFare ::
  ( CoreMetrics m,
    HasBAPMetrics m r,
    MonadFlow m,
    CacheFlow m r,
    EsqDBFlow m r,
    EncFlow m r
  ) =>
  CRISConfig ->
  Id MerchantOperatingCity ->
  CRISFareRequest ->
  Bool ->
  m ([FRFSUtils.FRFSFare], Maybe Text)
getRouteFare config merchantOperatingCityId request getAllFares = do
  let typeOfBooking :: Int = 0
  let mobileNo = request.mobileNo >>= (readMaybe @Int . T.unpack)
  let fareRequest =
        object
          [ "tpAccountId" .= (config.tpAccountId :: Int), -- Explicitly mark as Int
            "mobileNo" .= fromMaybe 9999999999 mobileNo,
            "imeiNo" .= request.imeiNo,
            "appCode" .= config.appCode,
            "appSession" .= request.appSession,
            "sourceZone" .= config.sourceZone,
            "sourceCode" .= sourceCode request,
            "changeOver" .= request.changeOver,
            "destCode" .= request.destCode,
            "ticketType" .= config.ticketType,
            "via" .= request.via,
            "typeOfBooking" .= typeOfBooking
          ]
  let jsonStr = decodeUtf8 $ LBS.toStrict $ encode fareRequest

  logInfo $ "getRouteFare Req: " <> jsonStr

  encryptionKey <- decrypt config.encryptionKey
  decryptionKey <- decrypt config.decryptionKey
  payload <- measureLatency (encryptPayload jsonStr encryptionKey) "CRIS getRouteFare encryptPayload"

  let eulerClientFn payload' token =
        let client = ET.client routeFareAPI
         in client (Just $ "Bearer " <> token) (Just "application/json") (Just "CUMTA") payload'
  encryptedResponse <- measureLatency (callCRISAPI config routeFareAPI (eulerClientFn payload) "getRouteFare") "CRIS getRouteFare API"

  logInfo $ "getRouteFare Resp: " <> show encryptedResponse

  -- Fix the encoding chain
  decryptedResponse :: CRISFareResponse <- case eitherDecode (encode encryptedResponse) of
    Left err -> throwError (CRISError $ "Failed to parse encrypted getRouteFare Resp: " <> T.pack (show err))
    Right encResp -> do
      logInfo $ "getRouteFare Resp Code: " <> responseCode encResp
      if encResp.responseCode == "0"
        then do
          case decryptResponseData (responseData encResp) decryptionKey of
            Left err -> throwError (CRISError $ "Failed to decrypt getRouteFare Resp: " <> T.pack err)
            Right decryptedJson -> do
              logInfo $ "getRouteFare Decrypted Resp: " <> decryptedJson
              case eitherDecode (LBS.fromStrict $ TE.encodeUtf8 decryptedJson) of
                Left err -> throwError (CRISError $ "Failed to decode getRouteFare Resp: " <> T.pack (show err))
                Right fareResponse -> pure fareResponse
        else throwError (CRISError $ "Non-zero response code in getRouteFare Resp: " <> encResp.responseCode <> " " <> encResp.responseData <> " [" <> request.sourceCode <> "-" <> request.destCode <> "] changeOver=" <> request.changeOver)
  let routeFareDetails = decryptedResponse.routeFareDetailsList

  frfsDetails <-
    routeFareDetails `forM` \routeFareDetail -> do
      let allFares = routeFareDetail.fareDtlsList
      let routeId = routeFareDetail.routeId
      let validStations = T.splitOn "-" request.via
      let fares' = if getAllFares then allFares else filter (\fare -> fare.via `Kernel.Prelude.elem` validStations) allFares
          fares'' = filter (\fare -> fare.via == " ") allFares
      let uniqueViaPoints = nub $ map (\fare -> fare.via) allFares
          fares =
            if request.changeOver == " "
              then if null fares'' || getAllFares then fares' else fares''
              else if length uniqueViaPoints == 1 then allFares else filter (\fare -> fare.via == request.rawChangeOver) allFares
      fares `forM` \fare -> do
        let mbFareAmount = readMaybe @HighPrecMoney . T.unpack $ fare.adultFare
            mbChildFareAmount = readMaybe @HighPrecMoney . T.unpack $ fare.childFare
        fareAmount <- mbFareAmount & fromMaybeM (CRISError $ "Failed to parse fare amount: " <> show fare.adultFare)
        childFareAmount <- mbChildFareAmount & fromMaybeM (CRISError $ "Failed to parse fare amount: " <> show fare.childFare)
        classCode <- pure fare.classCode & fromMaybeM (CRISError $ "Failed to parse class code: " <> show fare.classCode)
        serviceTiers <- measureLatency (QFRFSVehicleServiceTier.findByProviderCodeAndTrainType classCode (Just fare.trainTypeCode) merchantOperatingCityId) ("CRIS getRouteFare findByProviderCodeAndTrainType classCode=" <> show classCode <> " trainTypeCode=" <> show fare.trainTypeCode)
        let fareQuoteType = if fare.ticketTypeCode == "R" then DQuote.ReturnJourney else DQuote.SingleJourney
        serviceTier <- serviceTiers & listToMaybe & fromMaybeM (CRISError $ "Failed to find service tier: " <> show classCode <> " " <> show fare.trainTypeCode)
        return $
          FRFSUtils.FRFSFare
            { categories =
                [ FRFSUtils.FRFSTicketCategory
                    { category = ADULT,
                      price =
                        Price
                          { amountInt = round fareAmount,
                            amount = fareAmount,
                            currency = INR
                          },
                      offeredPrice =
                        Price
                          { amountInt = round fareAmount,
                            amount = fareAmount,
                            currency = INR
                          },
                      eligibility = True,
                      bppItemId = "CRIS Subway"
                    },
                  FRFSUtils.FRFSTicketCategory
                    { category = CHILD,
                      price =
                        Price
                          { amountInt = round childFareAmount,
                            amount = childFareAmount,
                            currency = INR
                          },
                      offeredPrice =
                        Price
                          { amountInt = round childFareAmount,
                            amount = childFareAmount,
                            currency = INR
                          },
                      eligibility = True,
                      bppItemId = "CRIS Subway"
                    }
                ],
              farePolicyId = Nothing,
              fareClassId = Nothing,
              fareDetails =
                Just
                  Quote.FRFSFareDetails
                    { providerRouteId = show routeId,
                      distance = kilometersToMeters $ Kilometers fare.distance,
                      via = fare.via,
                      ticketTypeCode = fare.ticketTypeCode,
                      trainTypeCode = fare.trainTypeCode,
                      appSession = request.appSession
                    },
              vehicleServiceTier =
                FRFSUtils.FRFSVehicleServiceTier
                  { serviceTierType = serviceTier._type,
                    serviceTierProviderCode = serviceTier.providerCode,
                    serviceTierShortName = serviceTier.shortName,
                    serviceTierDescription = serviceTier.description,
                    serviceTierLongName = serviceTier.longName,
                    isAirConditioned = serviceTier.isAirConditioned
                  },
              fareQuoteId = Nothing,
              fareQuoteType = Just fareQuoteType
            }
  let fares = concat frfsDetails
  return $ (fares, Nothing)

routeFareAPI :: Proxy RouteFareAPI
routeFareAPI = Proxy
