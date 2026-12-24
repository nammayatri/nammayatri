{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module API.UI.Call
  ( API,
    handler,
    DCall.CallCallbackRes,
    DCall.GetCustomerMobileNumberResp,
    backendBasedDriverCallHandler,
  )
where

import Data.ByteString.Lazy (fromStrict)
import qualified Domain.Action.UI.Call as DCall
import Domain.Types.CallStatus
import qualified Domain.Types.CallStatus as SCS
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import Domain.Types.Person as Person
import qualified Domain.Types.Ride as SRide
import Environment
import Kernel.External.Call.Exotel.Types (ExotelCallStatus)
import qualified Kernel.External.Call.Ozonetel.Types as Ozonetel
import Kernel.Prelude
import Kernel.Types.Error (AuthError (AuthBlocked), GenericError (InvalidRequest))
import Kernel.Types.Id
import Kernel.Types.Version (DeviceType)
import Kernel.Utils.Common
import Servant hiding (throwError)
import Storage.Beam.SystemConfigs ()
import Tools.Auth

data XML

instance Accept XML where
  contentType _ = "application/xml"

instance MimeRender XML Text where
  mimeRender _ = fromStrict . encodeUtf8

type API = BackendBasedCallAPI :<|> FrontendBasedCallAPI :<|> BackendBasedDriverCallApi :<|> SDKBasedCallAPI :<|> OzonetelCampaignAPI

handler :: FlowServer API
handler = backendBasedCallHandler :<|> frontendBasedCallHandler :<|> backendBasedDriverCallHandler :<|> sdkBasedCallHandler :<|> addCampaignDataHandler

-------- Initiate a call (Exotel) APIs --------
type BackendBasedCallAPI =
  "driver" :> "ride"
    :> ( Capture "rideId" (Id SRide.Ride)
           :> "call"
           :> ( "customer"
                  :> TokenAuth
                  -- a shared-route run: the seat (rider-platform booking id) whose rider to call
                  :> QueryParam "bookingId" Text
                  :> Post '[JSON] DCall.CallRes
                  :<|> Capture "callId" (Id SCS.CallStatus)
                    :> "status"
                    :> TokenAuth
                    :> Get '[JSON] DCall.GetCallStatusRes
              )
           :<|> "call"
             :> "statusCallback"
             :> ReqBody '[JSON] DCall.CallCallbackReq
             :> Post '[JSON] DCall.CallCallbackRes
       )

backendBasedCallHandler :: FlowServer BackendBasedCallAPI
backendBasedCallHandler =
  ( \rideId ->
      initiateCallToCustomer rideId
        :<|> getCallStatus
  )
    :<|> callStatusCallback

-------- Direct call (Exotel) APIs
type FrontendBasedCallAPI =
  "exotel"
    :> "call"
    :> ( "customer"
           :> "number"
           :> QueryParam "key" Text
           :> MandatoryQueryParam "CallSid" Text
           :> MandatoryQueryParam "CallFrom" Text
           :> MandatoryQueryParam "CallTo" Text
           :> QueryParam "digits" Text
           :> MandatoryQueryParam "CallStatus" ExotelCallStatus
           :> MandatoryQueryParam "To" Text
           :> Get '[JSON] DCall.GetCustomerMobileNumberResp
           :<|> "statusCallback"
           :> QueryParam "key" Text
           :> MandatoryQueryParam "CallSid" Text
           :> MandatoryQueryParam "DialCallStatus" ExotelCallStatus
           :> QueryParam "RecordingUrl" Text
           :> QueryParam "Legs[0][OnCallDuration]" Int
           :> QueryParam "CallDuration" Int
           :> Get '[JSON] DCall.CallCallbackRes
       )

type BackendBasedDriverCallApi =
  "driver"
    :> "register"
    :> "call"
    :> "driver"
    :> TokenAuth
    :> MandatoryQueryParam "RC" Text
    :> Get '[JSON] DCall.CallRes

type SDKBasedCallAPI =
  "call"
    :> "twillio"
    :> ( "accessToken"
           :> Header "token" RegToken
           :> QueryParam "callPushToken" Text
           :> QueryParam "bppRideId" (Id SRide.Ride)
           :> MandatoryQueryParam "user" DCall.EntityType
           :> MandatoryQueryParam "deviceType" DeviceType
           :> Get '[JSON] DCall.CallTwillioAccessTokenResp
           :<|> "connectedEntityTwiml"
           :> MandatoryQueryParam "bppRideId" (Id SRide.Ride)
           :> MandatoryQueryParam "user" DCall.EntityType
           :> Get '[XML] Text
       )

type OzonetelCampaignAPI =
  "ozonetel"
    :> "campaign"
    :> "add"
    :> TokenAuth
    :> ReqBody '[JSON] DCall.AddOzonetelCampaignDataReq
    :> Post '[JSON] Ozonetel.OzonetelAddCampaignDataResp

frontendBasedCallHandler :: FlowServer FrontendBasedCallAPI
frontendBasedCallHandler =
  getCustomerMobileNumber
    :<|> directCallStatusCallback

backendBasedDriverCallHandler :: FlowServer BackendBasedDriverCallApi
backendBasedDriverCallHandler =
  getDriverMobileNumber

sdkBasedCallHandler :: FlowServer SDKBasedCallAPI
sdkBasedCallHandler = getCallTwillioAccessToken :<|> getCallTwillioConnectedEntityTwiml

addCampaignDataHandler :: FlowServer OzonetelCampaignAPI
addCampaignDataHandler = addCampaignData

-- | Try to initiate a call driver -> customer
initiateCallToCustomer :: Id SRide.Ride -> (Id Person.Person, Id DM.Merchant, Id DMOC.MerchantOperatingCity) -> Maybe Text -> FlowHandler DCall.CallRes
initiateCallToCustomer rideId (personId, _, merchantOpCityId) mbSeatBookingId = withFlowHandlerAPI . withPersonIdLogTag personId $ DCall.initiateCallToCustomer rideId merchantOpCityId mbSeatBookingId

callStatusCallback :: DCall.CallCallbackReq -> FlowHandler DCall.CallCallbackRes
callStatusCallback = withFlowHandlerAPI . DCall.callStatusCallback

getCallStatus :: Id CallStatus -> (Id Person.Person, Id DM.Merchant, Id DMOC.MerchantOperatingCity) -> FlowHandler DCall.GetCallStatusRes
getCallStatus callStatusId _ = withFlowHandlerAPI $ DCall.getCallStatus callStatusId

directCallStatusCallback :: Maybe Text -> Text -> ExotelCallStatus -> Maybe Text -> Maybe Int -> Maybe Int -> FlowHandler DCall.CallCallbackRes
directCallStatusCallback mbKey callSid dialCallStatus_ recordingUrl_ duration callDuration = withFlowHandlerAPI $ do
  checkExotelKey "exotelStatusCallback" mbKey
  DCall.directCallStatusCallback callSid dialCallStatus_ recordingUrl_ duration callDuration

getCustomerMobileNumber :: Maybe Text -> Text -> Text -> Text -> Maybe Text -> ExotelCallStatus -> Text -> FlowHandler DCall.GetCustomerMobileNumberResp
getCustomerMobileNumber mbKey callSid callFrom_ callTo_ dtmfNumber exotelCallStatus to_ = withFlowHandlerAPI $ do
  checkExotelKey "exotelCustomerNumber" mbKey
  DCall.getCustomerMobileNumber callSid callFrom_ callTo_ dtmfNumber exotelCallStatus to_

-- | Exotel calls these URLs during a masked call (one of them returns the rider's real number), so the key put in
-- the URL configured in the Exotel flow is what tells Exotel apart from anyone else.
-- Rejected only while enforceSecurityChecks is on; with it off a missing key is logged, so the key can be added
-- to the Exotel flows before the check is switched on.
checkExotelKey :: Text -> Maybe Text -> Flow ()
checkExotelKey routeName mbKey = do
  keys <- asks (.exotelCallbackKeys)
  unless (maybe False (`elem` keys) mbKey) $ do
    enforce <- asks (.enforceSecurityChecks)
    if enforce
      then throwError $ AuthBlocked "Invalid exotel callback key"
      else logWarning $ "Exotel callback without a valid key on " <> routeName

getDriverMobileNumber :: (Id Person.Person, Id DM.Merchant, Id DMOC.MerchantOperatingCity) -> Text -> FlowHandler DCall.CallRes
getDriverMobileNumber (driverId, merchantId, merchantOpCityId) = withFlowHandlerAPI . DCall.getDriverMobileNumber (driverId, merchantId, merchantOpCityId)

-- | The login token is checked only when no ride id is given (registering outside a ride); with a
-- ride id the endpoint behaves as before.
getCallTwillioAccessToken :: Maybe RegToken -> Maybe Text -> Maybe (Id SRide.Ride) -> DCall.EntityType -> DeviceType -> FlowHandler DCall.CallTwillioAccessTokenResp
getCallTwillioAccessToken mbToken mbCallPushToken mbRideId entity deviceType = withFlowHandlerAPI $ do
  mbCaller <- case mbRideId of
    Just _ -> pure Nothing
    Nothing -> Just <$> (mbToken & fromMaybeM (InvalidRequest "token is required when bppRideId is not given") >>= verifyPerson)
  DCall.toAccessTokenResp mbCallPushToken
    <$> DCall.getCallTwillioAccessToken mbRideId mbCaller mbCallPushToken entity deviceType

getCallTwillioConnectedEntityTwiml :: Id SRide.Ride -> DCall.EntityType -> FlowHandler Text
getCallTwillioConnectedEntityTwiml rideId entity = withFlowHandlerAPI $ DCall.getCallTwillioConnectedEntityTwiml rideId entity

addCampaignData :: (Id Person.Person, Id DM.Merchant, Id DMOC.MerchantOperatingCity) -> DCall.AddOzonetelCampaignDataReq -> FlowHandler Ozonetel.OzonetelAddCampaignDataResp
addCampaignData (personId, _, merchantOpCityId) req = withFlowHandlerAPI . withPersonIdLogTag personId $ DCall.addCampaignData req merchantOpCityId
