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
    DCall.CallRes (..),
    DCall.CallCallbackReq,
    DCall.CallAttachments (..),
    DCall.CallCallbackRes,
    DCall.GetDriverMobileNumberResp,
    DCall.GetCallStatusRes,
  )
where

import Data.ByteString.Lazy (fromStrict)
import qualified Domain.Action.UI.Call as DCall
import qualified Domain.Types.Booking as BT
import Domain.Types.CallStatus
import qualified Domain.Types.CallStatus as SCS
import qualified Domain.Types.Merchant as Merchant
import qualified Domain.Types.Person as Person
import qualified Domain.Types.Ride as SRide
import Environment
import Kernel.External.Call.Exotel.Types (ExotelCallStatus)
import Kernel.Prelude
import Kernel.Types.Common
import Kernel.Types.Error (AuthError (AuthBlocked), GenericError (InvalidRequest))
import Kernel.Types.Id
import Kernel.Types.Version (DeviceType (..))
import Kernel.Utils.Common
import Servant hiding (throwError)
import Storage.Beam.SystemConfigs ()
import Tools.Auth
import Tools.FlowHandling (withFlowHandlerAPIPersonId)

data XML

instance Accept XML where
  contentType _ = "application/xml"

instance MimeRender XML Text where
  mimeRender _ = fromStrict . encodeUtf8

type API = BackendBasedCallAPI :<|> BookingBasedCallAPI :<|> FrontendBasedCallAPI :<|> SDKBasedCallAPI

handler :: FlowServer API
handler = backendBasedCallHandler :<|> bookingBasedCallHandler :<|> frontendBasedCallHandler :<|> sdkBasedCallHandler

-------- Initiate a call (Exotel) APIs --------
type BackendBasedCallAPI =
  "ride"
    :> ( Capture "rideId" (Id SRide.Ride)
           :> "call"
           :> ( "driver"
                  :> TokenAuth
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
      initiateCallToDriver rideId
        :<|> getCallStatus
  )
    :<|> callStatusCallback

-- Keyed on the booking rather than the ride: a confirmed scheduled booking has no ride row
-- until a driver is assigned, and support must be reachable in that window.
type BookingBasedCallAPI =
  "booking"
    :> Capture "bookingId" (Id BT.Booking)
    :> "call"
    :> "support"
    :> TokenAuth
    :> Post '[JSON] DCall.CallRes

bookingBasedCallHandler :: FlowServer BookingBasedCallAPI
bookingBasedCallHandler = initiateCallToSupport

type FrontendBasedCallAPI =
  "exotel"
    :> "call"
    :> ( "driver"
           :> "number"
           :> QueryParam "key" Text
           :> MandatoryQueryParam "CallSid" Text
           :> MandatoryQueryParam "CallFrom" Text
           :> MandatoryQueryParam "CallTo" Text
           :> QueryParam "digits" Text
           :> MandatoryQueryParam "CallStatus" ExotelCallStatus
           :> MandatoryQueryParam "To" Text
           :> Get '[JSON] DCall.GetDriverMobileNumberResp
           :<|> "statusCallback"
             :> QueryParam "key" Text
             :> MandatoryQueryParam "CallSid" Text
             :> MandatoryQueryParam "DialCallStatus" ExotelCallStatus
             :> QueryParam "RecordingUrl" Text
             :> QueryParam "Legs[0][OnCallDuration]" Int
             :> QueryParam "CallDuration" Int
             :> Get '[JSON] DCall.CallCallbackRes
           :<|> "alternate"
             :> "driver"
             :> "number"
             :> QueryParam "key" Text
             :> MandatoryQueryParam "CallSid" Text
             :> MandatoryQueryParam "CallFrom" Text
             :> MandatoryQueryParam "CallTo" Text
             :> QueryParam "digits" Text
             :> MandatoryQueryParam "CallStatus" ExotelCallStatus
             :> MandatoryQueryParam "To" Text
             :> Get '[JSON] DCall.GetDriverMobileNumberResp
       )

type SDKBasedCallAPI =
  "call"
    :> "twillio"
    :> ( "accessToken"
           :> Header "token" RegToken
           :> QueryParam "callPushToken" Text
           :> QueryParam "bapRideId" (Id SRide.Ride)
           :> MandatoryQueryParam "user" DCall.EntityType
           :> MandatoryQueryParam "deviceType" DeviceType
           :> Get '[JSON] DCall.CallTwillioAccessTokenResp
           :<|> "connectedEntityTwiml"
           :> MandatoryQueryParam "bapRideId" (Id SRide.Ride)
           :> MandatoryQueryParam "user" DCall.EntityType
           :> Get '[XML] Text
       )

frontendBasedCallHandler :: FlowServer FrontendBasedCallAPI
frontendBasedCallHandler =
  getDriverMobileNumber
    :<|> directCallStatusCallback
    :<|> getDriverAlternateNumber

-- | Try to initiate a call customer -> driver
initiateCallToDriver :: Id SRide.Ride -> (Id Person.Person, Id Merchant.Merchant) -> FlowHandler DCall.CallRes
initiateCallToDriver rideId (personId, _) = withFlowHandlerAPIPersonId personId . withPersonIdLogTag personId $ DCall.initiateCallToDriver rideId

-- | Try to initiate a call customer -> CX support agent
initiateCallToSupport :: Id BT.Booking -> (Id Person.Person, Id Merchant.Merchant) -> FlowHandler DCall.CallRes
initiateCallToSupport bookingId (personId, _) = withFlowHandlerAPIPersonId personId . withPersonIdLogTag personId $ DCall.initiateCallToSupport bookingId personId

callStatusCallback :: DCall.CallCallbackReq -> FlowHandler DCall.CallCallbackRes
callStatusCallback = withFlowHandlerAPI . DCall.callStatusCallback

directCallStatusCallback :: Maybe Text -> Text -> ExotelCallStatus -> Maybe Text -> Maybe Int -> Maybe Int -> FlowHandler DCall.CallCallbackRes
directCallStatusCallback mbKey callSid dialCallStatus_ recordingUrl_ duration callDuration = withFlowHandlerAPI $ do
  checkExotelKey "exotelStatusCallback" mbKey
  DCall.directCallStatusCallback callSid dialCallStatus_ recordingUrl_ duration callDuration

getDriverMobileNumber :: Maybe Text -> Text -> Text -> Text -> Maybe Text -> ExotelCallStatus -> Text -> FlowHandler DCall.GetDriverMobileNumberResp
getDriverMobileNumber mbKey callSid callFrom_ callTo_ dtmfNumber exotelCallStatus to_ = withFlowHandlerAPI $ do
  checkExotelKey "exotelDriverNumber" mbKey
  DCall.getDriverMobileNumber DCall.BothNumber callSid callFrom_ callTo_ dtmfNumber exotelCallStatus to_

getDriverAlternateNumber :: Maybe Text -> Text -> Text -> Text -> Maybe Text -> ExotelCallStatus -> Text -> FlowHandler DCall.GetDriverMobileNumberResp
getDriverAlternateNumber mbKey callSid callFrom_ callTo_ dtmfNumber exotelCallStatus to_ = withFlowHandlerAPI $ do
  checkExotelKey "exotelDriverAlternateNumber" mbKey
  DCall.getDriverMobileNumber DCall.AlternateNumber callSid callFrom_ callTo_ dtmfNumber exotelCallStatus to_

-- | Exotel calls these URLs during a masked call (two of them return the driver's or rider's real number), so the
-- key put in the URL configured in the Exotel flow is what tells Exotel apart from anyone else.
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

getCallStatus :: Id CallStatus -> (Id Person.Person, Id Merchant.Merchant) -> FlowHandler DCall.GetCallStatusRes
getCallStatus callStatusId (personId, _) = withFlowHandlerAPIPersonId personId . withPersonIdLogTag personId $ DCall.getCallStatus callStatusId

sdkBasedCallHandler :: FlowServer SDKBasedCallAPI
sdkBasedCallHandler = getCallTwillioAccessToken :<|> getCallTwillioConnectedEntityTwiml

-- | The login token is checked only when no ride id is given (registering outside a ride); with a
-- ride id the endpoint behaves as before.
getCallTwillioAccessToken :: Maybe RegToken -> Maybe Text -> Maybe (Id SRide.Ride) -> DCall.EntityType -> DeviceType -> FlowHandler DCall.CallTwillioAccessTokenResp
getCallTwillioAccessToken mbToken mbCallPushToken mbRideId entity deviceType = withFlowHandlerAPI $ do
  mbCaller <- case mbRideId of
    Just _ -> pure Nothing
    Nothing -> Just <$> (mbToken & fromMaybeM (InvalidRequest "token is required when bapRideId is not given") >>= verifyPerson)
  DCall.toAccessTokenResp mbCallPushToken
    <$> DCall.getCallTwillioAccessToken mbRideId mbCaller mbCallPushToken entity deviceType

getCallTwillioConnectedEntityTwiml :: Id SRide.Ride -> DCall.EntityType -> FlowHandler Text
getCallTwillioConnectedEntityTwiml rideId entity = withFlowHandlerAPI $ DCall.getCallTwillioConnectedEntityTwiml rideId entity
