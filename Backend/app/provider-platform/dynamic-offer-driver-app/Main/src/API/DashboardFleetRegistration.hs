{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | Fleet-owner login, OTP verification and registration, served directly.
--
-- provider-dashboard hosted this because it straddles two databases: the fleet
-- owner is a driver-app record, while the dashboard session it ends up holding
-- is an @atlas_dashboard@ one. It reached the driver-app half over HTTP
-- (@ProviderPlatformClient.DynamicOfferDriver.Fleet@).
--
-- Here the driver-app half is a direct call and only the dashboard half needs
-- redirecting, so each dashboard query is wrapped individually in
-- 'runInDashboardDb'. The wrapping is deliberately narrow: widening it to the
-- whole handler would send the fleet-owner reads and writes to the dashboard
-- database, where those tables do not exist.
module API.DashboardFleetRegistration
  ( API,
    handler,
  )
where

import qualified API.Dashboard.Fleet.Registration as DReg
import qualified Domain.Action.Dashboard.Fleet.Registration as DP
import qualified "lib-dashboard" Domain.Action.Dashboard.Registration as DashboardReg
import qualified Domain.Types.FleetOwnership as FOI
import qualified "lib-dashboard" Domain.Types.LoginDevice as DLD
import qualified "lib-dashboard" Domain.Types.Merchant as DM
import qualified Domain.Types.Person.Type as Fields
import Environment
import Kernel.Beam.Functions (runInDashboardDb)
import Kernel.Prelude
import Kernel.Types.APISuccess (APISuccess (..))
import qualified Kernel.Types.Beckn.Context as Context
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Utils.Common
import Servant hiding (throwError)
import qualified "lib-dashboard" Storage.Beam.SchemaInstances ()
import qualified "lib-dashboard" Storage.Queries.Merchant as QMerchant
import qualified "lib-dashboard" Storage.Queries.Person as QP
import qualified Tools.Auth.DashboardRegistration as DashboardRegistration
import "lib-dashboard" Tools.Servant.DeviceHeaders (DeviceHandler, WithDeviceHeaders, withLoginDevice)

type API =
  "fleet"
    :> ( DReg.FleetOwnerLoginAPI
           :<|> FleetOwnerVerifyAPI
           :<|> FleetOwnerRegisterAPI
       )

type FleetOwnerRegisterAPI =
  "register"
    :> WithDeviceHeaders
         ( ReqBody '[JSON] DP.FleetOwnerRegisterReq
             :> Post '[JSON] FleetOwnerRegisterResp
         )

type FleetOwnerVerifyAPI =
  "verify"
    :> "otp"
    :> WithDeviceHeaders
         ( ReqBody '[JSON] DP.FleetOwnerLoginReq
             :> Post '[JSON] DP.FleetOwnerVerifyRes
         )

data FleetOwnerRegisterResp = FleetOwnerRegisterResp
  { result :: Text,
    authToken :: Maybe Text
  }
  deriving (Show, ToJSON, FromJSON, Generic, ToSchema)

handler :: FlowServer API
handler =
  fleetOwnerLogin
    :<|> fleetOwnerVerify
    :<|> fleetOwnerRegister

-- | The merchant row is a dashboard row, so this read is the one part that has
-- to change database.
resolveDashboardMerchant :: Text -> Context.City -> Flow DM.Merchant
resolveDashboardMerchant merchantIdText city = do
  let merchantShortId = ShortId merchantIdText :: ShortId DM.Merchant
  merchant <-
    runInDashboardDb $
      QMerchant.findByShortId merchantShortId
        >>= fromMaybeM (MerchantDoesNotExist merchantShortId.getShortId)
  unless (city `elem` merchant.supportedOperatingCities) $
    throwError (InvalidRequest "Invalid request city is not supported by Merchant")
  pure merchant

fleetOwnerLogin :: DP.FleetOwnerLoginReq -> FlowHandler APISuccess
fleetOwnerLogin req = withFlowHandlerAPI' $ do
  void $ resolveDashboardMerchant req.merchantId req.city
  DP.fleetOwnerLogin req

fleetOwnerVerify :: DeviceHandler (DP.FleetOwnerLoginReq -> FlowHandler DP.FleetOwnerVerifyRes)
fleetOwnerVerify = withLoginDevice $ \getDevice req -> withFlowHandlerAPI' $ do
  device <- getDevice
  person <-
    runInDashboardDb $
      QP.findByMobileNumber req.mobileNumber req.mobileCountryCode
        >>= fromMaybeM (PersonDoesNotExist req.mobileNumber)
  runInDashboardDb $ DashboardRegistration.assertFleetLoginRole person
  merchant <- resolveDashboardMerchant req.merchantId req.city
  void $ DP.fleetOwnerVerify req
  (token, _) <- runInDashboardDb $ DashboardReg.startSession (DashboardReg.NewLogin DLD.FLEET_OTP) device person merchant
  when (person.verified /= Just True && (merchant.verifyFleetWhileLogin == Just True) && not (fromMaybe False merchant.requireAdminApprovalForFleetOnboarding)) $
    runInDashboardDb $
      QP.updatePersonVerifiedStatus person.id True
  pure $ DP.FleetOwnerVerifyRes {authToken = token}

fleetOwnerRegister :: DeviceHandler (DP.FleetOwnerRegisterReq -> FlowHandler FleetOwnerRegisterResp)
fleetOwnerRegister = withLoginDevice $ \getDevice req -> withFlowHandlerAPI' $ do
  device <- getDevice
  merchant <- resolveDashboardMerchant req.merchantId req.city
  let req' = buildFleetOwnerRegisterReq req
      enabled = not $ fromMaybe False merchant.requireAdminApprovalForFleetOnboarding
  -- Dashboard-side checks first: once the fleet owner exists in this server's
  -- database, a rejection there would leave it behind with no dashboard login.
  (dashboardMerchant, fleetOwnerRole) <- runInDashboardDb $ DashboardReg.validateFleetOwnerRegistration req'
  res <- DP.fleetOwnerRegister req (Just enabled)
  -- Mint the session token honouring the created fleet owner's allowMultiSession flag, same as
  -- login. Using the row returned by the create avoids a read-after-write round-trip.
  (token, _) <- runInDashboardDb $ do
    fleetOwner <- DashboardReg.createFleetOwnerDashboardOnly fleetOwnerRole dashboardMerchant req' (Id res.personId)
    DashboardReg.startSession (DashboardReg.NewLogin DLD.FLEET_REGISTRATION) device fleetOwner dashboardMerchant
  pure $ FleetOwnerRegisterResp "Success" (Just token)

buildFleetOwnerRegisterReq :: DP.FleetOwnerRegisterReq -> DashboardReg.FleetRegisterReq
buildFleetOwnerRegisterReq DP.FleetOwnerRegisterReq {..} =
  DashboardReg.FleetRegisterReq
    { merchantId = ShortId merchantId,
      fleetType = castFleetType fleetType,
      city = Just city,
      ..
    }

castFleetType :: Maybe FOI.FleetType -> Maybe DashboardReg.FleetType
castFleetType = \case
  Just FOI.RENTAL_FLEET -> Just DashboardReg.RENTAL_FLEET
  Just FOI.NORMAL_FLEET -> Just DashboardReg.NORMAL_FLEET
  Just FOI.BUSINESS_FLEET -> Just DashboardReg.BUSINESS_FLEET
  Just FOI.NORMAL_PRIVATE_VEHICLE_FLEET -> Just DashboardReg.NORMAL_PRIVATE_VEHICLE_FLEET
  Just FOI.DRIVER_PAID_FLEET -> Just DashboardReg.DRIVER_PAID_FLEET
  _ -> Nothing
