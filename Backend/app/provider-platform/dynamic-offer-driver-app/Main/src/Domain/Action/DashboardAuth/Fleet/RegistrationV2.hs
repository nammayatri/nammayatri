-- | Hand-written handlers for direct-dashboard routes whose request needs more
-- than the verified operator's id or name: fleet-owner resolution, fleet-owner
-- verification, dashboard-database writes after the call, and similar.
--
-- provider-dashboard did this work in its own hand-written
-- @Domain.Action.ProviderPlatform.*@ layer before forwarding the call. The
-- generated @API.Action.DashboardAuth@ handler calls these functions instead of
-- the domain handler for every endpoint marked @appServerHandler: custom@ in
-- the spec, so this logic lives here and is never overwritten by the generator.
module Domain.Action.DashboardAuth.Fleet.RegistrationV2
  ( postRegistrationV2LoginOtp,
    postRegistrationV2VerifyOtp,
    postRegistrationV2Register,
    putRegistrationV2ProfileLanguage,
    postRegistrationV2CreateFleet,
    postRegistrationV2AcceptFleetAssignment,
    getRegistrationV2Contact,
    postRegistrationV2Contact,
  )
where

import qualified API.Types.ProviderPlatform.Fleet.RegistrationV2
import qualified Dashboard.ProviderPlatform.Fleet.RegistrationV2
import qualified Domain.Action.Dashboard.Fleet.RegistrationV2
import qualified Domain.Types.Merchant
import qualified Environment
import EulerHS.Prelude
import qualified Kernel.Prelude
import qualified Kernel.Types.APISuccess
import qualified Kernel.Types.Beckn.Context
import qualified Kernel.Types.Error
import qualified Kernel.Types.Id
import qualified Kernel.Utils.Common
import qualified Kernel.Utils.Validation
import qualified SharedLogic.FleetScope
import qualified Tools.Auth.DashboardRegistration
import qualified Tools.Auth.DashboardUser as Fields
import Tools.Auth.DashboardUserAuth

postRegistrationV2LoginOtp :: (Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> API.Types.ProviderPlatform.Fleet.RegistrationV2.FleetOwnerLoginReqV2 -> Environment.Flow Kernel.Types.APISuccess.APISuccess)
postRegistrationV2LoginOtp a3 a2 a1 = do
  mbDashboardPersonId <- Tools.Auth.DashboardRegistration.fleetLoginDashboardPersonId a3.getShortId a1.mobileNumber a1.mobileCountryCode
  enabled <- Tools.Auth.DashboardRegistration.verifyFleetWhileLogin a3.getShortId a2
  res <- Domain.Action.Dashboard.Fleet.RegistrationV2.postRegistrationV2LoginOtp a3 a2 mbDashboardPersonId enabled a1
  Kernel.Prelude.when (Kernel.Prelude.isNothing mbDashboardPersonId) $
    Tools.Auth.DashboardRegistration.createFleetOwnerDashboardPerson a3.getShortId a2 a1.mobileNumber a1.mobileCountryCode res.personId.getId (Domain.Action.Dashboard.Fleet.RegistrationV2.castFleetType Kernel.Prelude.<$> a1.fleetType)
  Kernel.Prelude.pure Kernel.Types.APISuccess.Success

postRegistrationV2VerifyOtp :: (Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> API.Types.ProviderPlatform.Fleet.RegistrationV2.FleetOwnerVerifyReqV2 -> Environment.Flow API.Types.ProviderPlatform.Fleet.RegistrationV2.FleetOwnerVerifyResV2)
postRegistrationV2VerifyOtp a3 a2 a1 = do
  mbBoundPersonId <- Domain.Action.Dashboard.Fleet.RegistrationV2.fleetOwnerVerifyBoundPerson a3 a2 a1
  authToken <- Tools.Auth.DashboardRegistration.issueFleetOwnerAuthToken a3.getShortId a2 a1.mobileNumber a1.mobileCountryCode mbBoundPersonId
  Kernel.Prelude.pure API.Types.ProviderPlatform.Fleet.RegistrationV2.FleetOwnerVerifyResV2 {API.Types.ProviderPlatform.Fleet.RegistrationV2.authToken = authToken}

postRegistrationV2Register :: (Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> API.Types.ProviderPlatform.Fleet.RegistrationV2.FleetOwnerRegisterReqV2 -> Environment.Flow Kernel.Types.APISuccess.APISuccess)
postRegistrationV2Register a4 a3 a2 a1 = do
  reg <- Tools.Auth.DashboardUserAuth.beginFleetOwnerRegistration a2 a3 a1.email (Kernel.Types.Id.getId Kernel.Prelude.<$> a1.personId)
  Kernel.Utils.Validation.runRequestValidation (if reg.strongNameCheck then Dashboard.ProviderPlatform.Fleet.RegistrationV2.validateRegisterReqV2 else Dashboard.ProviderPlatform.Fleet.RegistrationV2.validateRegisterReqWithLooseCheck) a1
  let req = a1 {API.Types.ProviderPlatform.Fleet.RegistrationV2.adminApprovalRequired = reg.adminApprovalRequired, API.Types.ProviderPlatform.Fleet.RegistrationV2.email = reg.normalizedEmail} :: API.Types.ProviderPlatform.Fleet.RegistrationV2.FleetOwnerRegisterReqV2
  res <- Domain.Action.Dashboard.Fleet.RegistrationV2.postRegistrationV2Register a4 a3 reg.requestorId req
  Tools.Auth.DashboardUserAuth.completeFleetOwnerRegistration reg.fleetOwnerId reg.normalizedEmail a1.firstName a1.lastName (Domain.Action.Dashboard.Fleet.RegistrationV2.castFleetType Kernel.Prelude.<$> a1.fleetType) res.enabled
  Kernel.Prelude.pure Kernel.Types.APISuccess.Success

putRegistrationV2ProfileLanguage :: (Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> API.Types.ProviderPlatform.Fleet.RegistrationV2.FleetOwnerUpdateLanguageReq -> Environment.Flow Kernel.Types.APISuccess.APISuccess)
putRegistrationV2ProfileLanguage a4 a3 a2 a1 = do
  _ <- Domain.Action.Dashboard.Fleet.RegistrationV2.putRegistrationV2ProfileLanguage a4 a3 (Tools.Auth.DashboardUserAuth.dashboardRequestorId a2) a1
  Tools.Auth.DashboardRegistration.updateDashboardPersonLanguage (Tools.Auth.DashboardUserAuth.dashboardRequestorId a2) a1.language
  Kernel.Prelude.pure Kernel.Types.APISuccess.Success

-- | Create a fleet for the signed-in person; see 'Domain.Action.Dashboard.Fleet.RegistrationV2.createFleetAsPerson'.
postRegistrationV2CreateFleet ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  DashboardUser ->
  API.Types.ProviderPlatform.Fleet.RegistrationV2.FleetCreateReqV2 ->
  Environment.Flow API.Types.ProviderPlatform.Fleet.RegistrationV2.FleetCreateResV2
postRegistrationV2CreateFleet merchantShortId opCity dashboardUser req =
  Domain.Action.Dashboard.Fleet.RegistrationV2.createFleetAsPerson merchantShortId opCity dashboardUser.person dashboardUser.merchant req

-- | Accept an offer to work on a fleet; see 'Domain.Action.Dashboard.Fleet.RegistrationV2.acceptFleetAssignmentAsPerson'.
postRegistrationV2AcceptFleetAssignment ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  DashboardUser ->
  API.Types.ProviderPlatform.Fleet.RegistrationV2.AcceptFleetAssignmentReqV2 ->
  Environment.Flow Kernel.Types.APISuccess.APISuccess
postRegistrationV2AcceptFleetAssignment _merchantShortId _opCity dashboardUser req = do
  -- A person accepts an offer in their own session; a server-to-server call with an api key has none.
  sessionToken <- Kernel.Utils.Common.fromMaybeM (Kernel.Types.Error.InvalidRequest "This needs a session login") dashboardUser.sessionToken
  Domain.Action.Dashboard.Fleet.RegistrationV2.acceptFleetAssignmentAsPerson sessionToken dashboardUser.person req

-- | The contact a fleet is reached on. The fleet is the caller's selected one, or the one the request names when
-- it is in their scope; see 'Domain.Action.Dashboard.Fleet.RegistrationV2.getFleetContact'.
getRegistrationV2Contact :: (Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Environment.Flow API.Types.ProviderPlatform.Fleet.RegistrationV2.FleetContactRes)
getRegistrationV2Contact _ _ a2 a1 = do
  fleetOwnerId <- SharedLogic.FleetScope.scopedFleetOwnerId a2 a1
  Domain.Action.Dashboard.Fleet.RegistrationV2.getFleetContact fleetOwnerId

-- | Set the contact a fleet is reached on: the fleet the request names when it is in the caller's scope, else their
-- selected one.
postRegistrationV2Contact :: (Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> API.Types.ProviderPlatform.Fleet.RegistrationV2.UpdateFleetContactReq -> Environment.Flow Kernel.Types.APISuccess.APISuccess)
postRegistrationV2Contact _ _ a2 a1 = do
  fleetOwnerId <- SharedLogic.FleetScope.scopedFleetOwnerId a2 a1.fleetOwnerId
  Domain.Action.Dashboard.Fleet.RegistrationV2.updateFleetContact fleetOwnerId a1
