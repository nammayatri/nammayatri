-- | Hand-written handlers for direct-dashboard routes whose request needs more
-- than the verified operator's id or name: fleet-owner resolution, fleet-owner
-- verification, dashboard-database writes after the call, and similar.
--
-- provider-dashboard did this work in its own hand-written
-- @Domain.Action.ProviderPlatform.*@ layer before forwarding the call. The
-- generated @API.Action.DashboardAuth@ handler calls these functions instead of
-- the domain handler for every endpoint marked @appServerHandler: custom@ in
-- the spec, so this logic lives here and is never overwritten by the generator.
module Domain.Action.DashboardAuth.Fleet.Onboarding
  ( getOnboardingDocumentConfigs,
    getOnboardingDocumentFlows,
    getOnboardingFleetTypes,
    getOnboardingRegisterStatus,
    postOnboardingVerify,
    getOnboardingRegisterVehicleStatus,
    getOnboardingVehicleDocuments,
  )
where

import qualified API.Types.ProviderPlatform.Fleet.Endpoints.OnboardingExtra
import qualified API.Types.ProviderPlatform.Fleet.Onboarding
import qualified Dashboard.Common
import qualified Domain.Action.Dashboard.Fleet.Onboarding
import qualified Domain.Types.Merchant
import qualified Domain.Types.Person.Type as Fields
import qualified Domain.Types.VehicleCategory
import qualified Environment
import EulerHS.Prelude
import qualified Kernel.Prelude
import qualified Kernel.Types.APISuccess
import qualified Kernel.Types.Beckn.Context
import qualified Kernel.Types.Id
import qualified SharedLogic.FleetScope
import qualified Tools.Auth.DashboardRegistration
import qualified Tools.Auth.DashboardUser as Fields
import Tools.Auth.DashboardUserAuth

getOnboardingDocumentConfigs :: (Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Prelude.Maybe (Kernel.Types.Id.Id Dashboard.Common.Driver) -> Kernel.Prelude.Maybe (Kernel.Prelude.Bool) -> Kernel.Prelude.Maybe (Kernel.Prelude.Bool) -> Kernel.Prelude.Maybe (API.Types.ProviderPlatform.Fleet.Onboarding.Role) -> Kernel.Prelude.Maybe (API.Types.ProviderPlatform.Fleet.Endpoints.OnboardingExtra.DocumentOnboardingStage) -> Environment.Flow API.Types.ProviderPlatform.Fleet.Onboarding.DocumentVerificationConfigList)
getOnboardingDocumentConfigs a8 a7 a6 a5 a4 a3 a2 a1 = do
  -- An onboarding read: the fleet asks which documents it needs before it is verified.
  fleetOwnerId <- SharedLogic.FleetScope.scopedOnboardingFleetOwnerId a6 Kernel.Prelude.Nothing
  -- A driver the request names has to be one the caller may read: one of their fleets' drivers, or for an operator
  -- one they reach.
  Kernel.Prelude.whenJust a5 $ SharedLogic.FleetScope.assertMayReadSubject a6 . Kernel.Types.Id.getId
  Domain.Action.Dashboard.Fleet.Onboarding.getOnboardingDocumentConfigs a8 a7 a6.person.language fleetOwnerId a5 a4 a3 a2 a1

getOnboardingDocumentFlows :: (Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Environment.Flow [API.Types.ProviderPlatform.Fleet.Onboarding.OnboardingFlowAPIEntity])
getOnboardingDocumentFlows a3 a2 a1 = do
  -- An onboarding read, as for the document configs.
  fleetOwnerId <- SharedLogic.FleetScope.scopedOnboardingFleetOwnerId a1 Kernel.Prelude.Nothing
  Domain.Action.Dashboard.Fleet.Onboarding.getOnboardingDocumentFlows a3 a2 a1.person.language fleetOwnerId

getOnboardingFleetTypes :: (Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Environment.Flow [API.Types.ProviderPlatform.Fleet.Onboarding.FleetTypeAPIEntity])
getOnboardingFleetTypes merchantShortId opCity dashboardUser =
  Domain.Action.Dashboard.Fleet.Onboarding.getOnboardingFleetTypes merchantShortId opCity dashboardUser.person.language

getOnboardingRegisterStatus :: (Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Prelude.Maybe (Kernel.Types.Id.Id Dashboard.Common.Driver) -> Kernel.Prelude.Maybe (Kernel.Prelude.Bool) -> Kernel.Prelude.Maybe (Domain.Types.VehicleCategory.VehicleCategory) -> Kernel.Prelude.Maybe (Kernel.Prelude.Bool) -> Kernel.Prelude.Maybe (Kernel.Prelude.Bool) -> Kernel.Prelude.Maybe (Kernel.Prelude.Bool) -> Kernel.Prelude.Maybe (Kernel.Prelude.Text) -> Environment.Flow API.Types.ProviderPlatform.Fleet.Onboarding.StatusRes)
getOnboardingRegisterStatus a10 a9 a8 a7 a6 a5 a4 a3 a2 a1 = do
  -- An onboarding read: what the fleet has uploaded so far, which it needs before it is verified.
  fleetOwnerId <- SharedLogic.FleetScope.scopedOnboardingFleetOwnerId a8 Kernel.Prelude.Nothing
  -- The documents read are the named driver's when there is one: one the caller may read, one of their fleets'
  -- drivers or for an operator one they reach.
  Kernel.Prelude.whenJust a7 $ SharedLogic.FleetScope.assertMayReadSubject a8 . Kernel.Types.Id.getId
  res <- Domain.Action.Dashboard.Fleet.Onboarding.getOnboardingRegisterStatus a10 a9 a8.person.language fleetOwnerId a7 a6 a5 a4 a3 a2 a1
  Kernel.Prelude.when (Kernel.Prelude.maybe fleetOwnerId Kernel.Types.Id.getId a7 Kernel.Prelude.== fleetOwnerId) $
    Tools.Auth.DashboardUserAuth.syncDashboardPersonVerified fleetOwnerId res.verified
  Kernel.Prelude.pure res

postOnboardingVerify :: (Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> API.Types.ProviderPlatform.Fleet.Onboarding.VerifyType -> API.Types.ProviderPlatform.Fleet.Onboarding.VerifyReq -> Environment.Flow Kernel.Types.APISuccess.APISuccess)
postOnboardingVerify a5 a4 a3 a2 a1 = do
  SharedLogic.FleetScope.assertSubjectInScope a3 a1.driverId
  adminApprovalRequired <- Tools.Auth.DashboardRegistration.adminApprovalRequiredForDriver a5.getShortId a1.driverId
  res <- Domain.Action.Dashboard.Fleet.Onboarding.postOnboardingVerify a5 a4 a2 (Tools.Auth.DashboardRegistration.requestorDashboardAccessType a3) (Kernel.Prelude.Just adminApprovalRequired) a1
  Kernel.Prelude.when res.enableFleetOwner $ Tools.Auth.DashboardRegistration.markDashboardPersonVerifiedOnOnboarding a1.driverId
  Kernel.Prelude.pure Kernel.Types.APISuccess.Success

-- | A certificate a request names, by id or by number, has to belong to a fleet the caller's scope holds.
getOnboardingRegisterVehicleStatus :: (Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Kernel.Prelude.Maybe Kernel.Prelude.Bool -> Environment.Flow API.Types.ProviderPlatform.Fleet.Onboarding.RcVerifyStatusResp)
getOnboardingRegisterVehicleStatus a6 a5 a4 a3 a2 a1 = do
  SharedLogic.FleetScope.assertRcInScope a4 a2 a3
  Domain.Action.Dashboard.Fleet.Onboarding.getOnboardingRegisterVehicleStatus a6 a5 a3 a2 a1

getOnboardingVehicleDocuments :: (Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Kernel.Prelude.Maybe Kernel.Prelude.Bool -> Environment.Flow API.Types.ProviderPlatform.Fleet.Onboarding.VehicleDocumentStatusRes)
getOnboardingVehicleDocuments a6 a5 a4 a3 a2 a1 = do
  SharedLogic.FleetScope.assertRcInScope a4 a2 a3
  Domain.Action.Dashboard.Fleet.Onboarding.getOnboardingVehicleDocuments a6 a5 a3 a2 a1
