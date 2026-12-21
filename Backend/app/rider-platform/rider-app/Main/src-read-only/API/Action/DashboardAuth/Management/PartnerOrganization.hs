{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Action.DashboardAuth.Management.PartnerOrganization
  ( API,
    handler,
  )
where

import qualified API.Types.RiderPlatform.Management.PartnerOrganization
import qualified Control.Lens
import qualified Domain.Action.Dashboard.PartnerOrganization
import qualified Domain.Types.Merchant
import qualified Domain.Types.Person
import qualified Environment
import EulerHS.Prelude hiding (sortOn)
import qualified Kernel.Prelude
import qualified Kernel.Types.Beckn.Context
import qualified Kernel.Types.Id
import Kernel.Utils.Common
import Servant
import qualified Tools.ActorInfo
import Tools.Auth
import Tools.Auth.DashboardUserAuth

type API = "partnerOrganization" :> (GetPartnerOrganizationList :<|> GetPartnerOrganizationOfferEnrollmentConfig :<|> PostPartnerOrganizationOfferEnrollmentConfig)

type GetPartnerOrganizationList =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_MANAGEMENT/PARTNER_ORGANIZATION/GET_PARTNER_ORGANIZATION_LIST"
    :> API.Types.RiderPlatform.Management.PartnerOrganization.GetPartnerOrganizationList

type GetPartnerOrganizationOfferEnrollmentConfig =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_MANAGEMENT/PARTNER_ORGANIZATION/GET_PARTNER_ORGANIZATION_OFFER_ENROLLMENT_CONFIG"
    :> API.Types.RiderPlatform.Management.PartnerOrganization.GetPartnerOrganizationOfferEnrollmentConfig

type PostPartnerOrganizationOfferEnrollmentConfig =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_MANAGEMENT/PARTNER_ORGANIZATION/POST_PARTNER_ORGANIZATION_OFFER_ENROLLMENT_CONFIG"
    :> API.Types.RiderPlatform.Management.PartnerOrganization.PostPartnerOrganizationOfferEnrollmentConfig

handler :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> Environment.FlowServer API
handler merchantId city = getPartnerOrganizationList merchantId city :<|> getPartnerOrganizationOfferEnrollmentConfig merchantId city :<|> postPartnerOrganizationOfferEnrollmentConfig merchantId city

getPartnerOrganizationList :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Environment.FlowHandler API.Types.RiderPlatform.Management.PartnerOrganization.PartnerOrganizationListRes
getPartnerOrganizationList merchantShortId opCity dashboardUser =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.PartnerOrganization.getPartnerOrganizationList merchantShortId opCity
    )

getPartnerOrganizationOfferEnrollmentConfig :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Prelude.Text -> Environment.FlowHandler API.Types.RiderPlatform.Management.PartnerOrganization.OfferEnrollmentConfigRes
getPartnerOrganizationOfferEnrollmentConfig merchantShortId opCity dashboardUser partnerOrgId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.PartnerOrganization.getPartnerOrganizationOfferEnrollmentConfig merchantShortId opCity partnerOrgId
    )

postPartnerOrganizationOfferEnrollmentConfig :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Prelude.Text -> API.Types.RiderPlatform.Management.PartnerOrganization.UpsertOfferEnrollmentConfigReq -> Environment.FlowHandler API.Types.RiderPlatform.Management.PartnerOrganization.OfferEnrollmentConfigRes
postPartnerOrganizationOfferEnrollmentConfig merchantShortId opCity dashboardUser partnerOrgId req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_MANAGEMENT/PARTNER_ORGANIZATION/POST_PARTNER_ORGANIZATION_OFFER_ENROLLMENT_CONFIG" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.PartnerOrganization.postPartnerOrganizationOfferEnrollmentConfig merchantShortId opCity partnerOrgId req
    )
