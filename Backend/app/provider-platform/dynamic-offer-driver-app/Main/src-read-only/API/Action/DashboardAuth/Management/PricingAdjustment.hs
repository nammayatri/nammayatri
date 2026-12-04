{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Action.DashboardAuth.Management.PricingAdjustment
  ( API,
    handler,
  )
where

import qualified API.Types.ProviderPlatform.Management.PricingAdjustment
import qualified Control.Lens
import qualified Dashboard.Common
import qualified Domain.Action.Dashboard.Management.PricingAdjustment
import qualified Domain.Types.Merchant
import qualified Domain.Types.Person
import qualified Environment
import EulerHS.Prelude hiding (sortBy, sortOn)
import qualified Kernel.Prelude
import qualified Kernel.Types.APISuccess
import qualified Kernel.Types.Beckn.Context
import qualified Kernel.Types.Id
import Kernel.Utils.Common
import Servant
import qualified Tools.ActorInfo
import Tools.Auth
import Tools.Auth.DashboardUserAuth

type API = "pricingAdjustment" :> (GetPricingAdjustmentList :<|> PostPricingAdjustmentCreate :<|> PostPricingAdjustmentUpdate :<|> PostPricingAdjustmentStatus :<|> PostPricingAdjustmentPreview :<|> GetPricingAdjustmentResults)

type GetPricingAdjustmentList =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_MANAGEMENT/PRICING_ADJUSTMENT/GET_PRICING_ADJUSTMENT_LIST"
    :> API.Types.ProviderPlatform.Management.PricingAdjustment.GetPricingAdjustmentList

type PostPricingAdjustmentCreate =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_MANAGEMENT/PRICING_ADJUSTMENT/POST_PRICING_ADJUSTMENT_CREATE"
    :> API.Types.ProviderPlatform.Management.PricingAdjustment.PostPricingAdjustmentCreate

type PostPricingAdjustmentUpdate =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_MANAGEMENT/PRICING_ADJUSTMENT/POST_PRICING_ADJUSTMENT_UPDATE"
    :> API.Types.ProviderPlatform.Management.PricingAdjustment.PostPricingAdjustmentUpdate

type PostPricingAdjustmentStatus =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_MANAGEMENT/PRICING_ADJUSTMENT/POST_PRICING_ADJUSTMENT_STATUS"
    :> API.Types.ProviderPlatform.Management.PricingAdjustment.PostPricingAdjustmentStatus

type PostPricingAdjustmentPreview =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_MANAGEMENT/PRICING_ADJUSTMENT/POST_PRICING_ADJUSTMENT_PREVIEW"
    :> API.Types.ProviderPlatform.Management.PricingAdjustment.PostPricingAdjustmentPreview

type GetPricingAdjustmentResults =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_MANAGEMENT/PRICING_ADJUSTMENT/GET_PRICING_ADJUSTMENT_RESULTS"
    :> API.Types.ProviderPlatform.Management.PricingAdjustment.GetPricingAdjustmentResults

handler :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> Environment.FlowServer API)
handler merchantId city = getPricingAdjustmentList merchantId city :<|> postPricingAdjustmentCreate merchantId city :<|> postPricingAdjustmentUpdate merchantId city :<|> postPricingAdjustmentStatus merchantId city :<|> postPricingAdjustmentPreview merchantId city :<|> getPricingAdjustmentResults merchantId city

getPricingAdjustmentList :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> Environment.FlowHandler API.Types.ProviderPlatform.Management.PricingAdjustment.PricingAdjustmentListRes))
getPricingAdjustmentList merchantShortId opCity dashboardUser =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Management.PricingAdjustment.getPricingAdjustmentList merchantShortId opCity
    )

postPricingAdjustmentCreate :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (API.Types.ProviderPlatform.Management.PricingAdjustment.PricingAdjustmentReq -> Environment.FlowHandler API.Types.ProviderPlatform.Management.PricingAdjustment.PricingAdjustmentRes)))
postPricingAdjustmentCreate merchantShortId opCity dashboardUser req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_MANAGEMENT/PRICING_ADJUSTMENT/POST_PRICING_ADJUSTMENT_CREATE" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Management.PricingAdjustment.postPricingAdjustmentCreate merchantShortId opCity req
    )

postPricingAdjustmentUpdate :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id Dashboard.Common.FareAdjustment -> (API.Types.ProviderPlatform.Management.PricingAdjustment.PricingAdjustmentReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess))))
postPricingAdjustmentUpdate merchantShortId opCity dashboardUser adjustmentId req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_MANAGEMENT/PRICING_ADJUSTMENT/POST_PRICING_ADJUSTMENT_UPDATE" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Management.PricingAdjustment.postPricingAdjustmentUpdate merchantShortId opCity adjustmentId req
    )

postPricingAdjustmentStatus :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id Dashboard.Common.FareAdjustment -> (API.Types.ProviderPlatform.Management.PricingAdjustment.PricingAdjustmentStatusReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess))))
postPricingAdjustmentStatus merchantShortId opCity dashboardUser adjustmentId req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_MANAGEMENT/PRICING_ADJUSTMENT/POST_PRICING_ADJUSTMENT_STATUS" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Management.PricingAdjustment.postPricingAdjustmentStatus merchantShortId opCity adjustmentId req
    )

postPricingAdjustmentPreview :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (API.Types.ProviderPlatform.Management.PricingAdjustment.PricingAdjustmentPreviewReq -> Environment.FlowHandler API.Types.ProviderPlatform.Management.PricingAdjustment.PricingAdjustmentPreviewRes)))
postPricingAdjustmentPreview merchantShortId opCity dashboardUser req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_MANAGEMENT/PRICING_ADJUSTMENT/POST_PRICING_ADJUSTMENT_PREVIEW" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Management.PricingAdjustment.postPricingAdjustmentPreview merchantShortId opCity req
    )

getPricingAdjustmentResults :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id Dashboard.Common.FareAdjustment -> Environment.FlowHandler API.Types.ProviderPlatform.Management.PricingAdjustment.PricingAdjustmentResultsRes)))
getPricingAdjustmentResults merchantShortId opCity dashboardUser adjustmentId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Management.PricingAdjustment.getPricingAdjustmentResults merchantShortId opCity adjustmentId
    )
