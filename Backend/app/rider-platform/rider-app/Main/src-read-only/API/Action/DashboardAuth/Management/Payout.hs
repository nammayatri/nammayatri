{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Action.DashboardAuth.Management.Payout
  ( API,
    handler,
  )
where

import qualified API.Types.RiderPlatform.Management.Payout
import qualified Control.Lens
import qualified Domain.Action.Dashboard.Payout
import qualified Domain.Types.Merchant
import qualified Domain.Types.Person
import qualified Environment
import EulerHS.Prelude hiding (sortOn)
import qualified Kernel.Prelude
import qualified Kernel.Types.Beckn.Context
import qualified Kernel.Types.Id
import Kernel.Utils.Common
import qualified "payment" Lib.Payment.API.Payout.Types
import Servant
import qualified Tools.ActorInfo
import Tools.Auth
import Tools.Auth.DashboardUserAuth

type API = "payout" :> (GetPayoutPayoutOrder :<|> GetPayoutTransferNeedsReview :<|> PostPayoutTransferResolve)

type GetPayoutPayoutOrder = DashboardUserAuth 'APP_BACKEND_MANAGEMENT "RIDER_MANAGEMENT/PAYOUT/GET_PAYOUT_PAYOUT_ORDER" :> API.Types.RiderPlatform.Management.Payout.GetPayoutPayoutOrder

type GetPayoutTransferNeedsReview =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_MANAGEMENT/PAYOUT/GET_PAYOUT_TRANSFER_NEEDS_REVIEW"
    :> API.Types.RiderPlatform.Management.Payout.GetPayoutTransferNeedsReview

type PostPayoutTransferResolve =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_MANAGEMENT/PAYOUT/POST_PAYOUT_TRANSFER_RESOLVE"
    :> API.Types.RiderPlatform.Management.Payout.PostPayoutTransferResolve

handler :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> Environment.FlowServer API)
handler merchantId city = getPayoutPayoutOrder merchantId city :<|> getPayoutTransferNeedsReview merchantId city :<|> postPayoutTransferResolve merchantId city

getPayoutPayoutOrder :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Text -> Environment.FlowHandler Lib.Payment.API.Payout.Types.PayoutOrderResp)))
getPayoutPayoutOrder merchantShortId opCity dashboardUser payoutOrderId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Payout.getPayoutPayoutOrder merchantShortId opCity payoutOrderId (Kernel.Prelude.Just (Tools.Auth.DashboardUserAuth.dashboardRequestorId dashboardUser))
    )

getPayoutTransferNeedsReview :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> Environment.FlowHandler API.Types.RiderPlatform.Management.Payout.TransferReviewListRes))))
getPayoutTransferNeedsReview merchantShortId opCity dashboardUser limit offset =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Payout.getPayoutTransferNeedsReview merchantShortId opCity limit offset (Kernel.Prelude.Just (Tools.Auth.DashboardUserAuth.dashboardRequestorId dashboardUser))
    )

postPayoutTransferResolve :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Text -> (API.Types.RiderPlatform.Management.Payout.TransferResolveReq -> Environment.FlowHandler API.Types.RiderPlatform.Management.Payout.TransferResolveRes))))
postPayoutTransferResolve merchantShortId opCity dashboardUser transferId req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_MANAGEMENT/PAYOUT/POST_PAYOUT_TRANSFER_RESOLVE" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Payout.postPayoutTransferResolve merchantShortId opCity transferId (Kernel.Prelude.Just (Tools.Auth.DashboardUserAuth.dashboardRequestorId dashboardUser)) req
    )
