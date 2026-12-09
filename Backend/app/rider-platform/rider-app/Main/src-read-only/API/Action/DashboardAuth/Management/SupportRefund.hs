{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Action.DashboardAuth.Management.SupportRefund
  ( API,
    handler,
  )
where

import qualified API.Types.RiderPlatform.Management.SupportRefund
import qualified Control.Lens
import qualified Domain.Action.Dashboard.SupportRefund
import qualified Domain.Action.DashboardAuth.Management.SupportRefund
import qualified Domain.Types.Merchant
import qualified Domain.Types.Person
import qualified "this" Domain.Types.SupportRefundRequest
import qualified Environment
import EulerHS.Prelude
import qualified Kernel.Prelude
import qualified Kernel.Types.APISuccess
import qualified Kernel.Types.Beckn.Context
import qualified Kernel.Types.Id
import Kernel.Utils.Common
import Servant
import qualified Tools.ActorInfo
import Tools.Auth
import Tools.Auth.DashboardUserAuth

type API = "supportRefund" :> (GetSupportRefundRidePrefill :<|> (GetSupportRefundTicketPrefill :<|> (PostSupportRefundDraft :<|> (PostSupportRefundSubmit :<|> (PostSupportRefundEdit :<|> (PostSupportRefundCancel :<|> (PostSupportRefundReraise :<|> (PostSupportRefundProof :<|> (GetSupportRefundList :<|> (GetSupportRefundInfo :<|> (GetSupportRefundProof :<|> (PostSupportRefundReveal :<|> (PostSupportRefundApprove :<|> (PostSupportRefundReject :<|> (PostSupportRefundHoldRelease :<|> (PostSupportRefundMarkPaid :<|> PostSupportRefundMarkFailed))))))))))))))))

type GetSupportRefundRidePrefill =
  DashboardUserAuth
    ('APP_BACKEND_MANAGEMENT)
    "RIDER_MANAGEMENT/SUPPORT_REFUND/GET_SUPPORT_REFUND_RIDE_PREFILL"
    :> API.Types.RiderPlatform.Management.SupportRefund.GetSupportRefundRidePrefill

type GetSupportRefundTicketPrefill =
  DashboardUserAuth
    ('APP_BACKEND_MANAGEMENT)
    "RIDER_MANAGEMENT/SUPPORT_REFUND/GET_SUPPORT_REFUND_TICKET_PREFILL"
    :> API.Types.RiderPlatform.Management.SupportRefund.GetSupportRefundTicketPrefill

type PostSupportRefundDraft =
  DashboardUserAuth
    ('APP_BACKEND_MANAGEMENT)
    "RIDER_MANAGEMENT/SUPPORT_REFUND/POST_SUPPORT_REFUND_DRAFT"
    :> API.Types.RiderPlatform.Management.SupportRefund.PostSupportRefundDraft

type PostSupportRefundSubmit =
  DashboardUserAuth
    ('APP_BACKEND_MANAGEMENT)
    "RIDER_MANAGEMENT/SUPPORT_REFUND/POST_SUPPORT_REFUND_SUBMIT"
    :> API.Types.RiderPlatform.Management.SupportRefund.PostSupportRefundSubmit

type PostSupportRefundEdit =
  DashboardUserAuth
    ('APP_BACKEND_MANAGEMENT)
    "RIDER_MANAGEMENT/SUPPORT_REFUND/POST_SUPPORT_REFUND_EDIT"
    :> API.Types.RiderPlatform.Management.SupportRefund.PostSupportRefundEdit

type PostSupportRefundCancel =
  DashboardUserAuth
    ('APP_BACKEND_MANAGEMENT)
    "RIDER_MANAGEMENT/SUPPORT_REFUND/POST_SUPPORT_REFUND_CANCEL"
    :> API.Types.RiderPlatform.Management.SupportRefund.PostSupportRefundCancel

type PostSupportRefundReraise =
  DashboardUserAuth
    ('APP_BACKEND_MANAGEMENT)
    "RIDER_MANAGEMENT/SUPPORT_REFUND/POST_SUPPORT_REFUND_RERAISE"
    :> API.Types.RiderPlatform.Management.SupportRefund.PostSupportRefundReraise

type PostSupportRefundProof =
  DashboardUserAuth
    ('APP_BACKEND_MANAGEMENT)
    "RIDER_MANAGEMENT/SUPPORT_REFUND/POST_SUPPORT_REFUND_PROOF"
    :> API.Types.RiderPlatform.Management.SupportRefund.PostSupportRefundProof

type GetSupportRefundList =
  DashboardUserAuth
    ('APP_BACKEND_MANAGEMENT)
    "RIDER_MANAGEMENT/SUPPORT_REFUND/GET_SUPPORT_REFUND_LIST"
    :> API.Types.RiderPlatform.Management.SupportRefund.GetSupportRefundList

type GetSupportRefundInfo =
  DashboardUserAuth
    ('APP_BACKEND_MANAGEMENT)
    "RIDER_MANAGEMENT/SUPPORT_REFUND/GET_SUPPORT_REFUND_INFO"
    :> API.Types.RiderPlatform.Management.SupportRefund.GetSupportRefundInfo

type GetSupportRefundProof =
  DashboardUserAuth
    ('APP_BACKEND_MANAGEMENT)
    "RIDER_MANAGEMENT/SUPPORT_REFUND/GET_SUPPORT_REFUND_PROOF"
    :> API.Types.RiderPlatform.Management.SupportRefund.GetSupportRefundProof

type PostSupportRefundReveal =
  DashboardUserAuth
    ('APP_BACKEND_MANAGEMENT)
    "RIDER_MANAGEMENT/SUPPORT_REFUND/POST_SUPPORT_REFUND_REVEAL"
    :> API.Types.RiderPlatform.Management.SupportRefund.PostSupportRefundReveal

type PostSupportRefundApprove =
  DashboardUserAuth
    ('APP_BACKEND_MANAGEMENT)
    "RIDER_MANAGEMENT/SUPPORT_REFUND/POST_SUPPORT_REFUND_APPROVE"
    :> API.Types.RiderPlatform.Management.SupportRefund.PostSupportRefundApprove

type PostSupportRefundReject =
  DashboardUserAuth
    ('APP_BACKEND_MANAGEMENT)
    "RIDER_MANAGEMENT/SUPPORT_REFUND/POST_SUPPORT_REFUND_REJECT"
    :> API.Types.RiderPlatform.Management.SupportRefund.PostSupportRefundReject

type PostSupportRefundHoldRelease =
  DashboardUserAuth
    ('APP_BACKEND_MANAGEMENT)
    "RIDER_MANAGEMENT/SUPPORT_REFUND/POST_SUPPORT_REFUND_HOLD_RELEASE"
    :> API.Types.RiderPlatform.Management.SupportRefund.PostSupportRefundHoldRelease

type PostSupportRefundMarkPaid =
  DashboardUserAuth
    ('APP_BACKEND_MANAGEMENT)
    "RIDER_MANAGEMENT/SUPPORT_REFUND/POST_SUPPORT_REFUND_MARK_PAID"
    :> API.Types.RiderPlatform.Management.SupportRefund.PostSupportRefundMarkPaid

type PostSupportRefundMarkFailed =
  DashboardUserAuth
    ('APP_BACKEND_MANAGEMENT)
    "RIDER_MANAGEMENT/SUPPORT_REFUND/POST_SUPPORT_REFUND_MARK_FAILED"
    :> API.Types.RiderPlatform.Management.SupportRefund.PostSupportRefundMarkFailed

handler :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> Environment.FlowServer API)
handler merchantId city = getSupportRefundRidePrefill merchantId city :<|> getSupportRefundTicketPrefill merchantId city :<|> postSupportRefundDraft merchantId city :<|> postSupportRefundSubmit merchantId city :<|> postSupportRefundEdit merchantId city :<|> postSupportRefundCancel merchantId city :<|> postSupportRefundReraise merchantId city :<|> postSupportRefundProof merchantId city :<|> getSupportRefundList merchantId city :<|> getSupportRefundInfo merchantId city :<|> getSupportRefundProof merchantId city :<|> postSupportRefundReveal merchantId city :<|> postSupportRefundApprove merchantId city :<|> postSupportRefundReject merchantId city :<|> postSupportRefundHoldRelease merchantId city :<|> postSupportRefundMarkPaid merchantId city :<|> postSupportRefundMarkFailed merchantId city

getSupportRefundRidePrefill :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Text -> Environment.FlowHandler API.Types.RiderPlatform.Management.SupportRefund.PrefillRes)))
getSupportRefundRidePrefill a4 a3 a2 a1 =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser a2 a4 a3
        Tools.ActorInfo.withDashboardUserActorInfo a2 $ Domain.Action.DashboardAuth.Management.SupportRefund.getSupportRefundRidePrefill a4 a3 a2 a1
    )

getSupportRefundTicketPrefill :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Text -> Environment.FlowHandler API.Types.RiderPlatform.Management.SupportRefund.PrefillRes)))
getSupportRefundTicketPrefill a4 a3 a2 a1 =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser a2 a4 a3
        Tools.ActorInfo.withDashboardUserActorInfo a2 $ Domain.Action.DashboardAuth.Management.SupportRefund.getSupportRefundTicketPrefill a4 a3 a2 a1
    )

postSupportRefundDraft :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (API.Types.RiderPlatform.Management.SupportRefund.SaveDraftReq -> Environment.FlowHandler API.Types.RiderPlatform.Management.SupportRefund.StatusRes)))
postSupportRefundDraft a4 a3 a2 a1 =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser a2 a4 a3
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_MANAGEMENT/SUPPORT_REFUND/POST_SUPPORT_REFUND_DRAFT" a2 (Kernel.Prelude.Just a1)
        Tools.ActorInfo.withDashboardUserActorInfo a2 $ Domain.Action.DashboardAuth.Management.SupportRefund.postSupportRefundDraft a4 a3 a2 a1
    )

postSupportRefundSubmit :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (API.Types.RiderPlatform.Management.SupportRefund.SubmitReq -> Environment.FlowHandler API.Types.RiderPlatform.Management.SupportRefund.SubmitRes)))
postSupportRefundSubmit a4 a3 a2 a1 =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser a2 a4 a3
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_MANAGEMENT/SUPPORT_REFUND/POST_SUPPORT_REFUND_SUBMIT" a2 (Kernel.Prelude.Just a1)
        Tools.ActorInfo.withDashboardUserActorInfo a2 $ Domain.Action.DashboardAuth.Management.SupportRefund.postSupportRefundSubmit a4 a3 a2 a1
    )

postSupportRefundEdit :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Text -> (API.Types.RiderPlatform.Management.SupportRefund.RefundForm -> Environment.FlowHandler API.Types.RiderPlatform.Management.SupportRefund.StatusRes))))
postSupportRefundEdit a5 a4 a3 a2 a1 =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser a3 a5 a4
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_MANAGEMENT/SUPPORT_REFUND/POST_SUPPORT_REFUND_EDIT" a3 (Kernel.Prelude.Just a1)
        Tools.ActorInfo.withDashboardUserActorInfo a3 $ Domain.Action.DashboardAuth.Management.SupportRefund.postSupportRefundEdit a5 a4 a3 a2 a1
    )

postSupportRefundCancel :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Text -> (API.Types.RiderPlatform.Management.SupportRefund.ReasonReq -> Environment.FlowHandler API.Types.RiderPlatform.Management.SupportRefund.StatusRes))))
postSupportRefundCancel a5 a4 a3 a2 a1 =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser a3 a5 a4
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_MANAGEMENT/SUPPORT_REFUND/POST_SUPPORT_REFUND_CANCEL" a3 (Kernel.Prelude.Just a1)
        Tools.ActorInfo.withDashboardUserActorInfo a3 $ Domain.Action.DashboardAuth.Management.SupportRefund.postSupportRefundCancel a5 a4 a3 a2 a1
    )

postSupportRefundReraise :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Text -> Environment.FlowHandler API.Types.RiderPlatform.Management.SupportRefund.StatusRes)))
postSupportRefundReraise a4 a3 a2 a1 =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser a2 a4 a3
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_MANAGEMENT/SUPPORT_REFUND/POST_SUPPORT_REFUND_RERAISE" a2 (Kernel.Prelude.Nothing :: Kernel.Prelude.Maybe ())
        Tools.ActorInfo.withDashboardUserActorInfo a2 $ Domain.Action.DashboardAuth.Management.SupportRefund.postSupportRefundReraise a4 a3 a2 a1
    )

postSupportRefundProof :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Text -> (API.Types.RiderPlatform.Management.SupportRefund.ProofUploadReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess))))
postSupportRefundProof a5 a4 a3 a2 a1 =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser a3 a5 a4
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_MANAGEMENT/SUPPORT_REFUND/POST_SUPPORT_REFUND_PROOF" a3 (Kernel.Prelude.Just a1)
        Tools.ActorInfo.withDashboardUserActorInfo a3 $ Domain.Action.DashboardAuth.Management.SupportRefund.postSupportRefundProof a5 a4 a3 a2 a1
    )

getSupportRefundList :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe (API.Types.RiderPlatform.Management.SupportRefund.SupportRefundListView) -> (Kernel.Prelude.Maybe (Domain.Types.SupportRefundRequest.SupportRefundStatus) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Text) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Text) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Int) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Int) -> Environment.FlowHandler API.Types.RiderPlatform.Management.SupportRefund.SupportRefundListRes))))))))
getSupportRefundList a9 a8 a7 a6 a5 a4 a3 a2 a1 =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser a7 a9 a8
        Tools.ActorInfo.withDashboardUserActorInfo a7 $ Domain.Action.DashboardAuth.Management.SupportRefund.getSupportRefundList a9 a8 a7 a6 a5 a4 a3 a2 a1
    )

getSupportRefundInfo :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Text -> Environment.FlowHandler API.Types.RiderPlatform.Management.SupportRefund.SupportRefundDetailRes)))
getSupportRefundInfo a4 a3 a2 a1 =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser a2 a4 a3
        Tools.ActorInfo.withDashboardUserActorInfo a2 $ Domain.Action.DashboardAuth.Management.SupportRefund.getSupportRefundInfo a4 a3 a2 a1
    )

getSupportRefundProof :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Text -> (Kernel.Prelude.Text -> Environment.FlowHandler API.Types.RiderPlatform.Management.SupportRefund.ProofRes))))
getSupportRefundProof a5 a4 a3 a2 a1 =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser a3 a5 a4
        Tools.ActorInfo.withDashboardUserActorInfo a3 $ Domain.Action.DashboardAuth.Management.SupportRefund.getSupportRefundProof a5 a4 a3 a2 a1
    )

postSupportRefundReveal :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Text -> Environment.FlowHandler API.Types.RiderPlatform.Management.SupportRefund.RevealRes)))
postSupportRefundReveal a4 a3 a2 a1 =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser a2 a4 a3
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_MANAGEMENT/SUPPORT_REFUND/POST_SUPPORT_REFUND_REVEAL" a2 (Kernel.Prelude.Nothing :: Kernel.Prelude.Maybe ())
        Tools.ActorInfo.withDashboardUserActorInfo a2 $ Domain.Action.DashboardAuth.Management.SupportRefund.postSupportRefundReveal a4 a3 a2 a1
    )

postSupportRefundApprove :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Text -> (API.Types.RiderPlatform.Management.SupportRefund.ApproveReq -> Environment.FlowHandler API.Types.RiderPlatform.Management.SupportRefund.StatusRes))))
postSupportRefundApprove a5 a4 a3 a2 a1 =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser a3 a5 a4
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_MANAGEMENT/SUPPORT_REFUND/POST_SUPPORT_REFUND_APPROVE" a3 (Kernel.Prelude.Just a1)
        Tools.ActorInfo.withDashboardUserActorInfo a3 $ Domain.Action.DashboardAuth.Management.SupportRefund.postSupportRefundApprove a5 a4 a3 a2 a1
    )

postSupportRefundReject :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Text -> (API.Types.RiderPlatform.Management.SupportRefund.ReasonReq -> Environment.FlowHandler API.Types.RiderPlatform.Management.SupportRefund.StatusRes))))
postSupportRefundReject a5 a4 a3 a2 a1 =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser a3 a5 a4
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_MANAGEMENT/SUPPORT_REFUND/POST_SUPPORT_REFUND_REJECT" a3 (Kernel.Prelude.Just a1)
        Tools.ActorInfo.withDashboardUserActorInfo a3 $ Domain.Action.DashboardAuth.Management.SupportRefund.postSupportRefundReject a5 a4 a3 a2 a1
    )

postSupportRefundHoldRelease :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Text -> (API.Types.RiderPlatform.Management.SupportRefund.ReasonReq -> Environment.FlowHandler API.Types.RiderPlatform.Management.SupportRefund.StatusRes))))
postSupportRefundHoldRelease a5 a4 a3 a2 a1 =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser a3 a5 a4
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_MANAGEMENT/SUPPORT_REFUND/POST_SUPPORT_REFUND_HOLD_RELEASE" a3 (Kernel.Prelude.Just a1)
        Tools.ActorInfo.withDashboardUserActorInfo a3 $ Domain.Action.DashboardAuth.Management.SupportRefund.postSupportRefundHoldRelease a5 a4 a3 a2 a1
    )

postSupportRefundMarkPaid :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Text -> (API.Types.RiderPlatform.Management.SupportRefund.MarkPaidReq -> Environment.FlowHandler API.Types.RiderPlatform.Management.SupportRefund.StatusRes))))
postSupportRefundMarkPaid a5 a4 a3 a2 a1 =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser a3 a5 a4
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_MANAGEMENT/SUPPORT_REFUND/POST_SUPPORT_REFUND_MARK_PAID" a3 (Kernel.Prelude.Just a1)
        Tools.ActorInfo.withDashboardUserActorInfo a3 $ Domain.Action.DashboardAuth.Management.SupportRefund.postSupportRefundMarkPaid a5 a4 a3 a2 a1
    )

postSupportRefundMarkFailed :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Text -> (API.Types.RiderPlatform.Management.SupportRefund.ReasonReq -> Environment.FlowHandler API.Types.RiderPlatform.Management.SupportRefund.StatusRes))))
postSupportRefundMarkFailed a5 a4 a3 a2 a1 =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser a3 a5 a4
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_MANAGEMENT/SUPPORT_REFUND/POST_SUPPORT_REFUND_MARK_FAILED" a3 (Kernel.Prelude.Just a1)
        Tools.ActorInfo.withDashboardUserActorInfo a3 $ Domain.Action.DashboardAuth.Management.SupportRefund.postSupportRefundMarkFailed a5 a4 a3 a2 a1
    )
