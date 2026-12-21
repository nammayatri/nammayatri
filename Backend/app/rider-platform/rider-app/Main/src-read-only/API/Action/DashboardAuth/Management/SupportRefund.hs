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
import qualified "this" Domain.Types.SupportRefund
import qualified Environment
import EulerHS.Prelude hiding (sortOn)
import qualified Kernel.Prelude
import qualified Kernel.Types.APISuccess
import qualified Kernel.Types.Beckn.Context
import qualified Kernel.Types.Id
import Kernel.Utils.Common
import Servant
import qualified Tools.ActorInfo
import Tools.Auth
import Tools.Auth.DashboardUserAuth

type API = "supportRefund" :> (GetSupportRefundRidePrefill :<|> GetSupportRefundTicketPrefill :<|> PostSupportRefundDraft :<|> PostSupportRefundSubmit :<|> PostSupportRefundEdit :<|> PostSupportRefundCancel :<|> PostSupportRefundReraise :<|> PostSupportRefundProof :<|> GetSupportRefundList :<|> GetSupportRefundInfo :<|> GetSupportRefundProof :<|> PostSupportRefundReveal :<|> PostSupportRefundApprove :<|> PostSupportRefundReject :<|> PostSupportRefundHoldRelease :<|> PostSupportRefundMarkPaid :<|> PostSupportRefundMarkFailed)

type GetSupportRefundRidePrefill =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_MANAGEMENT/SUPPORT_REFUND/GET_SUPPORT_REFUND_RIDE_PREFILL"
    :> API.Types.RiderPlatform.Management.SupportRefund.GetSupportRefundRidePrefill

type GetSupportRefundTicketPrefill =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_MANAGEMENT/SUPPORT_REFUND/GET_SUPPORT_REFUND_TICKET_PREFILL"
    :> API.Types.RiderPlatform.Management.SupportRefund.GetSupportRefundTicketPrefill

type PostSupportRefundDraft =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_MANAGEMENT/SUPPORT_REFUND/POST_SUPPORT_REFUND_DRAFT"
    :> API.Types.RiderPlatform.Management.SupportRefund.PostSupportRefundDraft

type PostSupportRefundSubmit =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_MANAGEMENT/SUPPORT_REFUND/POST_SUPPORT_REFUND_SUBMIT"
    :> API.Types.RiderPlatform.Management.SupportRefund.PostSupportRefundSubmit

type PostSupportRefundEdit =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_MANAGEMENT/SUPPORT_REFUND/POST_SUPPORT_REFUND_EDIT"
    :> API.Types.RiderPlatform.Management.SupportRefund.PostSupportRefundEdit

type PostSupportRefundCancel =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_MANAGEMENT/SUPPORT_REFUND/POST_SUPPORT_REFUND_CANCEL"
    :> API.Types.RiderPlatform.Management.SupportRefund.PostSupportRefundCancel

type PostSupportRefundReraise =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_MANAGEMENT/SUPPORT_REFUND/POST_SUPPORT_REFUND_RERAISE"
    :> API.Types.RiderPlatform.Management.SupportRefund.PostSupportRefundReraise

type PostSupportRefundProof =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_MANAGEMENT/SUPPORT_REFUND/POST_SUPPORT_REFUND_PROOF"
    :> API.Types.RiderPlatform.Management.SupportRefund.PostSupportRefundProof

type GetSupportRefundList =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_MANAGEMENT/SUPPORT_REFUND/GET_SUPPORT_REFUND_LIST"
    :> API.Types.RiderPlatform.Management.SupportRefund.GetSupportRefundList

type GetSupportRefundInfo =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_MANAGEMENT/SUPPORT_REFUND/GET_SUPPORT_REFUND_INFO"
    :> API.Types.RiderPlatform.Management.SupportRefund.GetSupportRefundInfo

type GetSupportRefundProof =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_MANAGEMENT/SUPPORT_REFUND/GET_SUPPORT_REFUND_PROOF"
    :> API.Types.RiderPlatform.Management.SupportRefund.GetSupportRefundProof

type PostSupportRefundReveal =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_MANAGEMENT/SUPPORT_REFUND/POST_SUPPORT_REFUND_REVEAL"
    :> API.Types.RiderPlatform.Management.SupportRefund.PostSupportRefundReveal

type PostSupportRefundApprove =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_MANAGEMENT/SUPPORT_REFUND/POST_SUPPORT_REFUND_APPROVE"
    :> API.Types.RiderPlatform.Management.SupportRefund.PostSupportRefundApprove

type PostSupportRefundReject =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_MANAGEMENT/SUPPORT_REFUND/POST_SUPPORT_REFUND_REJECT"
    :> API.Types.RiderPlatform.Management.SupportRefund.PostSupportRefundReject

type PostSupportRefundHoldRelease =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_MANAGEMENT/SUPPORT_REFUND/POST_SUPPORT_REFUND_HOLD_RELEASE"
    :> API.Types.RiderPlatform.Management.SupportRefund.PostSupportRefundHoldRelease

type PostSupportRefundMarkPaid =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_MANAGEMENT/SUPPORT_REFUND/POST_SUPPORT_REFUND_MARK_PAID"
    :> API.Types.RiderPlatform.Management.SupportRefund.PostSupportRefundMarkPaid

type PostSupportRefundMarkFailed =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_MANAGEMENT/SUPPORT_REFUND/POST_SUPPORT_REFUND_MARK_FAILED"
    :> API.Types.RiderPlatform.Management.SupportRefund.PostSupportRefundMarkFailed

handler :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> Environment.FlowServer API
handler merchantId city = getSupportRefundRidePrefill merchantId city :<|> getSupportRefundTicketPrefill merchantId city :<|> postSupportRefundDraft merchantId city :<|> postSupportRefundSubmit merchantId city :<|> postSupportRefundEdit merchantId city :<|> postSupportRefundCancel merchantId city :<|> postSupportRefundReraise merchantId city :<|> postSupportRefundProof merchantId city :<|> getSupportRefundList merchantId city :<|> getSupportRefundInfo merchantId city :<|> getSupportRefundProof merchantId city :<|> postSupportRefundReveal merchantId city :<|> postSupportRefundApprove merchantId city :<|> postSupportRefundReject merchantId city :<|> postSupportRefundHoldRelease merchantId city :<|> postSupportRefundMarkPaid merchantId city :<|> postSupportRefundMarkFailed merchantId city

getSupportRefundRidePrefill :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Prelude.Text -> Environment.FlowHandler API.Types.RiderPlatform.Management.SupportRefund.PrefillRes
getSupportRefundRidePrefill merchantShortId opCity dashboardUser rideId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.DashboardAuth.Management.SupportRefund.getSupportRefundRidePrefill merchantShortId opCity dashboardUser rideId
    )

getSupportRefundTicketPrefill :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Prelude.Text -> Environment.FlowHandler API.Types.RiderPlatform.Management.SupportRefund.PrefillRes
getSupportRefundTicketPrefill merchantShortId opCity dashboardUser bookingId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.DashboardAuth.Management.SupportRefund.getSupportRefundTicketPrefill merchantShortId opCity dashboardUser bookingId
    )

postSupportRefundDraft :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> API.Types.RiderPlatform.Management.SupportRefund.SaveDraftReq -> Environment.FlowHandler API.Types.RiderPlatform.Management.SupportRefund.StatusRes
postSupportRefundDraft merchantShortId opCity dashboardUser req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_MANAGEMENT/SUPPORT_REFUND/POST_SUPPORT_REFUND_DRAFT" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.DashboardAuth.Management.SupportRefund.postSupportRefundDraft merchantShortId opCity dashboardUser req
    )

postSupportRefundSubmit :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> API.Types.RiderPlatform.Management.SupportRefund.SubmitReq -> Environment.FlowHandler API.Types.RiderPlatform.Management.SupportRefund.SubmitRes
postSupportRefundSubmit merchantShortId opCity dashboardUser req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_MANAGEMENT/SUPPORT_REFUND/POST_SUPPORT_REFUND_SUBMIT" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.DashboardAuth.Management.SupportRefund.postSupportRefundSubmit merchantShortId opCity dashboardUser req
    )

postSupportRefundEdit :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Prelude.Text -> API.Types.RiderPlatform.Management.SupportRefund.RefundForm -> Environment.FlowHandler API.Types.RiderPlatform.Management.SupportRefund.StatusRes
postSupportRefundEdit merchantShortId opCity dashboardUser requestId req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_MANAGEMENT/SUPPORT_REFUND/POST_SUPPORT_REFUND_EDIT" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.DashboardAuth.Management.SupportRefund.postSupportRefundEdit merchantShortId opCity dashboardUser requestId req
    )

postSupportRefundCancel :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Prelude.Text -> API.Types.RiderPlatform.Management.SupportRefund.ReasonReq -> Environment.FlowHandler API.Types.RiderPlatform.Management.SupportRefund.StatusRes
postSupportRefundCancel merchantShortId opCity dashboardUser requestId req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_MANAGEMENT/SUPPORT_REFUND/POST_SUPPORT_REFUND_CANCEL" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.DashboardAuth.Management.SupportRefund.postSupportRefundCancel merchantShortId opCity dashboardUser requestId req
    )

postSupportRefundReraise :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Prelude.Text -> Environment.FlowHandler API.Types.RiderPlatform.Management.SupportRefund.StatusRes
postSupportRefundReraise merchantShortId opCity dashboardUser requestId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_MANAGEMENT/SUPPORT_REFUND/POST_SUPPORT_REFUND_RERAISE" dashboardUser (Kernel.Prelude.Nothing :: Kernel.Prelude.Maybe ())
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.DashboardAuth.Management.SupportRefund.postSupportRefundReraise merchantShortId opCity dashboardUser requestId
    )

postSupportRefundProof :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Prelude.Text -> API.Types.RiderPlatform.Management.SupportRefund.ProofUploadReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess
postSupportRefundProof merchantShortId opCity dashboardUser requestId req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_MANAGEMENT/SUPPORT_REFUND/POST_SUPPORT_REFUND_PROOF" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.DashboardAuth.Management.SupportRefund.postSupportRefundProof merchantShortId opCity dashboardUser requestId req
    )

getSupportRefundList :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Prelude.Maybe API.Types.RiderPlatform.Management.SupportRefund.SupportRefundListView -> Kernel.Prelude.Maybe Domain.Types.SupportRefund.SupportRefundStatus -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Kernel.Prelude.Maybe Kernel.Prelude.Int -> Kernel.Prelude.Maybe Kernel.Prelude.Int -> Environment.FlowHandler API.Types.RiderPlatform.Management.SupportRefund.SupportRefundListRes
getSupportRefundList merchantShortId opCity dashboardUser listView status subjectId customerId limit offset =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.DashboardAuth.Management.SupportRefund.getSupportRefundList merchantShortId opCity dashboardUser listView status subjectId customerId limit offset
    )

getSupportRefundInfo :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Prelude.Text -> Environment.FlowHandler API.Types.RiderPlatform.Management.SupportRefund.SupportRefundDetailRes
getSupportRefundInfo merchantShortId opCity dashboardUser requestId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.DashboardAuth.Management.SupportRefund.getSupportRefundInfo merchantShortId opCity dashboardUser requestId
    )

getSupportRefundProof :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Prelude.Text -> Kernel.Prelude.Text -> Environment.FlowHandler API.Types.RiderPlatform.Management.SupportRefund.ProofRes
getSupportRefundProof merchantShortId opCity dashboardUser requestId proofId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.DashboardAuth.Management.SupportRefund.getSupportRefundProof merchantShortId opCity dashboardUser requestId proofId
    )

postSupportRefundReveal :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Prelude.Text -> Environment.FlowHandler API.Types.RiderPlatform.Management.SupportRefund.RevealRes
postSupportRefundReveal merchantShortId opCity dashboardUser requestId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_MANAGEMENT/SUPPORT_REFUND/POST_SUPPORT_REFUND_REVEAL" dashboardUser (Kernel.Prelude.Nothing :: Kernel.Prelude.Maybe ())
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.DashboardAuth.Management.SupportRefund.postSupportRefundReveal merchantShortId opCity dashboardUser requestId
    )

postSupportRefundApprove :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Prelude.Text -> API.Types.RiderPlatform.Management.SupportRefund.ApproveReq -> Environment.FlowHandler API.Types.RiderPlatform.Management.SupportRefund.StatusRes
postSupportRefundApprove merchantShortId opCity dashboardUser requestId req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_MANAGEMENT/SUPPORT_REFUND/POST_SUPPORT_REFUND_APPROVE" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.DashboardAuth.Management.SupportRefund.postSupportRefundApprove merchantShortId opCity dashboardUser requestId req
    )

postSupportRefundReject :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Prelude.Text -> API.Types.RiderPlatform.Management.SupportRefund.ReasonReq -> Environment.FlowHandler API.Types.RiderPlatform.Management.SupportRefund.StatusRes
postSupportRefundReject merchantShortId opCity dashboardUser requestId req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_MANAGEMENT/SUPPORT_REFUND/POST_SUPPORT_REFUND_REJECT" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.DashboardAuth.Management.SupportRefund.postSupportRefundReject merchantShortId opCity dashboardUser requestId req
    )

postSupportRefundHoldRelease :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Prelude.Text -> API.Types.RiderPlatform.Management.SupportRefund.ReasonReq -> Environment.FlowHandler API.Types.RiderPlatform.Management.SupportRefund.StatusRes
postSupportRefundHoldRelease merchantShortId opCity dashboardUser requestId req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_MANAGEMENT/SUPPORT_REFUND/POST_SUPPORT_REFUND_HOLD_RELEASE" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.DashboardAuth.Management.SupportRefund.postSupportRefundHoldRelease merchantShortId opCity dashboardUser requestId req
    )

postSupportRefundMarkPaid :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Prelude.Text -> API.Types.RiderPlatform.Management.SupportRefund.MarkPaidReq -> Environment.FlowHandler API.Types.RiderPlatform.Management.SupportRefund.StatusRes
postSupportRefundMarkPaid merchantShortId opCity dashboardUser requestId req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_MANAGEMENT/SUPPORT_REFUND/POST_SUPPORT_REFUND_MARK_PAID" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.DashboardAuth.Management.SupportRefund.postSupportRefundMarkPaid merchantShortId opCity dashboardUser requestId req
    )

postSupportRefundMarkFailed :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Prelude.Text -> API.Types.RiderPlatform.Management.SupportRefund.ReasonReq -> Environment.FlowHandler API.Types.RiderPlatform.Management.SupportRefund.StatusRes
postSupportRefundMarkFailed merchantShortId opCity dashboardUser requestId req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_MANAGEMENT/SUPPORT_REFUND/POST_SUPPORT_REFUND_MARK_FAILED" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.DashboardAuth.Management.SupportRefund.postSupportRefundMarkFailed merchantShortId opCity dashboardUser requestId req
    )
