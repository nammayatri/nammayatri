-- | Every support refund endpoint has a custom handler (it needs the dashboard user), in
-- "Domain.Action.DashboardAuth.Management.SupportRefund". The generator still expects a domain
-- handler per endpoint here; nothing routes to these.
module Domain.Action.Dashboard.SupportRefund
  ( getSupportRefundRidePrefill,
    getSupportRefundTicketPrefill,
    postSupportRefundDraft,
    postSupportRefundSubmit,
    postSupportRefundEdit,
    postSupportRefundCancel,
    postSupportRefundReraise,
    postSupportRefundProof,
    getSupportRefundList,
    getSupportRefundInfo,
    getSupportRefundProof,
    postSupportRefundReveal,
    postSupportRefundApprove,
    postSupportRefundReject,
    postSupportRefundHoldRelease,
    postSupportRefundMarkPaid,
    postSupportRefundMarkFailed,
  )
where

import qualified API.Types.RiderPlatform.Management.SupportRefund
import qualified Domain.Types.Merchant
import qualified Domain.Types.SupportRefundRequest
import qualified Environment
import EulerHS.Prelude hiding (id)
import qualified Kernel.Prelude
import qualified Kernel.Types.APISuccess
import qualified Kernel.Types.Beckn.Context
import Kernel.Types.Error (GenericError (InternalError))
import qualified Kernel.Types.Id
import Kernel.Utils.Common (throwError)

notCalled :: Environment.Flow a
notCalled = throwError $ InternalError "Support refunds are served by Domain.Action.DashboardAuth.Management.SupportRefund"

getSupportRefundRidePrefill :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (Kernel.Prelude.Text -> Environment.Flow API.Types.RiderPlatform.Management.SupportRefund.PrefillRes))
getSupportRefundRidePrefill _ _ _ = notCalled

getSupportRefundTicketPrefill :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (Kernel.Prelude.Text -> Environment.Flow API.Types.RiderPlatform.Management.SupportRefund.PrefillRes))
getSupportRefundTicketPrefill _ _ _ = notCalled

postSupportRefundDraft :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (API.Types.RiderPlatform.Management.SupportRefund.SaveDraftReq -> Environment.Flow API.Types.RiderPlatform.Management.SupportRefund.StatusRes))
postSupportRefundDraft _ _ _ = notCalled

postSupportRefundSubmit :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (API.Types.RiderPlatform.Management.SupportRefund.SubmitReq -> Environment.Flow API.Types.RiderPlatform.Management.SupportRefund.SubmitRes))
postSupportRefundSubmit _ _ _ = notCalled

postSupportRefundEdit :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (Kernel.Prelude.Text -> (API.Types.RiderPlatform.Management.SupportRefund.RefundForm -> Environment.Flow API.Types.RiderPlatform.Management.SupportRefund.StatusRes)))
postSupportRefundEdit _ _ _ _ = notCalled

postSupportRefundCancel :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (Kernel.Prelude.Text -> (API.Types.RiderPlatform.Management.SupportRefund.ReasonReq -> Environment.Flow API.Types.RiderPlatform.Management.SupportRefund.StatusRes)))
postSupportRefundCancel _ _ _ _ = notCalled

postSupportRefundReraise :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (Kernel.Prelude.Text -> Environment.Flow API.Types.RiderPlatform.Management.SupportRefund.StatusRes))
postSupportRefundReraise _ _ _ = notCalled

postSupportRefundProof :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (Kernel.Prelude.Text -> (API.Types.RiderPlatform.Management.SupportRefund.ProofUploadReq -> Environment.Flow Kernel.Types.APISuccess.APISuccess)))
postSupportRefundProof _ _ _ _ = notCalled

getSupportRefundList :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (Kernel.Prelude.Maybe (API.Types.RiderPlatform.Management.SupportRefund.SupportRefundListView) -> (Kernel.Prelude.Maybe (Domain.Types.SupportRefundRequest.SupportRefundStatus) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Text) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Text) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Int) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Int) -> Environment.Flow API.Types.RiderPlatform.Management.SupportRefund.SupportRefundListRes)))))))
getSupportRefundList _ _ _ _ _ _ _ _ = notCalled

getSupportRefundInfo :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (Kernel.Prelude.Text -> Environment.Flow API.Types.RiderPlatform.Management.SupportRefund.SupportRefundDetailRes))
getSupportRefundInfo _ _ _ = notCalled

getSupportRefundProof :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (Kernel.Prelude.Text -> (Kernel.Prelude.Text -> Environment.Flow API.Types.RiderPlatform.Management.SupportRefund.ProofRes)))
getSupportRefundProof _ _ _ _ = notCalled

postSupportRefundReveal :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (Kernel.Prelude.Text -> Environment.Flow API.Types.RiderPlatform.Management.SupportRefund.RevealRes))
postSupportRefundReveal _ _ _ = notCalled

postSupportRefundApprove :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (Kernel.Prelude.Text -> (API.Types.RiderPlatform.Management.SupportRefund.ApproveReq -> Environment.Flow API.Types.RiderPlatform.Management.SupportRefund.StatusRes)))
postSupportRefundApprove _ _ _ _ = notCalled

postSupportRefundReject :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (Kernel.Prelude.Text -> (API.Types.RiderPlatform.Management.SupportRefund.ReasonReq -> Environment.Flow API.Types.RiderPlatform.Management.SupportRefund.StatusRes)))
postSupportRefundReject _ _ _ _ = notCalled

postSupportRefundHoldRelease :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (Kernel.Prelude.Text -> (API.Types.RiderPlatform.Management.SupportRefund.ReasonReq -> Environment.Flow API.Types.RiderPlatform.Management.SupportRefund.StatusRes)))
postSupportRefundHoldRelease _ _ _ _ = notCalled

postSupportRefundMarkPaid :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (Kernel.Prelude.Text -> (API.Types.RiderPlatform.Management.SupportRefund.MarkPaidReq -> Environment.Flow API.Types.RiderPlatform.Management.SupportRefund.StatusRes)))
postSupportRefundMarkPaid _ _ _ _ = notCalled

postSupportRefundMarkFailed :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (Kernel.Prelude.Text -> (API.Types.RiderPlatform.Management.SupportRefund.ReasonReq -> Environment.Flow API.Types.RiderPlatform.Management.SupportRefund.StatusRes)))
postSupportRefundMarkFailed _ _ _ _ = notCalled
