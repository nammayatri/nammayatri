{-# LANGUAGE StandaloneKindSignatures #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Types.RiderPlatform.Management.Endpoints.SupportRefund where

import qualified AWS.S3
import Data.Aeson
import Data.OpenApi (ToSchema)
import qualified Data.Singletons.TH
import qualified "this" Domain.Types.SupportRefundEvent
import qualified "this" Domain.Types.SupportRefundRequest
import EulerHS.Prelude hiding (id, state)
import qualified EulerHS.Types
import qualified Kernel.Prelude
import qualified Kernel.Types.APISuccess
import Kernel.Types.Common
import qualified Kernel.Types.Common
import qualified Kernel.Types.HideSecrets
import Kernel.Utils.TH
import Servant
import Servant.Client

data ApproveReq = ApproveReq {holdOverride :: Kernel.Prelude.Maybe Kernel.Prelude.Bool, holdOverrideReason :: Kernel.Prelude.Maybe Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets ApproveReq where
  hideSecrets = Kernel.Prelude.identity

data MarkPaidReq = MarkPaidReq {utr :: Kernel.Prelude.Text, paidOn :: Kernel.Prelude.UTCTime, amount :: Kernel.Types.Common.HighPrecMoney}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets MarkPaidReq where
  hideSecrets = Kernel.Prelude.identity

data PrefillRes = PrefillRes
  { mode :: Domain.Types.SupportRefundRequest.SupportRefundMode,
    subjectId :: Kernel.Prelude.Text,
    rideId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    bookingId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    customerId :: Kernel.Prelude.Text,
    customerPhoneMasked :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    estimatedFare :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    actualFare :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    amountCollected :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    currency :: Kernel.Types.Common.Currency,
    alreadyRefunded :: Kernel.Types.Common.HighPrecMoney,
    openRequests :: [SupportRefundItem]
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ProofRes = ProofRes {fileType :: Kernel.Prelude.Text, content :: Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ProofUploadReq = ProofUploadReq {content :: Kernel.Prelude.Text, fileType :: AWS.S3.FileType, reqContentType :: Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ProofUploadTReq = ProofUploadTReq {fileType :: AWS.S3.FileType, reqContentType :: Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ReasonReq = ReasonReq {reason :: Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets ReasonReq where
  hideSecrets = Kernel.Prelude.identity

data RefundForm = RefundForm
  { mode :: Domain.Types.SupportRefundRequest.SupportRefundMode,
    subjectId :: Kernel.Prelude.Text,
    reason :: Domain.Types.SupportRefundRequest.SupportRefundReason,
    source :: Kernel.Prelude.Maybe Domain.Types.SupportRefundRequest.SupportRefundSource,
    issueType :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    amount :: Kernel.Types.Common.HighPrecMoney,
    payeeVpa :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    payeeEmail :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    costBearer :: Kernel.Prelude.Maybe Domain.Types.SupportRefundRequest.SupportRefundCostBearer,
    xyneTicketId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    noTicketReason :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    notes :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    customerMessage :: Kernel.Prelude.Maybe Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data RevealRes = RevealRes
  { payeeVpa :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    payeeEmail :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    customerPhone :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    driverPhone :: Kernel.Prelude.Maybe Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data SaveDraftReq = SaveDraftReq {draftId :: Kernel.Prelude.Maybe Kernel.Prelude.Text, form :: RefundForm}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data StatusRes = StatusRes {requestId :: Kernel.Prelude.Text, status :: Domain.Types.SupportRefundRequest.SupportRefundStatus}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data SubmitReq = SubmitReq {draftId :: Kernel.Prelude.Maybe Kernel.Prelude.Text, form :: RefundForm, idempotencyKey :: Kernel.Prelude.Text, paidSameReasonNote :: Kernel.Prelude.Maybe Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data SubmitRes = SubmitRes
  { requestId :: Kernel.Prelude.Text,
    status :: Domain.Types.SupportRefundRequest.SupportRefundStatus,
    band :: Domain.Types.SupportRefundRequest.SupportRefundBand,
    bandRange :: SupportRefundBandRange,
    cumulativeAmount :: Kernel.Types.Common.HighPrecMoney,
    currency :: Kernel.Types.Common.Currency,
    steps :: [Domain.Types.SupportRefundRequest.SupportRefundPool],
    stepTimerHours :: Kernel.Prelude.Int,
    holdApplies :: Kernel.Prelude.Bool
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data SupportRefundBandRange = SupportRefundBandRange {band :: Domain.Types.SupportRefundRequest.SupportRefundBand, minAmount :: Kernel.Types.Common.HighPrecMoney, maxAmount :: Kernel.Types.Common.HighPrecMoney}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data SupportRefundCheck
  = OVER_CAP
  | NEEDS_OPS_MANAGER
  | DUPLICATE_OPEN
  | TICKET_AMOUNT_EXCEEDED
  | NOT_WHOLE_RUPEES
  | INVALID_VPA
  | BLOCKED_EMAIL
  | VPA_REQUIRED
  | TICKET_OR_REASON_REQUIRED
  | PROOF_REQUIRED
  | PAID_SAME_REASON_NOTE_REQUIRED
  | REASON_NOT_ALLOWED_FOR_MODE
  | SOURCE_REQUIRED
  | ISSUE_TYPE_REQUIRED
  | COST_BEARER_REQUIRED
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data SupportRefundDetailRes = SupportRefundDetailRes
  { request :: SupportRefundItem,
    source :: Kernel.Prelude.Maybe Domain.Types.SupportRefundRequest.SupportRefundSource,
    issueType :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    subjectInfo :: SupportRefundSubjectInfo,
    rideId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    frfsBookingId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    customerId :: Kernel.Prelude.Text,
    payeeVpaMasked :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    payeeEmailMasked :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    cumulativeAtSubmit :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    bandRange :: Kernel.Prelude.Maybe SupportRefundBandRange,
    policyVersion :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    proofRequired :: Kernel.Prelude.Bool,
    holdApplies :: Kernel.Prelude.Bool,
    holdOverrideReason :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    holdReleaseReason :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    noTicketReason :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    notes :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    customerMessage :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    paidSameReasonNote :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    paidUtr :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    paidOn :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    paidByName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    failureReason :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    reraisedFromId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    steps :: [SupportRefundStepItem],
    events :: [SupportRefundEventItem],
    proofs :: [SupportRefundProofItem],
    subjectHistory :: [SupportRefundItem],
    canApprove :: Kernel.Prelude.Bool,
    canReleaseHold :: Kernel.Prelude.Bool,
    canRecordPayout :: Kernel.Prelude.Bool,
    canEdit :: Kernel.Prelude.Bool
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data SupportRefundEventItem = SupportRefundEventItem
  { eventType :: Domain.Types.SupportRefundEvent.SupportRefundEventType,
    actorName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    details :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    createdAt :: Kernel.Prelude.UTCTime
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data SupportRefundItem = SupportRefundItem
  { id :: Kernel.Prelude.Text,
    mode :: Domain.Types.SupportRefundRequest.SupportRefundMode,
    subjectId :: Kernel.Prelude.Text,
    reason :: Domain.Types.SupportRefundRequest.SupportRefundReason,
    amount :: Kernel.Types.Common.HighPrecMoney,
    currency :: Kernel.Types.Common.Currency,
    status :: Domain.Types.SupportRefundRequest.SupportRefundStatus,
    band :: Kernel.Prelude.Maybe Domain.Types.SupportRefundRequest.SupportRefundBand,
    approvers :: [Domain.Types.SupportRefundRequest.SupportRefundPool],
    costBearer :: Kernel.Prelude.Maybe Domain.Types.SupportRefundRequest.SupportRefundCostBearer,
    raisedByName :: Kernel.Prelude.Text,
    xyneTicketId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    activePool :: Kernel.Prelude.Maybe Domain.Types.SupportRefundRequest.SupportRefundPool,
    activeDeadline :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    heldPastMax :: Kernel.Prelude.Bool,
    createdAt :: Kernel.Prelude.UTCTime,
    updatedAt :: Kernel.Prelude.UTCTime
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data SupportRefundListRes = SupportRefundListRes {items :: [SupportRefundItem]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data SupportRefundListView
  = PENDING_FOR_ME
  | ALL
  | HELD
  | TO_PAY
  | FAILED
  | MINE
  deriving stock (Eq, Show, Generic, Read)
  deriving anyclass (ToJSON, FromJSON, ToSchema, Kernel.Prelude.ToParamSchema)

data SupportRefundProofItem = SupportRefundProofItem {id :: Kernel.Prelude.Text, fileType :: Kernel.Prelude.Text, createdAt :: Kernel.Prelude.UTCTime}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data SupportRefundStepItem = SupportRefundStepItem
  { stepNo :: Kernel.Prelude.Int,
    pool :: Domain.Types.SupportRefundRequest.SupportRefundPool,
    status :: SupportRefundStepStatus,
    deadline :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    escalatedFromPool :: Kernel.Prelude.Maybe Domain.Types.SupportRefundRequest.SupportRefundPool,
    decidedByName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    decidedAt :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    decisionReason :: Kernel.Prelude.Maybe Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data SupportRefundStepStatus
  = WAITING
  | PENDING
  | APPROVED
  | REJECTED
  | ESCALATED
  | CANCELLED
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data SupportRefundSubjectInfo = SupportRefundSubjectInfo
  { rideShortId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    travelDate :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    city :: Kernel.Prelude.Text,
    vehicleVariant :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    serviceTierName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    customerName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    customerPhoneMasked :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    driverName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    driverPhoneMasked :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    estimatedFare :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    actualFare :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

type API = "supportRefund" :> (GetSupportRefundRidePrefill :<|> (GetSupportRefundTicketPrefill :<|> (PostSupportRefundDraft :<|> (PostSupportRefundSubmit :<|> (PostSupportRefundEdit :<|> (PostSupportRefundCancel :<|> (PostSupportRefundReraise :<|> (PostSupportRefundProof :<|> (GetSupportRefundList :<|> (GetSupportRefundInfo :<|> (GetSupportRefundProof :<|> (PostSupportRefundReveal :<|> (PostSupportRefundApprove :<|> (PostSupportRefundReject :<|> (PostSupportRefundHoldRelease :<|> (PostSupportRefundMarkPaid :<|> PostSupportRefundMarkFailed))))))))))))))))

type GetSupportRefundRidePrefill = "ride" :> (Capture "rideId" Kernel.Prelude.Text :> ("prefill" :> Get ('[JSON]) PrefillRes))

type GetSupportRefundTicketPrefill = "ticket" :> (Capture "bookingId" Kernel.Prelude.Text :> ("prefill" :> Get ('[JSON]) PrefillRes))

type PostSupportRefundDraft = "draft" :> (ReqBody ('[JSON]) SaveDraftReq :> Post ('[JSON]) StatusRes)

type PostSupportRefundSubmit = "submit" :> (ReqBody ('[JSON]) SubmitReq :> Post ('[JSON]) SubmitRes)

type PostSupportRefundEdit = Capture "requestId" Kernel.Prelude.Text :> ("edit" :> (ReqBody ('[JSON]) RefundForm :> Post ('[JSON]) StatusRes))

type PostSupportRefundCancel = Capture "requestId" Kernel.Prelude.Text :> ("cancel" :> (ReqBody ('[JSON]) ReasonReq :> Post ('[JSON]) StatusRes))

type PostSupportRefundReraise = Capture "requestId" Kernel.Prelude.Text :> ("reraise" :> Post ('[JSON]) StatusRes)

type PostSupportRefundProof = Capture "requestId" Kernel.Prelude.Text :> ("proof" :> (ReqBody ('[JSON]) ProofUploadReq :> Post ('[JSON]) Kernel.Types.APISuccess.APISuccess))

type GetSupportRefundList =
  "list"
    :> ( QueryParam "view" SupportRefundListView
           :> ( QueryParam "status" Domain.Types.SupportRefundRequest.SupportRefundStatus
                  :> ( QueryParam
                         "subjectId"
                         Kernel.Prelude.Text
                         :> ( QueryParam "customerId" Kernel.Prelude.Text
                                :> ( QueryParam
                                       "limit"
                                       Kernel.Prelude.Int
                                       :> ( QueryParam
                                              "offset"
                                              Kernel.Prelude.Int
                                              :> Get
                                                   ('[JSON])
                                                   SupportRefundListRes
                                          )
                                   )
                            )
                     )
              )
       )

type GetSupportRefundInfo = Capture "requestId" Kernel.Prelude.Text :> ("info" :> Get ('[JSON]) SupportRefundDetailRes)

type GetSupportRefundProof = Capture "requestId" Kernel.Prelude.Text :> ("proof" :> (Capture "proofId" Kernel.Prelude.Text :> Get ('[JSON]) ProofRes))

type PostSupportRefundReveal = Capture "requestId" Kernel.Prelude.Text :> ("reveal" :> Post ('[JSON]) RevealRes)

type PostSupportRefundApprove = Capture "requestId" Kernel.Prelude.Text :> ("approve" :> (ReqBody ('[JSON]) ApproveReq :> Post ('[JSON]) StatusRes))

type PostSupportRefundReject = Capture "requestId" Kernel.Prelude.Text :> ("reject" :> (ReqBody ('[JSON]) ReasonReq :> Post ('[JSON]) StatusRes))

type PostSupportRefundHoldRelease = Capture "requestId" Kernel.Prelude.Text :> ("hold" :> ("release" :> (ReqBody ('[JSON]) ReasonReq :> Post ('[JSON]) StatusRes)))

type PostSupportRefundMarkPaid = Capture "requestId" Kernel.Prelude.Text :> ("markPaid" :> (ReqBody ('[JSON]) MarkPaidReq :> Post ('[JSON]) StatusRes))

type PostSupportRefundMarkFailed = Capture "requestId" Kernel.Prelude.Text :> ("markFailed" :> (ReqBody ('[JSON]) ReasonReq :> Post ('[JSON]) StatusRes))

data SupportRefundAPIs = SupportRefundAPIs
  { getSupportRefundRidePrefill :: (Kernel.Prelude.Text -> EulerHS.Types.EulerClient PrefillRes),
    getSupportRefundTicketPrefill :: (Kernel.Prelude.Text -> EulerHS.Types.EulerClient PrefillRes),
    postSupportRefundDraft :: (SaveDraftReq -> EulerHS.Types.EulerClient StatusRes),
    postSupportRefundSubmit :: (SubmitReq -> EulerHS.Types.EulerClient SubmitRes),
    postSupportRefundEdit :: (Kernel.Prelude.Text -> (RefundForm -> EulerHS.Types.EulerClient StatusRes)),
    postSupportRefundCancel :: (Kernel.Prelude.Text -> (ReasonReq -> EulerHS.Types.EulerClient StatusRes)),
    postSupportRefundReraise :: (Kernel.Prelude.Text -> EulerHS.Types.EulerClient StatusRes),
    postSupportRefundProof :: (Kernel.Prelude.Text -> (ProofUploadReq -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess)),
    getSupportRefundList :: (Kernel.Prelude.Maybe (SupportRefundListView) -> (Kernel.Prelude.Maybe (Domain.Types.SupportRefundRequest.SupportRefundStatus) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Text) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Text) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Int) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Int) -> EulerHS.Types.EulerClient SupportRefundListRes)))))),
    getSupportRefundInfo :: (Kernel.Prelude.Text -> EulerHS.Types.EulerClient SupportRefundDetailRes),
    getSupportRefundProof :: (Kernel.Prelude.Text -> (Kernel.Prelude.Text -> EulerHS.Types.EulerClient ProofRes)),
    postSupportRefundReveal :: (Kernel.Prelude.Text -> EulerHS.Types.EulerClient RevealRes),
    postSupportRefundApprove :: (Kernel.Prelude.Text -> (ApproveReq -> EulerHS.Types.EulerClient StatusRes)),
    postSupportRefundReject :: (Kernel.Prelude.Text -> (ReasonReq -> EulerHS.Types.EulerClient StatusRes)),
    postSupportRefundHoldRelease :: (Kernel.Prelude.Text -> (ReasonReq -> EulerHS.Types.EulerClient StatusRes)),
    postSupportRefundMarkPaid :: (Kernel.Prelude.Text -> (MarkPaidReq -> EulerHS.Types.EulerClient StatusRes)),
    postSupportRefundMarkFailed :: (Kernel.Prelude.Text -> (ReasonReq -> EulerHS.Types.EulerClient StatusRes))
  }

mkSupportRefundAPIs :: Client EulerHS.Types.EulerClient API -> SupportRefundAPIs
mkSupportRefundAPIs supportRefundClient = (SupportRefundAPIs {..})
  where
    getSupportRefundRidePrefill :<|> getSupportRefundTicketPrefill :<|> postSupportRefundDraft :<|> postSupportRefundSubmit :<|> postSupportRefundEdit :<|> postSupportRefundCancel :<|> postSupportRefundReraise :<|> postSupportRefundProof :<|> getSupportRefundList :<|> getSupportRefundInfo :<|> getSupportRefundProof :<|> postSupportRefundReveal :<|> postSupportRefundApprove :<|> postSupportRefundReject :<|> postSupportRefundHoldRelease :<|> postSupportRefundMarkPaid :<|> postSupportRefundMarkFailed = supportRefundClient

data SupportRefundUserActionType
  = GET_SUPPORT_REFUND_RIDE_PREFILL
  | GET_SUPPORT_REFUND_TICKET_PREFILL
  | POST_SUPPORT_REFUND_DRAFT
  | POST_SUPPORT_REFUND_SUBMIT
  | POST_SUPPORT_REFUND_EDIT
  | POST_SUPPORT_REFUND_CANCEL
  | POST_SUPPORT_REFUND_RERAISE
  | POST_SUPPORT_REFUND_PROOF
  | GET_SUPPORT_REFUND_LIST
  | GET_SUPPORT_REFUND_INFO
  | GET_SUPPORT_REFUND_PROOF
  | POST_SUPPORT_REFUND_REVEAL
  | POST_SUPPORT_REFUND_APPROVE
  | POST_SUPPORT_REFUND_REJECT
  | POST_SUPPORT_REFUND_HOLD_RELEASE
  | POST_SUPPORT_REFUND_MARK_PAID
  | POST_SUPPORT_REFUND_MARK_FAILED
  deriving stock (Show, Read, Generic, Eq, Ord)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

$(mkHttpInstancesForEnum (''SupportRefundListView))

$(Data.Singletons.TH.genSingletons [(''SupportRefundUserActionType)])
