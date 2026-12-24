{-# LANGUAGE StandaloneKindSignatures #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Types.RiderPlatform.Management.Endpoints.SupportRefund where

import qualified AWS.S3
import Data.Aeson
import Data.OpenApi (ToSchema)
import qualified Data.Singletons.TH
import qualified "this" Domain.Types.RefundRequest
import qualified "this" Domain.Types.SupportRefund
import qualified "this" Domain.Types.SupportRefundEvent
import qualified Domain.Types.TranslationKey
import EulerHS.Prelude hiding (id, state)
import qualified Kernel.Prelude
import qualified Kernel.Types.APISuccess
import Kernel.Types.Common
import qualified Kernel.Types.Common
import qualified Kernel.Types.HideSecrets
import Kernel.Utils.TH
import Servant

data ApproveReq = ApproveReq {holdOverride :: Kernel.Prelude.Maybe Kernel.Prelude.Bool, holdOverrideReason :: Kernel.Prelude.Maybe Kernel.Prelude.Text, seenUpdatedAt :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets ApproveReq where
  hideSecrets = Kernel.Prelude.identity

data MarkPaidReq = MarkPaidReq {utr :: Kernel.Prelude.Maybe Kernel.Prelude.Text, paidOn :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets MarkPaidReq where
  hideSecrets = Kernel.Prelude.identity

data PrefillRes = PrefillRes
  { mode :: Domain.Types.RefundRequest.SupportRefundMode,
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
  { mode :: Domain.Types.RefundRequest.SupportRefundMode,
    subjectId :: Kernel.Prelude.Text,
    reason :: Domain.Types.RefundRequest.SupportRefundReason,
    source :: Kernel.Prelude.Maybe Domain.Types.RefundRequest.SupportRefundSource,
    issueType :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    amount :: Kernel.Types.Common.HighPrecMoney,
    costBearer :: Kernel.Prelude.Maybe Domain.Types.RefundRequest.SupportRefundCostBearer,
    xyneTicketId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    noTicketReason :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    notes :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    customerMessage :: Kernel.Prelude.Maybe Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets RefundForm where
  hideSecrets = Kernel.Prelude.identity

data RevealRes = RevealRes {customerPhone :: Kernel.Prelude.Maybe Kernel.Prelude.Text, driverPhone :: Kernel.Prelude.Maybe Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data SaveDraftReq = SaveDraftReq {draftId :: Kernel.Prelude.Maybe Kernel.Prelude.Text, form :: RefundForm}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets SaveDraftReq where
  hideSecrets = Kernel.Prelude.identity

data StatusRes = StatusRes {requestId :: Kernel.Prelude.Text, status :: Domain.Types.SupportRefund.SupportRefundStatus}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data SubmitReq = SubmitReq {draftId :: Kernel.Prelude.Maybe Kernel.Prelude.Text, form :: RefundForm, idempotencyKey :: Kernel.Prelude.Text, paidSameReasonNote :: Kernel.Prelude.Maybe Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets SubmitReq where
  hideSecrets = Kernel.Prelude.identity

data SubmitRes = SubmitRes
  { requestId :: Kernel.Prelude.Text,
    status :: Domain.Types.SupportRefund.SupportRefundStatus,
    band :: Domain.Types.RefundRequest.SupportRefundBand,
    bandRange :: SupportRefundBandRange,
    cumulativeAmount :: Kernel.Types.Common.HighPrecMoney,
    currency :: Kernel.Types.Common.Currency,
    steps :: [Domain.Types.RefundRequest.SupportRefundPool],
    stepTimerHours :: Kernel.Prelude.Int,
    holdApplies :: Kernel.Prelude.Bool
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data SupportRefundBandRange = SupportRefundBandRange {band :: Domain.Types.RefundRequest.SupportRefundBand, minAmount :: Kernel.Types.Common.HighPrecMoney, maxAmount :: Kernel.Types.Common.HighPrecMoney}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data SupportRefundCheck
  = OVER_CAP
  | NEEDS_OPS_MANAGER
  | DUPLICATE_OPEN
  | CUSTOMER_REQUEST_OPEN
  | TICKET_AMOUNT_EXCEEDED
  | RIDE_FARE_EXCEEDED
  | NOT_WHOLE_RUPEES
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
    source :: Kernel.Prelude.Maybe Domain.Types.RefundRequest.SupportRefundSource,
    issueType :: Kernel.Prelude.Maybe Domain.Types.TranslationKey.TranslatedText,
    subjectInfo :: SupportRefundSubjectInfo,
    rideId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    frfsBookingId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    customerId :: Kernel.Prelude.Text,
    cumulativeAtSubmit :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    bandRange :: Kernel.Prelude.Maybe SupportRefundBandRange,
    proofRequired :: Kernel.Prelude.Bool,
    holdApplies :: Kernel.Prelude.Bool,
    holdOverrideReason :: Kernel.Prelude.Maybe Domain.Types.TranslationKey.TranslatedText,
    holdReleaseReason :: Kernel.Prelude.Maybe Domain.Types.TranslationKey.TranslatedText,
    noTicketReason :: Kernel.Prelude.Maybe Domain.Types.TranslationKey.TranslatedText,
    notes :: Kernel.Prelude.Maybe Domain.Types.TranslationKey.TranslatedText,
    customerMessage :: Kernel.Prelude.Maybe Domain.Types.TranslationKey.TranslatedText,
    paidSameReasonNote :: Kernel.Prelude.Maybe Domain.Types.TranslationKey.TranslatedText,
    paidUtr :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    paidOn :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    paidByName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    failureReason :: Kernel.Prelude.Maybe Domain.Types.TranslationKey.TranslatedText,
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
    stepNo :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    pool :: Kernel.Prelude.Maybe Domain.Types.RefundRequest.SupportRefundPool,
    band :: Kernel.Prelude.Maybe Domain.Types.RefundRequest.SupportRefundBand,
    cumulativeAmount :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    holdOn :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    utr :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    linkedRequestId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    reason :: Kernel.Prelude.Maybe Domain.Types.TranslationKey.TranslatedText,
    createdAt :: Kernel.Prelude.UTCTime
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data SupportRefundItem = SupportRefundItem
  { id :: Kernel.Prelude.Text,
    mode :: Domain.Types.RefundRequest.SupportRefundMode,
    subjectId :: Kernel.Prelude.Text,
    reason :: Domain.Types.RefundRequest.SupportRefundReason,
    amount :: Kernel.Types.Common.HighPrecMoney,
    currency :: Kernel.Types.Common.Currency,
    status :: Domain.Types.SupportRefund.SupportRefundStatus,
    band :: Kernel.Prelude.Maybe Domain.Types.RefundRequest.SupportRefundBand,
    approvers :: [Domain.Types.RefundRequest.SupportRefundPool],
    costBearer :: Kernel.Prelude.Maybe Domain.Types.RefundRequest.SupportRefundCostBearer,
    raisedByName :: Kernel.Prelude.Text,
    xyneTicketId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    activePool :: Kernel.Prelude.Maybe Domain.Types.RefundRequest.SupportRefundPool,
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
    pool :: Domain.Types.RefundRequest.SupportRefundPool,
    status :: SupportRefundStepStatus,
    deadline :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    decidedByName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    decidedAt :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    decisionReason :: Kernel.Prelude.Maybe Domain.Types.TranslationKey.TranslatedText
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data SupportRefundStepStatus
  = WAITING
  | PENDING
  | APPROVED
  | REJECTED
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

type GetSupportRefundRidePrefill = "ride" :> Capture "rideId" Kernel.Prelude.Text :> "prefill" :> Get '[JSON] PrefillRes

type GetSupportRefundTicketPrefill = "ticket" :> Capture "bookingId" Kernel.Prelude.Text :> "prefill" :> Get '[JSON] PrefillRes

type PostSupportRefundDraft = "draft" :> ReqBody '[JSON] SaveDraftReq :> Post '[JSON] StatusRes

type PostSupportRefundSubmit = "submit" :> ReqBody '[JSON] SubmitReq :> Post '[JSON] SubmitRes

type PostSupportRefundEdit = Capture "requestId" Kernel.Prelude.Text :> "edit" :> ReqBody '[JSON] RefundForm :> Post '[JSON] StatusRes

type PostSupportRefundCancel = Capture "requestId" Kernel.Prelude.Text :> "cancel" :> ReqBody '[JSON] ReasonReq :> Post '[JSON] StatusRes

type PostSupportRefundReraise = Capture "requestId" Kernel.Prelude.Text :> "reraise" :> Post '[JSON] StatusRes

type PostSupportRefundProof = Capture "requestId" Kernel.Prelude.Text :> "proof" :> ReqBody '[JSON] ProofUploadReq :> Post '[JSON] Kernel.Types.APISuccess.APISuccess

type GetSupportRefundList =
  "list" :> QueryParam "listView" SupportRefundListView :> QueryParam "status" Domain.Types.SupportRefund.SupportRefundStatus
    :> QueryParam
         "subjectId"
         Kernel.Prelude.Text
    :> QueryParam "customerId" Kernel.Prelude.Text
    :> QueryParam
         "limit"
         Kernel.Prelude.Int
    :> QueryParam
         "offset"
         Kernel.Prelude.Int
    :> Get
         '[JSON]
         SupportRefundListRes

type GetSupportRefundInfo = Capture "requestId" Kernel.Prelude.Text :> "info" :> Get '[JSON] SupportRefundDetailRes

type GetSupportRefundProof = Capture "requestId" Kernel.Prelude.Text :> "proof" :> Capture "proofId" Kernel.Prelude.Text :> Get '[JSON] ProofRes

type PostSupportRefundReveal = Capture "requestId" Kernel.Prelude.Text :> "reveal" :> Post '[JSON] RevealRes

type PostSupportRefundApprove = Capture "requestId" Kernel.Prelude.Text :> "approve" :> ReqBody '[JSON] ApproveReq :> Post '[JSON] StatusRes

type PostSupportRefundReject = Capture "requestId" Kernel.Prelude.Text :> "reject" :> ReqBody '[JSON] ReasonReq :> Post '[JSON] StatusRes

type PostSupportRefundHoldRelease = Capture "requestId" Kernel.Prelude.Text :> "hold" :> "release" :> ReqBody '[JSON] ReasonReq :> Post '[JSON] StatusRes

type PostSupportRefundMarkPaid = Capture "requestId" Kernel.Prelude.Text :> "markPaid" :> ReqBody '[JSON] MarkPaidReq :> Post '[JSON] StatusRes

type PostSupportRefundMarkFailed = Capture "requestId" Kernel.Prelude.Text :> "markFailed" :> ReqBody '[JSON] ReasonReq :> Post '[JSON] StatusRes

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

$(mkHttpInstancesForEnum ''SupportRefundListView)

$(Data.Singletons.TH.genSingletons [''SupportRefundUserActionType])
