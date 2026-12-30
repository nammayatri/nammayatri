{-# LANGUAGE ApplicativeDo #-}
{-# OPTIONS_GHC -Wno-dodgy-exports #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Domain.Types.RefundRequest (module Domain.Types.RefundRequest, module ReExport) where

import Data.Aeson
import Domain.Types.Extra.RefundRequest as ReExport
import qualified Domain.Types.Extra.RefundRequest
import qualified Domain.Types.FareBreakup
import qualified Domain.Types.Merchant
import qualified Domain.Types.MerchantOperatingCity
import qualified Domain.Types.Person
import qualified IssueManagement.Domain.Types.MediaFile
import Kernel.Prelude
import qualified Kernel.Types.Common
import qualified Kernel.Types.Id
import qualified Kernel.Utils.Common
import Kernel.Utils.TH
import qualified Lib.Payment.Domain.Types.PaymentOrder
import qualified Lib.Payment.Domain.Types.PaymentTransaction
import qualified Lib.Payment.Domain.Types.Refunds
import qualified Tools.Beam.UtilsTH

data RefundRequest = RefundRequest
  { approvedRefundedComponents :: Kernel.Prelude.Maybe [Domain.Types.RefundRequest.RefundComponentAmount],
    code :: Domain.Types.Extra.RefundRequest.RefundRequestCode,
    currency :: Kernel.Utils.Common.Currency,
    currentDeadline :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    currentPool :: Kernel.Prelude.Maybe Domain.Types.RefundRequest.SupportRefundPool,
    deductFromDriver :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    description :: Kernel.Prelude.Text,
    evidenceS3Path :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    id :: Kernel.Types.Id.Id Domain.Types.RefundRequest.RefundRequest,
    merchantId :: Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    merchantOperatingCityId :: Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity,
    orderId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Lib.Payment.Domain.Types.PaymentOrder.PaymentOrder),
    personId :: Kernel.Types.Id.Id Domain.Types.Person.Person,
    raisedById :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    refundPurpose :: Domain.Types.RefundRequest.RefundPurpose,
    refundsAmount :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    refundsId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Lib.Payment.Domain.Types.Refunds.Refunds),
    refundsTries :: Kernel.Prelude.Int,
    requestType :: Kernel.Prelude.Maybe Domain.Types.RefundRequest.RefundRequestType,
    requestedAmount :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    requestedRefundComponents :: Kernel.Prelude.Maybe [Domain.Types.RefundRequest.RefundComponentAmount],
    responseDescription :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    stage :: Kernel.Prelude.Maybe Domain.Types.RefundRequest.RefundRequestStage,
    status :: Domain.Types.RefundRequest.RefundRequestStatus,
    subjectId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    supportDetails :: Kernel.Prelude.Maybe Domain.Types.RefundRequest.SupportRefundDetails,
    transactionAmount :: Kernel.Types.Common.HighPrecMoney,
    transactionId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Lib.Payment.Domain.Types.PaymentTransaction.PaymentTransaction),
    createdAt :: Kernel.Prelude.UTCTime,
    updatedAt :: Kernel.Prelude.UTCTime
  }
  deriving (Generic, Show, ToJSON, FromJSON, ToSchema)

data RefundComponentAmount = RefundComponentAmount {amount :: Kernel.Types.Common.HighPrecMoney, component :: Domain.Types.FareBreakup.RefundFareComponent}
  deriving (Generic, Show, ToJSON, FromJSON, ToSchema, Eq)

data RefundPurpose
  = RIDE_FARE
  | CANCELLATION_FEE
  | BOOKING_DEPOSIT
  | TICKET_FARE
  deriving (Eq, Ord, Show, Read, Generic, ToJSON, FromJSON, ToSchema)

data RefundRequestStage
  = DRAFT
  | PENDING_APPROVAL
  | HELD
  | CANCELLED
  deriving (Eq, Ord, Show, Read, Generic, ToJSON, FromJSON, ToSchema)

data RefundRequestStatus
  = OPEN
  | APPROVED
  | REJECTED
  | FAILED
  | REFUNDED
  deriving (Eq, Ord, Show, Read, Generic, ToJSON, FromJSON, ToSchema, ToParamSchema)

data RefundRequestType
  = STANDARD
  | SUPPORT
  deriving (Eq, Ord, Show, Read, Generic, ToJSON, FromJSON, ToSchema)

data SupportRefundBand
  = B1
  | B2
  | B3
  | B4
  deriving (Eq, Ord, Show, Read, Generic, ToJSON, FromJSON, ToSchema, ToParamSchema)

data SupportRefundCostBearer
  = COMPANY
  | DRIVER
  deriving (Eq, Ord, Show, Read, Generic, ToJSON, FromJSON, ToSchema, ToParamSchema)

data SupportRefundDetails = SupportRefundDetails
  { approvalSteps :: [Domain.Types.RefundRequest.SupportRefundPool],
    band :: Kernel.Prelude.Maybe Domain.Types.RefundRequest.SupportRefundBand,
    costBearer :: Kernel.Prelude.Maybe Domain.Types.RefundRequest.SupportRefundCostBearer,
    cumulativeAtSubmit :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    currentStepNo :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    customerMessage :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    heldAt :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    holdApplies :: Kernel.Prelude.Bool,
    idempotencyKey :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    issueType :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    noTicketReason :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    notes :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    paidOn :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    paidSameReasonNote :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    paidUtr :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    payoutVpa :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    proofFileIds :: [Kernel.Types.Id.Id IssueManagement.Domain.Types.MediaFile.MediaFile],
    proofRequired :: Kernel.Prelude.Bool,
    raisedByName :: Kernel.Prelude.Text,
    reraisedFromId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.RefundRequest.RefundRequest),
    source :: Kernel.Prelude.Maybe Domain.Types.RefundRequest.SupportRefundSource,
    xyneTicketId :: Kernel.Prelude.Maybe Kernel.Prelude.Text
  }
  deriving (Generic, Show, ToJSON, FromJSON, ToSchema, Eq)

data SupportRefundMode
  = RIDE_REFUND
  | TICKET_REFUND
  deriving (Eq, Ord, Show, Read, Generic, ToJSON, FromJSON, ToSchema, ToParamSchema)

data SupportRefundPool
  = TL
  | CITY_OPS
  | OPS_OR_FINANCE
  | FINANCE_MANAGER
  | OPS_MANAGER
  deriving (Eq, Ord, Show, Read, Generic, ToJSON, FromJSON, ToSchema, ToParamSchema)

data SupportRefundReason
  = TOLL
  | WAITING_CHARGE
  | NIGHT_CHARGE
  | DUPLICATE_PAYMENT
  | DRIVER_CHARGED_EXTRA
  | TECH_ISSUE
  | TICKET_ISSUE
  | OTHER
  deriving (Eq, Ord, Show, Read, Generic, ToJSON, FromJSON, ToSchema, ToParamSchema)

data SupportRefundSource
  = EMAIL
  | APP
  | SOCIAL_MEDIA
  | CALL
  | SOS
  | OTHER_SOURCE
  deriving (Eq, Ord, Show, Read, Generic, ToJSON, FromJSON, ToSchema, ToParamSchema)

$(Tools.Beam.UtilsTH.mkBeamInstancesForEnumAndList ''RefundPurpose)

$(Tools.Beam.UtilsTH.mkBeamInstancesForEnumAndList ''RefundRequestStage)

$(Tools.Beam.UtilsTH.mkBeamInstancesForEnumAndList ''RefundRequestStatus)

$(mkHttpInstancesForEnum ''RefundRequestStatus)

$(Tools.Beam.UtilsTH.mkBeamInstancesForEnumAndList ''RefundRequestType)

$(Tools.Beam.UtilsTH.mkBeamInstancesForEnumAndList ''SupportRefundBand)

$(mkHttpInstancesForEnum ''SupportRefundBand)

$(Tools.Beam.UtilsTH.mkBeamInstancesForEnumAndList ''SupportRefundCostBearer)

$(mkHttpInstancesForEnum ''SupportRefundCostBearer)

$(Tools.Beam.UtilsTH.mkBeamInstancesForEnumAndList ''SupportRefundMode)

$(mkHttpInstancesForEnum ''SupportRefundMode)

$(Tools.Beam.UtilsTH.mkBeamInstancesForEnumAndList ''SupportRefundPool)

$(mkHttpInstancesForEnum ''SupportRefundPool)

$(Tools.Beam.UtilsTH.mkBeamInstancesForEnumAndList ''SupportRefundReason)

$(mkHttpInstancesForEnum ''SupportRefundReason)

$(Tools.Beam.UtilsTH.mkBeamInstancesForEnumAndList ''SupportRefundSource)

$(mkHttpInstancesForEnum ''SupportRefundSource)
