{-# LANGUAGE TemplateHaskell #-}

-- | A support refund: a refund_request of type SUPPORT, as the support refund code sees it. The rest of the
-- refund code never handles one, and this one never handles any other refund.
module Domain.Types.SupportRefund
  ( SupportRefund (..),
    SupportRefundStatus (..),
    SupportRefundMode (..),
    SupportRefundReason (..),
    SupportRefundCostBearer (..),
    SupportRefundSource (..),
    SupportRefundBand (..),
    SupportRefundPool (..),
    fromRefundRequest,
    toRefundRequest,
    rowStatus,
    modeOf,
  )
where

import Data.Aeson (eitherDecode, encode)
import qualified Domain.Types.Extra.RefundRequest as DRR
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Person as DP
import Domain.Types.RefundRequest (SupportRefundBand (..), SupportRefundCostBearer (..), SupportRefundDetails (..), SupportRefundMode (..), SupportRefundPool (..), SupportRefundReason (..), SupportRefundSource (..))
import qualified Domain.Types.RefundRequest as DRR
import Kernel.Prelude
import Kernel.Types.Common (Currency, HighPrecMoney)
import Kernel.Types.Id
import Kernel.Utils.TH (mkHttpInstancesForEnum)

-- | The row's status and stage in one. Open (one per subject and reason): PENDING_APPROVAL, HELD,
--   PAYOUT_PENDING (approved, not yet recorded as paid).
data SupportRefundStatus = DRAFT | PENDING_APPROVAL | HELD | PAYOUT_PENDING | PAID | PAYOUT_FAILED | REJECTED | CANCELLED
  deriving (Eq, Ord, Show, Read, Generic, Enum, Bounded, ToJSON, FromJSON, ToSchema, ToParamSchema)

$(mkHttpInstancesForEnum ''SupportRefundStatus)

data SupportRefund = SupportRefund
  { id :: Id DRR.RefundRequest,
    -- | The ride id or ticket booking id: the unit the band and the one-open-request rule are counted on.
    subjectId :: Text,
    purpose :: DRR.RefundPurpose,
    customerId :: Id DP.Person,
    reason :: SupportRefundReason,
    amount :: HighPrecMoney,
    -- | What the customer paid for the ride or ticket.
    amountCollected :: HighPrecMoney,
    currency :: Currency,
    status :: SupportRefundStatus,
    raisedById :: Text,
    -- | The approvers waited for, and until when; empty when no approval is pending.
    currentPool :: Maybe SupportRefundPool,
    currentDeadline :: Maybe UTCTime,
    details :: SupportRefundDetails,
    merchantId :: Id DM.Merchant,
    merchantOperatingCityId :: Id DMOC.MerchantOperatingCity,
    createdAt :: UTCTime,
    updatedAt :: UTCTime
  }
  deriving (Generic, Show, Eq)

modeOf :: SupportRefund -> SupportRefundMode
modeOf req = if req.purpose == DRR.TICKET_FARE then TICKET_REFUND else RIDE_REFUND

rowStatus :: SupportRefundStatus -> (DRR.RefundRequestStatus, Maybe DRR.RefundRequestStage)
rowStatus = \case
  DRAFT -> (DRR.OPEN, Just DRR.DRAFT)
  PENDING_APPROVAL -> (DRR.OPEN, Just DRR.PENDING_APPROVAL)
  HELD -> (DRR.OPEN, Just DRR.HELD)
  PAYOUT_PENDING -> (DRR.APPROVED, Nothing)
  PAID -> (DRR.REFUNDED, Nothing)
  PAYOUT_FAILED -> (DRR.FAILED, Nothing)
  REJECTED -> (DRR.REJECTED, Nothing)
  CANCELLED -> (DRR.REJECTED, Just DRR.CANCELLED)

-- | Nothing for a refund of any other type.
fromRefundRequest :: DRR.RefundRequest -> Maybe SupportRefund
fromRefundRequest DRR.RefundRequest {..} = do
  guard $ requestType == Just DRR.SUPPORT
  subject <- subjectId
  raiser <- raisedById
  details <- supportDetails
  amount <- requestedAmount
  reason <- readMaybe (toString code.getRefundRequestCode)
  supportStatus <- find ((== (status, stage)) . rowStatus) [minBound .. maxBound]
  pure
    SupportRefund
      { subjectId = subject,
        raisedById = raiser,
        purpose = refundPurpose,
        customerId = personId,
        amountCollected = transactionAmount,
        status = supportStatus,
        ..
      }

toRefundRequest :: SupportRefund -> DRR.RefundRequest
toRefundRequest SupportRefund {..} =
  DRR.RefundRequest
    { requestType = Just DRR.SUPPORT,
      orderId = Nothing,
      transactionId = Nothing,
      transactionAmount = amountCollected,
      refundPurpose = purpose,
      personId = customerId,
      requestedAmount = Just amount,
      requestedRefundComponents = Nothing,
      approvedRefundedComponents = Nothing,
      status = rowState,
      stage,
      code = DRR.RefundRequestCode (show reason),
      description = "Support refund",
      responseDescription = Nothing,
      refundsId = Nothing,
      refundsAmount = if rowState `elem` [DRR.APPROVED, DRR.REFUNDED] then Just amount else Nothing,
      refundsTries = 0,
      deductFromDriver = Nothing,
      evidenceS3Path = Nothing,
      subjectId = Just subjectId,
      raisedById = Just raisedById,
      supportDetails = Just details,
      ..
    }
  where
    (rowState, stage) = rowStatus status
