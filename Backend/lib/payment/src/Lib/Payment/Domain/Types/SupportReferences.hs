module Lib.Payment.Domain.Types.SupportReferences where

import qualified Data.Text as T
import Kernel.Prelude
import Kernel.Types.Id
import qualified Lib.Payment.Domain.Types.PaymentOrder as DOrder
import qualified Lib.Payment.Domain.Types.PayoutOrder as DPayoutOrder
import qualified Lib.Payment.Domain.Types.Refunds as DRefunds

data SupportReferences = SupportReferences
  { referenceId :: Maybe Text,
    gatewayReferenceId :: Maybe Text,
    bankReferenceId :: Maybe Text
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

paymentSupportReferences :: ShortId DOrder.PaymentOrder -> Text -> Maybe Text -> SupportReferences
paymentSupportReferences orderShortId gatewayOrderId txnBankReferenceId =
  SupportReferences
    { referenceId = Just $ getShortId orderShortId,
      gatewayReferenceId = Just gatewayOrderId,
      bankReferenceId = txnBankReferenceId
    }

refundSupportReferences :: DRefunds.Refunds -> SupportReferences
refundSupportReferences refunds =
  SupportReferences
    { referenceId = Just $ getShortId refunds.shortId,
      gatewayReferenceId = refunds.idAssignedByServiceProvider,
      bankReferenceId = refunds.arn
    }

payoutSupportReferences :: DPayoutOrder.PayoutOrder -> SupportReferences
payoutSupportReferences payoutOrder =
  SupportReferences
    { referenceId = Just $ maybe payoutOrder.orderId getShortId payoutOrder.shortId,
      gatewayReferenceId = payoutOrder.idAssignedByServiceProvider,
      bankReferenceId = mfilter (not . T.null) payoutOrder.settlementRef
    }
