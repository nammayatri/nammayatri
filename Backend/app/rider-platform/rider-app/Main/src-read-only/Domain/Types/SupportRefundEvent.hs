{-# LANGUAGE ApplicativeDo #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Domain.Types.SupportRefundEvent where

import Data.Aeson
import qualified Domain.Types.Merchant
import qualified Domain.Types.MerchantOperatingCity
import qualified Domain.Types.SupportRefundRequest
import Kernel.Prelude
import qualified Kernel.Types.Id
import Kernel.Utils.TH
import qualified Tools.Beam.UtilsTH

data SupportRefundEvent = SupportRefundEvent
  { actorId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    actorName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    deadline :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    decisionReason :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    details :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    escalatedFromPool :: Kernel.Prelude.Maybe Domain.Types.SupportRefundRequest.SupportRefundPool,
    eventType :: Domain.Types.SupportRefundEvent.SupportRefundEventType,
    id :: Kernel.Types.Id.Id Domain.Types.SupportRefundEvent.SupportRefundEvent,
    merchantId :: Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    merchantOperatingCityId :: Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity,
    pool :: Kernel.Prelude.Maybe Domain.Types.SupportRefundRequest.SupportRefundPool,
    requestId :: Kernel.Types.Id.Id Domain.Types.SupportRefundRequest.SupportRefundRequest,
    stepNo :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    createdAt :: Kernel.Prelude.UTCTime,
    updatedAt :: Kernel.Prelude.UTCTime
  }
  deriving (Generic)

data SupportRefundEventType
  = DRAFT_SAVED
  | SUBMITTED
  | EDITED
  | CANCELLED
  | STEP_APPROVED
  | REJECTED
  | ESCALATED
  | HELD
  | HOLD_OVERRIDDEN
  | HOLD_RELEASED
  | PAYOUT_PENDING
  | PAID
  | PAYOUT_FAILED
  | RERAISED
  | PII_REVEALED
  deriving (Eq, Ord, Show, Read, Generic, ToJSON, FromJSON, ToSchema, ToParamSchema)

$(Tools.Beam.UtilsTH.mkBeamInstancesForEnumAndList (''SupportRefundEventType))

$(mkHttpInstancesForEnum (''SupportRefundEventType))
