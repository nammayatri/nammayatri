{-# LANGUAGE ApplicativeDo #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Lib.Finance.Domain.Types.StateTransition where

import Data.Aeson
import Kernel.Prelude
import qualified Kernel.Types.Id
import qualified Lib.Finance.Core.Types
import qualified Tools.Beam.UtilsTH

data StateTransition = StateTransition
  { actorId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    actorType :: Lib.Finance.Core.Types.ActorType,
    createdAt :: Kernel.Prelude.UTCTime,
    entityId :: Kernel.Prelude.Text,
    entityType :: Lib.Finance.Domain.Types.StateTransition.PaymentEntityType,
    event :: Lib.Finance.Domain.Types.StateTransition.PaymentEvent,
    eventData :: Kernel.Prelude.Maybe Data.Aeson.Value,
    fromState :: Lib.Finance.Domain.Types.StateTransition.PaymentState,
    id :: Kernel.Types.Id.Id Lib.Finance.Domain.Types.StateTransition.StateTransition,
    merchantId :: Kernel.Prelude.Text,
    merchantOperatingCityId :: Kernel.Prelude.Text,
    toState :: Lib.Finance.Domain.Types.StateTransition.PaymentState,
    updatedAt :: Kernel.Prelude.UTCTime
  }
  deriving (Generic)

data PaymentEntityType
  = PaymentTransaction
  | PayoutRequest
  | Refunds
  | PayoutOrder
  deriving (Eq, Ord, Show, Read, Generic, ToJSON, FromJSON, ToSchema)

data PaymentEvent
  = INITIATE
  | AUTHORIZE
  | CAPTURE
  | SETTLE
  | FAIL
  | REFUND
  | CANCEL
  | CREDIT
  | RETRY
  | SETTLE_AT_BANK
  | REVERSE
  deriving (Eq, Ord, Show, Read, Generic, ToJSON, FromJSON, ToSchema, ToParamSchema)

data PaymentState
  = PENDING
  | AUTHORIZED
  | CAPTURED
  | SETTLED
  | FAILED
  | REFUNDED
  | CANCELLED
  | INITIATED
  | PROCESSING
  | CREDITED
  | AUTO_PAY_FAILED
  | RETRYING
  | CASH_PAID
  | CASH_PENDING
  | SETTLED_AT_BANK
  | REVERSED
  deriving (Eq, Ord, Show, Read, Generic, ToJSON, FromJSON, ToSchema, ToParamSchema)

$(Tools.Beam.UtilsTH.mkBeamInstancesForEnumAndList ''PaymentEntityType)

$(Tools.Beam.UtilsTH.mkBeamInstancesForEnumAndList ''PaymentEvent)

$(Tools.Beam.UtilsTH.mkBeamInstancesForEnumAndList ''PaymentState)
