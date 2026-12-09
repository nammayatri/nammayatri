{-# LANGUAGE ApplicativeDo #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Domain.Types.SupportRefundRequest where

import Data.Aeson
import qualified Domain.Types.Merchant
import qualified Domain.Types.MerchantOperatingCity
import qualified Domain.Types.Person
import qualified IssueManagement.Domain.Types.MediaFile
import Kernel.External.Encryption
import Kernel.Prelude
import qualified Kernel.Types.Common
import qualified Kernel.Types.Id
import qualified Kernel.Utils.Common
import Kernel.Utils.TH
import qualified Lib.Finance.Domain.Types.LedgerEntry
import qualified Tools.Beam.UtilsTH

data SupportRefundRequestE e = SupportRefundRequest
  { amount :: Kernel.Types.Common.HighPrecMoney,
    band :: Kernel.Prelude.Maybe Domain.Types.SupportRefundRequest.SupportRefundBand,
    costBearer :: Kernel.Prelude.Maybe Domain.Types.SupportRefundRequest.SupportRefundCostBearer,
    cumulativeAtSubmit :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    currency :: Kernel.Utils.Common.Currency,
    currentDeadline :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    currentPool :: Kernel.Prelude.Maybe Domain.Types.SupportRefundRequest.SupportRefundPool,
    currentStepNo :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    customerId :: Kernel.Types.Id.Id Domain.Types.Person.Person,
    customerMessage :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    heldAt :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    holdApplies :: Kernel.Prelude.Bool,
    id :: Kernel.Types.Id.Id Domain.Types.SupportRefundRequest.SupportRefundRequest,
    idempotencyKey :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    issueType :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    merchantId :: Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    merchantOperatingCityId :: Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity,
    mode :: Domain.Types.SupportRefundRequest.SupportRefundMode,
    noTicketReason :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    notes :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    paidOn :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    paidSameReasonNote :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    paidUtr :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    payableEntryId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Lib.Finance.Domain.Types.LedgerEntry.LedgerEntry),
    payeeEmail :: Kernel.Prelude.Maybe (Kernel.External.Encryption.EncryptedHashedField e Kernel.Prelude.Text),
    payeeVpa :: Kernel.Prelude.Maybe (Kernel.External.Encryption.EncryptedHashedField e Kernel.Prelude.Text),
    policyVersion :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    proofFileIds :: [Kernel.Types.Id.Id IssueManagement.Domain.Types.MediaFile.MediaFile],
    proofRequired :: Kernel.Prelude.Bool,
    raisedById :: Kernel.Prelude.Text,
    raisedByName :: Kernel.Prelude.Text,
    reason :: Domain.Types.SupportRefundRequest.SupportRefundReason,
    reraisedFromId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.SupportRefundRequest.SupportRefundRequest),
    source :: Kernel.Prelude.Maybe Domain.Types.SupportRefundRequest.SupportRefundSource,
    status :: Domain.Types.SupportRefundRequest.SupportRefundStatus,
    subjectId :: Kernel.Prelude.Text,
    xyneTicketId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    createdAt :: Kernel.Prelude.UTCTime,
    updatedAt :: Kernel.Prelude.UTCTime
  }
  deriving (Generic)

type SupportRefundRequest = SupportRefundRequestE ('AsEncrypted)

type DecryptedSupportRefundRequest = SupportRefundRequestE ('AsUnencrypted)

instance EncryptedItem SupportRefundRequest where
  type Unencrypted SupportRefundRequest = (DecryptedSupportRefundRequest, HashSalt)
  encryptItem (entity, salt) = do
    payeeEmail_ <- encryptItem $ (,salt) <$> payeeEmail entity
    payeeVpa_ <- encryptItem $ (,salt) <$> payeeVpa entity
    pure
      SupportRefundRequest
        { amount = amount entity,
          band = band entity,
          costBearer = costBearer entity,
          cumulativeAtSubmit = cumulativeAtSubmit entity,
          currency = currency entity,
          currentDeadline = currentDeadline entity,
          currentPool = currentPool entity,
          currentStepNo = currentStepNo entity,
          customerId = customerId entity,
          customerMessage = customerMessage entity,
          heldAt = heldAt entity,
          holdApplies = holdApplies entity,
          id = id entity,
          idempotencyKey = idempotencyKey entity,
          issueType = issueType entity,
          merchantId = merchantId entity,
          merchantOperatingCityId = merchantOperatingCityId entity,
          mode = mode entity,
          noTicketReason = noTicketReason entity,
          notes = notes entity,
          paidOn = paidOn entity,
          paidSameReasonNote = paidSameReasonNote entity,
          paidUtr = paidUtr entity,
          payableEntryId = payableEntryId entity,
          payeeEmail = payeeEmail_,
          payeeVpa = payeeVpa_,
          policyVersion = policyVersion entity,
          proofFileIds = proofFileIds entity,
          proofRequired = proofRequired entity,
          raisedById = raisedById entity,
          raisedByName = raisedByName entity,
          reason = reason entity,
          reraisedFromId = reraisedFromId entity,
          source = source entity,
          status = status entity,
          subjectId = subjectId entity,
          xyneTicketId = xyneTicketId entity,
          createdAt = createdAt entity,
          updatedAt = updatedAt entity
        }
  decryptItem entity = do
    payeeEmail_ <- fmap fst <$> decryptItem (payeeEmail entity)
    payeeVpa_ <- fmap fst <$> decryptItem (payeeVpa entity)
    pure
      ( SupportRefundRequest
          { amount = amount entity,
            band = band entity,
            costBearer = costBearer entity,
            cumulativeAtSubmit = cumulativeAtSubmit entity,
            currency = currency entity,
            currentDeadline = currentDeadline entity,
            currentPool = currentPool entity,
            currentStepNo = currentStepNo entity,
            customerId = customerId entity,
            customerMessage = customerMessage entity,
            heldAt = heldAt entity,
            holdApplies = holdApplies entity,
            id = id entity,
            idempotencyKey = idempotencyKey entity,
            issueType = issueType entity,
            merchantId = merchantId entity,
            merchantOperatingCityId = merchantOperatingCityId entity,
            mode = mode entity,
            noTicketReason = noTicketReason entity,
            notes = notes entity,
            paidOn = paidOn entity,
            paidSameReasonNote = paidSameReasonNote entity,
            paidUtr = paidUtr entity,
            payableEntryId = payableEntryId entity,
            payeeEmail = payeeEmail_,
            payeeVpa = payeeVpa_,
            policyVersion = policyVersion entity,
            proofFileIds = proofFileIds entity,
            proofRequired = proofRequired entity,
            raisedById = raisedById entity,
            raisedByName = raisedByName entity,
            reason = reason entity,
            reraisedFromId = reraisedFromId entity,
            source = source entity,
            status = status entity,
            subjectId = subjectId entity,
            xyneTicketId = xyneTicketId entity,
            createdAt = createdAt entity,
            updatedAt = updatedAt entity
          },
        ""
      )

instance EncryptedItem' SupportRefundRequest where
  type UnencryptedItem SupportRefundRequest = DecryptedSupportRefundRequest
  toUnencrypted a salt = (a, salt)
  fromUnencrypted = fst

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

data SupportRefundStatus
  = DRAFT
  | PENDING_APPROVAL
  | HELD
  | PAYOUT_PENDING
  | PAID
  | PAYOUT_FAILED
  | REJECTED
  | CANCELLED
  deriving (Eq, Ord, Show, Read, Generic, ToJSON, FromJSON, ToSchema, ToParamSchema)

$(Tools.Beam.UtilsTH.mkBeamInstancesForEnumAndList (''SupportRefundBand))

$(mkHttpInstancesForEnum (''SupportRefundBand))

$(Tools.Beam.UtilsTH.mkBeamInstancesForEnumAndList (''SupportRefundCostBearer))

$(mkHttpInstancesForEnum (''SupportRefundCostBearer))

$(Tools.Beam.UtilsTH.mkBeamInstancesForEnumAndList (''SupportRefundMode))

$(mkHttpInstancesForEnum (''SupportRefundMode))

$(Tools.Beam.UtilsTH.mkBeamInstancesForEnumAndList (''SupportRefundPool))

$(mkHttpInstancesForEnum (''SupportRefundPool))

$(Tools.Beam.UtilsTH.mkBeamInstancesForEnumAndList (''SupportRefundReason))

$(mkHttpInstancesForEnum (''SupportRefundReason))

$(Tools.Beam.UtilsTH.mkBeamInstancesForEnumAndList (''SupportRefundSource))

$(mkHttpInstancesForEnum (''SupportRefundSource))

$(Tools.Beam.UtilsTH.mkBeamInstancesForEnumAndList (''SupportRefundStatus))

$(mkHttpInstancesForEnum (''SupportRefundStatus))
