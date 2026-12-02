{-# LANGUAGE ApplicativeDo #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Lib.Payment.Domain.Types.PayoutOrder where

import qualified Kernel.Beam.Lib.UtilsTH
import Kernel.External.Encryption
import qualified Kernel.External.Payout.Interface.Types
import qualified Kernel.External.Payout.Juspay.Types.Payout
import Kernel.Prelude
import qualified Kernel.Types.Common
import qualified Kernel.Types.Id
import qualified Lib.Payment.Domain.Types.Common
import qualified Lib.Payment.Domain.Types.PayoutBatch
import qualified Tools.Beam.UtilsTH

data PayoutOrderE e = PayoutOrder
  { accountDetailsType :: Kernel.Prelude.Maybe Kernel.External.Payout.Juspay.Types.Payout.AccountDetailsType,
    amount :: Kernel.Types.Common.Price,
    batchId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Lib.Payment.Domain.Types.PayoutBatch.PayoutBatch),
    city :: Kernel.Prelude.Text,
    createdAt :: Kernel.Prelude.UTCTime,
    customerEmail :: Kernel.External.Encryption.EncryptedHashedField e Kernel.Prelude.Text,
    customerId :: Kernel.Prelude.Text,
    entityIds :: Kernel.Prelude.Maybe [Kernel.Prelude.Text],
    entityName :: Kernel.Prelude.Maybe Lib.Payment.Domain.Types.Common.EntityName,
    id :: Kernel.Types.Id.Id Lib.Payment.Domain.Types.PayoutOrder.PayoutOrder,
    idAssignedByServiceProvider :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    lastStatusCheckedAt :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    ledgerTransferAmount :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    merchantId :: Kernel.Prelude.Text,
    merchantOperatingCityId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    merchantTopUpAmount :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    mobileNo :: Kernel.External.Encryption.EncryptedHashedField e Kernel.Prelude.Text,
    orderId :: Kernel.Prelude.Text,
    pgBaseFee :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    pgGst :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    responseCode :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    responseMessage :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    retriedOrderId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    settlementRef :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    settlementRefType :: Kernel.Prelude.Maybe Kernel.External.Payout.Interface.Types.SettlementRefType,
    shortId :: Kernel.Prelude.Maybe (Kernel.Types.Id.ShortId Lib.Payment.Domain.Types.PayoutOrder.PayoutOrder),
    status :: Kernel.External.Payout.Juspay.Types.Payout.PayoutOrderStatus,
    transferAmount :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    transferId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    transferStatus :: Kernel.Prelude.Maybe Kernel.External.Payout.Interface.Types.TransferStatus,
    updatedAt :: Kernel.Prelude.UTCTime,
    vpa :: Kernel.Prelude.Maybe Kernel.Prelude.Text
  }
  deriving (Generic)

type PayoutOrder = PayoutOrderE 'AsEncrypted

type DecryptedPayoutOrder = PayoutOrderE 'AsUnencrypted

instance EncryptedItem PayoutOrder where
  type Unencrypted PayoutOrder = (DecryptedPayoutOrder, HashSalt)
  encryptItem (entity, salt) = do
    customerEmail_ <- encryptItem (customerEmail entity, salt)
    mobileNo_ <- encryptItem (mobileNo entity, salt)
    pure
      PayoutOrder
        { accountDetailsType = accountDetailsType entity,
          amount = amount entity,
          batchId = batchId entity,
          city = city entity,
          createdAt = createdAt entity,
          customerEmail = customerEmail_,
          customerId = customerId entity,
          entityIds = entityIds entity,
          entityName = entityName entity,
          id = id entity,
          idAssignedByServiceProvider = idAssignedByServiceProvider entity,
          lastStatusCheckedAt = lastStatusCheckedAt entity,
          ledgerTransferAmount = ledgerTransferAmount entity,
          merchantId = merchantId entity,
          merchantOperatingCityId = merchantOperatingCityId entity,
          merchantTopUpAmount = merchantTopUpAmount entity,
          mobileNo = mobileNo_,
          orderId = orderId entity,
          pgBaseFee = pgBaseFee entity,
          pgGst = pgGst entity,
          responseCode = responseCode entity,
          responseMessage = responseMessage entity,
          retriedOrderId = retriedOrderId entity,
          settlementRef = settlementRef entity,
          settlementRefType = settlementRefType entity,
          shortId = shortId entity,
          status = status entity,
          transferAmount = transferAmount entity,
          transferId = transferId entity,
          transferStatus = transferStatus entity,
          updatedAt = updatedAt entity,
          vpa = vpa entity
        }
  decryptItem entity = do
    customerEmail_ <- fst <$> decryptItem (customerEmail entity)
    mobileNo_ <- fst <$> decryptItem (mobileNo entity)
    pure
      ( PayoutOrder
          { accountDetailsType = accountDetailsType entity,
            amount = amount entity,
            batchId = batchId entity,
            city = city entity,
            createdAt = createdAt entity,
            customerEmail = customerEmail_,
            customerId = customerId entity,
            entityIds = entityIds entity,
            entityName = entityName entity,
            id = id entity,
            idAssignedByServiceProvider = idAssignedByServiceProvider entity,
            lastStatusCheckedAt = lastStatusCheckedAt entity,
            ledgerTransferAmount = ledgerTransferAmount entity,
            merchantId = merchantId entity,
            merchantOperatingCityId = merchantOperatingCityId entity,
            merchantTopUpAmount = merchantTopUpAmount entity,
            mobileNo = mobileNo_,
            orderId = orderId entity,
            pgBaseFee = pgBaseFee entity,
            pgGst = pgGst entity,
            responseCode = responseCode entity,
            responseMessage = responseMessage entity,
            retriedOrderId = retriedOrderId entity,
            settlementRef = settlementRef entity,
            settlementRefType = settlementRefType entity,
            shortId = shortId entity,
            status = status entity,
            transferAmount = transferAmount entity,
            transferId = transferId entity,
            transferStatus = transferStatus entity,
            updatedAt = updatedAt entity,
            vpa = vpa entity
          },
        ""
      )

instance EncryptedItem' PayoutOrder where
  type UnencryptedItem PayoutOrder = DecryptedPayoutOrder
  toUnencrypted a salt = (a, salt)
  fromUnencrypted = fst
