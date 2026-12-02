{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}
{-# OPTIONS_GHC -Wwarn=ambiguous-fields #-}

module Lib.Payment.Domain.Types.PaymentTransaction where

import qualified Kernel.External.Payment.Interface as Payment
import qualified Kernel.External.Payment.Interface.Types as KPayment
import Kernel.Prelude
import Kernel.Types.Common
import Kernel.Types.Id
import Lib.Payment.Domain.Types.Common
import Lib.Payment.Domain.Types.PaymentOrder as DOrder

data PaymentTransaction = PaymentTransaction
  { id :: Id PaymentTransaction,
    txnUUID :: Maybe Text,
    txnId :: Maybe Text,
    paymentMethodType :: Maybe Text,
    paymentMethod :: Maybe Text,
    paymentMethodId :: Maybe KPayment.PaymentMethodId,
    respMessage :: Maybe Text,
    respCode :: Maybe Text,
    gatewayReferenceId :: Maybe Text,
    orderId :: Id PaymentOrder,
    merchantId :: Id Merchant,
    amount :: HighPrecMoney,
    applicationFeeAmount :: HighPrecMoney,
    retryCount :: Int,
    currency :: Currency,
    dateCreated :: Maybe UTCTime,
    statusId :: Int,
    status :: Payment.TransactionStatus,
    juspayResponse :: Maybe Text, -- webhook resp dump
    mandateStatus :: Maybe Payment.MandateStatus,
    mandateStartDate :: Maybe UTCTime,
    mandateEndDate :: Maybe UTCTime,
    mandateId :: Maybe Text,
    bankErrorMessage :: Maybe Text,
    bankErrorCode :: Maybe Text,
    mandateFrequency :: Maybe Payment.MandateFrequency,
    mandateMaxAmount :: Maybe HighPrecMoney,
    splitSettlementResponse :: Maybe KPayment.SplitSettlementResponse,
    customerName :: Maybe Text,
    gatewayName :: Maybe Text,
    cardType :: Maybe Text,
    cardBrand :: Maybe Text,
    cardIsin :: Maybe Text,
    cardLastFourDigits :: Maybe Text,
    cardIssuer :: Maybe Text,
    surchargeAmount :: Maybe HighPrecMoney,
    taxAmount :: Maybe HighPrecMoney,
    netAmount :: Maybe HighPrecMoney,
    epgTxnId :: Maybe Text,
    rrn :: Maybe Text, -- support bankReferenceId: card network or bank reference of the payment, quoted to the bank
    authorizationDateTime :: Maybe UTCTime,
    captureDateTime :: Maybe UTCTime,
    createdAt :: UTCTime,
    updatedAt :: UTCTime,
    merchantOperatingCityId :: Maybe (Id MerchantOperatingCity)
  }
  deriving (Generic)
