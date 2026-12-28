{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Beckn.ACL.OnCancel
  ( buildOnCancelReq,
  )
where

import qualified Beckn.ACL.Common as ACLCommon
import qualified BecknV2.OnDemand.FareBreakup.Core as FB
import qualified BecknV2.OnDemand.Settlement as Settlement
import qualified BecknV2.OnDemand.Tags as Tag
import qualified BecknV2.OnDemand.Types as Spec
import qualified BecknV2.OnDemand.Utils.Common as Utils
import qualified BecknV2.OnDemand.Utils.Context as ContextV2
import qualified BecknV2.Utils as BecknV2Utils
import Data.Maybe (listToMaybe)
import qualified Domain.Action.Beckn.OnCancel as DOnCancel
import EulerHS.Prelude hiding (state)
import qualified Kernel.Types.Beckn.Context as Context
import Kernel.Types.Id
import Kernel.Utils.Common
import Tools.Error (GenericError (InvalidRequest))

buildOnCancelReq ::
  ( HasFlowEnv m r '["_version" ::: Text],
    EsqDBFlow m r
  ) =>
  Spec.OnCancelReq ->
  m (Maybe DOnCancel.OnCancelReq)
buildOnCancelReq req = do
  ContextV2.validateContext Context.ON_CANCEL $ req.onCancelReqContext
  _transactionId <- Utils.getTransactionId req.onCancelReqContext
  handleErrorV2 req $ \message -> do
    bookingCancelledEvent message.confirmReqMessageOrder

handleErrorV2 ::
  (MonadFlow m) =>
  Spec.OnCancelReq ->
  (Spec.ConfirmReqMessage -> m DOnCancel.OnCancelReq) ->
  m (Maybe DOnCancel.OnCancelReq)
handleErrorV2 req action = do
  onUpdMsg <- req.onCancelReqMessage & fromMaybeM (InvalidRequest "message not present in on_update request.")
  case req.onCancelReqError of
    Nothing -> Just <$> action onUpdMsg
    Just err -> do
      logTagError "on_update req" $ "on_update error: " <> show err
      pure Nothing

bookingCancelledEvent :: (MonadFlow m) => Spec.Order -> m DOnCancel.OnCancelReq
bookingCancelledEvent order = do
  bppBookingId <- order.orderId & fromMaybeM (InvalidRequest "order_id is not present in BookingCancelled Event.")
  let cancellationSource = order.orderCancellation >>= (.cancellationCancelledBy)
  let mbCancellationFee = order.orderCancellationTerms >>= listToMaybe >>= (.cancellationTermCancellationFee) >>= (.feeAmount)
  let cancellationFeeCurrency :: Maybe Currency = mbCancellationFee >>= (.priceCurrency) >>= readMaybe @Currency
  let cancellationReasonCode = order.orderCancellation >>= (.cancellationReason) >>= (.reasonDescriptor) >>= (.descriptorCode)
  let currency = fromMaybe INR cancellationFeeCurrency
      mbBreakupPairs =
        order.orderQuote >>= (.quotationBreakup) <&> \breakups ->
          mapMaybe (\b -> (,) <$> b.quotationBreakupInnerTitle <*> (b.quotationBreakupInnerPrice >>= (.priceValue) >>= highPrecMoneyFromText)) breakups
      parsedCancellation = (.cancellationFee) . FB.componentLines . map (uncurry FB.BreakupLine) <$> mbBreakupPairs
      mbCancellationBase = (parsedCancellation <&> fst >>= \v -> if v > 0 then Just v else Nothing) <|> (mbCancellationFee >>= (.priceValue) >>= highPrecMoneyFromText)
      mbCancellationTax = parsedCancellation <&> snd >>= \v -> if v > 0 then Just v else Nothing
      -- cancellationFee = base (tax-exclusive) from breakup; cancellationFeeTax = tax from breakup.
      -- BAP sums base + tax where the total is needed (Stripe charge, ride table) — no GST negation.
      effectiveFee = mbCancellationBase <&> \amount -> PriceAPIEntity amount currency
      effectiveTax = mbCancellationTax <&> \taxAmount -> PriceAPIEntity taxAmount currency
      fareBreakups = maybe [] (mapMaybe ACLCommon.mkDFareBreakup) (order.orderQuote >>= (.quotationBreakup))
      -- Cancellation-consequence handoff from the BPP consequence matrix (absent on old BPPs)
      mbCollectionMode = BecknV2Utils.getTag Tag.CANCELLATION_COLLECTION_MODE order.orderTags >>= readMaybe . toString
      mbCustomerNotificationKey = BecknV2Utils.getTag Tag.CUSTOMER_CANCELLATION_NOTIFICATION_KEY order.orderTags
      mbCancellationFaultParty = BecknV2Utils.getTag Tag.CANCELLATION_FAULT_PARTY order.orderTags
      orderSettlement = Settlement.settlementFromTags order.orderTags
      paymentSettlement = Settlement.settlementFromTags (order.orderPayments >>= listToMaybe >>= (.paymentTags))
      cancellationSettlement =
        Settlement.SettlementTags
          (orderSettlement.commission <|> paymentSettlement.commission)
          (orderSettlement.commissionTaxBreakup <|> paymentSettlement.commissionTaxBreakup)
          (orderSettlement.paymentCharge <|> paymentSettlement.paymentCharge)
          (orderSettlement.paymentChargeTaxBreakup <|> paymentSettlement.paymentChargeTaxBreakup)
          (orderSettlement.paymentChargeDetails <|> paymentSettlement.paymentChargeDetails)
  return $
    DOnCancel.BookingCancelledReq
      { bppBookingId = Id bppBookingId,
        cancellationSource = cancellationSource,
        cancellationFee = effectiveFee,
        cancellationFeeTax = effectiveTax,
        cancellationFeeTotal = (\amount -> PriceAPIEntity amount currency) <$> (mbCancellationFee >>= (.priceValue) >>= highPrecMoneyFromText),
        cancellationReasonCode = cancellationReasonCode,
        fareBreakups = fareBreakups,
        collectionMode = mbCollectionMode,
        customerCancellationNotificationKey = mbCustomerNotificationKey,
        cancellationFaultParty = mbCancellationFaultParty,
        cancellationSettlement
      }
