{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}
{-# LANGUAGE OverloadedLabels #-}

module Beckn.ACL.Select (buildSelectReqV2) where

import qualified Beckn.OnDemand.Utils.Common as UCommon
import qualified BecknV2.OnDemand.Enums as Enums
import qualified BecknV2.OnDemand.Settlement as PaymentCharge
import qualified BecknV2.OnDemand.Tags as Tags
import qualified BecknV2.OnDemand.Types as Spec
import qualified BecknV2.OnDemand.Utils.Common as UCommonV2
import qualified BecknV2.OnDemand.Utils.Common as Utils (computeTtlISO8601)
import BecknV2.OnDemand.Utils.Constructors
import qualified BecknV2.OnDemand.Utils.Context as ContextV2
import BecknV2.OnDemand.Utils.Payment
import qualified Data.List as L
import qualified Data.Text as T
import qualified Domain.Action.UI.Select as DSelect
import Domain.Types.BecknConfig
import qualified Domain.Types.Estimate as Fields
import qualified Domain.Types.Location as Location
import qualified Domain.Types.ParcelDetails as Fields
import qualified Domain.Types.SearchRequest as Fields
import Kernel.Prelude
import qualified Kernel.Types.Beckn.Context as Context
import Kernel.Types.Common
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getConfig)
import qualified SharedLogic.MerchantPaymentMethod as SLMPM
import qualified SharedLogic.RiderPayment.Policy as ChargePolicy
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import Storage.ConfigPilot.Config.BecknConfig (BecknConfigDimensions (..))
import qualified Storage.Queries.BecknConfig as SQBC
import Tools.Error
import qualified Tools.Fields as Fields

buildSelectReqV2 ::
  (MonadFlow m, HasFlowEnv m r '["nwAddress" ::: BaseUrl], CacheFlow m r, EsqDBFlow m r) =>
  DSelect.DSelectRes ->
  m Spec.SelectReq
buildSelectReqV2 dSelectRes = do
  endLoc <- dSelectRes.searchRequest.toLocation & fromMaybeM (InternalError "To location address not found")
  moc <- CQMOC.findByMerchantIdAndCity dSelectRes.merchant.id dSelectRes.city >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchant-Id-" <> dSelectRes.merchant.id.getId <> "-city-" <> show dSelectRes.city)
  instrumentDecidesFunding <- ChargePolicy.instrumentDecidesFunding moc.id
  bapConfig <- (listToMaybe <$> getConfig (BecknConfigDimensions {merchantOperatingCityId = moc.id.getId, merchantId = dSelectRes.merchant.id.getId, domain = Just "MOBILITY", vehicleCategory = Nothing, becknProtocol = Nothing}) (Just (SQBC.findByMerchantIdDomainandMerchantOperatingCityId (Just dSelectRes.merchant.id) "MOBILITY" (Just moc.id)))) >>= fromMaybeM (InvalidRequest $ "BecknConfig not found for merchantId " <> show dSelectRes.merchant.id.getId <> " merchantOperatingCityId " <> show moc.id.getId)
  -- stops <- dSelectRes.searchRequest.stops
  messageId <- generateGUID
  let message = buildSelectReqMessage dSelectRes endLoc dSelectRes.isValueAddNP bapConfig instrumentDecidesFunding
      transactionId = dSelectRes.searchRequest.id.getId
  bapUrl <- asks (.nwAddress) <&> #baseUrlPath %~ (<> "/" <> T.unpack dSelectRes.merchant.id.getId)
  ttl <- bapConfig.selectTTLSec & fromMaybeM (InternalError "Invalid ttl") <&> Utils.computeTtlISO8601
  context <- ContextV2.buildContextV2 Context.SELECT Context.MOBILITY messageId (Just transactionId) dSelectRes.merchant.bapId bapUrl (Just dSelectRes.providerId) (Just dSelectRes.providerUrl) dSelectRes.city dSelectRes.merchant.country (Just ttl)
  pure $ Spec.SelectReq {selectReqContext = context, selectReqMessage = message}

buildSelectReqMessage :: DSelect.DSelectRes -> Location.Location -> Bool -> BecknConfig -> Bool -> Spec.ConfirmReqMessage
buildSelectReqMessage res endLoc isValueAddNP bapConfig instrumentDecidesFunding =
  Spec.ConfirmReqMessage
    { confirmReqMessageOrder = tfOrder res endLoc isValueAddNP bapConfig instrumentDecidesFunding
    }

tfOrder :: DSelect.DSelectRes -> Location.Location -> Bool -> BecknConfig -> Bool -> Spec.Order
tfOrder res endLoc isValueAddNP bapConfig instrumentDecidesFunding =
  let orderPayments = tfPayments res bapConfig instrumentDecidesFunding
      orderQuote = tfQuote res
      startLoc = res.searchRequest.fromLocation
      orderItem = tfOrderItem res isValueAddNP
      orderFulfillment = tfFulfillment res startLoc endLoc isValueAddNP res.searchRequest.stops
   in emptyOrder
        { Spec.orderFulfillments = Just [orderFulfillment],
          Spec.orderItems = Just [orderItem],
          Spec.orderPayments = orderPayments,
          Spec.orderQuote = orderQuote,
          Spec.orderProvider = Just $ tfProvider res
        }

tfFulfillment :: DSelect.DSelectRes -> Location.Location -> Location.Location -> Bool -> [Location.Location] -> Spec.Fulfillment
tfFulfillment res startLoc endLoc isValueAddNP stops =
  let fulfillmentCustomer = if isValueAddNP then tfCustomer res.phoneNumber res.riderName else Nothing
      fulfillmentStops = UCommon.mkStops' (Just startLoc) stops (Just endLoc)
   in emptyFulfillment
        { Spec.fulfillmentId = Just res.estimate.bppEstimateId.getId,
          Spec.fulfillmentType = UCommonV2.tripCategoryToFulfillmentType <$> res.tripCategory,
          Spec.fulfillmentStops = fulfillmentStops,
          Spec.fulfillmentVehicle = Just $ tfVehicle res,
          Spec.fulfillmentCustomer = fulfillmentCustomer
        }

tfCustomer :: Maybe T.Text -> Maybe T.Text -> Maybe Spec.Customer
tfCustomer mbPhoneNumber mbRiderName = do
  let customerContact = Just $ Spec.Contact {contactPhone = mbPhoneNumber}
      -- Customer name for the one-shot assignment flow: the BPP stores it on
      -- SearchRequest.riderName so the driver app can show it at accept time.
      customerPerson =
        mbRiderName <&> \riderName ->
          Spec.Person
            { personCreds = Nothing,
              personGender = Nothing,
              personId = Nothing,
              personImage = Nothing,
              personName = Just riderName,
              personTags = Nothing
            }
      returnData = Spec.Customer {customerContact = customerContact, customerPerson = customerPerson}
      allNothing = UCommonV2.allNothing returnData
  if allNothing
    then Nothing
    else Just returnData

tfVehicle :: DSelect.DSelectRes -> Spec.Vehicle
tfVehicle res =
  let (category, variant) = UCommon.castVehicleVariant res.variant
   in emptyVehicle
        { Spec.vehicleVariant = Just variant,
          Spec.vehicleCategory = Just category
        }

tfOrderItem :: DSelect.DSelectRes -> Bool -> Spec.Item
tfOrderItem res isValueAddNP =
  let itemTags =
        if isValueAddNP
          then Just $ mkItemTags res
          else Nothing
   in emptyItem
        { Spec.itemId = Just res.estimate.itemId,
          Spec.itemTags = itemTags,
          Spec.itemPrice = Just $ tfPrice res
        }

mkItemTags :: DSelect.DSelectRes -> [Spec.TagGroup]
mkItemTags res =
  let baseTags =
        Tags.buildTagGroups $
          [ Tags.IS_AUTO_ASSIGN_ENABLED Tags.~= show res.autoAssignEnabled,
            Tags.IS_FORWARD_BATCH_ENABLED Tags.~= show res.isAdvancedBookingEnabled,
            Tags.DEVICE_ID_FLAG Tags.~=? (show <$> res.isMultipleOrNoDeviceIdExist),
            Tags.TO_UPDATE_DEVICE_ID Tags.~= show res.toUpdateDeviceIdInfo,
            Tags.CUSTOMER_DISABILITY_DISABLE Tags.~=? ((T.pack . show) <$> res.disabilityDisable),
            Tags.CUSTOMER_RATING Tags.~=? ((T.pack . show) <$> res.customerRating),
            Tags.CUSTOMER_TOTAL_RATINGS Tags.~= show res.customerTotalRatings,
            Tags.CUSTOMER_GENDER Tags.~= show res.customerGender,
            Tags.PREFER_SAFETY_PLUS Tags.~= show res.preferSafetyPlus,
            Tags.DRIVER_PREFERENCE Tags.~=? (T.intercalate "&" <$> res.driverPreference),
            Tags.IS_PET_RIDE Tags.~=? ((T.pack . show) <$> res.isPetRide),
            Tags.BILLING_CATEGORY Tags.~= show res.billingCategory,
            Tags.EMAIL_DOMAIN Tags.~=? res.emailDomain,
            Tags.CUSTOMER_TIP Tags.~=? (highPrecMoneyToText . (.amount) <$> res.customerExtraFeeWithCurrency),
            Tags.NEGATIVE_FARE_ADJUSTMENT Tags.~=? ((\charges -> show charges.getMoney) <$> res.negativeFareAdjustment),
            Tags.OTHER_SELECT_ESTIMATES Tags.~=| (not (null res.remainingEstimateBppIds), show (getId <$> res.remainingEstimateBppIds)),
            Tags.NUMBER_OF_PASSENGERS Tags.~=? (show <$> res.numberOfPassengers),
            Tags.NUMBER_OF_CHECKIN_BAGS Tags.~=? (show <$> res.numberOfCheckInBags),
            Tags.NUMBER_OF_CABIN_BAGS Tags.~=? (show <$> res.numberOfCabinBags)
          ]
            <> PaymentCharge.paymentChargeDetailsTagList res.paymentChargeDetails
            <> PaymentCharge.estimateOfferDiscountTagList res.estimateOfferDiscounts
      deliveryTags = mkSelectResDetailsTagGroup res
   in fromMaybe [] baseTags <> deliveryTags

mkSelectResDetailsTagGroup :: DSelect.DSelectRes -> [Spec.TagGroup]
mkSelectResDetailsTagGroup res =
  maybe
    []
    ( \case
        (DSelect.DSelectResDelivery details) ->
          fromMaybe [] $
            Tags.buildTagGroups
              [ Tags.PARCEL_TYPE Tags.~= show details.parcelType,
                Tags.PARCEL_QUANTITY Tags.~=? (show <$> details.quantity)
              ]
    )
    res.selectResDetails

tfPrice :: DSelect.DSelectRes -> Spec.Price
tfPrice res =
  emptyPrice
    { Spec.priceCurrency = Just $ show res.estimate.estimatedFare.currency,
      Spec.priceValue = Just $ show res.estimate.estimatedFare.amount
    }

-- | Build a quote with CUSTOMER_SELECTED_FARE and BUYER_ADDITIONAL_AMOUNT breakups
--   for v2.1.0 bidding flow. When the customer proposes a fare (customerExtraFee),
--   include it as quote breakup items so the BPP can parse it per the ONDC v2.1.0 spec.
--   CUSTOMER_SELECTED_FARE = base estimate + extra (total proposed fare).
--   BUYER_ADDITIONAL_AMOUNT = just the extra amount (tip/premium).
tfQuote :: DSelect.DSelectRes -> Maybe Spec.Quotation
tfQuote res =
  case res.customerExtraFeeWithCurrency of
    Nothing -> Nothing
    Just customerFare ->
      let currency = res.estimate.estimatedFare.currency
          baseFare = res.estimate.estimatedFare.amount
          extraFare = customerFare.amount
          totalProposedFare = baseFare + extraFare
          mkBreakupPrice val =
            Just
              Spec.Price
                { priceCurrency = Just $ show currency,
                  priceValue = Just $ show val,
                  priceComputedValue = Nothing,
                  priceMaximumValue = Nothing,
                  priceMinimumValue = Nothing,
                  priceOfferedValue = Nothing
                }
          customerSelectedFareBreakup =
            Spec.QuotationBreakupInner
              { quotationBreakupInnerTitle = Just $ show Enums.CUSTOMER_SELECTED_FARE,
                quotationBreakupInnerPrice = mkBreakupPrice totalProposedFare
              }
          -- v2.1.0: BUYER_ADDITIONAL_AMOUNT = just the extra amount above base fare
          buyerAdditionalAmountBreakup =
            Spec.QuotationBreakupInner
              { quotationBreakupInnerTitle = Just $ show Enums.BUYER_ADDITIONAL_AMOUNT,
                quotationBreakupInnerPrice = mkBreakupPrice extraFare
              }
          quotationPrice =
            Just
              Spec.Price
                { priceCurrency = Just $ show currency,
                  priceValue = Just $ show baseFare,
                  priceComputedValue = Nothing,
                  priceMaximumValue = Nothing,
                  priceMinimumValue = Nothing,
                  priceOfferedValue = Just $ show totalProposedFare
                }
       in Just
            Spec.Quotation
              { quotationBreakup = Just [customerSelectedFareBreakup, buyerAdditionalAmountBreakup],
                quotationPrice = quotationPrice,
                quotationTtl = Nothing
              }

-- | 'instrumentDecidesFunding': SharedLogic.RiderPayment.Policy.instrumentDecidesFunding for the city.
tfPayments :: DSelect.DSelectRes -> BecknConfig -> Bool -> Maybe [Spec.Payment]
tfPayments res bapConfig instrumentDecidesFunding = do
  let mPrice = Just res.estimate.estimatedFare
  let mkParams = SLMPM.mkBknPaymentParams res.paymentMethodInfo bapConfig instrumentDecidesFunding
  Just $ L.singleton $ mkPayment (show res.city) (show bapConfig.collectedBy) Enums.NOT_PAID mPrice Nothing mkParams bapConfig.settlementType bapConfig.settlementWindow bapConfig.staticTermsUrl bapConfig.buyerFinderFee False res.paymentMode (show <$> res.paymentInstrument)

tfProvider :: DSelect.DSelectRes -> Spec.Provider
tfProvider res = emptyProvider {Spec.providerId = Just res.providerId}
