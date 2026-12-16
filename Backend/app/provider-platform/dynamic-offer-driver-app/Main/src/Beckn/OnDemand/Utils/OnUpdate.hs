{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Beckn.OnDemand.Utils.OnUpdate where

import qualified Beckn.ACL.Common as Common
import qualified Beckn.OnDemand.Utils.Common as Utils
import qualified Beckn.Types.Core.Taxi.OnUpdate.OnUpdateEvent.BookingCancelledEvent as BookingCancelledOU
import qualified Beckn.Types.Core.Taxi.OnUpdate.OnUpdateEvent.RideCompletedEvent as OnUpdate
import qualified BecknV2.OnDemand.Enums as Enums
import BecknV2.OnDemand.Tags ((~=), (~=?))
import qualified BecknV2.OnDemand.Tags as Tags
import qualified BecknV2.OnDemand.Types as Spec
import BecknV2.OnDemand.Utils.Payment
import BecknV2.RSF.Utils (roundToPaise)
import qualified Data.Text as T
import Domain.Types
import qualified Domain.Types.BecknConfig as DBC
import qualified Domain.Types.Booking as DBooking
import qualified Domain.Types.Booking as DRB
import qualified Domain.Types.BookingCancellationReason as SBCR
import qualified Domain.Types.FareParameters as DFParams
import qualified Domain.Types.FarePolicy as FarePolicyD
import Domain.Types.Merchant
import qualified Domain.Types.MerchantPaymentMethod as DMPM
import qualified Domain.Types.Ride as DRide
import EulerHS.Prelude hiding (id, (%~))
import Kernel.Types.Common hiding (mkPrice)
import qualified Kernel.Types.Common as Common
import Kernel.Types.Id
import Kernel.Utils.Common hiding (mkPrice)
import qualified Lib.Types.SpecialLocation as SL
import SharedLogic.FareCalculator as Fare
import Tools.Error

-- TODO::Beckn, `Payment.ON_ORDER` Not present in spec.
mkRideCompletedPaymentType :: Maybe DMPM.PaymentMethodInfo -> Text
mkRideCompletedPaymentType = show . maybe OnUpdate.ON_FULFILLMENT (Common.castDPaymentType . (.paymentType))

showPaymentCollectedBy :: Maybe DMPM.PaymentMethodInfo -> Text
showPaymentCollectedBy = show . maybe OnUpdate.BPP (Common.castDPaymentCollector . (.collectedBy))

mkRideCompletedQuote :: MonadFlow m => Utils.IsValueAddNP -> DRide.Ride -> DFParams.FareParameters -> m Spec.Quotation
mkRideCompletedQuote isValueAddNP ride fareParams = do
  fare' <- ride.fare & fromMaybeM (InternalError "Ride fare is not present in RideCompletedReq ride.")
  let fare = moneyToText fare'
  let currency = show ride.currency
      price =
        Spec.Price
          { priceCurrency = Just currency,
            priceValue = Just fare,
            priceComputedValue = Nothing,
            priceMaximumValue = Nothing,
            priceMinimumValue = Nothing,
            priceOfferedValue = Nothing
          }
      fareBreakup =
        Fare.mkFareParamsBreakups isValueAddNP (mkPrice' currency) mkBreakupItem $
          if SL.edcCollectsParking fareParams.fareSettlementType
            then fareParams {DFParams.parkingCharge = Nothing, DFParams.parkingChargeTax = Nothing, DFParams.parkingTaxCgst = Nothing, DFParams.parkingTaxSgst = Nothing, DFParams.parkingTaxIgst = Nothing, DFParams.airportEntryFee = Nothing, DFParams.airportEntryFeeTax = Nothing, DFParams.airportEntryFeeTaxCgst = Nothing, DFParams.airportEntryFeeTaxSgst = Nothing, DFParams.airportEntryFeeTaxIgst = Nothing}
            else fareParams
      tipBreakup = mkTipBreakup currency ride.tipAmount
      breakup = fareBreakup <> tipBreakup
  pure
    Spec.Quotation
      { quotationBreakup = Just breakup,
        quotationPrice = Just price,
        quotationTtl = Nothing
      }
  where
    -- Prices go on the wire rounded to paise: the fare can carry binary noise from a Double on its way here
    -- (a KV read returns numbers through JSON as Double), and highPrecMoneyToText prints every digit it gets.
    moneyToText = highPrecMoneyToText . roundToPaise

    mkPrice' currency val =
      Spec.Price
        { priceCurrency = Just currency,
          priceValue = Just $ moneyToText val,
          priceComputedValue = Nothing,
          priceMaximumValue = Nothing,
          priceMinimumValue = Nothing,
          priceOfferedValue = Nothing
        }

    mkBreakupItem :: Text -> Spec.Price -> Spec.QuotationBreakupInner
    mkBreakupItem title price =
      Spec.QuotationBreakupInner
        { quotationBreakupInnerTitle = Just title,
          quotationBreakupInnerPrice = Just price
        }

    mkTipBreakup :: Text -> Maybe HighPrecMoney -> [Spec.QuotationBreakupInner]
    mkTipBreakup currency mTipAmount = maybeToList $ do
      tipAmt <- mTipAmount
      guard (tipAmt > 0)
      pure $
        Spec.QuotationBreakupInner
          { quotationBreakupInnerTitle = Just (show Enums.BUYER_ADDITIONAL_AMOUNT),
            quotationBreakupInnerPrice =
              Just $
                Spec.Price
                  { priceCurrency = Just currency,
                    priceValue = Just $ moneyToText tipAmt,
                    priceComputedValue = Nothing,
                    priceMaximumValue = Nothing,
                    priceMinimumValue = Nothing,
                    priceOfferedValue = Nothing
                  }
          }

mkPaymentParams :: Maybe DMPM.PaymentMethodInfo -> Maybe Text -> Merchant -> DBC.BecknConfig -> DRB.Booking -> Spec.Payment
mkPaymentParams paymentMethodInfo _paymentUrl merchant bppConfig booking = do
  let mPrice = Just $ Common.mkPrice (Just booking.currency) booking.estimatedFare
  let mkParams :: (Maybe BknPaymentParams) = decodeFromText =<< bppConfig.paymentParamsJson
      -- Echo the resolved instrument; omitting it lets the far side default to Cash.
      mPaymentInstrument = show <$> booking.paymentInstrument
  Utils.withBapPaymentStatus booking.paymentStatus $ mkPayment (show merchant.city) (Utils.resolvePaymentCollectedBy paymentMethodInfo bppConfig) Enums.NOT_PAID mPrice booking.paymentId mkParams bppConfig.settlementType bppConfig.settlementWindow bppConfig.staticTermsUrl bppConfig.buyerFinderFee False Nothing mPaymentInstrument

mkPaymentParamsSoftUpdate :: Maybe DMPM.PaymentMethodInfo -> Maybe Text -> Merchant -> DBC.BecknConfig -> HighPrecMoney -> Currency -> Spec.Payment
mkPaymentParamsSoftUpdate paymentMethodInfo _paymentUrl merchant bppConfig estimatedFare currency = do
  let mPrice = Just $ Common.mkPrice (Just currency) estimatedFare
  let mkParams :: (Maybe BknPaymentParams) = decodeFromText =<< bppConfig.paymentParamsJson
  mkPayment (show merchant.city) (Utils.resolvePaymentCollectedBy paymentMethodInfo bppConfig) Enums.NOT_PAID mPrice Nothing mkParams bppConfig.settlementType bppConfig.settlementWindow bppConfig.staticTermsUrl bppConfig.buyerFinderFee False Nothing Nothing

mkDistanceTagGroup :: MonadFlow m => DRide.Ride -> m (Maybe [Spec.TagGroup])
mkDistanceTagGroup ride = do
  chargeableDistance :: HighPrecMeters <-
    realToFrac <$> ride.chargeableDistance
      & fromMaybeM (InternalError "Ride chargeable distance is not present in OnUpdateBuildReq ride.")
  let traveledDistance :: HighPrecMeters = ride.traveledDistance
  let endOdometerReading :: Maybe Centesimal = (.value) <$> ride.endOdometerReading
  pure $
    Tags.buildTagGroups
      [ Tags.CHARGEABLE_DISTANCE ~= show chargeableDistance,
        Tags.TRAVELED_DISTANCE ~= show traveledDistance,
        Tags.END_ODOMETER_READING ~=? (show <$> endOdometerReading)
      ]

mkPreviousCancellationReasonsTags :: SBCR.CancellationSource -> Maybe [Spec.TagGroup]
mkPreviousCancellationReasonsTags cancellationSource =
  Tags.buildTagGroups
    [ Tags.CANCELLATION_REASON ~= show (castCancellationSource cancellationSource)
    ]

castCancellationSource :: SBCR.CancellationSource -> BookingCancelledOU.CancellationSource
castCancellationSource = \case
  SBCR.ByUser -> BookingCancelledOU.ByUser
  SBCR.ByDriver -> BookingCancelledOU.ByDriver
  SBCR.ByMerchant -> BookingCancelledOU.ByMerchant
  SBCR.ByAllocator -> BookingCancelledOU.ByAllocator
  SBCR.ByApplication -> BookingCancelledOU.ByApplication
  SBCR.ByFleetOwner -> BookingCancelledOU.ByFleetOwner

mkNewMessageTags :: Text -> Maybe [Spec.TagGroup]
mkNewMessageTags message =
  Tags.buildTagGroups
    [ Tags.MESSAGE ~= message
    ]

mkSafetyAlertTags :: Maybe Enums.SafetyReasonCode -> Maybe [Spec.TagGroup]
mkSafetyAlertTags reason =
  Tags.buildTagGroups
    [ Tags.SAFETY_REASON_CODE ~= T.pack (maybe "" show reason)
    ]

mkUpdatedDistanceTags :: Maybe HighPrecMeters -> Maybe [Spec.TagGroup]
mkUpdatedDistanceTags = Tags.mkSingleTagGroup Tags.UPDATED_ESTIMATED_DISTANCE

-- | The edit's fare preview tags: its distance, and the offer discount on the new fare when there is one.
mkSoftUpdateTags :: Maybe HighPrecMeters -> Maybe HighPrecMoney -> Maybe [Spec.TagGroup]
mkSoftUpdateTags estimatedDistance discountAmount =
  mkUpdatedDistanceTags estimatedDistance <> mkOfferDiscountTags discountAmount

-- | The discount the ride keeps once an edit is accepted; sent as 0 when there is none, so the BAP can tell it from an older BPP that sends nothing.
mkConfirmUpdateTags :: Maybe HighPrecMoney -> Maybe [Spec.TagGroup]
mkConfirmUpdateTags discountAmount = mkOfferDiscountTags (Just (fromMaybe 0 discountAmount))

mkOfferDiscountTags :: Maybe HighPrecMoney -> Maybe [Spec.TagGroup]
mkOfferDiscountTags discountAmount = Tags.buildTagGroups [Tags.DISCOUNT_AMOUNT ~=? (highPrecMoneyToText <$> discountAmount)]

tfItems :: DRide.Ride -> DBooking.Booking -> Utils.MerchantShortId -> Maybe Meters -> Maybe FarePolicyD.FarePolicy -> Maybe Text -> Maybe [Spec.Item]
tfItems ride booking shortId estimatedDistance mbFarePolicy mbPaymentId =
  Just
    [ Spec.Item
        { itemDescriptor = Utils.tfItemDescriptor booking,
          itemFulfillmentIds = Just [ride.id.getId],
          itemId = Just $ maybe (Common.mkItemId shortId booking.vehicleServiceTier) getId (booking.estimateId),
          itemCategoryIds = Just [Utils.tripCategoryToCategoryCode booking.tripCategory],
          itemLocationIds = Nothing,
          itemPaymentIds = Utils.tfPaymentId mbPaymentId,
          itemPrice = Utils.tfItemPrice booking.estimatedFare booking.currency,
          itemTags = Utils.mkRateCardTag estimatedDistance booking.fareParams.customerCancellationDues Nothing booking.estimatedFare booking.fareParams.congestionChargeViaDp mbFarePolicy Nothing Nothing Nothing (not $ null booking.stops),
          itemAddOns = Nothing,
          itemCancellationTerms = Nothing
        }
    ]
