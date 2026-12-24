module Beckn.OnDemand.Transformer.Init where

import qualified Beckn.OnDemand.Utils.Common
import qualified Beckn.OnDemand.Utils.Init
import qualified BecknV2.OnDemand.Settlement as PaymentCharge
import qualified BecknV2.OnDemand.Tags as Tags
import qualified BecknV2.OnDemand.Types
import qualified BecknV2.OnDemand.Types as Spec
import qualified BecknV2.OnDemand.Utils.Common as Utils
import qualified BecknV2.OnDemand.Utils.Context
import BecknV2.Utils (maskNumber)
import qualified Data.Aeson
import qualified Data.ByteString.Lazy
import qualified Data.List
import qualified Data.Text
import qualified Data.Text.Encoding
import qualified Domain.Types.BecknConfig as DBC
import qualified Domain.Types.DeliveryDetails as DTDD
import qualified Domain.Types.OfferEntity as Fields
import Domain.Types.SharedRoute (SharedRunSpec (..))
import qualified Domain.Types.Trip as Trip
import EulerHS.Prelude hiding (id)
import qualified Kernel.Prelude
import qualified Kernel.Types.App
import qualified Kernel.Types.Beckn.Context
import qualified Kernel.Types.Price
import qualified SharedLogic.Confirm
import qualified Tools.Fields as Fields

-- | 'instrumentDecidesFunding': the city's RideFare policy leaves the funding to the rider's instrument
--   (SharedLogic.RiderPayment.Policy.instrumentDecidesFunding), which shapes the payment terms sent.
buildInitReq :: (Kernel.Types.App.MonadFlow m) => SharedLogic.Confirm.DConfirmRes -> Kernel.Prelude.BaseUrl -> Kernel.Types.Beckn.Context.Action -> Kernel.Types.Beckn.Context.Domain -> Bool -> DBC.BecknConfig -> Bool -> Text -> m BecknV2.OnDemand.Types.InitReq
buildInitReq uiConfirm bapUrl action domain isValueAddNP bapConfig instrumentDecidesFunding initTtl = do
  initReqContext_ <- BecknV2.OnDemand.Utils.Context.buildContextV2 action domain uiConfirm.booking.id.getId (Just uiConfirm.searchRequestId.getId) uiConfirm.merchant.bapId bapUrl (Just uiConfirm.providerId) (Just uiConfirm.providerUrl) uiConfirm.city uiConfirm.merchant.country (Just initTtl)
  let initReqMessage_ = buildInitReqMessage uiConfirm isValueAddNP bapConfig instrumentDecidesFunding
  pure $ BecknV2.OnDemand.Types.InitReq {initReqContext = initReqContext_, initReqMessage = initReqMessage_}

buildInitReqMessage :: SharedLogic.Confirm.DConfirmRes -> Bool -> DBC.BecknConfig -> Bool -> BecknV2.OnDemand.Types.ConfirmReqMessage
buildInitReqMessage uiConfirm isValueAddNP bapConfig instrumentDecidesFunding = do
  let confirmReqMessageOrder_ = tfOrder uiConfirm isValueAddNP bapConfig instrumentDecidesFunding
  BecknV2.OnDemand.Types.ConfirmReqMessage {confirmReqMessageOrder = confirmReqMessageOrder_}

tfFulfillmentVehicle :: SharedLogic.Confirm.DConfirmRes -> BecknV2.OnDemand.Types.Vehicle
tfFulfillmentVehicle uiConfirm = do
  let (category, variant) = Beckn.OnDemand.Utils.Common.castVehicleVariant uiConfirm.vehicleVariant
  let vehicleCategory_ = Just category
  let vehicleColor_ = Nothing
  let vehicleMake_ = Nothing
  let vehicleModel_ = Nothing
  let vehicleRegistration_ = Nothing
  let vehicleVariant_ = Just variant
  let vehicleCapacity_ = Nothing
  let vehicleLuggageCapacity_ = Nothing
  BecknV2.OnDemand.Types.Vehicle {vehicleCategory = vehicleCategory_, vehicleColor = vehicleColor_, vehicleEnergyType = Nothing, vehicleMake = vehicleMake_, vehicleModel = vehicleModel_, vehicleRegistration = vehicleRegistration_, vehicleVariant = vehicleVariant_, vehicleCapacity = vehicleCapacity_, vehicleLuggageCapacity = vehicleLuggageCapacity_}

tfOrder :: SharedLogic.Confirm.DConfirmRes -> Bool -> DBC.BecknConfig -> Bool -> BecknV2.OnDemand.Types.Order
tfOrder uiConfirm isValueAddNP bapConfig instrumentDecidesFunding = do
  let orderCancellation_ = Nothing
  let orderCancellationTerms_ = Nothing
  let orderId_ = Nothing
  let orderProvider_ = Just $ tfProvider uiConfirm
  let orderPayments_ = Beckn.OnDemand.Utils.Init.mkPayment uiConfirm.paymentInstrument uiConfirm.paymentMethodInfo bapConfig instrumentDecidesFunding uiConfirm.city uiConfirm.isStripe uiConfirm.paymentMode & Just
  let orderStatus_ = Nothing
  let orderQuote_ = Nothing
  let orderBilling_ = tfOrderBilling uiConfirm.riderPhone uiConfirm.riderName & Just
  let orderFulfillments_ = Just $ Data.List.singleton $ tfOrderFulfillments uiConfirm isValueAddNP
  let orderItems_ = Just $ Data.List.singleton $ tfOrderItems uiConfirm
  BecknV2.OnDemand.Types.Order {orderBilling = orderBilling_, orderCancellation = orderCancellation_, orderCancellationTerms = orderCancellationTerms_, orderFulfillments = orderFulfillments_, orderId = orderId_, orderItems = orderItems_, orderPayments = orderPayments_, orderProvider = orderProvider_, orderQuote = orderQuote_, orderTags = Nothing, orderStatus = orderStatus_, orderDocuments = Nothing, orderCreatedAt = Just uiConfirm.booking.createdAt, orderUpdatedAt = Just uiConfirm.booking.updatedAt}

tfOrderBilling :: Maybe Data.Text.Text -> Maybe Data.Text.Text -> BecknV2.OnDemand.Types.Billing
tfOrderBilling mbPhoneNumber mbRiderName = do
  let billingPhone_ = mbPhoneNumber <&> maskNumber
  BecknV2.OnDemand.Types.Billing {billingPhone = billingPhone_, billingName = mbRiderName}

tfOrderFulfillments :: SharedLogic.Confirm.DConfirmRes -> Bool -> BecknV2.OnDemand.Types.Fulfillment
tfOrderFulfillments uiConfirm isValueAddNP = do
  let fulfillmentAgent_ = Nothing
  let fulfillmentCustomer_ = tfCustomer uiConfirm
  let fulfillmentId_ = Just uiConfirm.bppQuoteId
  let fulfillmentState_ = Nothing
  -- ONDC v2.1.0: Include scheduled pickup time window for scheduled bookings
  let mbScheduledPickupDuration = Beckn.OnDemand.Utils.Common.mkScheduledPickupDuration uiConfirm.booking.isScheduled
  let fulfillmentStops_ = Beckn.OnDemand.Utils.Init.mkStops uiConfirm.fromLoc uiConfirm.toLoc Nothing Nothing uiConfirm.stops uiConfirm.booking.startTime mbScheduledPickupDuration
  let fulfillmentTags_ = if isValueAddNP then Beckn.OnDemand.Utils.Init.mkFulfillmentTags uiConfirm.maxEstimatedDistance else Nothing
  let fulfillmentType_ = Utils.tripCategoryToFulfillmentType <$> uiConfirm.booking.tripCategory
  let fulfillmentVehicle_ = tfFulfillmentVehicle uiConfirm & Just
  BecknV2.OnDemand.Types.Fulfillment {fulfillmentAgent = fulfillmentAgent_, fulfillmentCustomer = fulfillmentCustomer_, fulfillmentId = fulfillmentId_, fulfillmentState = fulfillmentState_, fulfillmentStops = fulfillmentStops_, fulfillmentTags = fulfillmentTags_, fulfillmentType = fulfillmentType_, fulfillmentVehicle = fulfillmentVehicle_}

tfOrderItems :: SharedLogic.Confirm.DConfirmRes -> BecknV2.OnDemand.Types.Item
tfOrderItems uiConfirm = do
  let itemDescriptor_ = Nothing
  let itemFulfillmentIds_ = Just $ Data.List.singleton uiConfirm.bppQuoteId
  let itemId_ = Just uiConfirm.itemId
  let itemLocationIds_ = Nothing
  let itemPaymentIds_ = Nothing
  let itemPrice_ = Nothing
  let itemTags_ = Just $ mkItemTags uiConfirm
  -- TODO: ONDC v2.1.0 Rental Add-ons - When DConfirmRes includes customer-selected add-ons
  -- (e.g., extra km/time packages), populate itemAddOns here instead of Nothing.
  -- Currently DConfirmRes has no field for selected add-ons, so this requires extending
  -- the DConfirmRes type and the confirm flow to pass through add-on selections.
  BecknV2.OnDemand.Types.Item {itemAddOns = Nothing, itemCategoryIds = Nothing, itemCancellationTerms = Nothing, itemDescriptor = itemDescriptor_, itemFulfillmentIds = itemFulfillmentIds_, itemId = itemId_, itemLocationIds = itemLocationIds_, itemPaymentIds = itemPaymentIds_, itemPrice = itemPrice_, itemTags = itemTags_}

tfPrice :: SharedLogic.Confirm.DConfirmRes -> BecknV2.OnDemand.Types.Price
tfPrice uiConfirm = do
  let priceComputedValue_ = Nothing
  let priceCurrency_ = Nothing
  let priceMaximumValue_ = Nothing
  let priceMinimumValue_ = Nothing
  let priceOfferedValue_ = Kernel.Types.Price.highPrecMoneyToText uiConfirm.booking.estimatedTotalFare.amount & Just
  let priceValue_ = Kernel.Types.Price.highPrecMoneyToText uiConfirm.booking.estimatedTotalFare.amount & Just
  BecknV2.OnDemand.Types.Price {priceComputedValue = priceComputedValue_, priceCurrency = priceCurrency_, priceMaximumValue = priceMaximumValue_, priceMinimumValue = priceMinimumValue_, priceOfferedValue = priceOfferedValue_, priceValue = priceValue_}

tfProvider :: SharedLogic.Confirm.DConfirmRes -> BecknV2.OnDemand.Types.Provider
tfProvider uiConfirm = do
  let providerCategories = Nothing
      providerId = Just uiConfirm.providerId
      providerItems = Nothing
      providerLocations = Nothing
      providerPayments = Nothing
      providerDescriptor = Nothing
      providerFulfillments = Nothing

  BecknV2.OnDemand.Types.Provider {..}

tfCustomer :: SharedLogic.Confirm.DConfirmRes -> Maybe BecknV2.OnDemand.Types.Customer
tfCustomer res =
  Just $
    BecknV2.OnDemand.Types.Customer
      { customerContact = mkContact,
        customerPerson = mkPerson
      }
  where
    mkContact = do
      let trimCountryCode mbNumber = mbNumber <&> \number -> fromMaybe number (Data.Text.stripPrefix "+91" number)
      Just $
        BecknV2.OnDemand.Types.Contact
          { contactPhone = trimCountryCode res.riderPhone
          -- handling of passing virtual number at UIconfirm domain handler.
          }

    mkPerson = do
      riderName <- res.riderName
      return $
        BecknV2.OnDemand.Types.Person
          { personCreds = Nothing,
            personGender = res.riderGender, -- ONDC v2.1.0: rider gender from DConfirmRes
            personId = Nothing,
            personImage = Nothing,
            personName = Just riderName,
            personTags = Nothing
          }

mkItemTags :: SharedLogic.Confirm.DConfirmRes -> [Spec.TagGroup]
mkItemTags res =
  let itemTags = if maybe False Trip.isDeliveryTrip res.booking.tripCategory then mkDeliveryTagGroup res else []
      itemTags' = mkAdvancedBookingEnabledTagGroup res : itemTags
      itemTags'' = mkInsuranceTagGroup res : itemTags'
      itemTags''' = maybe itemTags'' (\displayId -> mkDisplayBookingIdTagGroup displayId : itemTags'') res.booking.displayBookingId
      itemTags'''' = mkOfferInfoTagGroup res : itemTags'''
   in mkPassengerLuggageTagGroups res <> itemTags'''' <> maybeToList (mkSharedRunTagGroup <$> res.sharedRun) <> fromMaybe [] (Tags.buildTagGroups (PaymentCharge.paymentChargeDetailsTagList res.paymentChargeDetails))

mkPassengerLuggageTagGroups :: SharedLogic.Confirm.DConfirmRes -> [Spec.TagGroup]
mkPassengerLuggageTagGroups res =
  fromMaybe [] $
    Tags.buildTagGroups
      [ Tags.NUMBER_OF_PASSENGERS Tags.~=? (show <$> res.numberOfPassengers),
        Tags.NUMBER_OF_CHECKIN_BAGS Tags.~=? (show <$> res.numberOfCheckInBags),
        Tags.NUMBER_OF_CABIN_BAGS Tags.~=? (show <$> res.numberOfCabinBags)
      ]

-- | A seat on a shared-route run names the run it is on: the BPP makes the run from the first seat's init and binds
-- every seat's init to it (tag group SHARED_RUN_INFO; the stops as JSON, in driving order).
mkSharedRunTagGroup :: SharedRunSpec -> Spec.TagGroup
mkSharedRunTagGroup spec =
  Tags.getFullTagGroup
    Tags.SHARED_RUN_INFO
    ( [ Tags.mkTag Tags.SHARED_RUN_ROUTE_CODE (Just spec.routeCode),
        Tags.mkTag Tags.SHARED_RUN_TRIP_ID (Just spec.tripId),
        Tags.mkTag Tags.SHARED_RUN_SERVICE_DATE (Just (show spec.serviceDate)),
        Tags.mkTag Tags.SHARED_RUN_STOPS (Just (Data.Text.Encoding.decodeUtf8 (Data.ByteString.Lazy.toStrict (Data.Aeson.encode spec.stops))))
      ]
        <> maybeToList (Tags.mkOptionalTag Tags.SHARED_RUN_SERVICE_TIER (show <$> spec.vehicleServiceTier))
        <> maybeToList (Tags.mkOptionalTag Tags.SHARED_RUN_DRIVER_MOBILE spec.driverMobileNumber)
        <> maybeToList (Tags.mkOptionalTag Tags.SHARED_RUN_DRIVER_COUNTRY_CODE spec.driverMobileCountryCode)
    )

mkDisplayBookingIdTagGroup :: Data.Text.Text -> Spec.TagGroup
mkDisplayBookingIdTagGroup displayBookingId =
  Tags.getFullTagGroup
    Tags.BOOKING_INFO
    [ Tags.mkTag Tags.DISPLAY_BOOKING_ID (Just displayBookingId)
    ]

mkAdvancedBookingEnabledTagGroup :: SharedLogic.Confirm.DConfirmRes -> Spec.TagGroup
mkAdvancedBookingEnabledTagGroup res =
  Tags.getFullTagGroup
    Tags.FORWARD_BATCHING_REQUEST_INFO
    [ Tags.mkTag Tags.IS_FORWARD_BATCH_ENABLED (Just $ show res.isAdvanceBookingEnabled)
    ]

mkInsuranceTagGroup :: SharedLogic.Confirm.DConfirmRes -> Spec.TagGroup
mkInsuranceTagGroup res =
  Tags.getFullTagGroup
    Tags.INSURANCE_INFO
    [ Tags.mkTag Tags.IS_INSURED (Just $ show $ fromMaybe False res.isInsured),
      Tags.mkTag Tags.INSURED_AMOUNT res.insuredAmount
    ]

mkOfferInfoTagGroup :: SharedLogic.Confirm.DConfirmRes -> Spec.TagGroup
mkOfferInfoTagGroup res =
  Tags.getFullTagGroup
    Tags.OFFER_INFO
    ( Tags.mkTag Tags.DISCOUNT_AMOUNT (Kernel.Types.Price.highPrecMoneyToText . (.discountAmount) <$> res.bookingOfferEntity) :
      maybeToList (Tags.mkOptionalTag Tags.FIXED_PRICE_INCLUDED_CHARGES (Data.Text.intercalate "," <$> fixedPriceIncludedCharges))
        <> maybeToList (Tags.mkOptionalTag Tags.FIXED_PRICE_REDEMPTION_METHOD (show <$> (fixedPriceIncludedCharges *> res.fixedPriceRedemptionMethod)))
    )
  where
    fixedPriceIncludedCharges = res.bookingOfferEntity >>= (.fixedPriceIncludedCharges)

mkDeliveryTagGroup :: SharedLogic.Confirm.DConfirmRes -> [Spec.TagGroup]
mkDeliveryTagGroup res =
  maybe
    []
    ( \(SharedLogic.Confirm.DConfirmResDelivery (DTDD.DeliveryDetails {..})) ->
        pure $
          Tags.getFullTagGroup
            Tags.DELIVERY
            [ Tags.mkTag Tags.INITIATED_AS (Just $ show initiatedAs),
              Tags.mkTag Tags.SENDER_NAME (Just senderDetails.name),
              Tags.mkTag Tags.SENDER_LOCATION_INSTRUCTIONS (Just $ mkLocationInstructions senderDetails.address.instructions senderDetails.address.extras),
              Tags.mkTag Tags.SENDER_NUMBER (Just senderDetails.phoneNumber),
              Tags.mkTag Tags.RECEIVER_NAME (Just receiverDetails.name),
              Tags.mkTag Tags.RECEIVER_LOCATION_INSTRUCTIONS (Just $ mkLocationInstructions receiverDetails.address.instructions receiverDetails.address.extras),
              Tags.mkTag Tags.RECEIVER_NUMBER (Just receiverDetails.phoneNumber)
            ]
    )
    res.confirmResDetails
  where
    mkLocationInstructions instructions extras =
      fromMaybe mempty instructions
        <> "|"
        <> fromMaybe mempty extras
