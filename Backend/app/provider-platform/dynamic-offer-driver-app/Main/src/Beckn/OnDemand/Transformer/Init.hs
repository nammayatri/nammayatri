module Beckn.OnDemand.Transformer.Init where

import qualified Beckn.OnDemand.Utils.Common
import qualified Beckn.OnDemand.Utils.Init
import qualified BecknV2.OnDemand.Enums
import qualified BecknV2.OnDemand.Settlement as PaymentCharge
import qualified BecknV2.OnDemand.Tags as Tag
import qualified BecknV2.OnDemand.Types
import qualified BecknV2.OnDemand.Types as Spec
import qualified BecknV2.OnDemand.Utils.Common
import qualified BecknV2.Utils as Utils
import qualified Data.Aeson as A
import qualified Data.Maybe
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Domain.Action.Beckn.Init
import Domain.Types
import qualified Domain.Types.DeliveryDetails as DTDD
import qualified Domain.Types.Location as Location
import Domain.Types.SharedRoute (SharedRunSpec (..))
import qualified Domain.Types.Trip as Trip
import EulerHS.Prelude hiding (id)
import qualified Kernel.Prelude
import qualified Kernel.Types.App
import qualified Kernel.Types.Common
import qualified Kernel.Types.Error
import qualified Kernel.Types.Id
import qualified Kernel.Types.Registry.Subscriber
import qualified Kernel.Utils.Common

buildDInitReq :: (Kernel.Types.App.MonadFlow m) => Kernel.Types.Registry.Subscriber.Subscriber -> BecknV2.OnDemand.Types.InitReq -> Bool -> m Domain.Action.Beckn.Init.InitReq
buildDInitReq subscriber req isValueAddNP = do
  let bapId_ = subscriber.subscriber_id
  -- Use contextBapUri if present, otherwise fall back to subscriber.subscriber_url
  bapUri_ <- case req.initReqContext.contextBapUri of
    Just bapUriText -> Kernel.Prelude.parseBaseUrl bapUriText
    Nothing -> pure subscriber.subscriber_url
  bapCityText <- req.initReqContext.contextLocation >>= (.locationCity) >>= (.cityCode) & Kernel.Utils.Common.fromMaybeM (Kernel.Types.Error.InvalidRequest "Couldn't find City")
  bapCity_ <- A.decode (A.encode bapCityText) & Kernel.Utils.Common.fromMaybeM (Kernel.Types.Error.InvalidRequest "Couldn't parse City")
  bapCountryText <- req.initReqContext.contextLocation >>= (.locationCountry) >>= (.countryCode) & Kernel.Utils.Common.fromMaybeM (Kernel.Types.Error.InvalidRequest "Couldn't find Country")
  bapCountry_ <- A.decode (A.encode bapCountryText) & Kernel.Utils.Common.fromMaybeM (Kernel.Types.Error.InvalidRequest "Couldn't parse Country")
  fulfillmentId__ <- req.initReqMessage.confirmReqMessageOrder.orderFulfillments >>= Kernel.Prelude.listToMaybe >>= (.fulfillmentId) & Kernel.Utils.Common.fromMaybeM (Kernel.Types.Error.InvalidRequest "FulfillmentId not found. It should either be estimateId or quoteId")
  tripCategory <- if isValueAddNP then req.initReqMessage.confirmReqMessageOrder.orderFulfillments >>= Kernel.Prelude.listToMaybe >>= (.fulfillmentType) >>= (Just . BecknV2.OnDemand.Utils.Common.fulfillmentTypeToTripCategory) & Kernel.Utils.Common.fromMaybeM (Kernel.Types.Error.InvalidRequest "FulfillmentType not found") else pure (req.initReqMessage.confirmReqMessageOrder.orderFulfillments >>= Kernel.Prelude.listToMaybe >>= (.fulfillmentType) >>= (Just . BecknV2.OnDemand.Utils.Common.fulfillmentTypeToTripCategory) & Data.Maybe.fromMaybe (OneWay OneWayOnDemandDynamicOffer))
  let fulfillmentId_ =
        case tripCategoryToPricingPolicy tripCategory of
          EstimateBased _ -> Domain.Action.Beckn.Init.DriverQuoteId (Kernel.Types.Id.Id fulfillmentId__)
          QuoteBased _ -> Domain.Action.Beckn.Init.QuoteId (Kernel.Types.Id.Id fulfillmentId__)
  let maxEstimatedDistance_ = req.initReqMessage.confirmReqMessageOrder.orderFulfillments >>= Kernel.Prelude.listToMaybe >>= (.fulfillmentTags) >>= Beckn.OnDemand.Utils.Init.getMaxEstimateDistance
  paymentMethodInfo_ <- req.initReqMessage.confirmReqMessageOrder.orderPayments >>= Kernel.Prelude.listToMaybe & Kernel.Prelude.mapM Beckn.OnDemand.Utils.Init.mkPaymentMethodInfo <&> Kernel.Prelude.join
  let paymentMode = req.initReqMessage.confirmReqMessageOrder.orderPayments >>= Kernel.Prelude.listToMaybe <&> Beckn.OnDemand.Utils.Init.mkPaymentMode & Kernel.Prelude.join
      -- Stored on the booking as-is and echoed back in on_init and later on_* callbacks; Nothing => NOT_PAID.
      paymentStatus = req.initReqMessage.confirmReqMessageOrder.orderPayments >>= Kernel.Prelude.listToMaybe >>= (.paymentStatus)
  let vehCategory = req.initReqMessage.confirmReqMessageOrder.orderFulfillments >>= Kernel.Prelude.listToMaybe >>= (.fulfillmentVehicle) >>= (.vehicleCategory)
      vehVariant = req.initReqMessage.confirmReqMessageOrder.orderFulfillments >>= Kernel.Prelude.listToMaybe >>= (.fulfillmentVehicle) >>= (.vehicleVariant)
  vehicleVariant_ <- Beckn.OnDemand.Utils.Init.castVehicleVariant vehCategory vehVariant & Kernel.Utils.Common.fromMaybeM (Kernel.Types.Error.InvalidRequest $ "Unable to parse vehicle variant:-" <> show vehVariant <> ",vehicle category:-" <> show vehCategory)
  let bppSubscriberId_ = req.initReqContext.contextBppId
  riderPhoneNumber <- req.initReqMessage.confirmReqMessageOrder.orderFulfillments >>= Kernel.Prelude.listToMaybe >>= (.fulfillmentCustomer) >>= (.customerContact) >>= (.contactPhone) & Kernel.Utils.Common.fromMaybeM (Kernel.Types.Error.InvalidRequest "Customer Phone not found.")
  let mbRiderName = req.initReqMessage.confirmReqMessageOrder.orderFulfillments >>= Kernel.Prelude.listToMaybe >>= (.fulfillmentCustomer) >>= (.customerPerson) >>= (.personName)
  let riderGender = req.initReqMessage.confirmReqMessageOrder.orderFulfillments >>= Kernel.Prelude.listToMaybe >>= (.fulfillmentCustomer) >>= (.customerPerson) >>= (.personGender)
  estimateId <- req.initReqMessage.confirmReqMessageOrder.orderItems >>= Kernel.Prelude.listToMaybe >>= (.itemId) & Kernel.Utils.Common.fromMaybeM (Kernel.Types.Error.InvalidRequest "Item Id not found.")
  orderItem <- req.initReqMessage.confirmReqMessageOrder.orderItems >>= Kernel.Prelude.listToMaybe & Kernel.Utils.Common.fromMaybeM (Kernel.Types.Error.InvalidRequest "Order Item not found.")
  let initReqDetails = case tripCategory of
        Delivery _ -> getDeliveryDetails orderItem.itemTags
        _ -> Nothing
  let isAdvanceBookingEnabled = Just $ getAdvancedBookingEnabled orderItem.itemTags
  let (isInsured, insuredAmount) = getIsInsured orderItem.itemTags
  let displayBookingId = getDisplayBookingId orderItem.itemTags
  let discountAmount = getOfferDiscountAmount orderItem.itemTags
      fixedPriceIncludedCharges = filter (not . T.null) . T.splitOn "," <$> Utils.getTag Tag.FIXED_PRICE_INCLUDED_CHARGES orderItem.itemTags
      fixedPriceRedemptionMethod = readMaybe . T.unpack =<< Utils.getTag Tag.FIXED_PRICE_REDEMPTION_METHOD orderItem.itemTags
      paymentChargeDetails = PaymentCharge.paymentChargeDetailsFromTags orderItem.itemTags
  let numberOfPassengers = readCountTag Tag.NUMBER_OF_PASSENGERS orderItem.itemTags
      sharedRun = getSharedRunSpec orderItem.itemTags
      numberOfCheckInBags = readCountTag Tag.NUMBER_OF_CHECKIN_BAGS orderItem.itemTags
      numberOfCabinBags = readCountTag Tag.NUMBER_OF_CABIN_BAGS orderItem.itemTags
  -- the fulfillment's start and end: a seat on a shared-route run names its own stop and the office here, and is priced
  -- between them; any other init repeats the quote's pickup and drop
  let fulfillmentStops = req.initReqMessage.confirmReqMessageOrder.orderFulfillments >>= Kernel.Prelude.listToMaybe >>= (.fulfillmentStops)
      stopGps stopType = fulfillmentStops >>= Kernel.Prelude.find ((== Just (show stopType)) . (.stopType)) >>= (.stopLocation) >>= (.locationGps)
  pickupPoint <- Kernel.Prelude.mapM Beckn.OnDemand.Utils.Common.parseLatLong (stopGps BecknV2.OnDemand.Enums.START)
  dropPoint <- Kernel.Prelude.mapM Beckn.OnDemand.Utils.Common.parseLatLong (stopGps BecknV2.OnDemand.Enums.END)
  pure $ Domain.Action.Beckn.Init.InitReq {bapCity = bapCity_, bapCountry = bapCountry_, bapId = bapId_, bapUri = bapUri_, fulfillmentId = fulfillmentId_, maxEstimatedDistance = maxEstimatedDistance_, paymentMethodInfo = paymentMethodInfo_, vehicleVariant = vehicleVariant_, bppSubscriberId = bppSubscriberId_, estimateId = estimateId, riderGender = riderGender, addOns = [], ..}

getDeliveryDetails :: Maybe [Spec.TagGroup] -> Maybe Domain.Action.Beckn.Init.InitReqDetails
getDeliveryDetails tagGroups = do
  initiatedAs <- Utils.getTag Tag.INITIATED_AS tagGroups
  senderName <- Utils.getTag Tag.SENDER_NAME tagGroups
  senderPhone <- Utils.getTag Tag.SENDER_NUMBER tagGroups
  senderLocIns <- Utils.getTag Tag.SENDER_LOCATION_INSTRUCTIONS tagGroups
  receiverName <- Utils.getTag Tag.RECEIVER_NAME tagGroups
  receiverPhone <- Utils.getTag Tag.RECEIVER_NUMBER tagGroups
  receiverLocIns <- Utils.getTag Tag.RECEIVER_LOCATION_INSTRUCTIONS tagGroups
  let (senderInstructions, senderAddressExtra) = splitInstructions senderLocIns
      (receiverInstructions, receiverAddressExtra) = splitInstructions receiverLocIns
      initiatedAsEnum = fromMaybe (Trip.DeliveryParty Trip.Sender) (readMaybe @(Trip.TripParty) $ T.unpack initiatedAs)
  pure $
    Domain.Action.Beckn.Init.InitReqDeliveryDetails $
      DTDD.DeliveryDetails
        { DTDD.senderDetails =
            DTDD.PersonDetails
              { DTDD.name = senderName,
                DTDD.phoneNumber = senderPhone,
                DTDD.address =
                  Location.LocationAddress
                    { Location.extras = senderAddressExtra,
                      Location.instructions = senderInstructions,
                      Location.area = Nothing,
                      Location.areaCode = Nothing,
                      Location.building = Nothing,
                      Location.city = Nothing,
                      Location.country = Nothing,
                      Location.door = Nothing,
                      Location.fullAddress = Nothing,
                      Location.state = Nothing,
                      Location.street = Nothing
                    }
              },
          DTDD.receiverDetails =
            DTDD.PersonDetails
              { DTDD.name = receiverName,
                DTDD.phoneNumber = receiverPhone,
                DTDD.address =
                  Location.LocationAddress
                    { Location.extras = receiverAddressExtra,
                      Location.instructions = receiverInstructions,
                      Location.area = Nothing,
                      Location.areaCode = Nothing,
                      Location.building = Nothing,
                      Location.city = Nothing,
                      Location.country = Nothing,
                      Location.door = Nothing,
                      Location.fullAddress = Nothing,
                      Location.state = Nothing,
                      Location.street = Nothing
                    }
              },
          DTDD.initiatedAs = initiatedAsEnum
        }
  where
    correctIns str = if T.null str then Nothing else Just str
    splitInstructions :: Text -> (Maybe Text, Maybe Text)
    splitInstructions ins = case T.splitOn "|" ins of
      [ins1, ins2] -> (correctIns ins1, correctIns ins2)
      _ -> (Nothing, Nothing)

getAdvancedBookingEnabled :: Maybe [Spec.TagGroup] -> Bool
getAdvancedBookingEnabled tagGroups =
  let tagValue = Utils.getTag Tag.IS_FORWARD_BATCH_ENABLED tagGroups
   in case tagValue of
        Just "True" -> True
        Just "False" -> False
        _ -> False

getIsInsured :: Maybe [Spec.TagGroup] -> (Maybe Bool, Maybe Text)
getIsInsured tagGroups =
  let tagValue = Utils.getTag Tag.IS_INSURED tagGroups
      insuredAmount = Utils.getTag Tag.INSURED_AMOUNT tagGroups
   in case tagValue of
        Just "True" -> (Just True, insuredAmount)
        Just "False" -> (Just False, Nothing)
        _ -> (Nothing, Nothing)

-- | The shared-route run a seat's init names (tag group SHARED_RUN_INFO), when the item carries one: the route, the
-- trip, the service day, the run's stops (JSON) and the vehicle the route runs with, plus in manual mode the driver ops
-- chose for it.
getSharedRunSpec :: Maybe [Spec.TagGroup] -> Maybe SharedRunSpec
getSharedRunSpec tagGroups = do
  routeCode <- Utils.getTag Tag.SHARED_RUN_ROUTE_CODE tagGroups
  tripId <- Utils.getTag Tag.SHARED_RUN_TRIP_ID tagGroups
  serviceDate <- readMaybe . T.unpack =<< Utils.getTag Tag.SHARED_RUN_SERVICE_DATE tagGroups
  stops <- A.decodeStrict . TE.encodeUtf8 =<< Utils.getTag Tag.SHARED_RUN_STOPS tagGroups
  pure
    SharedRunSpec
      { routeCode,
        tripId,
        serviceDate,
        stops,
        vehicleServiceTier = readMaybe . T.unpack =<< Utils.getTag Tag.SHARED_RUN_SERVICE_TIER tagGroups,
        driverMobileNumber = Utils.getTag Tag.SHARED_RUN_DRIVER_MOBILE tagGroups,
        driverMobileCountryCode = Utils.getTag Tag.SHARED_RUN_DRIVER_COUNTRY_CODE tagGroups
      }

readCountTag :: Tag.BecknTag -> Maybe [Spec.TagGroup] -> Maybe Int
readCountTag tag tagGroups = readMaybe . T.unpack =<< Utils.getTag tag tagGroups

getDisplayBookingId :: Maybe [Spec.TagGroup] -> Maybe Text
getDisplayBookingId = Utils.getTag Tag.DISPLAY_BOOKING_ID

getOfferDiscountAmount :: Maybe [Spec.TagGroup] -> Maybe Kernel.Types.Common.HighPrecMoney
getOfferDiscountAmount tagGroups =
  Utils.getTag Tag.DISCOUNT_AMOUNT tagGroups >>= readMaybe . T.unpack
