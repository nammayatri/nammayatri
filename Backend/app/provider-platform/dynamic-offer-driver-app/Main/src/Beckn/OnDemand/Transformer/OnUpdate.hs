{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Beckn.OnDemand.Transformer.OnUpdate
  ( buildOnUpdateReqV2,
    mkOnUpdateMessageV2,
  )
where

import qualified Beckn.ACL.Common.Order as Common
import qualified Beckn.OnDemand.Utils.Common as Utils
import qualified Beckn.OnDemand.Utils.OnUpdate as UtilsOU
import qualified Beckn.Types.Core.Taxi.OnUpdate.OnUpdateEvent.OnUpdateEventType as Event
import qualified BecknV2.OnDemand.Enums as EventEnum
import qualified BecknV2.OnDemand.Tags as Tag
import qualified BecknV2.OnDemand.Types as Spec
import qualified BecknV2.OnDemand.Utils.Common as Utils (computeTtlISO8601, mapServiceTierToCategory)
import qualified BecknV2.OnDemand.Utils.Context as CU
import qualified Data.List as List
import qualified Data.Text as T
import qualified Domain.Types.BecknConfig as DBC
import qualified Domain.Types.Booking as DRB
import qualified Domain.Types.BookingUpdateRequest as Fields
import qualified Domain.Types.FarePolicy as FarePolicyD
import qualified Domain.Types.OnUpdate as OU
import qualified Domain.Types.Ride as Fields
import EulerHS.Prelude hiding (id)
import qualified Kernel.Prelude
import qualified Kernel.Types.Beckn.Context as Context
import Kernel.Types.Error
import Kernel.Utils.Common
import SharedLogic.Beckn.Common
import qualified SharedLogic.FarePolicy as SFP
import qualified Storage.CachedQueries.BecknConfig as QBC
import qualified Storage.CachedQueries.ValueAddNP as CQVAN
import qualified Storage.Queries.FareParameters as QFP
import qualified Tools.Fields as Fields

buildOnUpdateReqV2 ::
  (MonadFlow m, EncFlow m r, CacheFlow m r, EsqDBFlow m r) =>
  Context.Action ->
  Context.Domain ->
  Text ->
  Text ->
  BaseUrl ->
  Context.City ->
  Context.Country ->
  DRB.Booking ->
  OU.OnUpdateBuildReq ->
  m Spec.OnUpdateReq
buildOnUpdateReqV2 action domain messageId bppSubscriberId bppUri city country booking req = do
  becknConfig <- QBC.findByMerchantIdDomainAndVehicle booking.providerId "MOBILITY" (Utils.mapServiceTierToCategory booking.vehicleServiceTier) >>= fromMaybeM (InternalError "Beckn Config not found")
  ttl <- becknConfig.onUpdateTTLSec & fromMaybeM (InternalError "Invalid ttl") <&> Utils.computeTtlISO8601
  bapUri <- Kernel.Prelude.parseBaseUrl booking.bapUri
  context <- CU.buildContextV2 action domain messageId (Just booking.transactionId) booking.bapId bapUri (Just bppSubscriberId) (Just bppUri) city country (Just ttl)
  farePolicy <- SFP.getFarePolicyByEstOrQuoteIdWithoutFallback booking.quoteId
  message <- mkOnUpdateMessageV2 booking req farePolicy becknConfig
  pure $
    Spec.OnUpdateReq
      { onUpdateReqError = Nothing,
        onUpdateReqContext = context,
        onUpdateReqMessage = message
      }

mkOnUpdateMessageV2 ::
  (MonadFlow m, EncFlow m r, CacheFlow m r, EsqDBFlow m r) =>
  DRB.Booking ->
  OU.OnUpdateBuildReq ->
  Maybe FarePolicyD.FullFarePolicy ->
  DBC.BecknConfig ->
  m (Maybe Spec.ConfirmReqMessage)
mkOnUpdateMessageV2 booking req mbFarePolicy becknConfig = do
  order <- buildOnUpdateReqOrderV2 booking req mbFarePolicy becknConfig
  pure . Just $
    Spec.ConfirmReqMessage
      { confirmReqMessageOrder = order
      }

buildOnUpdateReqOrderV2 ::
  (MonadFlow m, EncFlow m r, CacheFlow m r, EsqDBFlow m r) =>
  DRB.Booking ->
  OU.OnUpdateBuildReq ->
  Maybe FarePolicyD.FullFarePolicy ->
  DBC.BecknConfig ->
  m Spec.Order
buildOnUpdateReqOrderV2 outerBooking req' mbFarePolicy becknConfig = case req' of
  OU.ScheduledRideAssignedBuildReq req -> Common.tfAssignedReqToOrder req mbFarePolicy becknConfig EventEnum.SCHEDULED_RIDE_ASSIGNED
  OU.RideAssignedBuildReq req -> Common.tfAssignedReqToOrder req mbFarePolicy becknConfig EventEnum.RIDE_ASSIGNED
  OU.RideStartedBuildReq req -> Common.tfStartReqToOrder req mbFarePolicy becknConfig
  OU.RideCompletedBuildReq req -> Common.tfCompleteReqToOrder req mbFarePolicy becknConfig
  OU.BookingCancelledBuildReq req -> Common.tfCancelReqToOrder req becknConfig
  OU.DriverArrivedBuildReq req -> Common.tfArrivedReqToOrder req mbFarePolicy becknConfig
  OU.DriverReachedDestinationBuildReq req -> Common.tfReachedDestinationReqToOrder req
  OU.RideFareUpdatedBuildReq req -> Common.tfRideFareUpdatedReqToOrder req
  OU.DriverNearPickupBuildReq req -> Common.tfNearPickupReqToOrder req
  OU.ReturnTripStartedBuildReq req -> Common.tfReturnTripStartedReqToOrder req
  OU.EstimateRepetitionBuildReq OU.DEstimateRepetitionReq {..} -> do
    let BookingDetails {..} = bookingDetails
    let previousCancellationReasonsTags = UtilsOU.mkPreviousCancellationReasonsTags cancellationSource
    fulfillment <- Utils.mkFulfillmentV2 Nothing Nothing ride booking Nothing Nothing previousCancellationReasonsTags Nothing False False Nothing (Just $ show Event.ESTIMATE_REPETITION) isValueAddNP Nothing False 0 -- TODO::Beckn, decide on fulfillment.state.descriptor.code mapping according to spec-v2
    pure $
      Spec.Order
        { orderDocuments = Nothing,
          orderId = Just booking.id.getId,
          orderFulfillments = Just [fulfillment],
          orderItems =
            Just . List.singleton $
              Spec.Item
                { itemAddOns = Nothing,
                  itemCategoryIds = Just [Utils.tripCategoryToCategoryCode booking.tripCategory],
                  itemCancellationTerms = Nothing,
                  itemId = Just estimateId.getId,
                  itemDescriptor = Nothing,
                  itemFulfillmentIds = Nothing,
                  itemLocationIds = Nothing,
                  itemPaymentIds = Nothing,
                  itemPrice = Nothing,
                  itemTags = Utils.mkRateCardTag Nothing booking.fareParams.customerCancellationDues Nothing booking.estimatedFare booking.fareParams.congestionChargeViaDp (Just . FarePolicyD.fullFarePolicyToFarePolicy =<< mbFarePolicy) Nothing Nothing Nothing (not $ null booking.stops)
                },
          orderBilling = Nothing,
          orderCancellation = Nothing,
          orderCancellationTerms = Nothing,
          orderPayments = Utils.tfPayments booking bookingDetails.merchant becknConfig bookingDetails.paymentMethodInfo,
          orderProvider = Nothing,
          orderQuote = Nothing,
          orderTags = Nothing,
          orderStatus = Nothing,
          orderCreatedAt = Just booking.createdAt,
          orderUpdatedAt = Just booking.updatedAt
        }
  OU.NewMessageBuildReq OU.DNewMessageReq {..} -> do
    let BookingDetails {..} = bookingDetails
    let newMessageTags = UtilsOU.mkNewMessageTags message
    fulfillment <- Utils.mkFulfillmentV2 (Just driver) (Just driverStats) ride booking (Just vehicle) Nothing newMessageTags Nothing False False Nothing (Just $ show Event.NEW_MESSAGE) isValueAddNP Nothing False 0 -- TODO::Beckn, decide on fulfillment.state.descriptor.code mapping according to spec-v2
    pure $
      Spec.Order
        { orderDocuments = Nothing,
          orderId = Just ride.bookingId.getId,
          orderFulfillments = Just [fulfillment],
          orderBilling = Nothing,
          orderCancellation = Nothing,
          orderCancellationTerms = Nothing,
          orderItems = Nothing,
          orderPayments = Nothing,
          orderProvider = Nothing,
          orderQuote = Nothing,
          orderTags = Nothing,
          orderStatus = Nothing,
          orderCreatedAt = Just booking.createdAt,
          orderUpdatedAt = Just booking.updatedAt
        }
  OU.SafetyAlertBuildReq OU.DSafetyAlertReq {..} -> do
    let BookingDetails {..} = bookingDetails
    let safetyAlertTags = UtilsOU.mkSafetyAlertTags (readMaybe (T.unpack reason))
    fulfillment <- Utils.mkFulfillmentV2 Nothing Nothing ride booking Nothing Nothing safetyAlertTags Nothing False False Nothing (Just $ show Event.SAFETY_ALERT) isValueAddNP Nothing False 0 -- TODO::Beckn, decide on fulfillment.state.descriptor.code mapping according to spec-v2
    pure $
      Spec.Order
        { orderDocuments = Nothing,
          orderId = Just ride.bookingId.getId,
          orderFulfillments = Just [fulfillment],
          orderBilling = Nothing,
          orderCancellation = Nothing,
          orderCancellationTerms = Nothing,
          orderItems = Nothing,
          orderPayments = Nothing,
          orderProvider = Nothing,
          orderQuote = Nothing,
          orderTags = Nothing,
          orderStatus = Nothing,
          orderCreatedAt = Just booking.createdAt,
          orderUpdatedAt = Just booking.updatedAt
        }
  OU.PhoneCallRequestBuildReq OU.DPhoneCallRequestReq {..} -> do
    let BookingDetails {..} = bookingDetails
    fulfillment <- Utils.mkFulfillmentV2 Nothing Nothing ride booking Nothing Nothing Nothing Nothing False False Nothing (Just $ show Event.PHONE_CALL_REQUEST) isValueAddNP Nothing False 0
    pure $
      Spec.Order
        { orderDocuments = Nothing,
          orderId = Just ride.bookingId.getId,
          orderFulfillments = Just [fulfillment],
          orderBilling = Nothing,
          orderCancellation = Nothing,
          orderCancellationTerms = Nothing,
          orderItems = Nothing,
          orderPayments = Nothing,
          orderProvider = Nothing,
          orderQuote = Nothing,
          orderTags = Nothing,
          orderStatus = Nothing,
          orderCreatedAt = Just booking.createdAt,
          orderUpdatedAt = Just booking.updatedAt
        }
  OU.PhoneCallCompletedBuildReq OU.DPhoneCallCompletedReq {..} -> do
    let BookingDetails {..} = bookingDetails
    fulfillment <- Utils.mkFulfillmentV2 Nothing Nothing ride booking Nothing Nothing Nothing Nothing False False Nothing (Just $ show Event.PHONE_CALL_COMPLETED) isValueAddNP Nothing False 0
    pure $
      Spec.Order
        { orderDocuments = Nothing,
          orderId = Just ride.bookingId.getId,
          orderFulfillments = Just [fulfillment],
          orderBilling = Nothing,
          orderCancellation = Nothing,
          orderCancellationTerms = Nothing,
          orderItems = Nothing,
          orderPayments = Nothing,
          orderProvider = Nothing,
          orderQuote = Nothing,
          orderTags = Nothing,
          orderStatus = Nothing,
          orderCreatedAt = Just booking.createdAt,
          orderUpdatedAt = Just booking.updatedAt
        }
  OU.StopArrivedBuildReq OU.DStopArrivedBuildReq {..} -> do
    let BookingDetails {..} = bookingDetails
    fulfillment <- Utils.mkFulfillmentV2 Nothing Nothing ride booking Nothing Nothing Nothing Nothing False False Nothing (Just $ show Event.STOP_ARRIVED) isValueAddNP Nothing False 0
    pure $
      Spec.Order
        { orderDocuments = Nothing,
          orderId = Just ride.bookingId.getId,
          orderFulfillments = Just [fulfillment],
          orderBilling = Nothing,
          orderCancellation = Nothing,
          orderCancellationTerms = Nothing,
          orderItems = Nothing,
          orderPayments = Nothing,
          orderProvider = Nothing,
          orderQuote = Nothing,
          orderTags = Nothing,
          orderStatus = Nothing,
          orderCreatedAt = Just booking.createdAt,
          orderUpdatedAt = Just booking.updatedAt
        }
  OU.StopsUpdatedBuildReq OU.DStopsUpdatedBuildReq {..} -> do
    let BookingDetails {..} = bookingDetails
    fulfillment <- Utils.mkFulfillmentV2 Nothing Nothing ride booking Nothing Nothing Nothing Nothing False False Nothing (Just $ show EventEnum.STOPS_UPDATED) isValueAddNP Nothing False 0
    let lastOrder = (.order) <$> Kernel.Prelude.listToMaybe (reverse stops)
        mkUpdatedStop parentOrder stop =
          (Utils.mkIntermediateStop stop.location stop.order parentOrder)
            { Spec.stopType = Just $ show (if Just stop.order == lastOrder then EventEnum.END else EventEnum.INTERMEDIATE_STOP),
              Spec.stopTime = stop.reachedAt <&> \reachedAt -> Spec.Time {timeTimestamp = Just reachedAt, timeDuration = Nothing}
            }
        stopsUpdatedTags =
          [ Tag.getFullTagGroup
              Tag.UPDATE_DETAILS
              [Tag.getFullTag Tag.STOPS_VERSION (Just . T.pack $ show stopsVersion)]
          ]
    pure $
      Spec.Order
        { orderDocuments = Nothing,
          orderId = Just ride.bookingId.getId,
          orderFulfillments = Just [fulfillment {Spec.fulfillmentStops = Just $ zipWith mkUpdatedStop (0 : map (.order) stops) stops}],
          orderBilling = Nothing,
          orderCancellation = Nothing,
          orderCancellationTerms = Nothing,
          orderItems = Nothing,
          orderPayments = Nothing,
          orderProvider = Nothing,
          orderQuote = Nothing,
          orderTags = Just stopsUpdatedTags,
          orderStatus = Nothing,
          orderCreatedAt = Just booking.createdAt,
          orderUpdatedAt = Just booking.updatedAt
        }
  OU.EditDestinationUpdate OU.DEditDestinationUpdateReq {..} -> do
    let booking = outerBooking
    fareParameters <- QFP.findById bookingUpdateReqDetails.fareParamsId >>= fromMaybeM (InternalError "Fare Parameters not found")
    let farePolicy = FarePolicyD.fullFarePolicyToFarePolicy <$> mbFarePolicy
        statusCode = case updateType of
          OU.SOFT_UPDATE -> show EventEnum.SOFT_UPDATE
          OU.CONFIRM_UPDATE -> show EventEnum.CONFIRM_UPDATE
    now <- getCurrentTime
    -- The fare preview tells the BAP how long the request stays valid (confirm + driver answer), so it can
    -- stop waiting without the push. BAPs that don't read quote.ttl ignore it.
    let secondsLeft = max 0 (floor (diffUTCTime bookingUpdateReqDetails.validTill now)) :: Int
        withValidityTtl = case updateType of
          OU.SOFT_UPDATE -> fmap (\quotation -> quotation {Spec.quotationTtl = Just (Utils.computeTtlISO8601 secondsLeft)})
          OU.CONFIRM_UPDATE -> identity
    case bookingDetails of
      Just BookingDetails {ride, driver, driverStats, vehicle, paymentMethodInfo, paymentUrl, bppConfig, merchant, isValueAddNP} -> do
        let (items, quote, payment) = case updateType of
              OU.SOFT_UPDATE -> do
                let items' = Utils.tfItemsSoftUpdate booking merchant.shortId.getShortId bookingUpdateReqDetails.estimatedDistance farePolicy Nothing bookingUpdateReqDetails ride.id.getId
                    quote' = withValidityTtl $ Utils.tfQuotationSU isValueAddNP fareParameters bookingUpdateReqDetails.estimatedFare
                    payment' = Utils.withBapPaymentStatus booking.paymentStatus $ UtilsOU.mkPaymentParamsSoftUpdate paymentMethodInfo paymentUrl merchant bppConfig bookingUpdateReqDetails.estimatedFare fareParameters.currency
                (items', quote', payment')
              OU.CONFIRM_UPDATE -> do
                let items' = Utils.tfItems booking merchant.shortId.getShortId booking.estimatedDistance farePolicy Nothing
                    quote' = Utils.tfQuotation isValueAddNP booking
                    payment' = UtilsOU.mkPaymentParams paymentMethodInfo paymentUrl merchant bppConfig booking
                (items', quote', payment')
        fulfillment <- case updateType of
          OU.SOFT_UPDATE -> do
            newDestination' <- newDestination & fromMaybeM (InternalError "New Destination not found for SOFT UPDATE")
            let updateDetailsTagGroup = if isValueAddNP then UtilsOU.mkSoftUpdateTags bookingUpdateReqDetails.estimatedDistance bookingUpdateReqDetails.discountAmount else Nothing
                personTag = if isValueAddNP then Utils.mkLocationTagGroupV2 currentLocation else Nothing
            Utils.mkFulfillmentV2SoftUpdate (Just driver) (Just driverStats) ride booking (Just vehicle) Nothing updateDetailsTagGroup personTag False False Nothing Nothing isValueAddNP newDestination' False 0
          OU.CONFIRM_UPDATE -> Utils.mkFulfillmentV2 (Just driver) (Just driverStats) ride booking (Just vehicle) Nothing (if isValueAddNP then UtilsOU.mkConfirmUpdateTags ride.discountAmount else Nothing) Nothing False False Nothing Nothing isValueAddNP Nothing False 0
        pure $
          Spec.Order
            { orderDocuments = Nothing,
              orderId = Just $ booking.id.getId,
              orderTags = Nothing,
              orderStatus = Just statusCode,
              orderFulfillments = Just [fulfillment],
              orderBilling = Nothing,
              orderCancellation = Nothing,
              orderCancellationTerms = Nothing,
              orderItems = items,
              orderPayments = Just [payment],
              orderProvider = Utils.tfProvider (Just merchant) becknConfig,
              orderQuote = quote,
              orderCreatedAt = Just booking.createdAt,
              orderUpdatedAt = Just booking.updatedAt
            }
      Nothing -> do
        isValueAddNP <- CQVAN.isValueAddNP booking.bapId
        let distanceTagGroups = case updateType of
              OU.SOFT_UPDATE -> UtilsOU.mkSoftUpdateTags bookingUpdateReqDetails.estimatedDistance bookingUpdateReqDetails.discountAmount
              OU.CONFIRM_UPDATE -> UtilsOU.mkConfirmUpdateTags booking.discountAmount
            quote = withValidityTtl $ Utils.tfQuotationSU isValueAddNP fareParameters bookingUpdateReqDetails.estimatedFare
            fulfillment =
              Spec.Fulfillment
                { fulfillmentId = Nothing,
                  fulfillmentAgent = Nothing,
                  fulfillmentCustomer = Nothing,
                  fulfillmentState =
                    Just $
                      Spec.FulfillmentState
                        { fulfillmentStateDescriptor =
                            Just $
                              Spec.Descriptor
                                { descriptorLongDesc = Nothing,
                                  descriptorCode = Just statusCode,
                                  descriptorName = Nothing,
                                  descriptorShortDesc = Nothing
                                }
                        },
                  fulfillmentStops = Nothing,
                  fulfillmentTags = distanceTagGroups,
                  fulfillmentType = Nothing,
                  fulfillmentVehicle = Nothing
                }
        mbProvider <- Utils.tfProviderM becknConfig
        pure $
          Spec.Order
            { orderDocuments = Nothing,
              orderId = Just $ booking.id.getId,
              orderTags = Nothing,
              orderStatus = Just statusCode,
              orderFulfillments = Just [fulfillment],
              orderBilling = Nothing,
              orderCancellation = Nothing,
              orderCancellationTerms = Nothing,
              orderItems = Nothing,
              orderPayments = Nothing,
              orderProvider = mbProvider,
              orderQuote = quote,
              orderCreatedAt = Just booking.createdAt,
              orderUpdatedAt = Just booking.updatedAt
            }
  OU.QuoteRepetitionBuildReq OU.DQuoteRepetitionReq {..} -> do
    let BookingDetails {..} = bookingDetails
    let previousCancellationReasonsTags = UtilsOU.mkPreviousCancellationReasonsTags cancellationSource
    fulfillment <- Utils.mkFulfillmentV2 Nothing Nothing ride booking Nothing Nothing previousCancellationReasonsTags Nothing False False Nothing (Just $ show Event.QUOTE_REPETITION) isValueAddNP Nothing False 0
    pure $
      Spec.Order
        { orderDocuments = Nothing,
          orderId = Just booking.id.getId,
          orderFulfillments = Just [fulfillment],
          orderItems =
            Just . List.singleton $
              Spec.Item
                { itemAddOns = Nothing,
                  itemCategoryIds = Just [Utils.tripCategoryToCategoryCode booking.tripCategory],
                  itemCancellationTerms = Nothing,
                  itemId = Just newBookingId.getId,
                  itemDescriptor = Nothing,
                  itemFulfillmentIds = Nothing,
                  itemLocationIds = Nothing,
                  itemPaymentIds = Nothing,
                  itemPrice = Nothing,
                  itemTags = Utils.mkRateCardTag Nothing booking.fareParams.customerCancellationDues Nothing booking.estimatedFare booking.fareParams.congestionChargeViaDp (Just . FarePolicyD.fullFarePolicyToFarePolicy =<< mbFarePolicy) Nothing Nothing Nothing (not $ null booking.stops)
                },
          orderBilling = Nothing,
          orderCancellation = Nothing,
          orderCancellationTerms = Nothing,
          orderPayments = Utils.tfPayments booking bookingDetails.merchant becknConfig bookingDetails.paymentMethodInfo,
          orderProvider = Nothing,
          orderQuote = Nothing,
          orderTags = Nothing,
          orderStatus = Nothing,
          orderCreatedAt = Just booking.createdAt,
          orderUpdatedAt = Just booking.updatedAt
        }
  OU.RideBookingReallocationBuildReq OU.DBookingReallocationReq {..} -> do
    let BookingDetails {..} = bookingDetails
    let previousCancellationReasonsTags = UtilsOU.mkPreviousCancellationReasonsTags cancellationSource
    -- NY BAP handles a custom AWAITING_REALLOCATION state; 3rd-party BAPs get spec-native RIDE_CONFIRMED + null driver
    let reallocationState = if isValueAddNP then EventEnum.AWAITING_REALLOCATION else EventEnum.RIDE_CONFIRMED
    fulfillment <- Utils.mkFulfillmentV2Detached Nothing Nothing ride booking Nothing Nothing previousCancellationReasonsTags Nothing False False Nothing (Just $ show reallocationState) isValueAddNP Nothing False 0
    pure $
      Spec.Order
        { orderDocuments = Nothing,
          orderId = Just booking.id.getId,
          orderFulfillments = Just [fulfillment],
          orderBilling = Nothing,
          orderCancellation = Nothing,
          orderCancellationTerms = Nothing,
          orderItems = Nothing,
          orderPayments = Nothing,
          orderProvider = Nothing,
          orderQuote = Nothing,
          orderTags = Nothing,
          orderStatus = Nothing,
          orderCreatedAt = Just booking.createdAt,
          orderUpdatedAt = Just booking.updatedAt
        }
  OU.TollCrossedBuildReq OU.DTollCrossedBuildReq {..} -> do
    let BookingDetails {..} = bookingDetails
    fulfillment <- Utils.mkFulfillmentV2 Nothing Nothing ride booking Nothing Nothing Nothing Nothing False False Nothing (Just $ show Event.TOLL_CROSSED) isValueAddNP Nothing False 0
    pure $
      Spec.Order
        { orderDocuments = Nothing,
          orderId = Just ride.bookingId.getId,
          orderFulfillments = Just [fulfillment],
          orderBilling = Nothing,
          orderCancellation = Nothing,
          orderCancellationTerms = Nothing,
          orderItems = Nothing,
          orderPayments = Nothing,
          orderProvider = Nothing,
          orderQuote = Nothing,
          orderTags = Nothing,
          orderStatus = Nothing,
          orderCreatedAt = Just booking.createdAt,
          orderUpdatedAt = Just booking.updatedAt
        }
  OU.RideEstimatedEndTimeRangeBuildReq OU.DRideEstimatedEndTimeRangeReq {..} -> do
    let BookingDetails {..} = bookingDetails
    let estimatedEndTimeRangeTagGroup = Utils.mkEstimatedEndTimeRangeTagGroupV2 ride.estimatedEndTimeRange
    fulfillment <- Utils.mkFulfillmentV2 Nothing Nothing ride booking Nothing Nothing estimatedEndTimeRangeTagGroup Nothing False False Nothing (Just $ show Event.ESTIMATED_END_TIME_RANGE_UPDATED) isValueAddNP Nothing False 0
    pure $
      Spec.Order
        { orderDocuments = Nothing,
          orderId = Just ride.bookingId.getId,
          orderFulfillments = Just [fulfillment],
          orderBilling = Nothing,
          orderCancellation = Nothing,
          orderCancellationTerms = Nothing,
          orderItems = Nothing,
          orderPayments = Nothing,
          orderProvider = Nothing,
          orderQuote = Nothing,
          orderTags = Nothing,
          orderStatus = Nothing,
          orderCreatedAt = Just booking.createdAt,
          orderUpdatedAt = Just booking.updatedAt
        }
  OU.ParcelImageUploadedBuildReq OU.DParcelImageUploadedReq {..} -> do
    let BookingDetails {..} = bookingDetails
    let parcelImageUploadedTag = Utils.mkParcelImageUploadedTag
    fulfillment <- Utils.mkFulfillmentV2 Nothing Nothing ride booking Nothing Nothing parcelImageUploadedTag Nothing False False Nothing (Just $ show Event.PARCEL_IMAGE_UPLOADED) isValueAddNP Nothing False 0
    pure $
      Spec.Order
        { orderDocuments = Nothing,
          orderId = Just ride.bookingId.getId,
          orderFulfillments = Just [fulfillment],
          orderBilling = Nothing,
          orderCancellation = Nothing,
          orderCancellationTerms = Nothing,
          orderItems = Nothing,
          orderPayments = Nothing,
          orderProvider = Nothing,
          orderQuote = Nothing,
          orderTags = Nothing,
          orderStatus = Nothing,
          orderCreatedAt = Just booking.createdAt,
          orderUpdatedAt = Just booking.updatedAt
        }
  OU.ChangeServiceTierBuildReq OU.DChangeServiceTierReq {..} -> do
    isValueAddNP <- CQVAN.isValueAddNP outerBooking.bapId
    let changeServiceTierTags =
          [ Tag.getFullTagGroup
              Tag.CHANGE_SERVICE_TIER_DETAILS
              [ Tag.getFullTag Tag.NEW_VEHICLE_SERVICE_TIER (Just . T.pack $ show newVehicleServiceTier)
              ]
          ]
    pure $
      Spec.Order
        { orderDocuments = Nothing,
          orderId = Just bookingId.getId,
          orderItems =
            Just
              [ Spec.Item
                  { itemAddOns = Nothing,
                    itemCategoryIds = Nothing,
                    itemCancellationTerms = Nothing,
                    itemDescriptor = Nothing,
                    itemFulfillmentIds = Nothing,
                    itemId = Just bppQuoteId,
                    itemLocationIds = Nothing,
                    itemPaymentIds = Nothing,
                    itemPrice = Nothing,
                    itemTags = Nothing
                  }
              ],
          orderFulfillments =
            Just
              [ Spec.Fulfillment
                  { fulfillmentId = Nothing,
                    fulfillmentAgent = Nothing,
                    fulfillmentCustomer = Nothing,
                    fulfillmentState =
                      Just $
                        Spec.FulfillmentState
                          { fulfillmentStateDescriptor =
                              Just $
                                Spec.Descriptor
                                  { descriptorLongDesc = Nothing,
                                    descriptorCode = Just $ show EventEnum.CHANGE_SERVICE_TIER,
                                    descriptorName = Nothing,
                                    descriptorShortDesc = Nothing
                                  }
                          },
                    fulfillmentStops = Nothing,
                    fulfillmentTags = Nothing,
                    fulfillmentType = Nothing,
                    fulfillmentVehicle = Nothing
                  }
              ],
          orderBilling = Nothing,
          orderCancellation = Nothing,
          orderCancellationTerms = Nothing,
          orderPayments = Nothing,
          orderProvider = Nothing,
          orderQuote =
            Just $
              Spec.Quotation
                { quotationBreakup = Utils.mkQuotationBreakup isValueAddNP fareParams,
                  quotationPrice =
                    Just $
                      Spec.Price
                        { priceComputedValue = Just $ show newEstimatedFare,
                          priceCurrency = Just (show fareParams.currency),
                          priceMaximumValue = Nothing,
                          priceMinimumValue = Nothing,
                          priceOfferedValue = Nothing,
                          priceValue = Just $ show newEstimatedFare
                        },
                  quotationTtl = Nothing
                },
          orderTags = Just (changeServiceTierTags <> fromMaybe [] (UtilsOU.mkConfirmUpdateTags discountAmount)),
          orderStatus = Nothing,
          orderCreatedAt = Nothing,
          orderUpdatedAt = Nothing
        }
  OU.AcUpgradeBuildReq OU.DAcUpgradeReq {..} -> do
    isValueAddNP <- CQVAN.isValueAddNP booking.bapId
    now <- getCurrentTime
    let statusCode = case updateType of
          OU.SOFT_UPDATE -> show EventEnum.SOFT_UPDATE
          OU.CONFIRM_UPDATE -> show EventEnum.CONFIRM_UPDATE
        -- The fare preview says how long the request stays valid (rider confirm + driver answer).
        secondsLeft = max 0 (floor (diffUTCTime bookingUpdateReq.validTill now)) :: Int
        acUpgradeTags =
          [ Tag.getFullTagGroup
              Tag.AC_UPGRADE_DETAILS
              [Tag.getFullTag Tag.AC_UPGRADE_CHARGE (Just . T.pack $ show acUpgradeCharge)]
          ]
    pure $
      Spec.Order
        { orderDocuments = Nothing,
          orderId = Just booking.id.getId,
          orderItems = Nothing,
          orderFulfillments =
            Just
              [ Spec.Fulfillment
                  { fulfillmentId = Just rideId,
                    fulfillmentAgent = Nothing,
                    fulfillmentCustomer = Nothing,
                    fulfillmentState =
                      Just $
                        Spec.FulfillmentState
                          { fulfillmentStateDescriptor =
                              Just $
                                Spec.Descriptor
                                  { descriptorLongDesc = Nothing,
                                    descriptorCode = Just $ show EventEnum.AC_UPGRADE,
                                    descriptorName = Nothing,
                                    descriptorShortDesc = Nothing
                                  }
                          },
                    fulfillmentStops = Nothing,
                    fulfillmentTags = Nothing,
                    fulfillmentType = Nothing,
                    fulfillmentVehicle = Nothing
                  }
              ],
          orderBilling = Nothing,
          orderCancellation = Nothing,
          orderCancellationTerms = Nothing,
          orderPayments = Nothing,
          orderProvider = Nothing,
          orderQuote =
            Just $
              Spec.Quotation
                { quotationBreakup = Utils.mkQuotationBreakup isValueAddNP fareParams,
                  quotationPrice =
                    Just $
                      Spec.Price
                        { priceComputedValue = Just $ show bookingUpdateReq.estimatedFare,
                          priceCurrency = Just (show fareParams.currency),
                          priceMaximumValue = Nothing,
                          priceMinimumValue = Nothing,
                          priceOfferedValue = Nothing,
                          priceValue = Just $ show bookingUpdateReq.estimatedFare
                        },
                  quotationTtl = case updateType of
                    OU.SOFT_UPDATE -> Just (Utils.computeTtlISO8601 secondsLeft)
                    OU.CONFIRM_UPDATE -> Nothing
                },
          orderTags = Just acUpgradeTags,
          orderStatus = Just statusCode,
          orderCreatedAt = Just booking.createdAt,
          orderUpdatedAt = Just booking.updatedAt
        }
  OU.AddBaggageBuildReq OU.DAddBaggageReq {..} -> do
    isValueAddNP <- CQVAN.isValueAddNP outerBooking.bapId
    let addBaggageTags =
          [ Tag.getFullTagGroup
              Tag.SEARCH_REQUEST_INFO
              [ Tag.getFullTag Tag.NUMBER_OF_LUGGAGE (Just . T.pack $ show numberOfLuggages)
              ]
          ]
    pure $
      Spec.Order
        { orderDocuments = Nothing,
          orderId = Just bookingId.getId,
          orderItems = Nothing,
          orderFulfillments =
            Just
              [ Spec.Fulfillment
                  { fulfillmentId = Nothing,
                    fulfillmentAgent = Nothing,
                    fulfillmentCustomer = Nothing,
                    fulfillmentState =
                      Just $
                        Spec.FulfillmentState
                          { fulfillmentStateDescriptor =
                              Just $
                                Spec.Descriptor
                                  { descriptorLongDesc = Nothing,
                                    descriptorCode = Just $ show EventEnum.ADD_BAGGAGE,
                                    descriptorName = Nothing,
                                    descriptorShortDesc = Nothing
                                  }
                          },
                    fulfillmentStops = Nothing,
                    fulfillmentTags = Nothing,
                    fulfillmentType = Nothing,
                    fulfillmentVehicle = Nothing
                  }
              ],
          orderBilling = Nothing,
          orderCancellation = Nothing,
          orderCancellationTerms = Nothing,
          orderPayments = Nothing,
          orderProvider = Nothing,
          orderQuote =
            Just $
              Spec.Quotation
                { quotationBreakup = Utils.mkQuotationBreakup isValueAddNP fareParams,
                  quotationPrice =
                    Just $
                      Spec.Price
                        { priceComputedValue = Just $ show newEstimatedFare,
                          priceCurrency = Just (show fareParams.currency),
                          priceMaximumValue = Nothing,
                          priceMinimumValue = Nothing,
                          priceOfferedValue = Nothing,
                          priceValue = Just $ show newEstimatedFare
                        },
                  quotationTtl = Nothing
                },
          orderTags = Just addBaggageTags,
          orderStatus = Nothing,
          orderCreatedAt = Nothing,
          orderUpdatedAt = Nothing
        }
