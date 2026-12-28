{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Beckn.ACL.OnUpdate
  ( buildOnUpdateReqV2,
  )
where

import qualified Beckn.ACL.Common as Common
import qualified Beckn.OnDemand.Utils.Common as Utils
import qualified BecknV2.OnDemand.Enums as Enums
import qualified BecknV2.OnDemand.Tags as Tag
import qualified BecknV2.OnDemand.Types as Spec
import qualified BecknV2.OnDemand.Utils.Common as Utils
import qualified BecknV2.OnDemand.Utils.Context as ContextV2
import qualified BecknV2.Utils as Utils
import Data.Maybe (listToMaybe)
import qualified Data.Text as T
import qualified Domain.Action.Beckn.OnUpdate as DOnUpdate
import Domain.Types.LocationAddress (LocationAddress (..))
import EulerHS.Prelude hiding (state)
import qualified Kernel.External.Maps as Maps
import qualified Kernel.Types.Beckn.Context as Context
import qualified Kernel.Types.Beckn.DecimalValue as DecimalValue
import Kernel.Types.Id
import Kernel.Utils.Common
import Tools.Error (GenericError (InvalidRequest))

buildOnUpdateReqV2 ::
  ( HasFlowEnv m r '["_version" ::: Text],
    EsqDBFlow m r,
    CacheFlow m r
  ) =>
  Spec.OnUpdateReq ->
  m (Maybe DOnUpdate.OnUpdateReq)
buildOnUpdateReqV2 req = do
  ContextV2.validateContext Context.ON_UPDATE $ req.onUpdateReqContext
  transactionId <- Utils.getTransactionId req.onUpdateReqContext
  messageId <- Utils.getMessageId req.onUpdateReqContext
  bppUri <- Utils.getContextBppUri req.onUpdateReqContext
  handleErrorV2 req messageId $ \message -> do
    parseEventV2 transactionId messageId bppUri message.confirmReqMessageOrder

handleErrorV2 ::
  (MonadFlow m) =>
  Spec.OnUpdateReq ->
  Text ->
  (Spec.ConfirmReqMessage -> m DOnUpdate.OnUpdateReq) ->
  m (Maybe DOnUpdate.OnUpdateReq)
handleErrorV2 req messageId action = do
  case req.onUpdateReqMessage of
    Just onUpdMsg -> Just <$> action onUpdMsg
    Nothing -> case req.onUpdateReqError of
      Just err -> do
        logTagError "on_update req" $ "on_update error: " <> show err
        case (err.errorMessage, err.errorCode) of
          (Just errorMessage, Just errorCode) ->
            return $ Just $ DOnUpdate.OUEditDestError DOnUpdate.EditDestErrorReq {messageId, errorMessage, errorCode}
          (_, _) -> pure Nothing
      Nothing -> do
        logTagError "on_update req" "on_update message object is not present without any error."
        pure Nothing

parseEventV2 :: (MonadFlow m, CacheFlow m r) => Text -> Text -> Maybe BaseUrl -> Spec.Order -> m DOnUpdate.OnUpdateReq
parseEventV2 transactionId messageId bppUri order = do
  let eventCode = order.orderFulfillments >>= listToMaybe >>= (.fulfillmentState) >>= (.fulfillmentStateDescriptor) >>= (.descriptorCode)
  case order.orderStatus of
    -- An AC upgrade answers on the same statuses as an edit, with its own event code.
    Just status | status `elem` ["SOFT_UPDATE", "CONFIRM_UPDATE"] && eventCode == Just (show Enums.AC_UPGRADE) -> parseAcUpgradeUpdate (status == "CONFIRM_UPDATE") order messageId
    Just "SOFT_UPDATE" -> do
      editDestinationReq <- parseEditDestinationSoftUpdate transactionId order messageId
      return editDestinationReq
    Just "CONFIRM_UPDATE" -> do
      confirmUpdateReq <- parseEditDestinationConfirmUpdate transactionId order messageId
      return confirmUpdateReq
    _ -> do
      eventType <-
        order.orderFulfillments
          >>= listToMaybe
          >>= (.fulfillmentState)
          >>= (.fulfillmentStateDescriptor)
          >>= (.descriptorCode)
          & fromMaybeM (InvalidRequest "Event type is not present in OnUpdateReq.")

      -- TODO::Beckn, fix this codes after correct v2-spec mapping
      case eventType of
        "SCHEDULED_RIDE_ASSIGNED" -> do
          assignedReq <- Common.parseRideAssignedEvent order messageId transactionId bppUri
          return $ DOnUpdate.OUScheduledRideAssignedReq assignedReq
        "RIDE_ASSIGNED" -> do
          assignedReq <- Common.parseRideAssignedEvent order messageId transactionId bppUri
          return $ DOnUpdate.OURideAssignedReq assignedReq
        "RIDE_CONFIRMED" -> do
          -- ONDC v2.1.0: handle phased confirmation
          assignedReq <- Common.parseRideAssignedEvent order messageId transactionId bppUri
          return $ DOnUpdate.OURideAssignedReq assignedReq
        "RIDE_ARRIVED_PICKUP" -> do
          arrivedReq <- Common.parseDriverArrivedEvent order messageId transactionId
          return $ DOnUpdate.OUDriverArrivedReq arrivedReq
        "RIDE_STARTED" -> do
          startedReq <- Common.parseRideStartedEvent order messageId transactionId
          return $ DOnUpdate.OURideStartedReq startedReq
        "RIDE_ENDED" -> do
          completedReq <- Common.parseRideCompletedEvent order messageId transactionId
          return $ DOnUpdate.OURideCompletedReq completedReq
        "RIDE_CANCELLED" -> do
          cancelledReq <- Common.parseBookingCancelledEvent order messageId transactionId
          return $ DOnUpdate.OUBookingCancelledReq cancelledReq
        "ESTIMATE_REPETITION" -> parseEstimateRepetitionEvent transactionId order
        "QUOTE_REPETITION" -> parseQuoteRepetitionEvent transactionId order
        "AWAITING_REALLOCATION" -> parseBookingReallocationEvent transactionId order
        "NEW_MESSAGE" -> parseNewMessageEvent transactionId order
        "SAFETY_ALERT" -> parseSafetyAlertEvent transactionId order
        "PHONE_CALL_REQUEST" -> return $ DOnUpdate.OUPhoneCallRequestEventReq $ DOnUpdate.PhoneCallRequestEventReq transactionId
        "PHONE_CALL_COMPLETED" -> return $ DOnUpdate.OUPhoneCallCompletedEventReq $ DOnUpdate.PhoneCallCompletedEventReq transactionId
        "STOP_ARRIVED" -> parseStopArrivedEvent transactionId order
        "STOPS_UPDATED" -> parseStopsUpdatedEvent order
        "TOLL_CROSSED" -> return $ DOnUpdate.OUTollCrossedEventReq $ DOnUpdate.TollCrossedEventReq transactionId
        "DRIVER_REACHED_DESTINATION" -> parseDriverReachedDestinationEvent order
        "DRIVER_NEAR_PICKUP" -> parseDriverNearPickupEvent order
        "RIDE_FARE_UPDATED" -> parseRideFareUpdatedEvent order
        "RETURN_TRIP_STARTED" -> parseReturnTripStartedEvent order
        "ESTIMATED_END_TIME_RANGE_UPDATED" -> parseEstimatedEndTimeRangeUpdatedEvent order
        "PARCEL_IMAGE_UPLOADED" -> parseParcelImageUploaded order
        "CHANGE_SERVICE_TIER" -> parseChangeServiceTierEvent transactionId order
        "ADD_BAGGAGE" -> parseAddBaggageEvent transactionId order
        _ -> throwError $ InvalidRequest $ "Invalid event type: " <> eventType

parseNewMessageEvent :: (MonadFlow m) => Text -> Spec.Order -> m DOnUpdate.OnUpdateReq
parseNewMessageEvent transactionId order = do
  bppBookingId <- order.orderId & fromMaybeM (InvalidRequest "order_id is not present in NewMessage Event.")
  bppRideId <- order.orderFulfillments >>= listToMaybe >>= (.fulfillmentId) & fromMaybeM (InvalidRequest "fulfillment_id is not present in NewMessage Event.")
  tagGroups <- order.orderFulfillments >>= listToMaybe >>= (.fulfillmentTags) & fromMaybeM (InvalidRequest "fulfillment.tags is not present in NewMessage Event.")
  message <- Utils.getTag Tag.MESSAGE (Just tagGroups) & fromMaybeM (InvalidRequest "driver_new_message tag is not present in NewMessage Event.")
  return $
    DOnUpdate.OUNewMessageReq $
      DOnUpdate.NewMessageReq
        { bppBookingId = Id bppBookingId,
          bppRideId = Id bppRideId,
          message = message,
          transactionId
        }

parseEstimateRepetitionEvent :: (MonadFlow m) => Text -> Spec.Order -> m DOnUpdate.OnUpdateReq
parseEstimateRepetitionEvent transactionId order = do
  bppEstimateId <- order.orderItems >>= listToMaybe >>= (.itemId) & fromMaybeM (InvalidRequest "order_id is not present in EstimateRepetition Event.")
  bppBookingId <- order.orderId & fromMaybeM (InvalidRequest "order_id is not present in EstimateRepetition Event.")
  bppRideId <- order.orderFulfillments >>= listToMaybe >>= (.fulfillmentId) & fromMaybeM (InvalidRequest "fulfillment_id is not present in EstimateRepetition Event.")
  tagGroups <- order.orderFulfillments >>= listToMaybe >>= (.fulfillmentTags) & fromMaybeM (InvalidRequest "fulfillment.tags is not present in EstimateRepetition Event.")
  cancellationSource <- Utils.getTag Tag.CANCELLATION_REASON (Just tagGroups) & fromMaybeM (InvalidRequest "previous_cancellation_reasons tag is not present in EstimateRepetition Event.")
  return $
    DOnUpdate.OUEstimateRepetitionReq
      DOnUpdate.EstimateRepetitionReq
        { searchRequestId = Id transactionId,
          bppEstimateId = Id bppEstimateId,
          bppBookingId = Id bppBookingId,
          bppRideId = Id bppRideId,
          cancellationSource = Utils.castCancellationSourceV2 cancellationSource
        }

parseQuoteRepetitionEvent :: (MonadFlow m) => Text -> Spec.Order -> m DOnUpdate.OnUpdateReq
parseQuoteRepetitionEvent transactionId order = do
  newBppBookingId <- order.orderItems >>= listToMaybe >>= (.itemId) & fromMaybeM (InvalidRequest "order_id is not present in QuoteRepetition Event.")
  bppBookingId <- order.orderId & fromMaybeM (InvalidRequest "order_id is not present in QuoteRepetition Event.")
  bppRideId <- order.orderFulfillments >>= listToMaybe >>= (.fulfillmentId) & fromMaybeM (InvalidRequest "fulfillment_id is not present in QuoteRepetition Event.")
  tagGroups <- order.orderFulfillments >>= listToMaybe >>= (.fulfillmentTags) & fromMaybeM (InvalidRequest "fulfillment.tags is not present in QuoteRepetition Event.")
  cancellationSource <- Utils.getTag Tag.CANCELLATION_REASON (Just tagGroups) & fromMaybeM (InvalidRequest "previous_cancellation_reasons tag is not present in QuoteRepetition Event.")
  return $
    DOnUpdate.OUQuoteRepetitionReq
      DOnUpdate.QuoteRepetitionReq
        { searchRequestId = Id transactionId,
          newBppBookingId = Id newBppBookingId,
          bppBookingId = Id bppBookingId,
          bppRideId = Id bppRideId,
          cancellationSource = Utils.castCancellationSourceV2 cancellationSource
        }

parseBookingReallocationEvent :: (MonadFlow m) => Text -> Spec.Order -> m DOnUpdate.OnUpdateReq
parseBookingReallocationEvent transactionId order = do
  bppBookingId <- order.orderId & fromMaybeM (InvalidRequest "order_id is not present in BookingReallocation Event.")
  bppRideId <- order.orderFulfillments >>= listToMaybe >>= (.fulfillmentId) & fromMaybeM (InvalidRequest "fulfillment_id is not present in BookingReallocation Event.")
  tagGroups <- order.orderFulfillments >>= listToMaybe >>= (.fulfillmentTags) & fromMaybeM (InvalidRequest "fulfillment.tags is not present in BookingReallocation Event.")
  cancellationSource <- Utils.getTagV2 Tag.PREVIOUS_CANCELLATION_REASONS Tag.CANCELLATION_REASON (Just tagGroups) & fromMaybeM (InvalidRequest "previous_cancellation_reasons tag is not present in BookingReallocation Event.")
  return $
    DOnUpdate.OUBookingReallocationReq
      DOnUpdate.BookingReallocationReq
        { bppBookingId = Id bppBookingId,
          bppRideId = Id bppRideId,
          reallocationSource = Utils.castCancellationSourceV2 cancellationSource,
          transactionId = transactionId
        }

parseSafetyAlertEvent :: (MonadFlow m) => Text -> Spec.Order -> m DOnUpdate.OnUpdateReq
parseSafetyAlertEvent transactionId order = do
  bppBookingId <- order.orderId & fromMaybeM (InvalidRequest "order_id is not present in SafetyAlert Event.")
  bppRideId <- order.orderFulfillments >>= listToMaybe >>= (.fulfillmentId) & fromMaybeM (InvalidRequest "fulfillment_id is not present in SafetyAlert Event.")
  tagGroups <- order.orderFulfillments >>= listToMaybe >>= (.fulfillmentTags) & fromMaybeM (InvalidRequest "fulfillment.tags is not present in SafetyAlert Event.")
  safetyReasonCode <- Utils.getTag Tag.SAFETY_REASON_CODE (Just tagGroups) & fromMaybeM (InvalidRequest "deviation tag is not present in SafetyAlert Event.")
  return $
    DOnUpdate.OUSafetyAlertReq
      DOnUpdate.SafetyAlertReq
        { bppBookingId = Id bppBookingId,
          bppRideId = Id bppRideId,
          reason = safetyReasonCode,
          code = safetyReasonCode,
          transactionId
        }

parseStopArrivedEvent :: (MonadFlow m) => Text -> Spec.Order -> m DOnUpdate.OnUpdateReq
parseStopArrivedEvent transactionId order = do
  bppRideId <- order.orderFulfillments >>= listToMaybe >>= (.fulfillmentId) & fromMaybeM (InvalidRequest "fulfillment_id is not present in StopArrived Event.")
  return $
    DOnUpdate.OUStopArrivedReq $
      DOnUpdate.StopArrivedReq
        { bppRideId = Id bppRideId,
          transactionId
        }

parseStopsUpdatedEvent :: (MonadFlow m) => Spec.Order -> m DOnUpdate.OnUpdateReq
parseStopsUpdatedEvent order = do
  fulfillment <- order.orderFulfillments >>= listToMaybe & fromMaybeM (InvalidRequest "fulfillment is not present in StopsUpdated Event.")
  bppRideId <- fulfillment.fulfillmentId & fromMaybeM (InvalidRequest "fulfillment_id is not present in StopsUpdated Event.")
  stopsVersion <- Utils.getTag Tag.STOPS_VERSION order.orderTags >>= readMaybe . T.unpack & fromMaybeM (InvalidRequest "stops_version tag is not present in StopsUpdated Event.")
  stops <- forM (fromMaybe [] fulfillment.fulfillmentStops) $ \stop -> do
    stopOrder <- stop.stopId >>= readMaybe & fromMaybeM (InvalidRequest "stop id is not present in StopsUpdated Event.")
    location <- stop.stopLocation & fromMaybeM (InvalidRequest "stop location is not present in StopsUpdated Event.")
    gps <- location.locationGps & fromMaybeM (InvalidRequest "stop gps is not present in StopsUpdated Event.") >>= Utils.parseLatLong
    pure
      DOnUpdate.UpdatedStop
        { order = stopOrder,
          gps,
          address = mkOneLineAddress location,
          reachedAt = stop.stopTime >>= (.timeTimestamp)
        }
  pure $
    DOnUpdate.OUStopsUpdatedReq $
      DOnUpdate.StopsUpdatedReq
        { bppRideId = Id bppRideId,
          stopsVersion,
          stops
        }

mkOneLineAddress :: Spec.Location -> LocationAddress
mkOneLineAddress location =
  LocationAddress
    { street = Nothing,
      door = Nothing,
      city = location.locationCity >>= (.cityName),
      state = location.locationState >>= (.stateName),
      country = location.locationCountry >>= (.countryName),
      building = Nothing,
      areaCode = location.locationAreaCode,
      area = location.locationAddress,
      ward = Nothing,
      placeId = Nothing,
      instructions = Nothing,
      title = Nothing,
      extras = Nothing
    }

parseEditDestinationSoftUpdate :: (MonadFlow m, CacheFlow m r) => Text -> Spec.Order -> Text -> m DOnUpdate.OnUpdateReq
parseEditDestinationSoftUpdate transactionId order messageId = do
  bppBookingId <- Id <$> (order.orderId & fromMaybeM (InvalidRequest "order_id is not present in Soft Update Event."))
  let tagGroups = order.orderFulfillments >>= listToMaybe >>= (.fulfillmentTags)
      personTagsGroup = order.orderFulfillments >>= listToMaybe >>= (.fulfillmentAgent) >>= (.agentPerson) >>= (.personTags)
      currentPoint = Common.getLocationFromTagV2 personTagsGroup Tag.CURRENT_LOCATION_LAT Tag.CURRENT_LOCATION_LON
  newEstimatedDistance :: HighPrecMeters <- Utils.getTag Tag.UPDATED_ESTIMATED_DISTANCE tagGroups >>= readMaybe . T.unpack & fromMaybeM (InvalidRequest "updated_estimated_distance tag is not present in Soft Update Event.")
  fareBreakups' <- order.orderQuote >>= (.quotationBreakup) & fromMaybeM (InvalidRequest "Quote breakup is not present in Soft Update Event.")
  fare :: DecimalValue.DecimalValue <- order.orderQuote >>= (.quotationPrice) >>= (.priceValue) >>= DecimalValue.valueFromString & fromMaybeM (InvalidRequest "quote.price.value is not present in Soft Update Event.")
  currency :: Currency <- order.orderQuote >>= (.quotationPrice) >>= (.priceCurrency) >>= (readMaybe . T.unpack) & fromMaybeM (InvalidRequest "quote.price.currency is not present in Soft Update Event.")
  let fareBreakups = mapMaybe Common.mkDFareBreakup fareBreakups'
      mbDiscountText = Utils.getTag Tag.DISCOUNT_AMOUNT tagGroups
      discountAmount = mbDiscountText >>= decodeFromText
  whenJust mbDiscountText $ \discountText ->
    when (isNothing discountAmount) $
      logWarning $ "Soft Update: DISCOUNT_AMOUNT tag does not parse, treated as no discount. BppBookingId: " <> bppBookingId.getId <> ", value: " <> discountText
  now <- getCurrentTime
  -- The BPP's deadline for confirming and answering this request; older BPPs leave quote.ttl out.
  let validTill = Utils.addDurationToUTCTime now <$> (order.orderQuote >>= (.quotationTtl) >>= Utils.parseISO8601Duration)
  return $
    DOnUpdate.OUEditDestSoftUpdateReq $
      DOnUpdate.EditDestSoftUpdateReq
        { bppBookingId,
          bookingUpdateRequestId = Id messageId,
          newEstimatedDistance,
          fareBreakups,
          fare = Utils.decimalValueToPrice currency fare,
          ..
        }

-- | The provider's fare preview for an AC upgrade, or its confirmation once the driver accepted: the fare, its lines
-- (the AC fee among them) and the fee (AC_UPGRADE_CHARGE). The message id is the rider's booking update request id.
parseAcUpgradeUpdate :: (MonadFlow m) => Bool -> Spec.Order -> Text -> m DOnUpdate.OnUpdateReq
parseAcUpgradeUpdate isConfirmed order messageId = do
  fareBreakups' <- order.orderQuote >>= (.quotationBreakup) & fromMaybeM (InvalidRequest "Quote breakup is not present in AC upgrade update.")
  fare :: DecimalValue.DecimalValue <- order.orderQuote >>= (.quotationPrice) >>= (.priceValue) >>= DecimalValue.valueFromString & fromMaybeM (InvalidRequest "quote.price.value is not present in AC upgrade update.")
  currency :: Currency <- order.orderQuote >>= (.quotationPrice) >>= (.priceCurrency) >>= (readMaybe . T.unpack) & fromMaybeM (InvalidRequest "quote.price.currency is not present in AC upgrade update.")
  acUpgradeCharge :: HighPrecMoney <- Utils.getTag Tag.AC_UPGRADE_CHARGE order.orderTags >>= readMaybe . T.unpack & fromMaybeM (InvalidRequest "ac_upgrade_charge tag is not present in AC upgrade update.")
  now <- getCurrentTime
  let validTill = Utils.addDurationToUTCTime now <$> (order.orderQuote >>= (.quotationTtl) >>= Utils.parseISO8601Duration)
  return $
    DOnUpdate.OUAcUpgradeUpdateReq
      DOnUpdate.AcUpgradeUpdateReq
        { bookingUpdateRequestId = Id messageId,
          isConfirmed,
          fare = Utils.decimalValueToPrice currency fare,
          acUpgradeCharge,
          fareBreakups = mapMaybe Common.mkDFareBreakup fareBreakups',
          validTill
        }

parseEditDestinationConfirmUpdate :: (MonadFlow m, CacheFlow m r) => Text -> Spec.Order -> Text -> m DOnUpdate.OnUpdateReq
parseEditDestinationConfirmUpdate transactionId order messageId = do
  bppBookingId <- Id <$> (order.orderId & fromMaybeM (InvalidRequest "order_id is not present in Confirm Update Event."))
  -- The booking's stops after the change, as the BPP applied them. Only a stop change reads them, and it fails
  -- on a stop it can't read (the domain handler); a destination edit never does, so its callback can't fail here.
  let fulfillmentStops = fromMaybe [] (order.orderFulfillments >>= listToMaybe >>= (.fulfillmentStops))
      isIntermediate stop = stop.stopType == Just (show Enums.INTERMEDIATE_STOP)
      stopOrder stop = stop.stopId >>= readMaybe :: Maybe Int
      confirmedStops = forM (zip (sortOn stopOrder (filter isIntermediate fulfillmentStops)) [1 ..]) $ \(stop, order') -> do
        location <- maybeToRight "stop location is not present in Confirm Update Event." stop.stopLocation
        gpsText <- maybeToRight "stop gps is not present in Confirm Update Event." location.locationGps
        gps <- maybeToRight ("Unable to parse stop gps: " <> gpsText) (readLatLong gpsText)
        pure DOnUpdate.UpdatedStop {order = order', gps, address = mkOneLineAddress location, reachedAt = Nothing}
      readLatLong gpsText = case T.splitOn "," gpsText of
        [latText, lonText] -> Maps.LatLong <$> readMaybe (T.unpack (T.strip latText)) <*> readMaybe (T.unpack (T.strip lonText))
        _ -> Nothing
      finalDiscountAmount = Utils.getTag Tag.DISCOUNT_AMOUNT (order.orderFulfillments >>= listToMaybe >>= (.fulfillmentTags)) >>= decodeFromText
  return $
    DOnUpdate.OUEditDestConfirmUpdateReq $
      DOnUpdate.EditDestConfirmUpdateReq
        { bppBookingId,
          bookingUpdateRequestId = Id messageId,
          confirmedStops,
          transactionId,
          ..
        }

parseDriverReachedDestinationEvent :: (MonadFlow m) => Spec.Order -> m DOnUpdate.OnUpdateReq
parseDriverReachedDestinationEvent order = do
  bppRideId <- order.orderFulfillments >>= listToMaybe >>= (.fulfillmentId) & fromMaybeM (InvalidRequest "fulfillment_id is not present in DestinationReached Event.")
  tagGroups <- order.orderFulfillments >>= listToMaybe >>= (.fulfillmentTags) & fromMaybeM (InvalidRequest "fulfillment.tags is not present in DestinationReached Event.")
  destinationReachedTime :: UTCTime <-
    Utils.getTag Tag.DRIVER_REACHED_DESTINATION (Just tagGroups)
      >>= readMaybe . T.unpack & fromMaybeM (InvalidRequest "DRIVER_REACHED_DESTINATION tag is not present in DestinationReached Event.")
  let mbReturnOtp = Utils.getTag Tag.RETURN_TRIP_OTP (Just tagGroups)
  return $
    DOnUpdate.OUDestinationReachedReq $
      DOnUpdate.DestinationReachedReq
        { bppRideId = Id bppRideId,
          ..
        }

-- | Collect payment (custom on-us event): the fare the rider would pay if the ride ended now. The fare is
-- carried in quote.price exactly like RIDE_ENDED's final fare; the ride is still in progress.
parseRideFareUpdatedEvent :: (MonadFlow m) => Spec.Order -> m DOnUpdate.OnUpdateReq
parseRideFareUpdatedEvent order = do
  bppRideId <- order.orderFulfillments >>= listToMaybe >>= (.fulfillmentId) & fromMaybeM (InvalidRequest "fulfillment_id is not present in RideFareUpdated Event.")
  currency :: Currency <- order.orderQuote >>= (.quotationPrice) >>= (.priceCurrency) >>= (readMaybe . T.unpack) & fromMaybeM (InvalidRequest "quote.price.currency is not present in RideFareUpdated Event.")
  fare' <- order.orderQuote >>= (.quotationPrice) >>= (.priceValue) >>= decodeFromText & fromMaybeM (InvalidRequest "quote.price.value is not present in RideFareUpdated Event.")
  let tagGroups = order.orderFulfillments >>= listToMaybe >>= (.fulfillmentTags)
  computedAt :: UTCTime <- Utils.getTag Tag.FARE_COMPUTED_AT tagGroups >>= readMaybe . T.unpack & fromMaybeM (InvalidRequest "FARE_COMPUTED_AT tag is not present in RideFareUpdated Event.")
  let tollPendingConfirmation = fromMaybe False $ Utils.getTag Tag.TOLL_PENDING_CONFIRMATION tagGroups >>= readMaybe . T.unpack
      -- Offer discount on quote.price; absent from an older BPP or when there is none.
      mbDiscountText = Utils.getTag Tag.DISCOUNT_AMOUNT tagGroups
      discount = mbDiscountText >>= decodeFromText
      -- Same breakup the BPP builds for RIDE_ENDED (mkRideCompletedQuote), so the rider sees the driver's lines.
      fareBreakups = maybe [] (mapMaybe Common.mkDFareBreakup) (order.orderQuote >>= (.quotationBreakup))
  -- A tag that is sent but does not parse is shown as no discount, so the rider would see more than the driver
  -- asks for: log it, so a format change on the BPP side shows up.
  whenJust mbDiscountText $ \discountText ->
    when (isNothing discount) $
      logWarning $ "RIDE_FARE_UPDATED: DISCOUNT_AMOUNT tag does not parse, treated as no discount. BppRideId: " <> bppRideId <> ", value: " <> discountText
  return $
    DOnUpdate.OURideFareUpdatedReq $
      DOnUpdate.RideFareUpdatedReq
        { bppRideId = Id bppRideId,
          fare = Utils.decimalValueToPrice currency (DecimalValue.DecimalValue fare'),
          computedAt,
          tollPendingConfirmation,
          fareBreakups,
          discount = Utils.decimalValueToPrice currency . DecimalValue.DecimalValue <$> discount
        }

parseDriverNearPickupEvent :: (MonadFlow m) => Spec.Order -> m DOnUpdate.OnUpdateReq
parseDriverNearPickupEvent order = do
  bppRideId <- order.orderFulfillments >>= listToMaybe >>= (.fulfillmentId) & fromMaybeM (InvalidRequest "fulfillment_id is not present in DriverNearPickup Event.")
  return $
    DOnUpdate.OUDriverNearPickupReq $
      DOnUpdate.DriverNearPickupReq
        { bppRideId = Id bppRideId
        }

parseReturnTripStartedEvent :: (MonadFlow m) => Spec.Order -> m DOnUpdate.OnUpdateReq
parseReturnTripStartedEvent order = do
  bppRideId <- order.orderFulfillments >>= listToMaybe >>= (.fulfillmentId) & fromMaybeM (InvalidRequest "fulfillment_id is not present in ReturnTripStarted Event.")
  tagGroups <- order.orderFulfillments >>= listToMaybe >>= (.fulfillmentTags) & fromMaybeM (InvalidRequest "fulfillment.tags is not present in ReturnTripStarted Event.")
  let returnStartedAt :: Maybe UTCTime = Utils.getTag Tag.RETURN_TRIP_STARTED_TIME (Just tagGroups) >>= readMaybe . T.unpack
  return $
    DOnUpdate.OUReturnTripStartedReq $
      DOnUpdate.ReturnTripStartedReq
        { bppRideId = Id bppRideId,
          ..
        }

parseEstimatedEndTimeRangeUpdatedEvent :: (MonadFlow m) => Spec.Order -> m DOnUpdate.OnUpdateReq
parseEstimatedEndTimeRangeUpdatedEvent order = do
  bppRideId <- order.orderFulfillments >>= listToMaybe >>= (.fulfillmentId) & fromMaybeM (InvalidRequest "fulfillment_id is not present in DestinationReached Event.")
  tagGroups <- order.orderFulfillments >>= listToMaybe >>= (.fulfillmentTags) & fromMaybeM (InvalidRequest "fulfillment.tags is not present in DestinationReached Event.")
  estimatedEndTimeRangeStart :: UTCTime <-
    Utils.getTag Tag.ESTIMATED_END_TIME_RANGE_START (Just tagGroups)
      >>= readMaybe . T.unpack & fromMaybeM (InvalidRequest "ESTIMATED_END_TIME_RANGE_START tag is not present in EstimatedEndTimeRangeUpdated Event.")
  estimatedEndTimeRangeEnd :: UTCTime <-
    Utils.getTag Tag.ESTIMATED_END_TIME_RANGE_END (Just tagGroups)
      >>= readMaybe . T.unpack & fromMaybeM (InvalidRequest "ESTIMATED_END_TIME_RANGE_END tag is not present in EstimatedEndTimeRangeUpdated Event.")
  return $
    DOnUpdate.OUEstimatedEndTimeRangeReq $
      DOnUpdate.EstimatedEndTimeRangeReq
        { bppRideId = Id bppRideId,
          ..
        }

parseParcelImageUploaded :: (MonadFlow m) => Spec.Order -> m DOnUpdate.OnUpdateReq
parseParcelImageUploaded order = do
  bppRideId <- order.orderFulfillments >>= listToMaybe >>= (.fulfillmentId) & fromMaybeM (InvalidRequest "fulfillment_id is not present in DestinationReached Event.")
  tagGroups <- order.orderFulfillments >>= listToMaybe >>= (.fulfillmentTags) & fromMaybeM (InvalidRequest "fulfillment.tags is not present in DestinationReached Event.")
  isParcelImageUploaded :: Bool <-
    Utils.getTag Tag.PARCEL_IMAGE_UPLOADED (Just tagGroups)
      >>= readMaybe . T.unpack & fromMaybeM (InvalidRequest "PARCEL_IMAGE_UPLOADED tag is not present in ParcelImage Event.")
  return $
    DOnUpdate.OUParcelImageFileUploadReq $
      DOnUpdate.ParcelImageFileUploadReq {bppRideId = Id bppRideId, ..}

parseChangeServiceTierEvent :: (MonadFlow m) => Text -> Spec.Order -> m DOnUpdate.OnUpdateReq
parseChangeServiceTierEvent transactionId order = do
  bppBookingId <- order.orderId & fromMaybeM (InvalidRequest "order_id is not present in ChangeServiceTier Event.")
  newServiceTierText <-
    Utils.getTag Tag.NEW_VEHICLE_SERVICE_TIER order.orderTags
      & fromMaybeM (InvalidRequest "new_vehicle_service_tier tag is not present in ChangeServiceTier Event.")
  newServiceTier <- readMaybe (T.unpack newServiceTierText) & fromMaybeM (InvalidRequest $ "Invalid service tier: " <> newServiceTierText)
  let newEstimatedFare = order.orderQuote >>= (.quotationPrice) >>= (.priceValue) >>= readMaybe . T.unpack
  -- The BPP quote ID can be used by BAP to look up the corresponding BAP-side quote
  let newQuoteId = order.orderItems >>= listToMaybe >>= (.itemId)
  let fareBreakups = maybe [] (mapMaybe Common.mkDFareBreakup) (order.orderQuote >>= (.quotationBreakup))
      finalDiscountAmount = Utils.getTag Tag.DISCOUNT_AMOUNT order.orderTags >>= decodeFromText
  return $
    DOnUpdate.OUChangeServiceTierReq
      DOnUpdate.ChangeServiceTierReq
        { bppBookingId = Id bppBookingId,
          newVehicleServiceTier = newServiceTier,
          newEstimatedFare,
          newQuoteId,
          fareBreakups,
          finalDiscountAmount,
          transactionId
        }

parseAddBaggageEvent :: (MonadFlow m) => Text -> Spec.Order -> m DOnUpdate.OnUpdateReq
parseAddBaggageEvent transactionId order = do
  bppBookingId <- order.orderId & fromMaybeM (InvalidRequest "order_id is not present in AddBaggage Event.")
  luggageText <-
    Utils.getTag Tag.NUMBER_OF_LUGGAGE order.orderTags
      & fromMaybeM (InvalidRequest "number_of_luggage tag is not present in AddBaggage Event.")
  numberOfLuggages <- readMaybe (T.unpack luggageText) & fromMaybeM (InvalidRequest $ "Invalid number_of_luggage: " <> luggageText)
  let newEstimatedFare = order.orderQuote >>= (.quotationPrice) >>= (.priceValue) >>= readMaybe . T.unpack
  let fareBreakups = maybe [] (mapMaybe Common.mkDFareBreakup) (order.orderQuote >>= (.quotationBreakup))
  return $
    DOnUpdate.OUAddBaggageReq
      DOnUpdate.AddBaggageReq
        { bppBookingId = Id bppBookingId,
          numberOfLuggages,
          newEstimatedFare,
          fareBreakups,
          transactionId
        }
