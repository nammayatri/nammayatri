{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Beckn.ACL.Update (buildUpdateReq) where

import qualified Beckn.OnDemand.Utils.Common as Common
import qualified Beckn.OnDemand.Utils.Common as Utils
import qualified BecknV2.OnDemand.Enums as Enums
import qualified BecknV2.OnDemand.Tags as Tag
import qualified BecknV2.OnDemand.Types as Spec
import qualified BecknV2.OnDemand.Utils.Common as Utils
import qualified BecknV2.OnDemand.Utils.Context as ContextV2
import qualified BecknV2.Utils as Utils
import Data.Text (toLower)
import qualified Domain.Action.Beckn.Update as DUpdate
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantPaymentMethod as DMPM
import EulerHS.Prelude hiding (state)
import Kernel.Prelude
import qualified Kernel.Types.Beckn.Context as Context
import Kernel.Types.Id
import qualified Kernel.Types.Registry.Subscriber as Subscriber
import Kernel.Utils.Common
import qualified SharedLogic.AcUpgradeFlow as AcUpgradeFlow
import Tools.Error (GenericError (InvalidRequest))

buildUpdateReq ::
  (HasFlowEnv m r '["_version" ::: Text]) =>
  Id DM.Merchant ->
  Subscriber.Subscriber ->
  Spec.UpdateReq ->
  m DUpdate.DUpdateReq
buildUpdateReq merchantId subscriber req = do
  ContextV2.validateContext Context.UPDATE req.updateReqContext
  unless (Just subscriber.subscriber_id == req.updateReqContext.contextBapId) $
    throwError (InvalidRequest $ "Invalid bap_id " <> "bap_id: " <> show req.updateReqContext.contextBapId <> "subscriber_id: " <> show subscriber.subscriber_id)
  parseEvent merchantId req.updateReqMessage req.updateReqContext

parseEvent :: (MonadFlow m) => Id DM.Merchant -> Spec.UpdateReqMessage -> Spec.Context -> m DUpdate.DUpdateReq
parseEvent merchantId reqMsg context = do
  bookingId <- fmap Id reqMsg.updateReqMessageOrder.orderId & fromMaybeM (InvalidRequest "orderId not found")
  fulfillment <- reqMsg.updateReqMessageOrder.orderFulfillments >>= listToMaybe & fromMaybeM (InvalidRequest "Fulfillment not found")
  eventType <-
    fulfillment.fulfillmentState
      >>= (.fulfillmentStateDescriptor)
      >>= (.descriptorCode)
      & fromMaybeM (InvalidRequest "Event type is not present in UpdateReq.")

  case eventType of
    "PAYMENT_COMPLETED" -> do
      rideId <- fmap Id fulfillment.fulfillmentId & fromMaybeM (InvalidRequest "Fulfillment id not found")
      payment <- reqMsg.updateReqMessageOrder.orderPayments >>= listToMaybe & fromMaybeM (InvalidRequest "Payment not present")
      paymentMethodInfo <- mkPaymentMethodInfo payment
      pure $
        DUpdate.UPaymentCompletedReq $
          DUpdate.PaymentCompletedReq
            { bookingId,
              rideId,
              paymentStatus = castPaymentStatus payment.paymentStatus,
              paymentMethodInfo
            }
    "EDIT_LOCATION" -> do
      let mbRideId = fmap Id fulfillment.fulfillmentId
      parseEditLocationEvent bookingId fulfillment mbRideId
    "ADD_STOP" -> parseAddStopEvent bookingId fulfillment
    "EDIT_STOP" -> parseEditStopEvent bookingId fulfillment
    "UPDATE_STOPS" -> parseUpdateStopsEvent bookingId fulfillment
    "CHANGE_SERVICE_TIER" -> parseChangeServiceTierEvent bookingId fulfillment
    "ADD_BAGGAGE" -> parseAddBaggageEvent bookingId
    "AC_UPGRADE" -> parseAcUpgradeEvent bookingId fulfillment
    _ -> throwError (InvalidRequest "Invalid event type")
  where
    parseAddStopEvent bookingId fulfillment = do
      fulfillmentStops <- fulfillment.fulfillmentStops & fromMaybeM (InvalidRequest "Fulfillment stops not found")
      stops' <- mapM (Utils.buildLocation' merchantId) fulfillmentStops
      pure $
        DUpdate.UAddStopReq $
          DUpdate.AddStopReq
            { bookingId,
              stops'
            }

    parseEditStopEvent bookingId fulfillment = do
      fulfillmentStops <- fulfillment.fulfillmentStops & fromMaybeM (InvalidRequest "Fulfillment stops not found")
      stops' <- mapM (Utils.buildLocation' merchantId) fulfillmentStops
      pure $
        DUpdate.UEditStopReq $
          DUpdate.EditStopReq
            { bookingId,
              stops'
            }

    parseUpdateStopsEvent bookingId fulfillment = do
      stops <- forM (fromMaybe [] fulfillment.fulfillmentStops) $ \stop -> case stop.stopId of
        Just orderText -> DUpdate.KeepStop <$> (Kernel.Prelude.readMaybe orderText & fromMaybeM (InvalidRequest $ "Invalid stop id: " <> show orderText))
        Nothing -> DUpdate.AddStop <$> Utils.buildLocation' merchantId stop
      stopsVersion <- forM (Utils.getTag Tag.STOPS_VERSION reqMsg.updateReqMessageOrder.orderTags) $ \versionText ->
        Kernel.Prelude.readMaybe (toString versionText) & fromMaybeM (InvalidRequest $ "Invalid stops_version: " <> versionText)
      pure $
        DUpdate.UUpdateStopsReq $
          DUpdate.UpdateStopsReq
            { bookingId,
              stopsVersion,
              stops
            }

    parseEditLocationEvent bookingId fulfillment mbRideId = do
      fulfillmentStops <- fulfillment.fulfillmentStops & fromMaybeM (InvalidRequest "Fulfillment stops not found")
      let originStop = Utils.getStartLocation fulfillmentStops
      origin' <- traverse (Utils.buildLocation' merchantId) originStop
      let destinationStop = Utils.getDropLocation fulfillmentStops
      destination' <- traverse (Utils.buildLocation' merchantId) destinationStop
      -- A stop change carries the EDIT_STOPS tag and its stops as INTERMEDIATE_STOPs, ordered by stop id.
      -- Without the tag this stays a destination edit, whatever intermediate stops the message holds.
      stops' <-
        if isJust (Utils.getTag Tag.EDIT_STOPS reqMsg.updateReqMessageOrder.orderTags)
          then do
            let isIntermediate stop = stop.stopType == Just (show Enums.INTERMEDIATE_STOP)
                stopOrder stop = stop.stopId >>= (Kernel.Prelude.readMaybe . toString) :: Maybe Int
            Just <$> traverse (Utils.buildLocation' merchantId) (sortOn stopOrder (filter isIntermediate fulfillmentStops))
          else pure Nothing
      orderStatus <- reqMsg.updateReqMessageOrder.orderStatus & fromMaybeM (InvalidRequest "orderStatus not found")
      messageId <- Utils.getMessageId context
      status <- castOrderStatus orderStatus
      transactionId <- Utils.getTransactionId context
      pure $
        DUpdate.UEditLocationReq $
          DUpdate.EditLocationReq
            { bookingId,
              rideId = mbRideId,
              origin',
              destination',
              stops',
              status,
              bapBookingUpdateRequestId = messageId,
              transactionId
            }

    parseChangeServiceTierEvent bookingId _fulfillment = do
      let mbNewServiceTier = Utils.getTag Tag.NEW_VEHICLE_SERVICE_TIER reqMsg.updateReqMessageOrder.orderTags
      newServiceTierText <- mbNewServiceTier & fromMaybeM (InvalidRequest "new_vehicle_service_tier tag not found in CHANGE_SERVICE_TIER event")
      newServiceTier <- (Kernel.Prelude.readMaybe . toString $ newServiceTierText) & fromMaybeM (InvalidRequest $ "Invalid service tier: " <> newServiceTierText)
      item <- reqMsg.updateReqMessageOrder.orderItems >>= listToMaybe & fromMaybeM (InvalidRequest "Item not found in CHANGE_SERVICE_TIER event")
      bppQuoteId <- item.itemId & fromMaybeM (InvalidRequest "Item id (bppQuoteId) not found in CHANGE_SERVICE_TIER event")
      pure $
        DUpdate.UChangeServiceTierReq $
          DUpdate.ChangeServiceTierReq
            { bookingId,
              newVehicleServiceTier = newServiceTier,
              bppQuoteId
            }

    parseAcUpgradeEvent bookingId fulfillment = do
      rideId <- fmap Id fulfillment.fulfillmentId & fromMaybeM (InvalidRequest "Fulfillment id (rideId) not found in AC_UPGRADE event")
      orderStatus <- reqMsg.updateReqMessageOrder.orderStatus & fromMaybeM (InvalidRequest "orderStatus not found")
      status <- castOrderStatus orderStatus
      bapBookingUpdateRequestId <- Utils.getMessageId context
      pure $ DUpdate.UAcUpgradeReq AcUpgradeFlow.AcUpgradeReq {bookingId, rideId, status, bapBookingUpdateRequestId}

    parseAddBaggageEvent bookingId = do
      let mbLuggageText = Utils.getTag Tag.NUMBER_OF_LUGGAGE reqMsg.updateReqMessageOrder.orderTags
      luggageText <- mbLuggageText & fromMaybeM (InvalidRequest "number_of_luggage tag not found in ADD_BAGGAGE event")
      numberOfLuggages <- (Kernel.Prelude.readMaybe . toString $ luggageText) & fromMaybeM (InvalidRequest $ "Invalid number_of_luggage: " <> luggageText)
      pure $
        DUpdate.UAddBaggageReq $
          DUpdate.AddBaggageReq
            { bookingId,
              numberOfLuggages
            }

castOrderStatus :: (MonadFlow m) => Text -> m Enums.OrderStatus
castOrderStatus status =
  case toLower status of
    "soft_update" -> pure Enums.SOFT_UPDATE
    "confirm_update" -> pure Enums.CONFIRM_UPDATE
    _ -> throwError (InvalidRequest "Invalid order status in Edit Location Event")

mkPaymentMethodInfo :: (MonadFlow m) => Spec.Payment -> m DMPM.PaymentMethodInfo
mkPaymentMethodInfo Spec.Payment {..} = do
  collectedBy <- Common.castPaymentCollector (fromMaybe "" paymentCollectedBy)
  paymentType' <- Common.castPaymentType (fromMaybe "" paymentType)
  let paymentInstrument' = case Utils.getTagV2Compat Tag.BPP_TERMS Tag.PAYMENT_INSTRUMENT paymentTags of
        Just tagValue -> fromMaybe DMPM.UPI (Kernel.Prelude.readMaybe . toString $ tagValue)
        Nothing -> DMPM.Cash
  return $
    DMPM.PaymentMethodInfo
      { collectedBy = collectedBy,
        paymentType = paymentType',
        paymentInstrument = paymentInstrument'
      }

castPaymentStatus :: Maybe Text -> DUpdate.PaymentStatus
castPaymentStatus (Just "PAID") = DUpdate.PAID
castPaymentStatus (Just "NOT_PAID") = DUpdate.NOT_PAID
castPaymentStatus _ = DUpdate.NOT_PAID
