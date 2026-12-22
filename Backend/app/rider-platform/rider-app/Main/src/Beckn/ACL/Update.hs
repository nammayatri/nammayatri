{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}
{-# LANGUAGE OverloadedLabels #-}

module Beckn.ACL.Update
  ( buildUpdateReq,
    UpdateBuildReq (..),
    UpdateBuildReqDetails (..),
    PaymentCompletedBuildReqDetails (..),
    EditLocationBuildReqDetails (..),
    AddStopBuildReqDetails (..),
    EditStopBuildReqDetails (..),
    UpdateStopsBuildReqDetails (..),
    UpdateStopsBuildStop (..),
    ChangeServiceTierBuildReqDetails (..),
    AddBaggageBuildReqDetails (..),
    AcUpgradeBuildReqDetails (..),
    UpdateStatus (..),
  )
where

import qualified Beckn.OnDemand.Utils.Common as CommonUtils
import qualified BecknV2.OnDemand.Enums as Enums
import qualified BecknV2.OnDemand.Tags as Tag
import qualified BecknV2.OnDemand.Types as Spec
import qualified BecknV2.OnDemand.Utils.Common as CommonUtils
import qualified BecknV2.OnDemand.Utils.Context as ContextV2
import qualified Data.Text as T
import qualified Domain.Types.Booking as DBooking
import qualified Domain.Types.Location as DLoc
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantPaymentMethod as DMPM
import qualified Domain.Types.Ride as DRide
import qualified Domain.Types.ServiceTierType as DVST
import Kernel.Prelude
import qualified Kernel.Types.Beckn.Context as Context
-- import Kernel.Types.Beckn.ReqTypes
import Kernel.Types.Common
import Kernel.Types.Id
import Kernel.Utils.Common

data UpdateBuildReq = UpdateBuildReq
  { bppBookingId :: Id DBooking.BPPBooking,
    bppId :: Text,
    bppUrl :: BaseUrl,
    transactionId :: Text,
    merchant :: DM.Merchant,
    messageId :: Text,
    city :: Context.City, -- Booking city, not merchant default city
    details :: UpdateBuildReqDetails
  }

data UpdateBuildReqDetails
  = UPaymentCompletedBuildReqDetails PaymentCompletedBuildReqDetails
  | UEditLocationBuildReqDetails EditLocationBuildReqDetails
  | UAddStopBuildReqDetails AddStopBuildReqDetails
  | UEditStopBuildReqDetails EditStopBuildReqDetails
  | UUpdateStopsBuildReqDetails UpdateStopsBuildReqDetails
  | UChangeServiceTierBuildReqDetails ChangeServiceTierBuildReqDetails
  | UAddBaggageBuildReqDetails AddBaggageBuildReqDetails
  | UAcUpgradeBuildReqDetails AcUpgradeBuildReqDetails

data PaymentCompletedBuildReqDetails = PaymentCompletedBuildReqDetails
  { bppRideId :: Id DRide.BPPRide,
    paymentMethodInfo :: DMPM.PaymentMethodInfo,
    paymentStatus :: Enums.PaymentStatus
  }

data EditLocationBuildReqDetails = EditLocationBuildReqDetails
  { bppRideId :: Maybe (Id DRide.BPPRide),
    origin :: Maybe DLoc.Location,
    destination :: Maybe DLoc.Location,
    stops :: Maybe [DLoc.Location],
    status :: UpdateStatus
  }

data UpdateStatus = SOFT_UPDATE | CONFIRM_UPDATE
  deriving (Generic, Show, ToJSON, FromJSON, ToSchema)

newtype AddStopBuildReqDetails = AddStopBuildReqDetails
  { stops :: [DLoc.Location]
  }

newtype EditStopBuildReqDetails = EditStopBuildReqDetails
  { stops :: [DLoc.Location]
  }

data UpdateStopsBuildReqDetails = UpdateStopsBuildReqDetails
  { stopsVersion :: Maybe Int,
    stops :: [UpdateStopsBuildStop]
  }

data UpdateStopsBuildStop = UpdateStopsBuildStop
  { order :: Maybe Int,
    location :: DLoc.Location
  }

data ChangeServiceTierBuildReqDetails = ChangeServiceTierBuildReqDetails
  { newVehicleServiceTier :: DVST.ServiceTierType,
    bppQuoteId :: Text
  }

newtype AddBaggageBuildReqDetails = AddBaggageBuildReqDetails
  { numberOfLuggages :: Int
  }

-- | A rider's AC upgrade on an assigned ride: SOFT_UPDATE asks for the fee and fare, CONFIRM_UPDATE sends the
-- request to the driver. The message id is the rider's booking update request id at both steps.
data AcUpgradeBuildReqDetails = AcUpgradeBuildReqDetails
  { bppRideId :: Id DRide.BPPRide,
    status :: UpdateStatus
  }

buildUpdateReq ::
  (MonadFlow m, HasFlowEnv m r '["nwAddress" ::: BaseUrl]) =>
  UpdateBuildReq ->
  m Spec.UpdateReq
buildUpdateReq res = do
  bapUrl <- asks (.nwAddress) <&> #baseUrlPath %~ (<> "/" <> T.unpack res.merchant.id.getId)
  ---------------Need to fix as per use case---------
  let ttl = CommonUtils.computeTtlISO8601 30
  context <-
    ContextV2.buildContextV2
      Context.UPDATE
      Context.MOBILITY
      res.messageId
      (Just res.transactionId)
      res.merchant.bapId
      bapUrl
      (Just res.bppId)
      (Just res.bppUrl)
      res.city
      res.merchant.country
      (Just ttl)

  pure $ Spec.UpdateReq context $ mkUpdateMessage res res.details

mkUpdateMessage ::
  UpdateBuildReq ->
  UpdateBuildReqDetails ->
  Spec.UpdateReqMessage
mkUpdateMessage req (UPaymentCompletedBuildReqDetails details) = do
  Spec.UpdateReqMessage
    { updateReqMessageOrder =
        Spec.Order
          { orderDocuments = Nothing,
            orderBilling = Nothing,
            orderCancellation = Nothing,
            orderCancellationTerms = Nothing,
            orderId = Just $ req.bppBookingId.getId,
            orderItems = Nothing,
            orderProvider = Nothing,
            orderCreatedAt = Nothing,
            orderUpdatedAt = Nothing,
            orderQuote = Nothing,
            orderTags = Nothing,
            orderStatus = Nothing,
            orderPayments =
              Just
                [ Spec.Payment
                    { paymentCollectedBy = Just $ show details.paymentMethodInfo.collectedBy,
                      paymentType = Just "ON_FULFILLMENT",
                      paymentStatus = Just $ show details.paymentStatus,
                      paymentId = Nothing,
                      paymentParams = Nothing,
                      paymentTags = Just [Tag.getFullTagGroup Tag.SETTLEMENT_TERMS [Tag.mkTag Tag.PAYMENT_INSTRUMENT (Just $ show details.paymentMethodInfo.paymentInstrument)]],
                      paymentTlMethod = Nothing
                    }
                ],
            orderFulfillments =
              Just
                [ Spec.Fulfillment
                    { fulfillmentId = Just details.bppRideId.getId,
                      fulfillmentAgent = Nothing,
                      fulfillmentCustomer = Nothing,
                      fulfillmentState =
                        Just $
                          Spec.FulfillmentState
                            { fulfillmentStateDescriptor =
                                Just $
                                  Spec.Descriptor
                                    { descriptorLongDesc = Nothing,
                                      descriptorCode = Just $ show Enums.PAYMENT_COMPLETED,
                                      descriptorName = Nothing,
                                      descriptorShortDesc = Nothing
                                    }
                            },
                      fulfillmentStops = Nothing,
                      fulfillmentTags = Nothing,
                      fulfillmentType = Nothing,
                      fulfillmentVehicle = Nothing
                    }
                ]
          },
      updateReqMessageUpdateTarget = "order.payments, order.fullfillments"
    }
mkUpdateMessage req (UEditLocationBuildReqDetails details) = do
  -- stops is set only for a stop change; the tag tells the BPP so, even when no stop is left.
  let editStopsTags = details.stops $> [Tag.getFullTagGroup Tag.UPDATE_DETAILS [Tag.getFullTag Tag.EDIT_STOPS (Just "true")]]
  Spec.UpdateReqMessage
    { updateReqMessageOrder =
        Spec.Order
          { orderDocuments = Nothing,
            orderBilling = Nothing,
            orderCancellation = Nothing,
            orderCancellationTerms = Nothing,
            orderId = Just $ req.bppBookingId.getId,
            orderItems = Nothing,
            orderProvider = Nothing,
            orderQuote = Nothing,
            orderCreatedAt = Nothing,
            orderUpdatedAt = Nothing,
            orderTags = editStopsTags,
            orderStatus = Just $ show details.status,
            orderPayments = Nothing,
            orderFulfillments =
              Just
                [ Spec.Fulfillment
                    { fulfillmentId = (.getId) <$> details.bppRideId,
                      fulfillmentStops = CommonUtils.mkStops' details.origin (fromMaybe [] details.stops) details.destination,
                      fulfillmentAgent = Nothing,
                      fulfillmentCustomer = Nothing,
                      fulfillmentState =
                        Just $
                          Spec.FulfillmentState
                            { fulfillmentStateDescriptor =
                                Just $
                                  Spec.Descriptor
                                    { descriptorLongDesc = Nothing,
                                      descriptorCode = Just $ show Enums.EDIT_LOCATION,
                                      descriptorName = Nothing,
                                      descriptorShortDesc = Nothing
                                    }
                            },
                      fulfillmentTags = Nothing,
                      fulfillmentType = Nothing,
                      fulfillmentVehicle = Nothing
                    }
                ]
          },
      updateReqMessageUpdateTarget = "order.fullfillments"
    }
mkUpdateMessage req (UAddStopBuildReqDetails details) = do
  Spec.UpdateReqMessage
    { updateReqMessageOrder =
        Spec.Order
          { orderDocuments = Nothing,
            orderBilling = Nothing,
            orderCancellation = Nothing,
            orderCancellationTerms = Nothing,
            orderId = Just $ req.bppBookingId.getId,
            orderItems = Nothing,
            orderProvider = Nothing,
            orderQuote = Nothing,
            orderCreatedAt = Nothing,
            orderUpdatedAt = Nothing,
            orderTags = Nothing,
            orderStatus = Nothing,
            orderPayments = Nothing,
            orderFulfillments =
              Just
                [ Spec.Fulfillment
                    { fulfillmentId = Nothing,
                      fulfillmentStops = Just $ map CommonUtils.makeStop details.stops,
                      fulfillmentAgent = Nothing,
                      fulfillmentCustomer = Nothing,
                      fulfillmentState =
                        Just $
                          Spec.FulfillmentState
                            { fulfillmentStateDescriptor =
                                Just $
                                  Spec.Descriptor
                                    { descriptorLongDesc = Nothing,
                                      descriptorCode = Just $ show Enums.ADD_STOP,
                                      descriptorName = Nothing,
                                      descriptorShortDesc = Nothing
                                    }
                            },
                      fulfillmentTags = Nothing,
                      fulfillmentType = Nothing,
                      fulfillmentVehicle = Nothing
                    }
                ]
          },
      updateReqMessageUpdateTarget = "order.fullfillments"
    }
mkUpdateMessage req (UEditStopBuildReqDetails details) = do
  Spec.UpdateReqMessage
    { updateReqMessageOrder =
        Spec.Order
          { orderDocuments = Nothing,
            orderBilling = Nothing,
            orderCancellation = Nothing,
            orderCancellationTerms = Nothing,
            orderId = Just $ req.bppBookingId.getId,
            orderItems = Nothing,
            orderProvider = Nothing,
            orderQuote = Nothing,
            orderTags = Nothing,
            orderStatus = Nothing,
            orderPayments = Nothing,
            orderCreatedAt = Nothing,
            orderUpdatedAt = Nothing,
            orderFulfillments =
              Just
                [ Spec.Fulfillment
                    { fulfillmentId = Nothing,
                      fulfillmentStops = Just $ map CommonUtils.makeStop details.stops,
                      fulfillmentAgent = Nothing,
                      fulfillmentCustomer = Nothing,
                      fulfillmentState =
                        Just $
                          Spec.FulfillmentState
                            { fulfillmentStateDescriptor =
                                Just $
                                  Spec.Descriptor
                                    { descriptorLongDesc = Nothing,
                                      descriptorCode = Just $ show Enums.EDIT_STOP,
                                      descriptorName = Nothing,
                                      descriptorShortDesc = Nothing
                                    }
                            },
                      fulfillmentTags = Nothing,
                      fulfillmentType = Nothing,
                      fulfillmentVehicle = Nothing
                    }
                ]
          },
      updateReqMessageUpdateTarget = "order.fullfillments"
    }
mkUpdateMessage req (UUpdateStopsBuildReqDetails details) = do
  let mkUpdatedStop stop = (CommonUtils.makeStop stop.location) {Spec.stopId = show <$> stop.order}
      updateStopsTags =
        [ Tag.getFullTagGroup
            Tag.UPDATE_DETAILS
            [Tag.getFullTag Tag.STOPS_VERSION (T.pack . show <$> details.stopsVersion)]
        ]
  Spec.UpdateReqMessage
    { updateReqMessageOrder =
        Spec.Order
          { orderDocuments = Nothing,
            orderBilling = Nothing,
            orderCancellation = Nothing,
            orderCancellationTerms = Nothing,
            orderId = Just $ req.bppBookingId.getId,
            orderItems = Nothing,
            orderProvider = Nothing,
            orderQuote = Nothing,
            orderCreatedAt = Nothing,
            orderUpdatedAt = Nothing,
            orderTags = Just updateStopsTags,
            orderStatus = Nothing,
            orderPayments = Nothing,
            orderFulfillments =
              Just
                [ Spec.Fulfillment
                    { fulfillmentId = Nothing,
                      fulfillmentStops = Just $ map mkUpdatedStop details.stops,
                      fulfillmentAgent = Nothing,
                      fulfillmentCustomer = Nothing,
                      fulfillmentState =
                        Just $
                          Spec.FulfillmentState
                            { fulfillmentStateDescriptor =
                                Just $
                                  Spec.Descriptor
                                    { descriptorLongDesc = Nothing,
                                      descriptorCode = Just $ show Enums.UPDATE_STOPS,
                                      descriptorName = Nothing,
                                      descriptorShortDesc = Nothing
                                    }
                            },
                      fulfillmentTags = Nothing,
                      fulfillmentType = Nothing,
                      fulfillmentVehicle = Nothing
                    }
                ]
          },
      updateReqMessageUpdateTarget = "order.fullfillments"
    }
mkUpdateMessage req (UChangeServiceTierBuildReqDetails details) = do
  let changeServiceTierTags =
        [ Tag.getFullTagGroup
            Tag.CHANGE_SERVICE_TIER_DETAILS
            [ Tag.getFullTag Tag.NEW_VEHICLE_SERVICE_TIER (Just . T.pack $ show details.newVehicleServiceTier)
            ]
        ]
  Spec.UpdateReqMessage
    { updateReqMessageOrder =
        Spec.Order
          { orderDocuments = Nothing,
            orderBilling = Nothing,
            orderCancellation = Nothing,
            orderCancellationTerms = Nothing,
            orderId = Just $ req.bppBookingId.getId,
            orderProvider = Nothing,
            orderQuote = Nothing,
            orderCreatedAt = Nothing,
            orderUpdatedAt = Nothing,
            orderStatus = Nothing,
            orderPayments = Nothing,
            orderTags = Just changeServiceTierTags,
            orderItems =
              Just
                [ Spec.Item
                    { itemAddOns = Nothing,
                      itemCategoryIds = Nothing,
                      itemCancellationTerms = Nothing,
                      itemDescriptor = Nothing,
                      itemFulfillmentIds = Nothing,
                      itemId = Just details.bppQuoteId,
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
                      fulfillmentStops = Nothing,
                      fulfillmentAgent = Nothing,
                      fulfillmentCustomer = Nothing,
                      fulfillmentState =
                        Just $
                          Spec.FulfillmentState
                            { fulfillmentStateDescriptor =
                                Just $
                                  Spec.Descriptor
                                    { descriptorLongDesc = Nothing,
                                      descriptorCode = Just $ show Enums.CHANGE_SERVICE_TIER,
                                      descriptorName = Nothing,
                                      descriptorShortDesc = Nothing
                                    }
                            },
                      fulfillmentTags = Nothing,
                      fulfillmentType = Nothing,
                      fulfillmentVehicle = Nothing
                    }
                ]
          },
      updateReqMessageUpdateTarget = "order.items, order.fullfillments"
    }
mkUpdateMessage req (UAddBaggageBuildReqDetails details) = do
  let addBaggageTags =
        [ Tag.getFullTagGroup
            Tag.SEARCH_REQUEST_INFO
            [ Tag.getFullTag Tag.NUMBER_OF_LUGGAGE (Just . T.pack $ show details.numberOfLuggages)
            ]
        ]
  Spec.UpdateReqMessage
    { updateReqMessageOrder =
        Spec.Order
          { orderDocuments = Nothing,
            orderBilling = Nothing,
            orderCancellation = Nothing,
            orderCancellationTerms = Nothing,
            orderId = Just $ req.bppBookingId.getId,
            orderProvider = Nothing,
            orderQuote = Nothing,
            orderCreatedAt = Nothing,
            orderUpdatedAt = Nothing,
            orderStatus = Nothing,
            orderPayments = Nothing,
            orderTags = Just addBaggageTags,
            orderItems = Nothing,
            orderFulfillments =
              Just
                [ Spec.Fulfillment
                    { fulfillmentId = Nothing,
                      fulfillmentStops = Nothing,
                      fulfillmentAgent = Nothing,
                      fulfillmentCustomer = Nothing,
                      fulfillmentState =
                        Just $
                          Spec.FulfillmentState
                            { fulfillmentStateDescriptor =
                                Just $
                                  Spec.Descriptor
                                    { descriptorLongDesc = Nothing,
                                      descriptorCode = Just $ show Enums.ADD_BAGGAGE,
                                      descriptorName = Nothing,
                                      descriptorShortDesc = Nothing
                                    }
                            },
                      fulfillmentTags = Nothing,
                      fulfillmentType = Nothing,
                      fulfillmentVehicle = Nothing
                    }
                ]
          },
      updateReqMessageUpdateTarget = "order.fullfillments"
    }
mkUpdateMessage req (UAcUpgradeBuildReqDetails details) = do
  Spec.UpdateReqMessage
    { updateReqMessageOrder =
        Spec.Order
          { orderDocuments = Nothing,
            orderBilling = Nothing,
            orderCancellation = Nothing,
            orderCancellationTerms = Nothing,
            orderId = Just $ req.bppBookingId.getId,
            orderProvider = Nothing,
            orderQuote = Nothing,
            orderCreatedAt = Nothing,
            orderUpdatedAt = Nothing,
            orderStatus = Just $ show details.status,
            orderPayments = Nothing,
            orderTags = Nothing,
            orderItems = Nothing,
            orderFulfillments =
              Just
                [ Spec.Fulfillment
                    { fulfillmentId = Just details.bppRideId.getId,
                      fulfillmentStops = Nothing,
                      fulfillmentAgent = Nothing,
                      fulfillmentCustomer = Nothing,
                      fulfillmentState =
                        Just $
                          Spec.FulfillmentState
                            { fulfillmentStateDescriptor =
                                Just $
                                  Spec.Descriptor
                                    { descriptorLongDesc = Nothing,
                                      descriptorCode = Just $ show Enums.AC_UPGRADE,
                                      descriptorName = Nothing,
                                      descriptorShortDesc = Nothing
                                    }
                            },
                      fulfillmentTags = Nothing,
                      fulfillmentType = Nothing,
                      fulfillmentVehicle = Nothing
                    }
                ]
          },
      updateReqMessageUpdateTarget = "order.fullfillments"
    }
