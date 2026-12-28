{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | The rider platform's code-owned text keys, one type per table that holds the text.
-- See "Domain.Types.TranslationKey" for the stored form and the legacy-name rule.
module Domain.Types.TranslationKeys
  ( RiderTranslationKey (..),
    RiderPushKey (..),
    SmsKey (..),
    pushNotificationType,
  )
where

import qualified BecknV2.OnDemand.Enums as Enums
import qualified Data.Text as T
import qualified Domain.Types.MerchantMessage as DMM
import qualified Domain.Types.ServiceTierType as DST
import Domain.Types.TranslationKey
import qualified IssueManagement.Common as IC
import qualified Kernel.External.Notification.Interface.Types as Notification
import Kernel.Prelude
import qualified Lib.Payment.Domain.Types.PaymentOrder as DOrder
import qualified Text.Show

-- | Text stored in the rider @translations@ table.
data RiderTranslationKey
  = ServiceTier_Name DST.ServiceTierType
  | ServiceTier_ShortDescription DST.ServiceTierType
  | -- The description a refund gets when the admin or agent types none
    Refund_Description_AdminInitiated
  | Refund_Description_AgentInitiated
  | -- The trip kind named in the scheduled-ride reminders
    TripCategory_Name_Rental
  | TripCategory_Name_InterCity
  | -- The line the iOS Live Activity shows when a ride ends without a trip
    LiveActivity_Message_SearchExpired
  | LiveActivity_Message_NoDriversFound
  | LiveActivity_Message_DriverCancelled
  | LiveActivity_Message_UserCancelled
  | -- The part of a bus trip's details that changed, named in the trip-updated push
    Frfs_UpdatedField_DriverAndBus
  | Frfs_UpdatedField_BusNumber
  | Frfs_UpdatedField_Driver
  | -- The end-of-ride fare-change line on the booking (SharedLogic.FareUpdateReason): one whole
    -- sentence per outcome ({amount}, {distance}, {time}), and the units ({value})
    FareUpdate_Sentence_Increased
  | FareUpdate_Sentence_IncreasedDistanceLonger
  | FareUpdate_Sentence_IncreasedTimeLonger
  | FareUpdate_Sentence_IncreasedDistanceAndTimeLonger
  | FareUpdate_Sentence_IncreasedWaitTimeLonger
  | FareUpdate_Sentence_IncreasedDistanceLongerWaitTimeLonger
  | FareUpdate_Sentence_IncreasedTimeLongerWaitTimeLonger
  | FareUpdate_Sentence_IncreasedDistanceAndTimeLongerWaitTimeLonger
  | FareUpdate_Sentence_Reduced
  | FareUpdate_Sentence_ReducedDistanceShorter
  | FareUpdate_Sentence_ReducedRideShorter
  | FareUpdate_Unit_Kilometres
  | FareUpdate_Unit_Metres
  | FareUpdate_Unit_Hours
  | FareUpdate_Unit_Minutes
  | -- An offer row's texts, by the row's id; the dashboard lists them from the city's offers
    Offer_Title Text
  | Offer_Description Text
  | Offer_Tnc Text
  | Offer_FareSplitTitle Text
  | Offer_FareSplitSubtitle Text
  | Offer_FareSplitCustomerLabel Text
  | Offer_FareSplitDiscountLabel Text
  | -- The title a fare line has on the rider's invoice
    FareBreakup_Title_RideEditCharge
  | FareBreakup_Title_FareRoundOff
  | FareBreakup_Title_AcUpgradeCharge
  | -- The error a rider sees when a stop can't be changed
    StopChange_Error_StopAlreadyReached
  | StopChange_Error_StopTooClose
  | StopChange_Error_StopNotPending
  | -- Untyped: a name held or built by a config row (a cancellation reason, a pass text), or sent
    -- by another service. Stored and read under the name as given.
    Untyped_Key Text
  deriving stock (Eq, Generic)

instance Show RiderTranslationKey where
  show = \case
    ServiceTier_Name t -> dotted ["ServiceTier", "Name", keyName t]
    ServiceTier_ShortDescription t -> dotted ["ServiceTier", "ShortDescription", keyName t]
    Offer_Title offerId -> dotted ["Offer", "Title", offerId]
    Offer_Description offerId -> dotted ["Offer", "Description", offerId]
    Offer_Tnc offerId -> dotted ["Offer", "Tnc", offerId]
    Offer_FareSplitTitle offerId -> dotted ["Offer", "FareSplit", "Title", offerId]
    Offer_FareSplitSubtitle offerId -> dotted ["Offer", "FareSplit", "Subtitle", offerId]
    Offer_FareSplitCustomerLabel offerId -> dotted ["Offer", "FareSplit", "CustomerLabel", offerId]
    Offer_FareSplitDiscountLabel offerId -> dotted ["Offer", "FareSplit", "DiscountLabel", offerId]
    Untyped_Key name -> T.unpack name
    k -> dottedConstructorName k

instance IsTranslationKey RiderTranslationKey where
  allKeys =
    concat
      [ map ServiceTier_Name serviceTiers,
        map ServiceTier_ShortDescription serviceTiers,
        [ Refund_Description_AdminInitiated,
          Refund_Description_AgentInitiated,
          TripCategory_Name_Rental,
          TripCategory_Name_InterCity,
          LiveActivity_Message_SearchExpired,
          LiveActivity_Message_NoDriversFound,
          LiveActivity_Message_DriverCancelled,
          LiveActivity_Message_UserCancelled,
          Frfs_UpdatedField_DriverAndBus,
          Frfs_UpdatedField_BusNumber,
          Frfs_UpdatedField_Driver,
          FareBreakup_Title_RideEditCharge,
          FareBreakup_Title_FareRoundOff,
          FareBreakup_Title_AcUpgradeCharge,
          FareUpdate_Sentence_Increased,
          FareUpdate_Sentence_IncreasedDistanceLonger,
          FareUpdate_Sentence_IncreasedTimeLonger,
          FareUpdate_Sentence_IncreasedDistanceAndTimeLonger,
          FareUpdate_Sentence_IncreasedWaitTimeLonger,
          FareUpdate_Sentence_IncreasedDistanceLongerWaitTimeLonger,
          FareUpdate_Sentence_IncreasedTimeLongerWaitTimeLonger,
          FareUpdate_Sentence_IncreasedDistanceAndTimeLongerWaitTimeLonger,
          FareUpdate_Sentence_Reduced,
          FareUpdate_Sentence_ReducedDistanceShorter,
          FareUpdate_Sentence_ReducedRideShorter,
          FareUpdate_Unit_Kilometres,
          FareUpdate_Unit_Metres,
          FareUpdate_Unit_Hours,
          FareUpdate_Unit_Minutes,
          StopChange_Error_StopAlreadyReached,
          StopChange_Error_StopTooClose,
          StopChange_Error_StopNotPending
        ]
      ]
    where
      serviceTiers = [minBound .. maxBound]

  legacyKeyName = \case
    ServiceTier_Name _ -> Nothing
    ServiceTier_ShortDescription _ -> Nothing
    Refund_Description_AdminInitiated -> Nothing
    Refund_Description_AgentInitiated -> Nothing
    TripCategory_Name_Rental -> Nothing
    TripCategory_Name_InterCity -> Nothing
    LiveActivity_Message_SearchExpired -> Nothing
    LiveActivity_Message_NoDriversFound -> Nothing
    LiveActivity_Message_DriverCancelled -> Nothing
    LiveActivity_Message_UserCancelled -> Nothing
    Frfs_UpdatedField_DriverAndBus -> Nothing
    Frfs_UpdatedField_BusNumber -> Nothing
    Frfs_UpdatedField_Driver -> Nothing
    FareBreakup_Title_RideEditCharge -> Nothing
    FareBreakup_Title_FareRoundOff -> Nothing
    FareBreakup_Title_AcUpgradeCharge -> Nothing
    FareUpdate_Sentence_Increased -> Nothing
    FareUpdate_Sentence_IncreasedDistanceLonger -> Nothing
    FareUpdate_Sentence_IncreasedTimeLonger -> Nothing
    FareUpdate_Sentence_IncreasedDistanceAndTimeLonger -> Nothing
    FareUpdate_Sentence_IncreasedWaitTimeLonger -> Nothing
    FareUpdate_Sentence_IncreasedDistanceLongerWaitTimeLonger -> Nothing
    FareUpdate_Sentence_IncreasedTimeLongerWaitTimeLonger -> Nothing
    FareUpdate_Sentence_IncreasedDistanceAndTimeLongerWaitTimeLonger -> Nothing
    FareUpdate_Sentence_Reduced -> Nothing
    FareUpdate_Sentence_ReducedDistanceShorter -> Nothing
    FareUpdate_Sentence_ReducedRideShorter -> Nothing
    FareUpdate_Unit_Kilometres -> Nothing
    FareUpdate_Unit_Metres -> Nothing
    FareUpdate_Unit_Hours -> Nothing
    FareUpdate_Unit_Minutes -> Nothing
    StopChange_Error_StopAlreadyReached -> Nothing
    StopChange_Error_StopTooClose -> Nothing
    StopChange_Error_StopNotPending -> Nothing
    -- The offer rows are stored under the name the offer lookup builds from the offer id
    Offer_Title offerId -> Just ("OFFER_" <> offerId <> "_title")
    Offer_Description offerId -> Just ("OFFER_" <> offerId <> "_description")
    Offer_Tnc offerId -> Just ("OFFER_" <> offerId <> "_tnc")
    Offer_FareSplitTitle _ -> Nothing
    Offer_FareSplitSubtitle _ -> Nothing
    Offer_FareSplitCustomerLabel _ -> Nothing
    Offer_FareSplitDiscountLabel _ -> Nothing
    Untyped_Key _ -> Nothing

-- | Text stored in the rider @merchant_push_notification@ table.
data RiderPushKey
  = RiderPush_Booking_CancelledWithRide
  | RiderPush_Booking_CancelledNoRide
  | RiderPush_Booking_Reallocated
  | RiderPush_Booking_EstimateReallocated
  | RiderPush_Trip_Started
  | RiderPush_Trip_Finished
  | RiderPush_Refund_RequestApproved
  | RiderPush_Refund_RequestRejected
  | RiderPush_Refund_Failed
  | RiderPush_Refund_Succeeded
  | RiderPush_IssueStatus IC.IssueStatus
  | RiderPush_IssueChat_Title
  | RiderPush_IssueChat_ImageFallback
  | RiderPush_IssueChat_MessageFallback
  | -- Search and quotes
    RiderPush_Search_Expired
  | RiderPush_Quote_Received
  | RiderPush_Quote_DriverIncoming
  | -- Driver and trip progress
    RiderPush_Driver_Assigned
  | RiderPush_Driver_AssignedScheduled
  | RiderPush_ScheduledRide_Reminder
  | RiderPush_Driver_BetterAssigned
  | RiderPush_Driver_OnTheWay
  | RiderPush_Driver_Reaching
  | RiderPush_Driver_Reached
  | RiderPush_Driver_ReachedOtpLess
  | RiderPush_Driver_ReachedDestination
  | RiderPush_Driver_ReachingDestination
  | RiderPush_Driver_StartedReturnTrip
  | RiderPush_Trip_Updated
  | RiderPush_Ride_OtpConfirmed
  | RiderPush_Ride_ServiceTierChanged
  | RiderPush_Ride_StopReached
  | RiderPush_Ride_TollCrossed
  | RiderPush_Ride_TollChargeApprovalRequired
  | RiderPush_Ride_FareUpdated
  | RiderPush_Ride_MissedCall
  | RiderPush_RideChat_Title
  | RiderPush_Ride_EditDestError Enums.EditDestinationError
  | RiderPush_AcUpgrade_Error Enums.AcUpgradeError
  | RiderPush_Ride_EndOffer
  | RiderPush_Ride_FirstRide
  | RiderPush_Ride_EkdLiveCallFeedback
  | RiderPush_Parcel_ImageUploaded
  | -- Account
    RiderPush_Account_RegistrationApproved
  | RiderPush_Account_Deleted
  | RiderPush_CancellationRate_NudgeDaily
  | RiderPush_CancellationRate_NudgeWeekly
  | RiderPush_CancellationRate_NudgeMonthly
  | -- Safety (sent to the rider's emergency contacts)
    RiderPush_Safety_AlertDeviation
  | RiderPush_Safety_AlertRideStoppage
  | RiderPush_Safety_FollowRide
  | RiderPush_Safety_SosAlert
  | RiderPush_Safety_SosResolved
  | RiderPush_Safety_SosResolvedSafe
  | RiderPush_Safety_LiveTrackingStarted
  | RiderPush_Safety_LiveTrackingStopped
  | RiderPush_Safety_ShareRideInvite
  | RiderPush_Safety_MockDrillStarting
  | RiderPush_Safety_MockDrill
  | RiderPush_Safety_PostRideCheck
  | RiderPush_Safety_EarlyRideEndCheck
  | RiderPush_Safety_EmergencyContactAdded
  | -- Rewards and referrals
    RiderPush_Reward_Unlock
  | RiderPush_OfferCashback_Initiated
  | RiderPush_OfferCashback_Completed
  | RiderPush_OfferCashback_Failed
  | RiderPush_Referral_BonusEarned
  | RiderPush_Referral_RewardAddVpa
  | RiderPush_Referral_ReferredByRewardAddVpa
  | RiderPush_Driver_Birthday
  | -- Public transport
    RiderPush_Bus_TripStarted
  | RiderPush_Bus_TripEnded
  | RiderPush_Bus_ApproachingNearing
  | RiderPush_Bus_ApproachingRelaxed
  | RiderPush_Bus_PrevStopCrossed
  | RiderPush_Frfs_TripDetailsUpdated
  | RiderPush_Frfs_CancelledByOps
  | RiderPush_Frfs_RescheduledByOps
  | RiderPush_Frfs_TripCancelledByOperatorOnline
  | RiderPush_Frfs_TripCancelledByOperatorPass
  | RiderPush_Frfs_TripCancelledByOperatorPassPartial
  | RiderPush_Shuttle_TrackingOnStart
  | RiderPush_Shuttle_TripPlanned
  | RiderPush_Shuttle_StopApproved
  | RiderPush_Shuttle_StopRejected
  | RiderPush_Ticket_Cancelled
  | RiderPush_Pass_ExpiryReminder
  | RiderPush_FavBus_Live
  | RiderPush_FavBus_Scheduled
  | RiderPush_FavBus_NoBus
  | RiderPush_FavBus_Arriving
  | -- Parking: the stay is ending, and each step of a violation of a plate the rider parked
    RiderPush_Parking_StayEndingSoon
  | RiderPush_Parking_Warned
  | RiderPush_Parking_FineApproved
  | RiderPush_Parking_Clamped
  | RiderPush_Parking_Towed
  | RiderPush_Parking_Paid
  | RiderPush_Parking_Waived
  | RiderPush_Parking_Cancelled
  | RiderPush_Parking_Released
  | RiderPush_Parking_BayChanged
  | -- Payment order status, one key per service type and outcome
    RiderPush_Payment DOrder.PaymentServiceType Notification.Category
  | -- Untyped: a push name held by a config row (a scheduled notification, a feedback rule) or
    -- sent by another service. Read under the name as given.
    RiderPush_Untyped Text
  deriving stock (Eq, Generic)

instance Show RiderPushKey where
  show = \case
    RiderPush_IssueStatus status -> dotted ["RiderPush", "IssueStatus", keyName status]
    RiderPush_Ride_EditDestError code -> dotted ["RiderPush", "Ride", "EditDestError", keyName code]
    RiderPush_AcUpgrade_Error code -> dotted ["RiderPush", "AcUpgrade", "Error", keyName code]
    RiderPush_Payment serviceType category -> dotted ["RiderPush", "Payment", keyName serviceType, keyName category]
    RiderPush_Untyped name -> T.unpack name
    k -> dottedConstructorName k

instance IsTranslationKey RiderPushKey where
  allKeys =
    [ RiderPush_Booking_CancelledWithRide,
      RiderPush_Booking_CancelledNoRide,
      RiderPush_Booking_Reallocated,
      RiderPush_Booking_EstimateReallocated,
      RiderPush_Trip_Started,
      RiderPush_Trip_Finished,
      RiderPush_Refund_RequestApproved,
      RiderPush_Refund_RequestRejected,
      RiderPush_Refund_Failed,
      RiderPush_Refund_Succeeded
    ]
      <> map RiderPush_IssueStatus [minBound .. maxBound]
      <> [ RiderPush_IssueChat_Title,
           RiderPush_IssueChat_ImageFallback,
           RiderPush_IssueChat_MessageFallback,
           RiderPush_Search_Expired,
           RiderPush_Quote_Received,
           RiderPush_Quote_DriverIncoming,
           RiderPush_Driver_Assigned,
           RiderPush_Driver_AssignedScheduled,
           RiderPush_ScheduledRide_Reminder,
           RiderPush_Driver_BetterAssigned,
           RiderPush_Driver_OnTheWay,
           RiderPush_Driver_Reaching,
           RiderPush_Driver_Reached,
           RiderPush_Driver_ReachedOtpLess,
           RiderPush_Driver_ReachedDestination,
           RiderPush_Driver_ReachingDestination,
           RiderPush_Driver_StartedReturnTrip,
           RiderPush_Trip_Updated,
           RiderPush_Ride_OtpConfirmed,
           RiderPush_Ride_ServiceTierChanged,
           RiderPush_Ride_StopReached,
           RiderPush_Ride_TollCrossed,
           RiderPush_Ride_TollChargeApprovalRequired,
           RiderPush_Ride_FareUpdated,
           RiderPush_Ride_MissedCall,
           RiderPush_RideChat_Title,
           RiderPush_Ride_EndOffer,
           RiderPush_Ride_FirstRide,
           RiderPush_Ride_EkdLiveCallFeedback,
           RiderPush_Parcel_ImageUploaded,
           RiderPush_Account_RegistrationApproved,
           RiderPush_Account_Deleted,
           RiderPush_CancellationRate_NudgeDaily,
           RiderPush_CancellationRate_NudgeWeekly,
           RiderPush_CancellationRate_NudgeMonthly,
           RiderPush_Safety_AlertDeviation,
           RiderPush_Safety_AlertRideStoppage,
           RiderPush_Safety_FollowRide,
           RiderPush_Safety_SosAlert,
           RiderPush_Safety_SosResolved,
           RiderPush_Safety_SosResolvedSafe,
           RiderPush_Safety_LiveTrackingStarted,
           RiderPush_Safety_LiveTrackingStopped,
           RiderPush_Safety_ShareRideInvite,
           RiderPush_Safety_MockDrillStarting,
           RiderPush_Safety_MockDrill,
           RiderPush_Safety_PostRideCheck,
           RiderPush_Safety_EarlyRideEndCheck,
           RiderPush_Safety_EmergencyContactAdded,
           RiderPush_Reward_Unlock,
           RiderPush_OfferCashback_Initiated,
           RiderPush_OfferCashback_Completed,
           RiderPush_OfferCashback_Failed,
           RiderPush_Referral_BonusEarned,
           RiderPush_Referral_RewardAddVpa,
           RiderPush_Referral_ReferredByRewardAddVpa,
           RiderPush_Driver_Birthday,
           RiderPush_Bus_TripStarted,
           RiderPush_Bus_TripEnded,
           RiderPush_Bus_ApproachingNearing,
           RiderPush_Bus_ApproachingRelaxed,
           RiderPush_Bus_PrevStopCrossed,
           RiderPush_Frfs_TripDetailsUpdated,
           RiderPush_Frfs_CancelledByOps,
           RiderPush_Frfs_RescheduledByOps,
           RiderPush_Frfs_TripCancelledByOperatorOnline,
           RiderPush_Frfs_TripCancelledByOperatorPass,
           RiderPush_Frfs_TripCancelledByOperatorPassPartial,
           RiderPush_Shuttle_TrackingOnStart,
           RiderPush_Shuttle_TripPlanned,
           RiderPush_Shuttle_StopApproved,
           RiderPush_Shuttle_StopRejected,
           RiderPush_Ticket_Cancelled,
           RiderPush_Pass_ExpiryReminder,
           RiderPush_FavBus_Live,
           RiderPush_FavBus_Scheduled,
           RiderPush_FavBus_NoBus,
           RiderPush_FavBus_Arriving,
           RiderPush_Parking_StayEndingSoon,
           RiderPush_Parking_Warned,
           RiderPush_Parking_FineApproved,
           RiderPush_Parking_Clamped,
           RiderPush_Parking_Towed,
           RiderPush_Parking_Paid,
           RiderPush_Parking_Waived,
           RiderPush_Parking_Cancelled,
           RiderPush_Parking_Released,
           RiderPush_Parking_BayChanged
         ]
      <> map RiderPush_Ride_EditDestError [minBound .. maxBound]
      <> map RiderPush_AcUpgrade_Error [minBound .. maxBound]
      <> [ RiderPush_Payment serviceType category
           | serviceType <- [minBound .. maxBound],
             category <- paymentCategories
         ]
    where
      paymentCategories =
        [ Notification.REFUND_PENDING,
          Notification.REFUND_FAILED,
          Notification.REFUND_SUCCESS,
          Notification.FULFILLMENT_PENDING,
          Notification.FULFILLMENT_SUCCESS
        ]

  legacyKeyName = \case
    RiderPush_Booking_CancelledWithRide -> Just "BOOKING_CANCEL_WITH_RIDE"
    RiderPush_Booking_CancelledNoRide -> Just "BOOKING_CANCEL_WITH_NO_RIDE"
    RiderPush_Booking_Reallocated -> Just "BOOKING_REALLOCATED"
    RiderPush_Booking_EstimateReallocated -> Just "EST_OR_QUOTE_REALLOCATED"
    RiderPush_Trip_Started -> Just "TRIP_STARTED"
    RiderPush_Trip_Finished -> Just "TRIP_FINISHED"
    RiderPush_Refund_RequestApproved -> Just "REFUND_REQUEST_APPROVED"
    RiderPush_Refund_RequestRejected -> Just "REFUND_REQUEST_REJECTED"
    RiderPush_Refund_Failed -> Just "REFUND_FAILED"
    RiderPush_Refund_Succeeded -> Just "REFUND_SUCCESS"
    RiderPush_IssueStatus _ -> Nothing
    RiderPush_IssueChat_Title -> Nothing
    RiderPush_IssueChat_ImageFallback -> Nothing
    RiderPush_IssueChat_MessageFallback -> Nothing
    RiderPush_Search_Expired -> Just "EXPIRED_CASE"
    RiderPush_Quote_Received -> Just "QUOTE_RECEIVED"
    RiderPush_Quote_DriverIncoming -> Just "DRIVER_QUOTE_INCOMING"
    RiderPush_Driver_Assigned -> Just "DRIVER_ASSIGNMENT"
    RiderPush_Driver_AssignedScheduled -> Nothing
    RiderPush_ScheduledRide_Reminder -> Nothing
    RiderPush_Driver_BetterAssigned -> Just "BETTER_DRIVER_ASSIGNED"
    RiderPush_Driver_OnTheWay -> Just "DRIVER_ON_THE_WAY"
    RiderPush_Driver_Reaching -> Just "DRIVER_REACHING"
    RiderPush_Driver_Reached -> Just "DRIVER_HAS_REACHED"
    RiderPush_Driver_ReachedOtpLess -> Just "DRIVER_HAS_REACHED_OTP_LESS"
    RiderPush_Driver_ReachedDestination -> Just "DRIVER_HAS_REACHED_DESTINATION"
    RiderPush_Driver_ReachingDestination -> Just "DRIVER_REACHING_DESTINATION"
    RiderPush_Driver_StartedReturnTrip -> Just "DRIVER_STARTED_RETURN_TRIP"
    RiderPush_Trip_Updated -> Just "TRIP_UPDATED"
    RiderPush_Ride_OtpConfirmed -> Just "OTP_RIDE_CONFIRMED"
    RiderPush_Ride_ServiceTierChanged -> Just "SERVICE_TIER_CHANGED"
    RiderPush_Ride_StopReached -> Just "STOP_REACHED"
    RiderPush_Ride_TollCrossed -> Just "TOLL_CROSSED"
    RiderPush_Ride_TollChargeApprovalRequired -> Just "TOLL_CHARGE_APPROVAL_REQUIRED"
    RiderPush_Ride_FareUpdated -> Just "RIDE_FARE_UPDATED"
    RiderPush_Ride_MissedCall -> Just "FCM_CHAT_MESSAGE"
    RiderPush_RideChat_Title -> Nothing
    RiderPush_Ride_EditDestError _ -> Nothing
    RiderPush_AcUpgrade_Error _ -> Nothing
    RiderPush_Ride_EndOffer -> Just "RIDE_END_OFFER"
    RiderPush_Ride_FirstRide -> Just "FIRST_RIDE_EVENT"
    RiderPush_Ride_EkdLiveCallFeedback -> Just "EKD_LIVE_CALL_FEEDBACK"
    RiderPush_Parcel_ImageUploaded -> Just "PARCEL_IMAGE_UPLOADED"
    RiderPush_Account_RegistrationApproved -> Just "REGISTRATION_APPROVED"
    RiderPush_Account_Deleted -> Just "ACCOUNT_DELETED"
    RiderPush_CancellationRate_NudgeDaily -> Just "CUSTOMER_CANCELLATION_RATE_NUDGE_DAILY"
    RiderPush_CancellationRate_NudgeWeekly -> Just "CUSTOMER_CANCELLATION_RATE_NUDGE_WEEKLY"
    RiderPush_CancellationRate_NudgeMonthly -> Just "CUSTOMER_CANCELLATION_RATE_NUDGE_MONTHLY"
    RiderPush_Safety_AlertDeviation -> Just "SAFETY_ALERT_DEVIATION"
    RiderPush_Safety_AlertRideStoppage -> Just "SAFETY_ALERT_RIDE_STOPPAGE"
    RiderPush_Safety_FollowRide -> Just "FOLLOW_RIDE"
    RiderPush_Safety_SosAlert -> Just "SOS_ALERT"
    RiderPush_Safety_SosResolved -> Just "SOS_RESOLVED"
    RiderPush_Safety_SosResolvedSafe -> Just "SOS_RESOLVED_SAFE"
    RiderPush_Safety_LiveTrackingStarted -> Just "LIVE_TRACKING_STARTED"
    RiderPush_Safety_LiveTrackingStopped -> Just "LIVE_TRACKING_STOPPED"
    RiderPush_Safety_ShareRideInvite -> Nothing
    RiderPush_Safety_MockDrillStarting -> Nothing
    RiderPush_Safety_MockDrill -> Nothing
    RiderPush_Safety_PostRideCheck -> Nothing
    RiderPush_Safety_EarlyRideEndCheck -> Nothing
    RiderPush_Safety_EmergencyContactAdded -> Nothing
    RiderPush_Reward_Unlock -> Just "REWARD_UNLOCK"
    RiderPush_OfferCashback_Initiated -> Just "OFFER_CASHBACK_INITIATED"
    RiderPush_OfferCashback_Completed -> Just "OFFER_CASHBACK_COMPLETED"
    RiderPush_OfferCashback_Failed -> Just "OFFER_CASHBACK_FAILED"
    RiderPush_Referral_BonusEarned -> Just "REFERRAL_BONUS_EARNED"
    RiderPush_Referral_RewardAddVpa -> Just "REFERRAL_REWARD_ADD_VPA"
    RiderPush_Referral_ReferredByRewardAddVpa -> Just "REFERRED_BY_REWARD_ADD_VPA"
    RiderPush_Driver_Birthday -> Just "DRIVER_BIRTHDAY"
    RiderPush_Bus_TripStarted -> Just "BUS_TRIP_STARTED"
    RiderPush_Bus_TripEnded -> Just "BUS_TRIP_ENDED"
    RiderPush_Bus_ApproachingNearing -> Just "BUS_APPROACHING_NEARING"
    RiderPush_Bus_ApproachingRelaxed -> Just "BUS_APPROACHING_RELAXED"
    RiderPush_Bus_PrevStopCrossed -> Just "BUS_PREV_STOP_CROSSED"
    RiderPush_Frfs_TripDetailsUpdated -> Just "FRFS_TRIP_DETAILS_UPDATED"
    RiderPush_Frfs_CancelledByOps -> Just "FRFS_CANCELLED_BY_OPS"
    RiderPush_Frfs_RescheduledByOps -> Just "FRFS_RESCHEDULED_BY_OPS"
    RiderPush_Frfs_TripCancelledByOperatorOnline -> Just "FRFS_TRIP_CANCELLED_BY_OPERATOR_ONLINE"
    RiderPush_Frfs_TripCancelledByOperatorPass -> Just "FRFS_TRIP_CANCELLED_BY_OPERATOR_PASS"
    RiderPush_Frfs_TripCancelledByOperatorPassPartial -> Just "FRFS_TRIP_CANCELLED_BY_OPERATOR_PASS_PARTIAL"
    RiderPush_Shuttle_TrackingOnStart -> Just "SHUTTLE_TRACKING_ON_START"
    RiderPush_Shuttle_TripPlanned -> Nothing
    RiderPush_Shuttle_StopApproved -> Nothing
    RiderPush_Shuttle_StopRejected -> Nothing
    RiderPush_Ticket_Cancelled -> Just "TICKET_CANCELLED"
    RiderPush_Pass_ExpiryReminder -> Just "PASS_EXPIRY_REMINDER"
    RiderPush_FavBus_Live -> Just "FAV_BUS_REMINDER_LIVE"
    RiderPush_FavBus_Scheduled -> Just "FAV_BUS_REMINDER_SCHEDULED"
    RiderPush_FavBus_NoBus -> Just "FAV_BUS_REMINDER_NO_BUS"
    RiderPush_FavBus_Arriving -> Just "FAV_BUS_REMINDER_ARRIVING"
    RiderPush_Parking_StayEndingSoon -> Nothing
    RiderPush_Parking_Warned -> Nothing
    RiderPush_Parking_FineApproved -> Nothing
    RiderPush_Parking_Clamped -> Nothing
    RiderPush_Parking_Towed -> Nothing
    RiderPush_Parking_Paid -> Nothing
    RiderPush_Parking_Waived -> Nothing
    RiderPush_Parking_Cancelled -> Nothing
    RiderPush_Parking_Released -> Nothing
    RiderPush_Parking_BayChanged -> Nothing
    RiderPush_Payment serviceType category -> Just (keyName serviceType <> "_" <> keyName category)
    RiderPush_Untyped _ -> Nothing

-- | The notification type a key's first row gets when the dashboard creates it: the one the
-- sender passes in code, so the row only carries the texts. Nothing for keys whose sender takes
-- the type from the row; their first row keeps coming from SQL or ConfigPilot.
pushNotificationType :: RiderPushKey -> Maybe Notification.Category
pushNotificationType = \case
  RiderPush_IssueStatus _ -> Just Notification.CHAT_MESSAGE
  RiderPush_IssueChat_Title -> Just Notification.CHAT_MESSAGE
  RiderPush_IssueChat_ImageFallback -> Just Notification.CHAT_MESSAGE
  RiderPush_IssueChat_MessageFallback -> Just Notification.CHAT_MESSAGE
  RiderPush_Driver_AssignedScheduled -> Just Notification.DRIVER_ASSIGNMENT
  RiderPush_ScheduledRide_Reminder -> Just Notification.SCHEDULED_RIDE_REMINDER
  RiderPush_Trip_Updated -> Just Notification.TRIP_UPDATED
  RiderPush_RideChat_Title -> Just Notification.CHAT_MESSAGE
  RiderPush_Ride_EditDestError _ -> Just Notification.TRIP_UPDATED
  RiderPush_AcUpgrade_Error _ -> Just Notification.TRIP_UPDATED
  RiderPush_Safety_SosResolved -> Just Notification.SOS_RESOLVED
  RiderPush_Safety_SosResolvedSafe -> Just Notification.SOS_RESOLVED
  RiderPush_Safety_LiveTrackingStarted -> Just Notification.SHARE_RIDE
  RiderPush_Safety_LiveTrackingStopped -> Just Notification.SOS_RESOLVED
  RiderPush_Safety_ShareRideInvite -> Just Notification.SHARE_RIDE
  RiderPush_Safety_MockDrillStarting -> Just Notification.SOS_MOCK_DRILL_NOTIFY
  RiderPush_Safety_MockDrill -> Just Notification.SOS_MOCK_DRILL
  RiderPush_Safety_PostRideCheck -> Just Notification.POST_RIDE_SAFETY_CHECK
  RiderPush_Safety_EarlyRideEndCheck -> Just Notification.EARLY_RIDE_END_SAFETY_CHECK
  RiderPush_Safety_EmergencyContactAdded -> Just Notification.EMERGENCY_CONTACT_ADDED
  RiderPush_FavBus_Live -> Just Notification.BUS_REMINDER
  RiderPush_FavBus_Scheduled -> Just Notification.BUS_REMINDER
  RiderPush_FavBus_NoBus -> Just Notification.BUS_REMINDER
  RiderPush_FavBus_Arriving -> Just Notification.FAV_BUS_ARRIVING
  RiderPush_Frfs_TripCancelledByOperatorOnline -> Just Notification.TRIGGER_FCM
  RiderPush_Frfs_TripCancelledByOperatorPass -> Just Notification.TRIGGER_FCM
  RiderPush_Frfs_TripCancelledByOperatorPassPartial -> Just Notification.TRIGGER_FCM
  RiderPush_Payment _ category -> Just category
  RiderPush_Parking_StayEndingSoon -> Just Notification.TRIGGER_FCM
  RiderPush_Parking_Warned -> Just Notification.TRIGGER_FCM
  RiderPush_Parking_FineApproved -> Just Notification.TRIGGER_FCM
  RiderPush_Parking_Clamped -> Just Notification.TRIGGER_FCM
  RiderPush_Parking_Towed -> Just Notification.TRIGGER_FCM
  RiderPush_Parking_Paid -> Just Notification.TRIGGER_FCM
  RiderPush_Parking_Waived -> Just Notification.TRIGGER_FCM
  RiderPush_Parking_Cancelled -> Just Notification.TRIGGER_FCM
  RiderPush_Parking_Released -> Just Notification.TRIGGER_FCM
  RiderPush_Parking_BayChanged -> Just Notification.TRIGGER_FCM
  RiderPush_Shuttle_TripPlanned -> Just Notification.PASS_RELATED
  RiderPush_Shuttle_StopApproved -> Just Notification.PASS_RELATED
  RiderPush_Shuttle_StopRejected -> Just Notification.PASS_RELATED
  _ -> Nothing

-- | Text stored in @merchant_message@. The row's key column stays the 'DMM.MessageKey' enum;
-- this is the key's name in the registry and on the dashboard.
newtype SmsKey = Sms_Body DMM.MessageKey
  deriving stock (Eq)

instance Show SmsKey where
  show (Sms_Body k) = dotted ["Sms", "Body", keyName k]

instance IsTranslationKey SmsKey where
  allKeys = map Sms_Body [minBound .. maxBound]
  legacyKeyName (Sms_Body k) = Just (keyName k)
