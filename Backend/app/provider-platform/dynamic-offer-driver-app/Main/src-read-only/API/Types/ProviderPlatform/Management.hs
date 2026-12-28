{-# LANGUAGE StandaloneKindSignatures #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Types.ProviderPlatform.Management where

import qualified API.Types.ProviderPlatform.Management.Account
import qualified API.Types.ProviderPlatform.Management.Booking
import qualified API.Types.ProviderPlatform.Management.CancellationConsequence
import qualified API.Types.ProviderPlatform.Management.CoinsConfig
import qualified API.Types.ProviderPlatform.Management.Communication
import qualified API.Types.ProviderPlatform.Management.DomainDiscountConfig
import qualified API.Types.ProviderPlatform.Management.Driver
import qualified API.Types.ProviderPlatform.Management.DriverAppAttestation
import qualified API.Types.ProviderPlatform.Management.DriverCoins
import qualified API.Types.ProviderPlatform.Management.DriverGoHome
import qualified API.Types.ProviderPlatform.Management.DriverLocation
import qualified API.Types.ProviderPlatform.Management.DriverOnlineTime
import qualified API.Types.ProviderPlatform.Management.DriverReferral
import qualified API.Types.ProviderPlatform.Management.DriverRegistration
import qualified API.Types.ProviderPlatform.Management.DriverVehicleQuality
import qualified API.Types.ProviderPlatform.Management.EntityInfo
import qualified API.Types.ProviderPlatform.Management.FareCalculation
import qualified API.Types.ProviderPlatform.Management.FarePolicyV2
import qualified API.Types.ProviderPlatform.Management.FeedbackForm
import qualified API.Types.ProviderPlatform.Management.FinanceManagement
import qualified API.Types.ProviderPlatform.Management.GeohashArea
import qualified API.Types.ProviderPlatform.Management.KnowledgeCenter
import qualified API.Types.ProviderPlatform.Management.Media
import qualified API.Types.ProviderPlatform.Management.MediaFileDocument
import qualified API.Types.ProviderPlatform.Management.Merchant
import qualified API.Types.ProviderPlatform.Management.Message
import qualified API.Types.ProviderPlatform.Management.NammaTag
import qualified API.Types.ProviderPlatform.Management.Notification
import qualified API.Types.ProviderPlatform.Management.Payout
import qualified API.Types.ProviderPlatform.Management.Person
import qualified API.Types.ProviderPlatform.Management.PlanManagement
import qualified API.Types.ProviderPlatform.Management.PolicyDocument
import qualified API.Types.ProviderPlatform.Management.Pricing
import qualified API.Types.ProviderPlatform.Management.PricingAdjustment
import qualified API.Types.ProviderPlatform.Management.RSFReconciliation
import qualified API.Types.ProviderPlatform.Management.RadarTickets
import qualified API.Types.ProviderPlatform.Management.Revenue
import qualified API.Types.ProviderPlatform.Management.Ride
import qualified API.Types.ProviderPlatform.Management.RideFeedback
import qualified API.Types.ProviderPlatform.Management.ScheduledBooking
import qualified API.Types.ProviderPlatform.Management.SearchTry
import qualified API.Types.ProviderPlatform.Management.SosMedia
import qualified API.Types.ProviderPlatform.Management.SpecialZoneQueue
import qualified API.Types.ProviderPlatform.Management.TdsDistribution
import qualified API.Types.ProviderPlatform.Management.Translation
import qualified API.Types.ProviderPlatform.Management.Vehicle
import qualified API.Types.ProviderPlatform.Management.VehicleDetails
import qualified API.Types.ProviderPlatform.Management.VehicleInfo
import qualified API.Types.ProviderPlatform.Management.VehicleRouteMapping
import qualified API.Types.ProviderPlatform.Management.Volunteer
import qualified API.Types.ProviderPlatform.Management.ZoneLiveBookings
import qualified Data.List
import Data.OpenApi (ToSchema)
import qualified Data.Singletons.TH
import EulerHS.Prelude
import qualified Text.Read
import qualified Text.Show

data ManagementUserActionType
  = ACCOUNT API.Types.ProviderPlatform.Management.Account.AccountUserActionType
  | BOOKING API.Types.ProviderPlatform.Management.Booking.BookingUserActionType
  | CANCELLATION_CONSEQUENCE API.Types.ProviderPlatform.Management.CancellationConsequence.CancellationConsequenceUserActionType
  | COINS_CONFIG API.Types.ProviderPlatform.Management.CoinsConfig.CoinsConfigUserActionType
  | COMMUNICATION API.Types.ProviderPlatform.Management.Communication.CommunicationUserActionType
  | DOMAIN_DISCOUNT_CONFIG API.Types.ProviderPlatform.Management.DomainDiscountConfig.DomainDiscountConfigUserActionType
  | DRIVER API.Types.ProviderPlatform.Management.Driver.DriverUserActionType
  | DRIVER_APP_ATTESTATION API.Types.ProviderPlatform.Management.DriverAppAttestation.DriverAppAttestationUserActionType
  | DRIVER_COINS API.Types.ProviderPlatform.Management.DriverCoins.DriverCoinsUserActionType
  | DRIVER_GO_HOME API.Types.ProviderPlatform.Management.DriverGoHome.DriverGoHomeUserActionType
  | DRIVER_LOCATION API.Types.ProviderPlatform.Management.DriverLocation.DriverLocationUserActionType
  | DRIVER_ONLINE_TIME API.Types.ProviderPlatform.Management.DriverOnlineTime.DriverOnlineTimeUserActionType
  | DRIVER_REFERRAL API.Types.ProviderPlatform.Management.DriverReferral.DriverReferralUserActionType
  | DRIVER_REGISTRATION API.Types.ProviderPlatform.Management.DriverRegistration.DriverRegistrationUserActionType
  | DRIVER_VEHICLE_QUALITY API.Types.ProviderPlatform.Management.DriverVehicleQuality.DriverVehicleQualityUserActionType
  | ENTITY_INFO API.Types.ProviderPlatform.Management.EntityInfo.EntityInfoUserActionType
  | FARE_CALCULATION API.Types.ProviderPlatform.Management.FareCalculation.FareCalculationUserActionType
  | FARE_POLICY_V2 API.Types.ProviderPlatform.Management.FarePolicyV2.FarePolicyV2UserActionType
  | FEEDBACK_FORM API.Types.ProviderPlatform.Management.FeedbackForm.FeedbackFormUserActionType
  | FINANCE_MANAGEMENT API.Types.ProviderPlatform.Management.FinanceManagement.FinanceManagementUserActionType
  | GEOHASH_AREA API.Types.ProviderPlatform.Management.GeohashArea.GeohashAreaUserActionType
  | KNOWLEDGE_CENTER API.Types.ProviderPlatform.Management.KnowledgeCenter.KnowledgeCenterUserActionType
  | MEDIA API.Types.ProviderPlatform.Management.Media.MediaUserActionType
  | MEDIA_FILE_DOCUMENT API.Types.ProviderPlatform.Management.MediaFileDocument.MediaFileDocumentUserActionType
  | MERCHANT API.Types.ProviderPlatform.Management.Merchant.MerchantUserActionType
  | MESSAGE API.Types.ProviderPlatform.Management.Message.MessageUserActionType
  | NAMMA_TAG API.Types.ProviderPlatform.Management.NammaTag.NammaTagUserActionType
  | NOTIFICATION API.Types.ProviderPlatform.Management.Notification.NotificationUserActionType
  | PAYOUT API.Types.ProviderPlatform.Management.Payout.PayoutUserActionType
  | PERSON API.Types.ProviderPlatform.Management.Person.PersonUserActionType
  | PLAN_MANAGEMENT API.Types.ProviderPlatform.Management.PlanManagement.PlanManagementUserActionType
  | POLICY_DOCUMENT API.Types.ProviderPlatform.Management.PolicyDocument.PolicyDocumentUserActionType
  | PRICING API.Types.ProviderPlatform.Management.Pricing.PricingUserActionType
  | PRICING_ADJUSTMENT API.Types.ProviderPlatform.Management.PricingAdjustment.PricingAdjustmentUserActionType
  | RSF_RECONCILIATION API.Types.ProviderPlatform.Management.RSFReconciliation.RSFReconciliationUserActionType
  | RADAR_TICKETS API.Types.ProviderPlatform.Management.RadarTickets.RadarTicketsUserActionType
  | REVENUE API.Types.ProviderPlatform.Management.Revenue.RevenueUserActionType
  | RIDE API.Types.ProviderPlatform.Management.Ride.RideUserActionType
  | RIDE_FEEDBACK API.Types.ProviderPlatform.Management.RideFeedback.RideFeedbackUserActionType
  | SCHEDULED_BOOKING API.Types.ProviderPlatform.Management.ScheduledBooking.ScheduledBookingUserActionType
  | SEARCH_TRY API.Types.ProviderPlatform.Management.SearchTry.SearchTryUserActionType
  | SOS_MEDIA API.Types.ProviderPlatform.Management.SosMedia.SosMediaUserActionType
  | SPECIAL_ZONE_QUEUE API.Types.ProviderPlatform.Management.SpecialZoneQueue.SpecialZoneQueueUserActionType
  | TDS_DISTRIBUTION API.Types.ProviderPlatform.Management.TdsDistribution.TdsDistributionUserActionType
  | TRANSLATION API.Types.ProviderPlatform.Management.Translation.TranslationUserActionType
  | VEHICLE API.Types.ProviderPlatform.Management.Vehicle.VehicleUserActionType
  | VEHICLE_DETAILS API.Types.ProviderPlatform.Management.VehicleDetails.VehicleDetailsUserActionType
  | VEHICLE_INFO API.Types.ProviderPlatform.Management.VehicleInfo.VehicleInfoUserActionType
  | VEHICLE_ROUTE_MAPPING API.Types.ProviderPlatform.Management.VehicleRouteMapping.VehicleRouteMappingUserActionType
  | VOLUNTEER API.Types.ProviderPlatform.Management.Volunteer.VolunteerUserActionType
  | ZONE_LIVE_BOOKINGS API.Types.ProviderPlatform.Management.ZoneLiveBookings.ZoneLiveBookingsUserActionType
  deriving stock (Generic, Eq, Ord)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Text.Show.Show ManagementUserActionType where
  show = \case
    ACCOUNT e -> "ACCOUNT/" <> show e
    BOOKING e -> "BOOKING/" <> show e
    CANCELLATION_CONSEQUENCE e -> "CANCELLATION_CONSEQUENCE/" <> show e
    COINS_CONFIG e -> "COINS_CONFIG/" <> show e
    COMMUNICATION e -> "COMMUNICATION/" <> show e
    DOMAIN_DISCOUNT_CONFIG e -> "DOMAIN_DISCOUNT_CONFIG/" <> show e
    DRIVER e -> "DRIVER/" <> show e
    DRIVER_APP_ATTESTATION e -> "DRIVER_APP_ATTESTATION/" <> show e
    DRIVER_COINS e -> "DRIVER_COINS/" <> show e
    DRIVER_GO_HOME e -> "DRIVER_GO_HOME/" <> show e
    DRIVER_LOCATION e -> "DRIVER_LOCATION/" <> show e
    DRIVER_ONLINE_TIME e -> "DRIVER_ONLINE_TIME/" <> show e
    DRIVER_REFERRAL e -> "DRIVER_REFERRAL/" <> show e
    DRIVER_REGISTRATION e -> "DRIVER_REGISTRATION/" <> show e
    DRIVER_VEHICLE_QUALITY e -> "DRIVER_VEHICLE_QUALITY/" <> show e
    ENTITY_INFO e -> "ENTITY_INFO/" <> show e
    FARE_CALCULATION e -> "FARE_CALCULATION/" <> show e
    FARE_POLICY_V2 e -> "FARE_POLICY_V2/" <> show e
    FEEDBACK_FORM e -> "FEEDBACK_FORM/" <> show e
    FINANCE_MANAGEMENT e -> "FINANCE_MANAGEMENT/" <> show e
    GEOHASH_AREA e -> "GEOHASH_AREA/" <> show e
    KNOWLEDGE_CENTER e -> "KNOWLEDGE_CENTER/" <> show e
    MEDIA e -> "MEDIA/" <> show e
    MEDIA_FILE_DOCUMENT e -> "MEDIA_FILE_DOCUMENT/" <> show e
    MERCHANT e -> "MERCHANT/" <> show e
    MESSAGE e -> "MESSAGE/" <> show e
    NAMMA_TAG e -> "NAMMA_TAG/" <> show e
    NOTIFICATION e -> "NOTIFICATION/" <> show e
    PAYOUT e -> "PAYOUT/" <> show e
    PERSON e -> "PERSON/" <> show e
    PLAN_MANAGEMENT e -> "PLAN_MANAGEMENT/" <> show e
    POLICY_DOCUMENT e -> "POLICY_DOCUMENT/" <> show e
    PRICING e -> "PRICING/" <> show e
    PRICING_ADJUSTMENT e -> "PRICING_ADJUSTMENT/" <> show e
    RSF_RECONCILIATION e -> "RSF_RECONCILIATION/" <> show e
    RADAR_TICKETS e -> "RADAR_TICKETS/" <> show e
    REVENUE e -> "REVENUE/" <> show e
    RIDE e -> "RIDE/" <> show e
    RIDE_FEEDBACK e -> "RIDE_FEEDBACK/" <> show e
    SCHEDULED_BOOKING e -> "SCHEDULED_BOOKING/" <> show e
    SEARCH_TRY e -> "SEARCH_TRY/" <> show e
    SOS_MEDIA e -> "SOS_MEDIA/" <> show e
    SPECIAL_ZONE_QUEUE e -> "SPECIAL_ZONE_QUEUE/" <> show e
    TDS_DISTRIBUTION e -> "TDS_DISTRIBUTION/" <> show e
    TRANSLATION e -> "TRANSLATION/" <> show e
    VEHICLE e -> "VEHICLE/" <> show e
    VEHICLE_DETAILS e -> "VEHICLE_DETAILS/" <> show e
    VEHICLE_INFO e -> "VEHICLE_INFO/" <> show e
    VEHICLE_ROUTE_MAPPING e -> "VEHICLE_ROUTE_MAPPING/" <> show e
    VOLUNTEER e -> "VOLUNTEER/" <> show e
    ZONE_LIVE_BOOKINGS e -> "ZONE_LIVE_BOOKINGS/" <> show e

instance Text.Read.Read ManagementUserActionType where
  readsPrec d' =
    Text.Read.readParen
      (d' > app_prec)
      ( \r ->
          [(ACCOUNT v1, r2) | r1 <- stripPrefix "ACCOUNT/" r, (v1, r2) <- Text.Read.readsPrec (app_prec + 1) r1]
            ++ [ ( BOOKING v1,
                   r2
                 )
                 | r1 <- stripPrefix "BOOKING/" r,
                   (v1, r2) <- Text.Read.readsPrec (app_prec + 1) r1
               ]
            ++ [ ( CANCELLATION_CONSEQUENCE v1,
                   r2
                 )
                 | r1 <- stripPrefix "CANCELLATION_CONSEQUENCE/" r,
                   ( v1,
                     r2
                     ) <-
                     Text.Read.readsPrec (app_prec + 1) r1
               ]
            ++ [ ( COINS_CONFIG v1,
                   r2
                 )
                 | r1 <- stripPrefix "COINS_CONFIG/" r,
                   ( v1,
                     r2
                     ) <-
                     Text.Read.readsPrec (app_prec + 1) r1
               ]
            ++ [ ( COMMUNICATION v1,
                   r2
                 )
                 | r1 <- stripPrefix "COMMUNICATION/" r,
                   ( v1,
                     r2
                     ) <-
                     Text.Read.readsPrec (app_prec + 1) r1
               ]
            ++ [ ( DOMAIN_DISCOUNT_CONFIG v1,
                   r2
                 )
                 | r1 <- stripPrefix "DOMAIN_DISCOUNT_CONFIG/" r,
                   ( v1,
                     r2
                     ) <-
                     Text.Read.readsPrec (app_prec + 1) r1
               ]
            ++ [ ( DRIVER v1,
                   r2
                 )
                 | r1 <- stripPrefix "DRIVER/" r,
                   ( v1,
                     r2
                     ) <-
                     Text.Read.readsPrec (app_prec + 1) r1
               ]
            ++ [ ( DRIVER_APP_ATTESTATION v1,
                   r2
                 )
                 | r1 <- stripPrefix "DRIVER_APP_ATTESTATION/" r,
                   ( v1,
                     r2
                     ) <-
                     Text.Read.readsPrec (app_prec + 1) r1
               ]
            ++ [ ( DRIVER_COINS v1,
                   r2
                 )
                 | r1 <- stripPrefix "DRIVER_COINS/" r,
                   ( v1,
                     r2
                     ) <-
                     Text.Read.readsPrec (app_prec + 1) r1
               ]
            ++ [ ( DRIVER_GO_HOME v1,
                   r2
                 )
                 | r1 <- stripPrefix "DRIVER_GO_HOME/" r,
                   ( v1,
                     r2
                     ) <-
                     Text.Read.readsPrec (app_prec + 1) r1
               ]
            ++ [ ( DRIVER_LOCATION v1,
                   r2
                 )
                 | r1 <- stripPrefix "DRIVER_LOCATION/" r,
                   ( v1,
                     r2
                     ) <-
                     Text.Read.readsPrec (app_prec + 1) r1
               ]
            ++ [ ( DRIVER_ONLINE_TIME v1,
                   r2
                 )
                 | r1 <- stripPrefix "DRIVER_ONLINE_TIME/" r,
                   ( v1,
                     r2
                     ) <-
                     Text.Read.readsPrec (app_prec + 1) r1
               ]
            ++ [ ( DRIVER_REFERRAL v1,
                   r2
                 )
                 | r1 <- stripPrefix "DRIVER_REFERRAL/" r,
                   ( v1,
                     r2
                     ) <-
                     Text.Read.readsPrec (app_prec + 1) r1
               ]
            ++ [ ( DRIVER_REGISTRATION v1,
                   r2
                 )
                 | r1 <- stripPrefix "DRIVER_REGISTRATION/" r,
                   ( v1,
                     r2
                     ) <-
                     Text.Read.readsPrec (app_prec + 1) r1
               ]
            ++ [ ( DRIVER_VEHICLE_QUALITY v1,
                   r2
                 )
                 | r1 <- stripPrefix "DRIVER_VEHICLE_QUALITY/" r,
                   ( v1,
                     r2
                     ) <-
                     Text.Read.readsPrec (app_prec + 1) r1
               ]
            ++ [ ( ENTITY_INFO v1,
                   r2
                 )
                 | r1 <- stripPrefix "ENTITY_INFO/" r,
                   ( v1,
                     r2
                     ) <-
                     Text.Read.readsPrec (app_prec + 1) r1
               ]
            ++ [ ( FARE_CALCULATION v1,
                   r2
                 )
                 | r1 <- stripPrefix "FARE_CALCULATION/" r,
                   ( v1,
                     r2
                     ) <-
                     Text.Read.readsPrec (app_prec + 1) r1
               ]
            ++ [ ( FARE_POLICY_V2 v1,
                   r2
                 )
                 | r1 <- stripPrefix "FARE_POLICY_V2/" r,
                   ( v1,
                     r2
                     ) <-
                     Text.Read.readsPrec (app_prec + 1) r1
               ]
            ++ [ ( FEEDBACK_FORM v1,
                   r2
                 )
                 | r1 <- stripPrefix "FEEDBACK_FORM/" r,
                   ( v1,
                     r2
                     ) <-
                     Text.Read.readsPrec (app_prec + 1) r1
               ]
            ++ [ ( FINANCE_MANAGEMENT v1,
                   r2
                 )
                 | r1 <- stripPrefix "FINANCE_MANAGEMENT/" r,
                   ( v1,
                     r2
                     ) <-
                     Text.Read.readsPrec (app_prec + 1) r1
               ]
            ++ [ ( GEOHASH_AREA v1,
                   r2
                 )
                 | r1 <- stripPrefix "GEOHASH_AREA/" r,
                   ( v1,
                     r2
                     ) <-
                     Text.Read.readsPrec (app_prec + 1) r1
               ]
            ++ [ ( KNOWLEDGE_CENTER v1,
                   r2
                 )
                 | r1 <- stripPrefix "KNOWLEDGE_CENTER/" r,
                   ( v1,
                     r2
                     ) <-
                     Text.Read.readsPrec (app_prec + 1) r1
               ]
            ++ [ ( MEDIA v1,
                   r2
                 )
                 | r1 <- stripPrefix "MEDIA/" r,
                   ( v1,
                     r2
                     ) <-
                     Text.Read.readsPrec (app_prec + 1) r1
               ]
            ++ [ ( MEDIA_FILE_DOCUMENT v1,
                   r2
                 )
                 | r1 <- stripPrefix "MEDIA_FILE_DOCUMENT/" r,
                   ( v1,
                     r2
                     ) <-
                     Text.Read.readsPrec (app_prec + 1) r1
               ]
            ++ [ ( MERCHANT v1,
                   r2
                 )
                 | r1 <- stripPrefix "MERCHANT/" r,
                   ( v1,
                     r2
                     ) <-
                     Text.Read.readsPrec (app_prec + 1) r1
               ]
            ++ [ ( MESSAGE v1,
                   r2
                 )
                 | r1 <- stripPrefix "MESSAGE/" r,
                   ( v1,
                     r2
                     ) <-
                     Text.Read.readsPrec (app_prec + 1) r1
               ]
            ++ [ ( NAMMA_TAG v1,
                   r2
                 )
                 | r1 <- stripPrefix "NAMMA_TAG/" r,
                   ( v1,
                     r2
                     ) <-
                     Text.Read.readsPrec (app_prec + 1) r1
               ]
            ++ [ ( NOTIFICATION v1,
                   r2
                 )
                 | r1 <- stripPrefix "NOTIFICATION/" r,
                   ( v1,
                     r2
                     ) <-
                     Text.Read.readsPrec (app_prec + 1) r1
               ]
            ++ [ ( PAYOUT v1,
                   r2
                 )
                 | r1 <- stripPrefix "PAYOUT/" r,
                   ( v1,
                     r2
                     ) <-
                     Text.Read.readsPrec (app_prec + 1) r1
               ]
            ++ [ ( PERSON v1,
                   r2
                 )
                 | r1 <- stripPrefix "PERSON/" r,
                   ( v1,
                     r2
                     ) <-
                     Text.Read.readsPrec (app_prec + 1) r1
               ]
            ++ [ ( PLAN_MANAGEMENT v1,
                   r2
                 )
                 | r1 <- stripPrefix "PLAN_MANAGEMENT/" r,
                   ( v1,
                     r2
                     ) <-
                     Text.Read.readsPrec (app_prec + 1) r1
               ]
            ++ [ ( POLICY_DOCUMENT v1,
                   r2
                 )
                 | r1 <- stripPrefix "POLICY_DOCUMENT/" r,
                   ( v1,
                     r2
                     ) <-
                     Text.Read.readsPrec (app_prec + 1) r1
               ]
            ++ [ ( PRICING v1,
                   r2
                 )
                 | r1 <- stripPrefix "PRICING/" r,
                   ( v1,
                     r2
                     ) <-
                     Text.Read.readsPrec (app_prec + 1) r1
               ]
            ++ [ ( PRICING_ADJUSTMENT v1,
                   r2
                 )
                 | r1 <- stripPrefix "PRICING_ADJUSTMENT/" r,
                   ( v1,
                     r2
                     ) <-
                     Text.Read.readsPrec (app_prec + 1) r1
               ]
            ++ [ ( RSF_RECONCILIATION v1,
                   r2
                 )
                 | r1 <- stripPrefix "RSF_RECONCILIATION/" r,
                   ( v1,
                     r2
                     ) <-
                     Text.Read.readsPrec (app_prec + 1) r1
               ]
            ++ [ ( RADAR_TICKETS v1,
                   r2
                 )
                 | r1 <- stripPrefix "RADAR_TICKETS/" r,
                   ( v1,
                     r2
                     ) <-
                     Text.Read.readsPrec (app_prec + 1) r1
               ]
            ++ [ ( REVENUE v1,
                   r2
                 )
                 | r1 <- stripPrefix "REVENUE/" r,
                   ( v1,
                     r2
                     ) <-
                     Text.Read.readsPrec (app_prec + 1) r1
               ]
            ++ [ ( RIDE v1,
                   r2
                 )
                 | r1 <- stripPrefix "RIDE/" r,
                   ( v1,
                     r2
                     ) <-
                     Text.Read.readsPrec (app_prec + 1) r1
               ]
            ++ [ ( RIDE_FEEDBACK v1,
                   r2
                 )
                 | r1 <- stripPrefix "RIDE_FEEDBACK/" r,
                   ( v1,
                     r2
                     ) <-
                     Text.Read.readsPrec (app_prec + 1) r1
               ]
            ++ [ ( SCHEDULED_BOOKING v1,
                   r2
                 )
                 | r1 <- stripPrefix "SCHEDULED_BOOKING/" r,
                   ( v1,
                     r2
                     ) <-
                     Text.Read.readsPrec (app_prec + 1) r1
               ]
            ++ [ ( SEARCH_TRY v1,
                   r2
                 )
                 | r1 <- stripPrefix "SEARCH_TRY/" r,
                   ( v1,
                     r2
                     ) <-
                     Text.Read.readsPrec (app_prec + 1) r1
               ]
            ++ [ ( SOS_MEDIA v1,
                   r2
                 )
                 | r1 <- stripPrefix "SOS_MEDIA/" r,
                   ( v1,
                     r2
                     ) <-
                     Text.Read.readsPrec (app_prec + 1) r1
               ]
            ++ [ ( SPECIAL_ZONE_QUEUE v1,
                   r2
                 )
                 | r1 <- stripPrefix "SPECIAL_ZONE_QUEUE/" r,
                   ( v1,
                     r2
                     ) <-
                     Text.Read.readsPrec (app_prec + 1) r1
               ]
            ++ [ ( TDS_DISTRIBUTION v1,
                   r2
                 )
                 | r1 <- stripPrefix "TDS_DISTRIBUTION/" r,
                   ( v1,
                     r2
                     ) <-
                     Text.Read.readsPrec (app_prec + 1) r1
               ]
            ++ [ ( TRANSLATION v1,
                   r2
                 )
                 | r1 <- stripPrefix "TRANSLATION/" r,
                   ( v1,
                     r2
                     ) <-
                     Text.Read.readsPrec (app_prec + 1) r1
               ]
            ++ [ ( VEHICLE v1,
                   r2
                 )
                 | r1 <- stripPrefix "VEHICLE/" r,
                   ( v1,
                     r2
                     ) <-
                     Text.Read.readsPrec (app_prec + 1) r1
               ]
            ++ [ ( VEHICLE_DETAILS v1,
                   r2
                 )
                 | r1 <- stripPrefix "VEHICLE_DETAILS/" r,
                   ( v1,
                     r2
                     ) <-
                     Text.Read.readsPrec (app_prec + 1) r1
               ]
            ++ [ ( VEHICLE_INFO v1,
                   r2
                 )
                 | r1 <- stripPrefix "VEHICLE_INFO/" r,
                   ( v1,
                     r2
                     ) <-
                     Text.Read.readsPrec (app_prec + 1) r1
               ]
            ++ [ ( VEHICLE_ROUTE_MAPPING v1,
                   r2
                 )
                 | r1 <- stripPrefix "VEHICLE_ROUTE_MAPPING/" r,
                   ( v1,
                     r2
                     ) <-
                     Text.Read.readsPrec (app_prec + 1) r1
               ]
            ++ [ ( VOLUNTEER v1,
                   r2
                 )
                 | r1 <- stripPrefix "VOLUNTEER/" r,
                   ( v1,
                     r2
                     ) <-
                     Text.Read.readsPrec (app_prec + 1) r1
               ]
            ++ [ ( ZONE_LIVE_BOOKINGS v1,
                   r2
                 )
                 | r1 <- stripPrefix "ZONE_LIVE_BOOKINGS/" r,
                   ( v1,
                     r2
                     ) <-
                     Text.Read.readsPrec (app_prec + 1) r1
               ]
      )
    where
      app_prec = 10; stripPrefix pref r = bool [] [Data.List.drop (length pref) r] $ Data.List.isPrefixOf pref r

$(Data.Singletons.TH.genSingletons [(''ManagementUserActionType)])
