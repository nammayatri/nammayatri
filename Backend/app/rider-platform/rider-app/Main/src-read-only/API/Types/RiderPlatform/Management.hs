{-# LANGUAGE StandaloneKindSignatures #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Types.RiderPlatform.Management where

import qualified API.Types.RiderPlatform.Management.AlertIncident
import qualified API.Types.RiderPlatform.Management.AppAttestation
import qualified API.Types.RiderPlatform.Management.Booking
import qualified API.Types.RiderPlatform.Management.Customer
import qualified API.Types.RiderPlatform.Management.FRFSAlerts
import qualified API.Types.RiderPlatform.Management.FRFSTicket
import qualified API.Types.RiderPlatform.Management.FeedbackForm
import qualified API.Types.RiderPlatform.Management.Invoice
import qualified API.Types.RiderPlatform.Management.Media
import qualified API.Types.RiderPlatform.Management.Merchant
import qualified API.Types.RiderPlatform.Management.NammaTag
import qualified API.Types.RiderPlatform.Management.Notification
import qualified API.Types.RiderPlatform.Management.Offer
import qualified API.Types.RiderPlatform.Management.OpenMeter
import qualified API.Types.RiderPlatform.Management.PartnerOrganization
import qualified API.Types.RiderPlatform.Management.Payout
import qualified API.Types.RiderPlatform.Management.PolicyDocument
import qualified API.Types.RiderPlatform.Management.Rewards
import qualified API.Types.RiderPlatform.Management.Ride
import qualified API.Types.RiderPlatform.Management.RideFeedback
import qualified API.Types.RiderPlatform.Management.SearchTry
import qualified API.Types.RiderPlatform.Management.Sos
import qualified API.Types.RiderPlatform.Management.SosMedia
import qualified API.Types.RiderPlatform.Management.SupportRefund
import qualified API.Types.RiderPlatform.Management.Translation
import qualified Data.List
import Data.OpenApi (ToSchema)
import qualified Data.Singletons.TH
import EulerHS.Prelude
import qualified Text.Read
import qualified Text.Show

data ManagementUserActionType
  = ALERT_INCIDENT API.Types.RiderPlatform.Management.AlertIncident.AlertIncidentUserActionType
  | APP_ATTESTATION API.Types.RiderPlatform.Management.AppAttestation.AppAttestationUserActionType
  | BOOKING API.Types.RiderPlatform.Management.Booking.BookingUserActionType
  | CUSTOMER API.Types.RiderPlatform.Management.Customer.CustomerUserActionType
  | FRFS_ALERTS API.Types.RiderPlatform.Management.FRFSAlerts.FRFSAlertsUserActionType
  | FRFS_TICKET API.Types.RiderPlatform.Management.FRFSTicket.FRFSTicketUserActionType
  | FEEDBACK_FORM API.Types.RiderPlatform.Management.FeedbackForm.FeedbackFormUserActionType
  | INVOICE API.Types.RiderPlatform.Management.Invoice.InvoiceUserActionType
  | MEDIA API.Types.RiderPlatform.Management.Media.MediaUserActionType
  | MERCHANT API.Types.RiderPlatform.Management.Merchant.MerchantUserActionType
  | NAMMA_TAG API.Types.RiderPlatform.Management.NammaTag.NammaTagUserActionType
  | NOTIFICATION API.Types.RiderPlatform.Management.Notification.NotificationUserActionType
  | OFFER API.Types.RiderPlatform.Management.Offer.OfferUserActionType
  | OPEN_METER API.Types.RiderPlatform.Management.OpenMeter.OpenMeterUserActionType
  | PARTNER_ORGANIZATION API.Types.RiderPlatform.Management.PartnerOrganization.PartnerOrganizationUserActionType
  | PAYOUT API.Types.RiderPlatform.Management.Payout.PayoutUserActionType
  | POLICY_DOCUMENT API.Types.RiderPlatform.Management.PolicyDocument.PolicyDocumentUserActionType
  | REWARDS API.Types.RiderPlatform.Management.Rewards.RewardsUserActionType
  | RIDE API.Types.RiderPlatform.Management.Ride.RideUserActionType
  | RIDE_FEEDBACK API.Types.RiderPlatform.Management.RideFeedback.RideFeedbackUserActionType
  | SEARCH_TRY API.Types.RiderPlatform.Management.SearchTry.SearchTryUserActionType
  | SOS API.Types.RiderPlatform.Management.Sos.SosUserActionType
  | SOS_MEDIA API.Types.RiderPlatform.Management.SosMedia.SosMediaUserActionType
  | SUPPORT_REFUND API.Types.RiderPlatform.Management.SupportRefund.SupportRefundUserActionType
  | TRANSLATION API.Types.RiderPlatform.Management.Translation.TranslationUserActionType
  deriving stock (Generic, Eq, Ord)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Text.Show.Show ManagementUserActionType where
  show = \case
    ALERT_INCIDENT e -> "ALERT_INCIDENT/" <> show e
    APP_ATTESTATION e -> "APP_ATTESTATION/" <> show e
    BOOKING e -> "BOOKING/" <> show e
    CUSTOMER e -> "CUSTOMER/" <> show e
    FRFS_ALERTS e -> "FRFS_ALERTS/" <> show e
    FRFS_TICKET e -> "FRFS_TICKET/" <> show e
    FEEDBACK_FORM e -> "FEEDBACK_FORM/" <> show e
    INVOICE e -> "INVOICE/" <> show e
    MEDIA e -> "MEDIA/" <> show e
    MERCHANT e -> "MERCHANT/" <> show e
    NAMMA_TAG e -> "NAMMA_TAG/" <> show e
    NOTIFICATION e -> "NOTIFICATION/" <> show e
    OFFER e -> "OFFER/" <> show e
    OPEN_METER e -> "OPEN_METER/" <> show e
    PARTNER_ORGANIZATION e -> "PARTNER_ORGANIZATION/" <> show e
    PAYOUT e -> "PAYOUT/" <> show e
    POLICY_DOCUMENT e -> "POLICY_DOCUMENT/" <> show e
    REWARDS e -> "REWARDS/" <> show e
    RIDE e -> "RIDE/" <> show e
    RIDE_FEEDBACK e -> "RIDE_FEEDBACK/" <> show e
    SEARCH_TRY e -> "SEARCH_TRY/" <> show e
    SOS e -> "SOS/" <> show e
    SOS_MEDIA e -> "SOS_MEDIA/" <> show e
    SUPPORT_REFUND e -> "SUPPORT_REFUND/" <> show e
    TRANSLATION e -> "TRANSLATION/" <> show e

instance Text.Read.Read ManagementUserActionType where
  readsPrec d' =
    Text.Read.readParen
      (d' > app_prec)
      ( \r ->
          [ (ALERT_INCIDENT v1, r2) | r1 <- stripPrefix "ALERT_INCIDENT/" r, (v1, r2) <- Text.Read.readsPrec (app_prec + 1) r1
          ]
            ++ [(APP_ATTESTATION v1, r2) | r1 <- stripPrefix "APP_ATTESTATION/" r, (v1, r2) <- Text.Read.readsPrec (app_prec + 1) r1]
            ++ [ ( BOOKING v1,
                   r2
                 )
                 | r1 <- stripPrefix "BOOKING/" r,
                   ( v1,
                     r2
                     ) <-
                     Text.Read.readsPrec (app_prec + 1) r1
               ]
            ++ [ ( CUSTOMER v1,
                   r2
                 )
                 | r1 <- stripPrefix "CUSTOMER/" r,
                   ( v1,
                     r2
                     ) <-
                     Text.Read.readsPrec (app_prec + 1) r1
               ]
            ++ [ ( FRFS_ALERTS v1,
                   r2
                 )
                 | r1 <- stripPrefix "FRFS_ALERTS/" r,
                   ( v1,
                     r2
                     ) <-
                     Text.Read.readsPrec (app_prec + 1) r1
               ]
            ++ [ ( FRFS_TICKET v1,
                   r2
                 )
                 | r1 <- stripPrefix "FRFS_TICKET/" r,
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
            ++ [ ( INVOICE v1,
                   r2
                 )
                 | r1 <- stripPrefix "INVOICE/" r,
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
            ++ [ ( MERCHANT v1,
                   r2
                 )
                 | r1 <- stripPrefix "MERCHANT/" r,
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
            ++ [ ( OFFER v1,
                   r2
                 )
                 | r1 <- stripPrefix "OFFER/" r,
                   ( v1,
                     r2
                     ) <-
                     Text.Read.readsPrec (app_prec + 1) r1
               ]
            ++ [ ( OPEN_METER v1,
                   r2
                 )
                 | r1 <- stripPrefix "OPEN_METER/" r,
                   ( v1,
                     r2
                     ) <-
                     Text.Read.readsPrec (app_prec + 1) r1
               ]
            ++ [ ( PARTNER_ORGANIZATION v1,
                   r2
                 )
                 | r1 <- stripPrefix "PARTNER_ORGANIZATION/" r,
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
            ++ [ ( POLICY_DOCUMENT v1,
                   r2
                 )
                 | r1 <- stripPrefix "POLICY_DOCUMENT/" r,
                   ( v1,
                     r2
                     ) <-
                     Text.Read.readsPrec (app_prec + 1) r1
               ]
            ++ [ ( REWARDS v1,
                   r2
                 )
                 | r1 <- stripPrefix "REWARDS/" r,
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
            ++ [ ( SEARCH_TRY v1,
                   r2
                 )
                 | r1 <- stripPrefix "SEARCH_TRY/" r,
                   ( v1,
                     r2
                     ) <-
                     Text.Read.readsPrec (app_prec + 1) r1
               ]
            ++ [ ( SOS v1,
                   r2
                 )
                 | r1 <- stripPrefix "SOS/" r,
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
            ++ [ ( SUPPORT_REFUND v1,
                   r2
                 )
                 | r1 <- stripPrefix "SUPPORT_REFUND/" r,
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
      )
    where
      app_prec = 10; stripPrefix pref r = bool [] [Data.List.drop (length pref) r] $ Data.List.isPrefixOf pref r

$(Data.Singletons.TH.genSingletons [(''ManagementUserActionType)])
