{-# LANGUAGE ApplicativeDo #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Domain.Types.MerchantServiceUsageConfig where

import Data.Aeson
import qualified Data.Map.Strict
import Domain.Types.Common (UsageSafety (..))
import qualified Domain.Types.Merchant
import qualified Domain.Types.MerchantOperatingCity
import qualified Kernel.External.AadhaarVerification
import qualified Kernel.External.Call.Types
import qualified Kernel.External.EventTracking
import qualified Kernel.External.Insurance.Types
import qualified Kernel.External.Maps.Types
import qualified Kernel.External.MultiModal.Types
import qualified Kernel.External.Notification.Types
import qualified Kernel.External.Payment.Types
import qualified Kernel.External.Payout.Types
import qualified Kernel.External.SMS.Types
import qualified Kernel.External.Ticket.Types
import qualified Kernel.External.Whatsapp.Types
import Kernel.Prelude
import qualified Kernel.Types.Id
import qualified Tools.Beam.UtilsTH

data MerchantServiceUsageConfigD (s :: UsageSafety) = MerchantServiceUsageConfig
  { aadhaarVerificationService :: Kernel.External.AadhaarVerification.AadhaarVerificationService,
    additionalIssueTicketServices :: Kernel.Prelude.Maybe [Kernel.External.Ticket.Types.IssueTicketService],
    additionalSosTicketServices :: Kernel.Prelude.Maybe [Kernel.External.Ticket.Types.IssueTicketService],
    autoComplete :: Kernel.External.Maps.Types.MapsService,
    cancelPaymentIntent :: Kernel.External.Payment.Types.PaymentService,
    capturePaymentIntent :: Kernel.External.Payment.Types.PaymentService,
    createEphemeralKeys :: Kernel.External.Payment.Types.PaymentService,
    createPaymentCustomer :: Kernel.External.Payment.Types.PaymentService,
    createPaymentIntent :: Kernel.External.Payment.Types.PaymentService,
    createPayoutOrder :: Kernel.External.Payout.Types.PayoutService,
    createRefunds :: Kernel.External.Payment.Types.PaymentService,
    createSetupIntent :: Kernel.External.Payment.Types.PaymentService,
    createdAt :: Kernel.Prelude.UTCTime,
    deleteCard :: Kernel.External.Payment.Types.PaymentService,
    enableDashboardSms :: Kernel.Prelude.Bool,
    eventTrackingOverrides :: Kernel.Prelude.Maybe (Data.Map.Strict.Map Kernel.Prelude.Text [Kernel.External.EventTracking.EventTrackingService]),
    eventTrackingProviders :: [Kernel.External.EventTracking.EventTrackingService],
    getBetterPointWalkDistance :: Kernel.External.Maps.Types.MapsService,
    getCardList :: Kernel.External.Payment.Types.PaymentService,
    getDistances :: Kernel.External.Maps.Types.MapsService,
    getDistancesForCancelRide :: Kernel.External.Maps.Types.MapsService,
    getDistancesForScheduledRides :: Kernel.External.Maps.Types.MapsService,
    getExophone :: Kernel.External.Call.Types.CallService,
    getFirstPickupRoute :: Kernel.Prelude.Maybe Kernel.External.Maps.Types.MapsService,
    getFrfsAutocompleteDistances :: Kernel.External.Maps.Types.MapsService,
    getInstructionRoute :: Kernel.External.Maps.Types.MapsService,
    getMultiModalService :: Kernel.External.MultiModal.Types.MultiModalService,
    getMultimodalWalkDistance :: Kernel.External.Maps.Types.MapsService,
    getPickupRoutes :: Kernel.External.Maps.Types.MapsService,
    getPlaceDetails :: Kernel.External.Maps.Types.MapsService,
    getPlaceName :: Kernel.External.Maps.Types.MapsService,
    getRefunds :: Kernel.External.Payment.Types.PaymentService,
    getRouteAtDeparture :: Kernel.External.Maps.Types.MapsService,
    getRoutes :: Kernel.External.Maps.Types.MapsService,
    getTripRoutes :: Kernel.External.Maps.Types.MapsService,
    initiateCall :: Kernel.External.Call.Types.CallService,
    insuranceService :: Kernel.External.Insurance.Types.InsuranceService,
    issueTicketService :: Kernel.External.Ticket.Types.IssueTicketService,
    merchantId :: Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    merchantOperatingCityId :: Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity,
    notifyPerson :: Kernel.External.Notification.Types.NotificationService,
    notifyPersonProviders :: Kernel.Prelude.Maybe [Kernel.External.Notification.Types.NotificationService],
    notifyPersonProvidersCategories :: Kernel.Prelude.Maybe [Kernel.Prelude.Text],
    payoutOrderStatus :: Kernel.External.Payout.Types.PayoutService,
    smsProvidersPriorityList :: [Kernel.External.SMS.Types.SmsService],
    snapToRoad :: Kernel.External.Maps.Types.MapsService,
    sosTicketService :: Kernel.Prelude.Maybe Kernel.External.Ticket.Types.IssueTicketService,
    updateAmountInPaymentIntent :: Kernel.External.Payment.Types.PaymentService,
    updatePaymentMethodInIntent :: Kernel.External.Payment.Types.PaymentService,
    updatedAt :: Kernel.Prelude.UTCTime,
    useFraudDetection :: Kernel.Prelude.Bool,
    whatsappProvidersPriorityList :: [Kernel.External.Whatsapp.Types.WhatsappService]
  }
  deriving (Generic, Show)

type MerchantServiceUsageConfig = MerchantServiceUsageConfigD 'Safe

instance FromJSON (MerchantServiceUsageConfigD 'Unsafe)

instance ToJSON (MerchantServiceUsageConfigD 'Unsafe)

instance FromJSON (MerchantServiceUsageConfigD 'Safe)

instance ToJSON (MerchantServiceUsageConfigD 'Safe)
