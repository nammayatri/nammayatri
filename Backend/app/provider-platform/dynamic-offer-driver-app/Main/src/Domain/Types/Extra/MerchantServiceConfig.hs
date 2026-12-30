{-# LANGUAGE ApplicativeDo #-}

module Domain.Types.Extra.MerchantServiceConfig where

import qualified AppAttestation.Domain.Types.Common as AppAttestation
import ChatCompletion.Interface.Types
import ChatCompletion.Types
import qualified Data.List as List
import Domain.Types.Common (UsageSafety (..))
import qualified Kernel.External.AadhaarVerification as AadhaarVerification
import Kernel.External.AadhaarVerification.Interface.Types
import Kernel.External.BackgroundVerification.Types as BackgroundVerification
import qualified Kernel.External.Call as Call
import Kernel.External.Call.Interface.Types
import qualified Kernel.External.ChallanSearch.Interface.Types as ChallanSearchInterface
import qualified Kernel.External.ChallanSearch.Types as ChallanSearch
import Kernel.External.Encryption
import qualified Kernel.External.EventTracking as EventTracking
import qualified Kernel.External.EventTracking.Interface.Types as EventTrackingInterface
import Kernel.External.FleetEngine.Config (FleetEngineCfg)
import qualified Kernel.External.GSTEInvoice.Interface.Types as GSTEInvoice
import qualified Kernel.External.GSTEInvoice.Types as GSTEInvoice
import qualified Kernel.External.Grid.Types as GridTypes
import qualified Kernel.External.IncidentReport.Interface.Types as IncidentReport
import qualified Kernel.External.Maps as Maps
import Kernel.External.Maps.Interface.Types
import qualified Kernel.External.Notification as Notification
import Kernel.External.Notification.Interface.Types
import qualified Kernel.External.PartnerSdk.Interface.Types as PartnerSdk
import Kernel.External.Payment.Interface as Payment
import Kernel.External.Payout.Interface as Payout
import qualified Kernel.External.Plasma as Plasma
import qualified Kernel.External.SAP.Interface as SAP
import Kernel.External.SMS as Sms
import qualified Kernel.External.Settlement.Types as Settlement
import qualified Kernel.External.SocialSecurity.EShram.Types as EShram
import qualified Kernel.External.SocialSecurity.Types as SocialSecurity
import qualified Kernel.External.Ticket.Interface.Types as Ticket
import qualified Kernel.External.Tokenize as Tokenize
import qualified Kernel.External.Verification as Verification
import Kernel.External.Verification.Interface.Types
import Kernel.External.Whatsapp.Interface as Whatsapp
import Kernel.Prelude
import Lib.BmsBackend.Types (BmsBackendConfig)
import Lib.Dashcam.Domain.Interface as DashcamInter
import Lib.Dashcam.Domain.Types as Dashcam
import qualified Text.Show
import Tools.Beam.UtilsTH (mkBeamInstancesForEnum)

-- Extra code goes here --

data IffcoTokioConfig = IffcoTokioConfig
  { url :: Text,
    username :: Text,
    password :: EncryptedField 'AsEncrypted Text,
    masterPolicyClient :: Text,
    insurancePlan :: Text,
    insuredAddress :: Text,
    insuredEmail :: Text,
    fcmNotificationTitle :: Text,
    fcmNotificationMessage :: Text,
    endpointPath :: Maybe Text
  }
  deriving stock (Show, Generic)
  deriving anyclass (FromJSON, ToJSON)

data InsuranceProvider = IffcoTokio
  deriving stock (Eq, Ord, Show, Read, Generic)
  deriving anyclass (FromJSON, ToJSON)

data PartnerSdkProvider = Aarokya
  deriving stock (Eq, Ord, Show, Read, Generic)
  deriving anyclass (FromJSON, ToJSON)

data LiwipStoreProvider = LiwipStore
  deriving stock (Eq, Ord, Show, Read, Generic)
  deriving anyclass (FromJSON, ToJSON)

data LiwipStoreCfg = LiwipStoreCfg
  { url :: BaseUrl,
    apiKey :: EncryptedField 'AsEncrypted Text
  }
  deriving (Generic, Show)
  deriving anyclass (FromJSON, ToJSON)

-- | eShram's own settings, and the two addresses of ours that its registration needs.
data EShramCfg = EShramCfg
  { eshram :: EShram.EShramConfig,
    -- | Public address of this backend, which the launch link is built on.
    launchBaseUrl :: Text,
    -- | App link that brings the driver back from the result page.
    appReturnUrl :: Text
  }
  deriving (Generic, Show)
  deriving anyclass (FromJSON, ToJSON)

data SAPProvider = Journal
  deriving stock (Eq, Ord, Show, Read, Generic)
  deriving anyclass (FromJSON, ToJSON)

data FleetEngineProvider = GoogleFleetEngine
  deriving stock (Eq, Ord, Show, Read, Generic)
  deriving anyclass (FromJSON, ToJSON)

data BmsProvider = DtcBms
  deriving stock (Eq, Ord, Show, Read, Generic)
  deriving anyclass (FromJSON, ToJSON)

data GridProvider = Grid
  deriving stock (Eq, Ord, Show, Read, Generic)
  deriving anyclass (FromJSON, ToJSON)

data ServiceName
  = MapsService Maps.MapsService
  | SmsService Sms.SmsService
  | WhatsappService Whatsapp.WhatsappService
  | VerificationService Verification.VerificationService
  | AadhaarVerificationService AadhaarVerification.AadhaarVerificationService
  | DriverBackgroundVerificationService Verification.DriverBackgroundVerificationService
  | CallService Call.CallService
  | PaymentService Payment.PaymentService
  | RentalPaymentService Payment.PaymentService
  | CautioPaymentService Payment.PaymentService
  | MembershipPaymentService Payment.PaymentService
  | PayoutService Payout.PayoutService
  | RentalPayoutService Payout.PayoutService
  | RidePayoutService Payout.PayoutService
  | IssueTicketService Ticket.IssueTicketService
  | NotificationService Notification.NotificationService
  | TokenizationService Tokenize.TokenizationService
  | BackgroundVerificationService BackgroundVerification.BackgroundVerificationService
  | IncidentReportService IncidentReport.IncidentReportService
  | LLMChatCompletionService ChatCompletion.Types.LLMChatCompletionService
  | DashCamService Dashcam.DashcamService
  | PlasmaService Plasma.PlasmaService
  | InsuranceDeclarationService InsuranceProvider
  | PartnerSdkService PartnerSdkProvider
  | LiwipStoreService LiwipStoreProvider
  | SAPService SAPProvider
  | SettlementService Settlement.SettlementService
  | SocialSecurityService SocialSecurity.SocialSecurityService
  | GSTEInvoiceService GSTEInvoice.GSTEInvoiceService
  | AirportReachargeService Payment.PaymentService
  | ChallanSearchService ChallanSearch.ChallanSearchService
  | FleetEngineService FleetEngineProvider
  | BmsService BmsProvider
  | EventTrackingService EventTracking.EventTrackingService
  | GridService GridProvider
  | -- | Keys for Juspay's encrypted payout APIs. Optional: when a city has this row, Juspay payout
    -- orders are created encrypted; when it has none, through the plain API.
    JuspayPayoutEncryptionService
  | AppAttestationService AppAttestation.AppAttestationProvider
  | CaptchaService AppAttestation.CaptchaProvider
  deriving stock (Eq, Ord, Generic)
  deriving anyclass (FromJSON, ToJSON)

$(mkBeamInstancesForEnum ''ServiceName)

instance Show ServiceName where
  show (MapsService s) = "Maps_" <> show s
  show (SmsService s) = "Sms_" <> show s
  show (WhatsappService s) = "Whatsapp_" <> show s
  show (VerificationService s) = "Verification_" <> show s
  show (AadhaarVerificationService s) = "AadhaarVerification_" <> show s
  show (DriverBackgroundVerificationService s) = "DriverBackgroundVerification_" <> show s
  show (CallService s) = "Call_" <> show s
  show (PaymentService s) = "Payment_" <> show s
  show (RentalPaymentService s) = "RentalPayment_" <> show s
  show (CautioPaymentService s) = "CautioPayment_" <> show s
  show (MembershipPaymentService s) = "MembershipPayment_" <> show s
  show (PayoutService s) = "Payout_" <> show s
  show (RentalPayoutService s) = "RentalPayout_" <> show s
  show (RidePayoutService s) = "RidePayout_" <> show s
  show (IssueTicketService s) = "Ticket_" <> show s
  show (NotificationService s) = "Notification_" <> show s
  show (TokenizationService s) = "Tokenization_" <> show s
  show (BackgroundVerificationService s) = "BackgroundVerification_" <> show s
  show (IncidentReportService s) = "IncidentReport_" <> show s
  show (LLMChatCompletionService s) = "LLMChatCompletion_" <> show s
  show (DashCamService s) = "DashCamService_" <> show s
  show (PlasmaService s) = "Plasma_" <> show s
  show (InsuranceDeclarationService s) = "InsuranceDeclaration_" <> show s
  show (PartnerSdkService s) = "PartnerSdk_" <> show s
  show (LiwipStoreService s) = "LiwipStore_" <> show s
  show (SAPService s) = "SAP_" <> show s
  show (SettlementService s) = "Settlement_" <> show s
  show (SocialSecurityService s) = "SocialSecurity_" <> show s
  show (GSTEInvoiceService s) = "GSTEInvoice_" <> show s
  show (AirportReachargeService s) = "AirportReacharge_" <> show s
  show (ChallanSearchService s) = "ChallanSearch_" <> show s
  show (FleetEngineService s) = "FleetEngine_" <> show s
  show (BmsService s) = "Bms_" <> show s
  show (EventTrackingService s) = "EventTracking_" <> show s
  show (GridService s) = "Grid_" <> show s
  show JuspayPayoutEncryptionService = "JuspayPayoutEncryption"
  show (AppAttestationService s) = "AppAttestation_" <> show s
  show (CaptchaService s) = "Captcha_" <> show s

instance Read ServiceName where
  readsPrec d' =
    readParen
      (d' > app_prec)
      ( \r ->
          [ (MapsService v1, r2)
            | r1 <- stripPrefix "Maps_" r,
              (v1, r2) <- readsPrec (app_prec + 1) r1
          ]
            ++ [ (SmsService v1, r2)
                 | r1 <- stripPrefix "Sms_" r,
                   (v1, r2) <- readsPrec (app_prec + 1) r1
               ]
            ++ [ (WhatsappService v1, r2)
                 | r1 <- stripPrefix "Whatsapp_" r,
                   (v1, r2) <- readsPrec (app_prec + 1) r1
               ]
            ++ [ (VerificationService v1, r2)
                 | r1 <- stripPrefix "Verification_" r,
                   (v1, r2) <- readsPrec (app_prec + 1) r1
               ]
            ++ [ (AadhaarVerificationService v1, r2)
                 | r1 <- stripPrefix "AadhaarVerification_" r,
                   (v1, r2) <- readsPrec (app_prec + 1) r1
               ]
            ++ [ (DriverBackgroundVerificationService v1, r2)
                 | r1 <- stripPrefix "DriverBackgroundVerification_" r,
                   (v1, r2) <- readsPrec (app_prec + 1) r1
               ]
            ++ [ (CallService v1, r2)
                 | r1 <- stripPrefix "Call_" r,
                   (v1, r2) <- readsPrec (app_prec + 1) r1
               ]
            ++ [ (PaymentService v1, r2)
                 | r1 <- stripPrefix "Payment_" r,
                   (v1, r2) <- readsPrec (app_prec + 1) r1
               ]
            ++ [ (RentalPaymentService v1, r2)
                 | r1 <- stripPrefix "RentalPayment_" r,
                   (v1, r2) <- readsPrec (app_prec + 1) r1
               ]
            ++ [ (CautioPaymentService v1, r2)
                 | r1 <- stripPrefix "CautioPayment_" r,
                   (v1, r2) <- readsPrec (app_prec + 1) r1
               ]
            ++ [ (MembershipPaymentService v1, r2)
                 | r1 <- stripPrefix "MembershipPayment_" r,
                   (v1, r2) <- readsPrec (app_prec + 1) r1
               ]
            ++ [ (PayoutService v1, r2)
                 | r1 <- stripPrefix "Payout_" r,
                   (v1, r2) <- readsPrec (app_prec + 1) r1
               ]
            ++ [ (RentalPayoutService v1, r2)
                 | r1 <- stripPrefix "RentalPayout_" r,
                   (v1, r2) <- readsPrec (app_prec + 1) r1
               ]
            ++ [ (RidePayoutService v1, r2)
                 | r1 <- stripPrefix "RidePayout_" r,
                   (v1, r2) <- readsPrec (app_prec + 1) r1
               ]
            ++ [ (IssueTicketService v1, r2)
                 | r1 <- stripPrefix "Ticket_" r,
                   (v1, r2) <- readsPrec (app_prec + 1) r1
               ]
            ++ [ (NotificationService v1, r2)
                 | r1 <- stripPrefix "Notification_" r,
                   (v1, r2) <- readsPrec (app_prec + 1) r1
               ]
            ++ [ (TokenizationService v1, r2)
                 | r1 <- stripPrefix "Tokenization_" r,
                   (v1, r2) <- readsPrec (app_prec + 1) r1
               ]
            ++ [ (BackgroundVerificationService v1, r2)
                 | r1 <- stripPrefix "BackgroundVerification_" r,
                   (v1, r2) <- readsPrec (app_prec + 1) r1
               ]
            ++ [ (IncidentReportService v1, r2)
                 | r1 <- stripPrefix "IncidentReport_" r,
                   (v1, r2) <- readsPrec (app_prec + 1) r1
               ]
            ++ [ (LLMChatCompletionService v1, r2)
                 | r1 <- stripPrefix "LLMChatCompletion_" r,
                   (v1, r2) <- readsPrec (app_prec + 1) r1
               ]
            ++ [ (DashCamService v1, r2)
                 | r1 <- stripPrefix "DashCamService_" r,
                   (v1, r2) <- readsPrec (app_prec + 1) r1
               ]
            ++ [ (PlasmaService v1, r2)
                 | r1 <- stripPrefix "Plasma_" r,
                   (v1, r2) <- readsPrec (app_prec + 1) r1
               ]
            ++ [ (InsuranceDeclarationService v1, r2)
                 | r1 <- stripPrefix "InsuranceDeclaration_" r,
                   (v1, r2) <- readsPrec (app_prec + 1) r1
               ]
            ++ [ (PartnerSdkService v1, r2)
                 | r1 <- stripPrefix "PartnerSdk_" r,
                   (v1, r2) <- readsPrec (app_prec + 1) r1
               ]
            ++ [ (LiwipStoreService v1, r2)
                 | r1 <- stripPrefix "LiwipStore_" r,
                   (v1, r2) <- readsPrec (app_prec + 1) r1
               ]
            ++ [ (SAPService v1, r2)
                 | r1 <- stripPrefix "SAP_" r,
                   (v1, r2) <- readsPrec (app_prec + 1) r1
               ]
            ++ [ (SettlementService v1, r2)
                 | r1 <- stripPrefix "Settlement_" r,
                   (v1, r2) <- readsPrec (app_prec + 1) r1
               ]
            ++ [ (SocialSecurityService v1, r2)
                 | r1 <- stripPrefix "SocialSecurity_" r,
                   (v1, r2) <- readsPrec (app_prec + 1) r1
               ]
            ++ [ (GSTEInvoiceService v1, r2)
                 | r1 <- stripPrefix "GSTEInvoice_" r,
                   (v1, r2) <- readsPrec (app_prec + 1) r1
               ]
            ++ [ (AirportReachargeService v1, r2)
                 | r1 <- stripPrefix "AirportReacharge_" r,
                   (v1, r2) <- readsPrec (app_prec + 1) r1
               ]
            ++ [ (ChallanSearchService v1, r2)
                 | r1 <- stripPrefix "ChallanSearch_" r,
                   (v1, r2) <- readsPrec (app_prec + 1) r1
               ]
            ++ [ (FleetEngineService v1, r2)
                 | r1 <- stripPrefix "FleetEngine_" r,
                   (v1, r2) <- readsPrec (app_prec + 1) r1
               ]
            ++ [ (BmsService v1, r2)
                 | r1 <- stripPrefix "Bms_" r,
                   (v1, r2) <- readsPrec (app_prec + 1) r1
               ]
            ++ [ (EventTrackingService v1, r2)
                 | r1 <- stripPrefix "EventTracking_" r,
                   (v1, r2) <- readsPrec (app_prec + 1) r1
               ]
            ++ [ (GridService v1, r2)
                 | r1 <- stripPrefix "Grid_" r,
                   (v1, r2) <- readsPrec (app_prec + 1) r1
               ]
            ++ [ (JuspayPayoutEncryptionService, r1)
                 | r1 <- stripPrefix "JuspayPayoutEncryption" r
               ]
            ++ [ (AppAttestationService v1, r2)
                 | r1 <- stripPrefix "AppAttestation_" r,
                   (v1, r2) <- readsPrec (app_prec + 1) r1
               ]
            ++ [ (CaptchaService v1, r2)
                 | r1 <- stripPrefix "Captcha_" r,
                   (v1, r2) <- readsPrec (app_prec + 1) r1
               ]
      )
    where
      app_prec = 10
      stripPrefix pref r = bool [] [List.drop (length pref) r] $ List.isPrefixOf pref r

data ServiceConfigD (s :: UsageSafety)
  = MapsServiceConfig !MapsServiceConfig
  | SmsServiceConfig !SmsServiceConfig
  | WhatsappServiceConfig !WhatsappServiceConfig
  | VerificationServiceConfig !VerificationServiceConfig
  | AadhaarVerificationServiceConfig !AadhaarVerificationServiceConfig
  | DriverBackgroundVerificationServiceConfig !DriverBackgroundVerificationServiceConfig
  | CallServiceConfig !CallServiceConfig
  | PaymentServiceConfig !PaymentServiceConfig
  | RentalPaymentServiceConfig !PaymentServiceConfig
  | CautioPaymentServiceConfig !PaymentServiceConfig
  | MembershipPaymentServiceConfig !PaymentServiceConfig
  | PayoutServiceConfig !PayoutServiceConfig
  | RentalPayoutServiceConfig !PayoutServiceConfig
  | RidePayoutServiceConfig !PayoutServiceConfig
  | IssueTicketServiceConfig !Ticket.IssueTicketServiceConfig
  | NotificationServiceConfig !NotificationServiceConfig
  | TokenizationServiceConfig !Tokenize.TokenizationServiceConfig
  | BackgroundVerificationServiceConfig !BackgroundVerification.BackgroundVerificationServiceConfig
  | IncidentReportServiceConfig !IncidentReport.IncidentReportServiceConfig
  | LLMChatCompletionServiceConfig !ChatCompletion.Interface.Types.LLMChatCompletionServiceConfig
  | DashCamServiceConfig !DashcamInter.DashCamServiceConfig
  | PlasmaServiceConfig !Plasma.PlasmaServiceConfig
  | InsuranceDeclarationServiceConfig !IffcoTokioConfig
  | PartnerSdkServiceConfig !PartnerSdk.PartnerSdkConfig
  | LiwipStoreServiceConfig !LiwipStoreCfg
  | SAPServiceConfig !SAP.SAPServiceConfig
  | SettlementServiceConfig !Settlement.SettlementServiceConfig
  | SocialSecurityServiceConfig !EShramCfg
  | GSTEInvoiceServiceConfig !GSTEInvoice.GSTEInvoiceConfig
  | AirportReachargeServiceConfig !PaymentServiceConfig
  | ChallanSearchServiceConfig !ChallanSearchInterface.ChallanSearchServiceConfig
  | FleetEngineServiceConfig !FleetEngineCfg
  | BmsServiceConfig !BmsBackendConfig
  | EventTrackingServiceConfig !EventTrackingInterface.EventTrackingServiceConfig
  | GridServiceConfig !GridTypes.GridCfg
  | JuspayPayoutEncryptionServiceConfig !Payout.JuspayPayoutEncryptionConfig
  | AppAttestationServiceConfig !AppAttestation.PlayIntegrityConfig
  | CaptchaServiceConfig !AppAttestation.CaptchaConfig
  deriving (Generic, Show)

type ServiceConfig = ServiceConfigD 'Safe

instance FromJSON (ServiceConfigD 'Unsafe)

instance ToJSON (ServiceConfigD 'Unsafe)

instance FromJSON (ServiceConfigD 'Safe)

instance ToJSON (ServiceConfigD 'Safe)
