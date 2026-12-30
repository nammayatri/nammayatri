module Storage.Queries.Transformers.MerchantServiceConfig where

import qualified AppAttestation.Domain.Types.Common as AppAttestation
import ChatCompletion.Interface.Types as CIT
import ChatCompletion.Types
import qualified Data.Aeson
import qualified Data.Aeson as A
import qualified Data.Text as T
import qualified Domain.Types.MerchantServiceConfig as Domain
import qualified Kernel.External.AadhaarVerification.Interface as AadhaarVerification
import qualified Kernel.External.BackgroundVerification.Types as BackgroundVerification
import qualified Kernel.External.Call as Call
import qualified Kernel.External.ChallanSearch.Interface.Types as ChallanSearchInterface
import qualified Kernel.External.ChallanSearch.Types as ChallanSearch
import qualified Kernel.External.EventTracking as EventTracking
import qualified Kernel.External.EventTracking.Interface.Types as EventTrackingInterface
import qualified Kernel.External.GSTEInvoice.Interface.Types as GSTEInvoice
import qualified Kernel.External.GSTEInvoice.Types as GSTEInvoice
import Kernel.External.IncidentReport.Interface.Types as IncidentReport
import qualified Kernel.External.Maps.Interface.Types as Maps
import qualified Kernel.External.Maps.Types as Maps
import qualified Kernel.External.Notification as Notification
import Kernel.External.Notification.Interface.Types as Notification
import qualified Kernel.External.PartnerSdk.Interface.Types as PartnerSdk
import qualified Kernel.External.Payment.Interface as Payment
import qualified Kernel.External.Payment.Interface.Juspay as Juspay
import qualified Kernel.External.Payment.Stripe.Config as Stripe
import qualified Kernel.External.Payout.Interface as Payout
import qualified Kernel.External.Payout.Stripe.Config as Fields
import qualified Kernel.External.Plasma as Plasma
import qualified Kernel.External.SMS.Interface as Sms
import qualified Kernel.External.Settlement.Types as Fields
import qualified Kernel.External.SocialSecurity.Types as SocialSecurity
import Kernel.External.Ticket.Interface.Types as Ticket
import qualified Kernel.External.Tokenize as Tokenize
import qualified Kernel.External.Verification.Interface as Verification
import qualified Kernel.External.Whatsapp.Interface as Whatsapp
import Kernel.Prelude as P
import Kernel.Types.Common
import Kernel.Types.Error
import Kernel.Utils.Common
import qualified Lib.Dashcam.Domain.Interface as DashcamInter
import qualified Lib.Dashcam.Domain.Types as Dashcam

getConfigJSON :: Domain.ServiceConfig -> Data.Aeson.Value
getConfigJSON = \case
  Domain.MapsServiceConfig mapsCfg -> case mapsCfg of
    Maps.GoogleConfig cfg -> toJSON cfg
    Maps.OSRMConfig cfg -> toJSON cfg
    Maps.DishaConfig cfg -> toJSON cfg
    Maps.MMIConfig cfg -> toJSON cfg
    Maps.NextBillionConfig cfg -> toJSON cfg
  Domain.SmsServiceConfig smsCfg -> case smsCfg of
    Sms.ExotelSmsConfig cfg -> toJSON cfg
    Sms.MyValueFirstConfig cfg -> toJSON cfg
    Sms.GupShupConfig cfg -> toJSON cfg
    Sms.TwillioSmsConfig cfg -> toJSON cfg
    Sms.DigoEngageSmsConfig cfg -> toJSON cfg
    Sms.VonageSmsConfig cfg -> toJSON cfg
    Sms.KarixSmsConfig cfg -> toJSON cfg
    Sms.PinbixSmsConfig cfg -> toJSON cfg
    Sms.KaleyraSmsConfig cfg -> toJSON cfg
    Sms.CerfSmsConfig cfg -> toJSON cfg
  Domain.WhatsappServiceConfig whatsappCfg -> case whatsappCfg of
    Whatsapp.GupShupConfig cfg -> toJSON cfg
    Whatsapp.TataCommunicationsConfig cfg -> toJSON cfg
    Whatsapp.KarixConfig cfg -> toJSON cfg
    Whatsapp.TwilioConfig cfg -> toJSON cfg
    Whatsapp.CerfConfig cfg -> toJSON cfg
  Domain.VerificationServiceConfig verificationCfg -> case verificationCfg of
    Verification.IdfyConfig cfg -> toJSON cfg
    Verification.FaceVerificationConfig cfg -> toJSON cfg
    Verification.GovtDataConfig -> toJSON (A.object [])
    Verification.HyperVergeVerificationConfig cfg -> toJSON cfg
    Verification.HyperVergeVerificationConfigRCDL cfg -> toJSON cfg
    Verification.DigiLockerConfig cfg -> toJSON cfg
    Verification.TtenVerificationConfig cfg -> toJSON cfg
    Verification.MorthConfig cfg -> toJSON cfg
    Verification.MorthV2Config cfg -> toJSON cfg
    Verification.EkatraConfig cfg -> toJSON cfg
    Verification.InternalOCRConfig cfg -> toJSON cfg
    Verification.InternalImageDetectionConfig cfg -> toJSON cfg
  Domain.DriverBackgroundVerificationServiceConfig driverBackgroundVerificationCfg -> case driverBackgroundVerificationCfg of
    Verification.SafetyPortalConfig cfg -> toJSON cfg
  Domain.CallServiceConfig callCfg -> case callCfg of
    Call.ExotelConfig cfg -> toJSON cfg
    Call.TwillioCallConfig cfg -> toJSON cfg
    Call.TataClickToCallConfig cfg -> toJSON cfg
    Call.OzonetelConfig cfg -> toJSON cfg
  Domain.AadhaarVerificationServiceConfig aadhaarVerificationCfg -> case aadhaarVerificationCfg of
    AadhaarVerification.GridlineConfig cfg -> toJSON cfg
  Domain.PaymentServiceConfig paymentCfg -> case paymentCfg of
    Payment.JuspayConfig cfg -> toJSON cfg
    Payment.StripeConfig cfg -> toJSON cfg
    Payment.PaytmEDCConfig cfg -> toJSON cfg
  Domain.PayoutServiceConfig payoutCfg -> case payoutCfg of
    Payout.JuspayConfig cfg -> toJSON cfg
    Payout.StripeConfig cfg -> toJSON cfg
    Payout.HdfcCbxConfig cfg -> toJSON cfg
  Domain.RentalPayoutServiceConfig payoutCfg -> case payoutCfg of
    Payout.JuspayConfig cfg -> toJSON cfg
    Payout.StripeConfig cfg -> toJSON cfg
    Payout.HdfcCbxConfig cfg -> toJSON cfg
  Domain.RentalPaymentServiceConfig paymentCfg -> case paymentCfg of
    Payment.JuspayConfig cfg -> toJSON cfg
    Payment.StripeConfig cfg -> toJSON cfg
    Payment.PaytmEDCConfig cfg -> toJSON cfg
  Domain.RidePayoutServiceConfig payoutCfg -> case payoutCfg of
    Payout.JuspayConfig cfg -> toJSON cfg
    Payout.StripeConfig cfg -> toJSON cfg
    Payout.HdfcCbxConfig cfg -> toJSON cfg
  Domain.CautioPaymentServiceConfig paymentCfg -> case paymentCfg of
    Payment.JuspayConfig cfg -> toJSON cfg
    Payment.StripeConfig cfg -> toJSON cfg
    Payment.PaytmEDCConfig cfg -> toJSON cfg
  Domain.MembershipPaymentServiceConfig paymentCfg -> case paymentCfg of
    Payment.JuspayConfig cfg -> toJSON cfg
    Payment.StripeConfig cfg -> toJSON cfg
    Payment.PaytmEDCConfig cfg -> toJSON cfg
  Domain.IssueTicketServiceConfig ticketCfg -> case ticketCfg of
    Ticket.KaptureConfig cfg -> toJSON cfg
    Ticket.ZendeskConfig cfg -> toJSON cfg
    Ticket.XyneSpacesConfig cfg -> toJSON cfg
    Ticket.RadarXyneSpacesConfig cfg -> toJSON cfg
  Domain.NotificationServiceConfig notificationServiceCfg -> case notificationServiceCfg of
    Notification.FCMConfig cfg -> toJSON cfg
    Notification.PayTMConfig cfg -> toJSON cfg
    Notification.GRPCConfig cfg -> toJSON cfg
  Domain.TokenizationServiceConfig tokenizationCfg -> case tokenizationCfg of
    Tokenize.HyperVergeTokenizationServiceConfig cfg -> toJSON cfg
    Tokenize.JourneyMonitoringTokenizationServiceConfig cfg -> toJSON cfg
    Tokenize.GullakTokenizationServiceConfig cfg -> toJSON cfg
    Tokenize.DigilockerTokenizationServiceConfig cfg -> toJSON cfg
    Tokenize.TtenTokenizationServiceConfig cfg -> toJSON cfg
  Domain.BackgroundVerificationServiceConfig backgroundVerificationCfg -> case backgroundVerificationCfg of
    BackgroundVerification.CheckrConfig cfg -> toJSON cfg
  Domain.IncidentReportServiceConfig incidentReportCfg -> case incidentReportCfg of
    IncidentReport.ERSSConfig cfg -> toJSON cfg
  Domain.LLMChatCompletionServiceConfig chatCompletionCfg -> case chatCompletionCfg of
    CIT.AzureOpenAI cfg -> toJSON cfg
    CIT.Gemini cfg -> toJSON cfg
  Domain.DashCamServiceConfig dashcamCfg -> case dashcamCfg of
    DashcamInter.CautioConfig cfg -> toJSON cfg
  Domain.PlasmaServiceConfig plasmaCfg -> case plasmaCfg of
    Plasma.LMSConfig cfg -> toJSON cfg
  Domain.InsuranceDeclarationServiceConfig iffcoTokioCfg -> toJSON iffcoTokioCfg
  Domain.PartnerSdkServiceConfig partnerSdkCfg -> case partnerSdkCfg of
    PartnerSdk.AarokyaPartnerSdkConfig cfg -> toJSON cfg
  Domain.LiwipStoreServiceConfig liwipCfg -> toJSON liwipCfg
  Domain.SAPServiceConfig sapCfg -> toJSON sapCfg
  Domain.SettlementServiceConfig settlementCfg -> toJSON settlementCfg
  Domain.SocialSecurityServiceConfig eshramCfg -> toJSON eshramCfg
  Domain.GSTEInvoiceServiceConfig eInvCfg -> case eInvCfg of
    GSTEInvoice.CharteredInfoEInvoiceConfig cfg -> toJSON cfg
    GSTEInvoice.DigiGSTEInvoiceConfig cfg -> toJSON cfg
  Domain.AirportReachargeServiceConfig paymentCfg -> case paymentCfg of
    Payment.JuspayConfig cfg -> toJSON cfg
    Payment.StripeConfig cfg -> toJSON cfg
    Payment.PaytmEDCConfig cfg -> toJSON cfg
  Domain.ChallanSearchServiceConfig challanCfg -> case challanCfg of
    ChallanSearchInterface.SignzyChallanSearch cfg -> toJSON cfg
  Domain.FleetEngineServiceConfig cfg -> toJSON cfg
  Domain.BmsServiceConfig cfg -> toJSON cfg
  Domain.EventTrackingServiceConfig eventTrackingCfg -> case eventTrackingCfg of
    EventTrackingInterface.MoengageConfig cfg -> toJSON cfg
    EventTrackingInterface.ClevertapConfig cfg -> toJSON cfg
    EventTrackingInterface.FirebaseAnalyticsConfig cfg -> toJSON cfg
    EventTrackingInterface.BreezeConfig cfg -> toJSON cfg
    EventTrackingInterface.AppMonitorConfig cfg -> toJSON cfg
  Domain.GridServiceConfig cfg -> toJSON cfg
  Domain.JuspayPayoutEncryptionServiceConfig cfg -> toJSON cfg
  Domain.AppAttestationServiceConfig cfg -> toJSON cfg
  Domain.CaptchaServiceConfig cfg -> toJSON cfg

getServiceName :: Domain.ServiceConfig -> Domain.ServiceName
getServiceName = \case
  Domain.MapsServiceConfig mapsCfg -> case mapsCfg of
    Maps.GoogleConfig _ -> Domain.MapsService Maps.Google
    Maps.OSRMConfig _ -> Domain.MapsService Maps.OSRM
    Maps.DishaConfig _ -> Domain.MapsService Maps.Disha
    Maps.MMIConfig _ -> Domain.MapsService Maps.MMI
    Maps.NextBillionConfig _ -> Domain.MapsService Maps.NextBillion
  Domain.SmsServiceConfig smsCfg -> case smsCfg of
    Sms.ExotelSmsConfig _ -> Domain.SmsService Sms.ExotelSms
    Sms.MyValueFirstConfig _ -> Domain.SmsService Sms.MyValueFirst
    Sms.GupShupConfig _ -> Domain.SmsService Sms.GupShup
    Sms.TwillioSmsConfig _ -> Domain.SmsService Sms.TwillioSms
    Sms.DigoEngageSmsConfig _ -> Domain.SmsService Sms.DigoEngage
    Sms.VonageSmsConfig _ -> Domain.SmsService Sms.VonageSms
    Sms.KarixSmsConfig _ -> Domain.SmsService Sms.KarixSms
    Sms.PinbixSmsConfig _ -> Domain.SmsService Sms.PinbixSms
    Sms.KaleyraSmsConfig _ -> Domain.SmsService Sms.KaleyraSms
    Sms.CerfSmsConfig _ -> Domain.SmsService Sms.CerfSms
  Domain.WhatsappServiceConfig whatsappCfg -> case whatsappCfg of
    Whatsapp.GupShupConfig _ -> Domain.WhatsappService Whatsapp.GupShup
    Whatsapp.TataCommunicationsConfig _ -> Domain.WhatsappService Whatsapp.TataCommunications
    Whatsapp.KarixConfig _ -> Domain.WhatsappService Whatsapp.Karix
    Whatsapp.TwilioConfig _ -> Domain.WhatsappService Whatsapp.Twilio
    Whatsapp.CerfConfig _ -> Domain.WhatsappService Whatsapp.Cerf
  Domain.VerificationServiceConfig verificationCfg -> case verificationCfg of
    Verification.IdfyConfig _ -> Domain.VerificationService Verification.Idfy
    Verification.FaceVerificationConfig _ -> Domain.VerificationService Verification.InternalScripts
    Verification.GovtDataConfig -> Domain.VerificationService Verification.GovtData
    Verification.HyperVergeVerificationConfig _ -> Domain.VerificationService Verification.HyperVerge
    Verification.HyperVergeVerificationConfigRCDL _ -> Domain.VerificationService Verification.HyperVergeRCDL
    Verification.DigiLockerConfig _ -> Domain.VerificationService Verification.DigiLocker
    Verification.TtenVerificationConfig _ -> Domain.VerificationService Verification.Tten
    Verification.MorthConfig _ -> Domain.VerificationService Verification.Morth
    Verification.MorthV2Config _ -> Domain.VerificationService Verification.MorthV2
    Verification.EkatraConfig _ -> Domain.VerificationService Verification.Ekatra
    Verification.InternalOCRConfig _ -> Domain.VerificationService Verification.InternalOCR
    Verification.InternalImageDetectionConfig _ -> Domain.VerificationService Verification.InternalImageDetection
  Domain.DriverBackgroundVerificationServiceConfig driverBackgroundVerificationCfg -> case driverBackgroundVerificationCfg of
    Verification.SafetyPortalConfig _ -> Domain.DriverBackgroundVerificationService Verification.SafetyPortal
  Domain.CallServiceConfig callCfg -> case callCfg of
    Call.ExotelConfig _ -> Domain.CallService Call.Exotel
    Call.TwillioCallConfig _ -> Domain.CallService Call.TwillioCall
    Call.TataClickToCallConfig _ -> Domain.CallService Call.TataClickToCall
    Call.OzonetelConfig _ -> Domain.CallService Call.Ozonetel
  Domain.AadhaarVerificationServiceConfig aadhaarVerificationCfg -> case aadhaarVerificationCfg of
    AadhaarVerification.GridlineConfig _ -> Domain.AadhaarVerificationService AadhaarVerification.Gridline
  Domain.PaymentServiceConfig paymentCfg -> Domain.PaymentService $ getPaymentServiceConfigJson paymentCfg
  Domain.PayoutServiceConfig payoutCfg -> Domain.PayoutService $ getPayoutServiceConfigJson payoutCfg
  Domain.RentalPayoutServiceConfig payoutCfg -> Domain.RentalPayoutService $ getPayoutServiceConfigJson payoutCfg
  Domain.RidePayoutServiceConfig payoutCfg -> Domain.RidePayoutService $ getPayoutServiceConfigJson payoutCfg
  Domain.RentalPaymentServiceConfig paymentCfg -> Domain.RentalPaymentService $ getPaymentServiceConfigJson paymentCfg
  Domain.CautioPaymentServiceConfig paymentCfg -> Domain.CautioPaymentService $ getPaymentServiceConfigJson paymentCfg
  Domain.MembershipPaymentServiceConfig paymentCfg -> Domain.MembershipPaymentService $ getPaymentServiceConfigJson paymentCfg
  Domain.IssueTicketServiceConfig ticketCfg -> case ticketCfg of
    Ticket.KaptureConfig _ -> Domain.IssueTicketService Ticket.Kapture
    Ticket.ZendeskConfig _ -> Domain.IssueTicketService Ticket.Zendesk
    Ticket.XyneSpacesConfig _ -> Domain.IssueTicketService Ticket.XyneSpaces
    Ticket.RadarXyneSpacesConfig _ -> Domain.IssueTicketService Ticket.RadarXyneSpaces
  Domain.NotificationServiceConfig notificationServiceCfg -> case notificationServiceCfg of
    Notification.FCMConfig _ -> Domain.NotificationService Notification.FCM
    Notification.PayTMConfig _ -> Domain.NotificationService Notification.PayTM
    Notification.GRPCConfig _ -> Domain.NotificationService Notification.GRPC
  Domain.TokenizationServiceConfig tokenizationConfig -> case tokenizationConfig of
    Tokenize.HyperVergeTokenizationServiceConfig _ -> Domain.TokenizationService Tokenize.HyperVerge
    Tokenize.GullakTokenizationServiceConfig _ -> Domain.TokenizationService Tokenize.Gullak
    Tokenize.JourneyMonitoringTokenizationServiceConfig _ -> Domain.TokenizationService Tokenize.JourneyMonitoring
    Tokenize.DigilockerTokenizationServiceConfig _ -> Domain.TokenizationService Tokenize.Digilocker
    Tokenize.TtenTokenizationServiceConfig _ -> Domain.TokenizationService Tokenize.Tten
  Domain.BackgroundVerificationServiceConfig backgroundVerificationCfg -> case backgroundVerificationCfg of
    BackgroundVerification.CheckrConfig _ -> Domain.BackgroundVerificationService BackgroundVerification.Checkr
  Domain.IncidentReportServiceConfig incidentReportCfg -> case incidentReportCfg of
    IncidentReport.ERSSConfig _ -> Domain.IncidentReportService IncidentReport.ERSS
  Domain.LLMChatCompletionServiceConfig chatCompletionCfg -> case chatCompletionCfg of
    CIT.AzureOpenAI _ -> Domain.LLMChatCompletionService ChatCompletion.Types.AzureOpenAI
    CIT.Gemini _ -> Domain.LLMChatCompletionService ChatCompletion.Types.Gemini
  Domain.DashCamServiceConfig dashcamCfg -> case dashcamCfg of
    DashcamInter.CautioConfig _ -> Domain.DashCamService Dashcam.Cautio
  Domain.PlasmaServiceConfig plasmaCfg -> case plasmaCfg of
    Plasma.LMSConfig _ -> Domain.PlasmaService Plasma.LMS
  Domain.InsuranceDeclarationServiceConfig _ -> Domain.InsuranceDeclarationService Domain.IffcoTokio
  Domain.PartnerSdkServiceConfig partnerSdkCfg -> case partnerSdkCfg of
    PartnerSdk.AarokyaPartnerSdkConfig _ -> Domain.PartnerSdkService Domain.Aarokya
  Domain.LiwipStoreServiceConfig _ -> Domain.LiwipStoreService Domain.LiwipStore
  Domain.SAPServiceConfig _ -> Domain.SAPService Domain.Journal
  Domain.SettlementServiceConfig settlementCfg -> Domain.SettlementService settlementCfg.settlementService
  Domain.SocialSecurityServiceConfig _ -> Domain.SocialSecurityService SocialSecurity.EShram
  Domain.GSTEInvoiceServiceConfig eInvCfg -> case eInvCfg of
    GSTEInvoice.CharteredInfoEInvoiceConfig _ -> Domain.GSTEInvoiceService GSTEInvoice.CharteredInfo
    GSTEInvoice.DigiGSTEInvoiceConfig _ -> Domain.GSTEInvoiceService GSTEInvoice.DigiGST
  Domain.AirportReachargeServiceConfig paymentCfg -> Domain.AirportReachargeService $ getPaymentServiceConfigJson paymentCfg
  Domain.ChallanSearchServiceConfig challanCfg -> case challanCfg of
    ChallanSearchInterface.SignzyChallanSearch _ -> Domain.ChallanSearchService ChallanSearch.Signzy
  Domain.FleetEngineServiceConfig _ -> Domain.FleetEngineService Domain.GoogleFleetEngine
  Domain.BmsServiceConfig _ -> Domain.BmsService Domain.DtcBms
  Domain.EventTrackingServiceConfig eventTrackingCfg -> case eventTrackingCfg of
    EventTrackingInterface.MoengageConfig _ -> Domain.EventTrackingService EventTracking.Moengage
    EventTrackingInterface.ClevertapConfig _ -> Domain.EventTrackingService EventTracking.Clevertap
    EventTrackingInterface.FirebaseAnalyticsConfig _ -> Domain.EventTrackingService EventTracking.FirebaseAnalytics
    EventTrackingInterface.BreezeConfig _ -> Domain.EventTrackingService EventTracking.Breeze
    EventTrackingInterface.AppMonitorConfig _ -> Domain.EventTrackingService EventTracking.AppMonitor
  Domain.GridServiceConfig _ -> Domain.GridService Domain.Grid
  Domain.JuspayPayoutEncryptionServiceConfig _ -> Domain.JuspayPayoutEncryptionService
  Domain.AppAttestationServiceConfig _ -> Domain.AppAttestationService AppAttestation.PlayIntegrity
  Domain.CaptchaServiceConfig _ -> Domain.CaptchaService AppAttestation.SiteVerify

getPaymentServiceConfigJson :: Payment.PaymentServiceConfig -> Payment.PaymentService
getPaymentServiceConfigJson = \case
  Payment.JuspayConfig cfg -> case cfg.serviceMode of
    Just Juspay.AA -> Payment.AAJuspay
    _ -> Payment.Juspay
  Payment.StripeConfig cfg -> case cfg.serviceMode of
    Just Stripe.Live -> Payment.Stripe
    Just Stripe.Test -> Payment.StripeTest
    Nothing -> Payment.Stripe
  Payment.PaytmEDCConfig _ -> Payment.PaytmEDC

getPayoutServiceConfigJson :: Payout.PayoutServiceConfig -> Payout.PayoutService
getPayoutServiceConfigJson = \case
  Payout.JuspayConfig _ -> Payout.Juspay
  Payout.StripeConfig cfg -> case cfg.serviceMode of
    Just Stripe.Live -> Payout.Stripe
    Just Stripe.Test -> Payout.StripeTest
    Nothing -> Payout.Stripe
  Payout.HdfcCbxConfig _ -> Payout.HdfcCbx

mkServiceConfig :: (MonadThrow m, Log m) => Data.Aeson.Value -> Domain.ServiceName -> m Domain.ServiceConfig
mkServiceConfig configJSON serviceName = either (\err -> throwError $ InternalError ("Unable to decode MerchantServiceConfigT.configJSON for serviceName: " <> show serviceName <> " Error:" <> err)) return $ case serviceName of
  Domain.MapsService Maps.Google -> Domain.MapsServiceConfig . Maps.GoogleConfig <$> eitherValue configJSON
  Domain.MapsService Maps.OSRM -> Domain.MapsServiceConfig . Maps.OSRMConfig <$> eitherValue configJSON
  Domain.MapsService Maps.Disha -> Domain.MapsServiceConfig . Maps.DishaConfig <$> eitherValue configJSON
  Domain.MapsService Maps.MMI -> Domain.MapsServiceConfig . Maps.MMIConfig <$> eitherValue configJSON
  Domain.MapsService Maps.NextBillion -> Domain.MapsServiceConfig . Maps.NextBillionConfig <$> eitherValue configJSON
  Domain.MapsService Maps.SelfTuned -> Left "No Config Found For SelfTuned."
  Domain.SmsService Sms.ExotelSms -> Domain.SmsServiceConfig . Sms.ExotelSmsConfig <$> eitherValue configJSON
  Domain.SmsService Sms.MyValueFirst -> Domain.SmsServiceConfig . Sms.MyValueFirstConfig <$> eitherValue configJSON
  Domain.SmsService Sms.GupShup -> Domain.SmsServiceConfig . Sms.GupShupConfig <$> eitherValue configJSON
  Domain.SmsService Sms.TwillioSms -> Domain.SmsServiceConfig . Sms.TwillioSmsConfig <$> eitherValue configJSON
  Domain.SmsService Sms.DigoEngage -> Domain.SmsServiceConfig . Sms.DigoEngageSmsConfig <$> eitherValue configJSON
  Domain.SmsService Sms.VonageSms -> Domain.SmsServiceConfig . Sms.VonageSmsConfig <$> eitherValue configJSON
  Domain.SmsService Sms.KarixSms -> Domain.SmsServiceConfig . Sms.KarixSmsConfig <$> eitherValue configJSON
  Domain.SmsService Sms.PinbixSms -> Domain.SmsServiceConfig . Sms.PinbixSmsConfig <$> eitherValue configJSON
  Domain.SmsService Sms.KaleyraSms -> Domain.SmsServiceConfig . Sms.KaleyraSmsConfig <$> eitherValue configJSON
  Domain.SmsService Sms.CerfSms -> Domain.SmsServiceConfig . Sms.CerfSmsConfig <$> eitherValue configJSON
  Domain.WhatsappService Whatsapp.GupShup -> Domain.WhatsappServiceConfig . Whatsapp.GupShupConfig <$> eitherValue configJSON
  Domain.WhatsappService Whatsapp.TataCommunications -> Domain.WhatsappServiceConfig . Whatsapp.TataCommunicationsConfig <$> eitherValue configJSON
  Domain.WhatsappService Whatsapp.Karix -> Domain.WhatsappServiceConfig . Whatsapp.KarixConfig <$> eitherValue configJSON
  Domain.WhatsappService Whatsapp.Twilio -> Domain.WhatsappServiceConfig . Whatsapp.TwilioConfig <$> eitherValue configJSON
  Domain.WhatsappService Whatsapp.Cerf -> Domain.WhatsappServiceConfig . Whatsapp.CerfConfig <$> eitherValue configJSON
  Domain.VerificationService Verification.Idfy -> Domain.VerificationServiceConfig . Verification.IdfyConfig <$> eitherValue configJSON
  Domain.VerificationService Verification.InternalScripts -> Domain.VerificationServiceConfig . Verification.FaceVerificationConfig <$> eitherValue configJSON
  Domain.VerificationService Verification.GovtData -> Right $ Domain.VerificationServiceConfig Verification.GovtDataConfig
  Domain.VerificationService Verification.HyperVerge -> Domain.VerificationServiceConfig . Verification.HyperVergeVerificationConfig <$> eitherValue configJSON
  Domain.VerificationService Verification.HyperVergeRCDL -> Domain.VerificationServiceConfig . Verification.HyperVergeVerificationConfigRCDL <$> eitherValue configJSON
  Domain.VerificationService Verification.DigiLocker -> Domain.VerificationServiceConfig . Verification.DigiLockerConfig <$> eitherValue configJSON
  Domain.VerificationService Verification.Tten -> Domain.VerificationServiceConfig . Verification.TtenVerificationConfig <$> eitherValue configJSON
  Domain.VerificationService Verification.Morth -> Domain.VerificationServiceConfig . Verification.MorthConfig <$> eitherValue configJSON
  Domain.VerificationService Verification.MorthV2 -> Domain.VerificationServiceConfig . Verification.MorthV2Config <$> eitherValue configJSON
  Domain.VerificationService Verification.Ekatra -> Domain.VerificationServiceConfig . Verification.EkatraConfig <$> eitherValue configJSON
  Domain.VerificationService Verification.InternalOCR -> Domain.VerificationServiceConfig . Verification.InternalOCRConfig <$> eitherValue configJSON
  Domain.VerificationService Verification.InternalImageDetection -> Domain.VerificationServiceConfig . Verification.InternalImageDetectionConfig <$> eitherValue configJSON
  Domain.DriverBackgroundVerificationService Verification.SafetyPortal -> Domain.DriverBackgroundVerificationServiceConfig . Verification.SafetyPortalConfig <$> eitherValue configJSON
  Domain.CallService Call.Exotel -> Domain.CallServiceConfig . Call.ExotelConfig <$> eitherValue configJSON
  Domain.CallService Call.TwillioCall -> Domain.CallServiceConfig . Call.TwillioCallConfig <$> eitherValue configJSON
  Domain.CallService Call.TataClickToCall -> Domain.CallServiceConfig . Call.TataClickToCallConfig <$> eitherValue configJSON
  Domain.CallService Call.Ozonetel -> Domain.CallServiceConfig . Call.OzonetelConfig <$> eitherValue configJSON
  Domain.CallService Call.Knowlarity -> Left "No Config Found For Knowlarity."
  Domain.AadhaarVerificationService AadhaarVerification.Gridline -> Domain.AadhaarVerificationServiceConfig . AadhaarVerification.GridlineConfig <$> eitherValue configJSON
  Domain.PaymentService paymentServiceName -> Domain.PaymentServiceConfig <$> mkPaymentServiceConfig configJSON paymentServiceName
  Domain.PayoutService payoutServiceName -> Domain.PayoutServiceConfig <$> mkPayoutServiceConfig configJSON payoutServiceName
  Domain.RentalPayoutService payoutServiceName -> Domain.RentalPayoutServiceConfig <$> mkPayoutServiceConfig configJSON payoutServiceName
  Domain.RentalPaymentService paymentServiceName -> Domain.RentalPaymentServiceConfig <$> mkPaymentServiceConfig configJSON paymentServiceName
  Domain.RidePayoutService payoutServiceName -> Domain.RidePayoutServiceConfig <$> mkPayoutServiceConfig configJSON payoutServiceName
  Domain.CautioPaymentService paymentServiceName -> Domain.CautioPaymentServiceConfig <$> mkPaymentServiceConfig configJSON paymentServiceName
  Domain.MembershipPaymentService paymentServiceName -> Domain.MembershipPaymentServiceConfig <$> mkPaymentServiceConfig configJSON paymentServiceName
  Domain.IssueTicketService Ticket.Kapture -> Domain.IssueTicketServiceConfig . Ticket.KaptureConfig <$> eitherValue configJSON
  Domain.IssueTicketService Ticket.Zendesk -> Domain.IssueTicketServiceConfig . Ticket.ZendeskConfig <$> eitherValue configJSON
  Domain.IssueTicketService Ticket.XyneSpaces -> Domain.IssueTicketServiceConfig . Ticket.XyneSpacesConfig <$> eitherValue configJSON
  Domain.IssueTicketService Ticket.RadarXyneSpaces -> Domain.IssueTicketServiceConfig . Ticket.RadarXyneSpacesConfig <$> eitherValue configJSON
  Domain.NotificationService Notification.FCM -> Domain.NotificationServiceConfig . Notification.FCMConfig <$> eitherValue configJSON
  Domain.NotificationService Notification.PayTM -> Domain.NotificationServiceConfig . Notification.PayTMConfig <$> eitherValue configJSON
  Domain.NotificationService Notification.GRPC -> Domain.NotificationServiceConfig . Notification.GRPCConfig <$> eitherValue configJSON
  Domain.TokenizationService Tokenize.HyperVerge -> Domain.TokenizationServiceConfig . Tokenize.HyperVergeTokenizationServiceConfig <$> eitherValue configJSON
  Domain.TokenizationService Tokenize.JourneyMonitoring -> Domain.TokenizationServiceConfig . Tokenize.JourneyMonitoringTokenizationServiceConfig <$> eitherValue configJSON
  Domain.TokenizationService Tokenize.Gullak -> Domain.TokenizationServiceConfig . Tokenize.GullakTokenizationServiceConfig <$> eitherValue configJSON
  Domain.TokenizationService Tokenize.Digilocker -> Domain.TokenizationServiceConfig . Tokenize.DigilockerTokenizationServiceConfig <$> eitherValue configJSON
  Domain.TokenizationService Tokenize.Tten -> Domain.TokenizationServiceConfig . Tokenize.TtenTokenizationServiceConfig <$> eitherValue configJSON
  Domain.BackgroundVerificationService BackgroundVerification.Checkr -> Domain.BackgroundVerificationServiceConfig . BackgroundVerification.CheckrConfig <$> eitherValue configJSON
  Domain.IncidentReportService IncidentReport.ERSS -> Domain.IncidentReportServiceConfig . IncidentReport.ERSSConfig <$> eitherValue configJSON
  Domain.LLMChatCompletionService ChatCompletion.Types.AzureOpenAI -> Domain.LLMChatCompletionServiceConfig . CIT.AzureOpenAI <$> eitherValue configJSON
  Domain.LLMChatCompletionService ChatCompletion.Types.Gemini -> Domain.LLMChatCompletionServiceConfig . CIT.Gemini <$> eitherValue configJSON
  Domain.DashCamService Dashcam.Cautio -> Domain.DashCamServiceConfig . DashcamInter.CautioConfig <$> eitherValue configJSON
  Domain.PlasmaService Plasma.LMS -> Domain.PlasmaServiceConfig . Plasma.LMSConfig <$> eitherValue configJSON
  Domain.InsuranceDeclarationService Domain.IffcoTokio -> Domain.InsuranceDeclarationServiceConfig <$> eitherValue configJSON
  Domain.PartnerSdkService Domain.Aarokya -> Domain.PartnerSdkServiceConfig . PartnerSdk.AarokyaPartnerSdkConfig <$> eitherValue configJSON
  Domain.LiwipStoreService Domain.LiwipStore -> Domain.LiwipStoreServiceConfig <$> eitherValue configJSON
  Domain.SAPService Domain.Journal -> Domain.SAPServiceConfig <$> eitherValue configJSON
  Domain.SettlementService svc ->
    case eitherValue configJSON of
      Right cfg
        | cfg.settlementService == svc -> Right $ Domain.SettlementServiceConfig cfg
        | otherwise ->
          Left $
            "settlementService in JSON ("
              <> show cfg.settlementService
              <> ") does not match merchant_service_config row ("
              <> show svc
              <> ")"
      Left err -> Left err
  Domain.SocialSecurityService SocialSecurity.EShram -> Domain.SocialSecurityServiceConfig <$> eitherValue configJSON
  Domain.GSTEInvoiceService GSTEInvoice.CharteredInfo -> Domain.GSTEInvoiceServiceConfig . GSTEInvoice.CharteredInfoEInvoiceConfig <$> eitherValue configJSON
  Domain.GSTEInvoiceService GSTEInvoice.DigiGST -> Domain.GSTEInvoiceServiceConfig . GSTEInvoice.DigiGSTEInvoiceConfig <$> eitherValue configJSON
  Domain.AirportReachargeService paymentServiceName -> Domain.AirportReachargeServiceConfig <$> mkPaymentServiceConfig configJSON paymentServiceName
  Domain.ChallanSearchService ChallanSearch.Signzy -> Domain.ChallanSearchServiceConfig . ChallanSearchInterface.SignzyChallanSearch <$> eitherValue configJSON
  Domain.FleetEngineService Domain.GoogleFleetEngine -> Domain.FleetEngineServiceConfig <$> eitherValue configJSON
  Domain.BmsService Domain.DtcBms -> Domain.BmsServiceConfig <$> eitherValue configJSON
  Domain.EventTrackingService EventTracking.Moengage -> Domain.EventTrackingServiceConfig . EventTrackingInterface.MoengageConfig <$> eitherValue configJSON
  Domain.EventTrackingService EventTracking.Clevertap -> Domain.EventTrackingServiceConfig . EventTrackingInterface.ClevertapConfig <$> eitherValue configJSON
  Domain.EventTrackingService EventTracking.FirebaseAnalytics -> Domain.EventTrackingServiceConfig . EventTrackingInterface.FirebaseAnalyticsConfig <$> eitherValue configJSON
  Domain.EventTrackingService EventTracking.Breeze -> Domain.EventTrackingServiceConfig . EventTrackingInterface.BreezeConfig <$> eitherValue configJSON
  Domain.EventTrackingService EventTracking.AppMonitor -> Domain.EventTrackingServiceConfig . EventTrackingInterface.AppMonitorConfig <$> eitherValue configJSON
  Domain.GridService Domain.Grid -> Domain.GridServiceConfig <$> eitherValue configJSON
  Domain.JuspayPayoutEncryptionService -> Domain.JuspayPayoutEncryptionServiceConfig <$> eitherValue configJSON
  Domain.AppAttestationService AppAttestation.PlayIntegrity -> Domain.AppAttestationServiceConfig <$> eitherValue configJSON
  Domain.CaptchaService AppAttestation.SiteVerify -> Domain.CaptchaServiceConfig <$> eitherValue configJSON

eitherValue :: FromJSON a => A.Value -> Either Text a
eitherValue value = case A.fromJSON value of
  A.Success a -> Right a
  A.Error err -> Left $ T.pack err

mkPaymentServiceConfig :: A.Value -> Payment.PaymentService -> Either Text Payment.PaymentServiceConfig
mkPaymentServiceConfig configJSON = \case
  Payment.Juspay -> Payment.JuspayConfig <$> eitherValue configJSON
  Payment.AAJuspay -> Payment.JuspayConfig <$> eitherValue configJSON
  Payment.Stripe -> Payment.StripeConfig <$> eitherValue configJSON
  Payment.StripeTest -> Payment.StripeConfig <$> eitherValue configJSON
  Payment.PaytmEDC -> Payment.PaytmEDCConfig <$> eitherValue configJSON

mkPayoutServiceConfig :: A.Value -> Payout.PayoutService -> Either Text Payout.PayoutServiceConfig
mkPayoutServiceConfig configJSON = \case
  Payout.Juspay -> Payout.JuspayConfig <$> eitherValue configJSON
  Payout.AAJuspay -> Payout.JuspayConfig <$> eitherValue configJSON
  Payout.Stripe -> Payout.StripeConfig <$> eitherValue configJSON
  Payout.StripeTest -> Payout.StripeConfig <$> eitherValue configJSON
  Payout.HdfcCbx -> Payout.HdfcCbxConfig <$> eitherValue configJSON
