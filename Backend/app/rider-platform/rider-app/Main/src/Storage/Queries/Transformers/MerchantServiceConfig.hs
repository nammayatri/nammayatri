module Storage.Queries.Transformers.MerchantServiceConfig where

import qualified AppAttestation.Domain.Types.Common as AppAttestation
import qualified Data.Aeson as A
import qualified Domain.Types.MerchantServiceConfig as Domain
import qualified Kernel.External.AadhaarVerification.Interface as AadhaarVerification
import qualified Kernel.External.Call as Call
import qualified Kernel.External.EventTracking as EventTracking
import qualified Kernel.External.EventTracking.Interface.Types as EventTrackingInterface
import Kernel.External.IncidentReport.Interface.Types as IncidentReport
import qualified Kernel.External.Insurance.Interface.Types as Insurance
import qualified Kernel.External.Insurance.Types as Insurance
import qualified Kernel.External.Maps.Interface.Types as Maps
import qualified Kernel.External.Maps.Types as Maps
import Kernel.External.MultiModal.Interface.Types as MultiModal
import Kernel.External.MultiModal.Types as MultiModal
import qualified Kernel.External.Notification as Notification
import Kernel.External.Notification.Interface.Types as Notification
import qualified Kernel.External.PartnerSdk.Interface.Types as PartnerSdk
import qualified Kernel.External.Payment.Interface as Payment
import qualified Kernel.External.Payment.Interface.Juspay as Juspay
import qualified Kernel.External.Payment.Stripe.Config as Stripe
import qualified Kernel.External.Payout.Interface as Payout
import qualified Kernel.External.Payout.Stripe.Config as Fields
import qualified Kernel.External.SMS.Interface as Sms
import qualified Kernel.External.SOS.Interface.Types as SOSInterface
import qualified Kernel.External.SOS.Types as SOS
import qualified Kernel.External.Settlement.Types as Settlement
import Kernel.External.Ticket.Interface.Types as Ticket
import qualified Kernel.External.Tokenize as Tokenize
import qualified Kernel.External.Whatsapp.Interface as Whatsapp
import Kernel.Prelude
import Kernel.Types.Error
import Kernel.Utils.Common
import Kernel.Utils.JSON (valueToMaybe)
import qualified Utils.Common.JWT.Config as GW

getServiceConfigFromDomain :: (MonadFlow m) => Domain.ServiceName -> A.Value -> m Domain.ServiceConfig
getServiceConfigFromDomain serviceName configJSON = do
  maybe (throwError $ InternalError ("Unable to decode MerchantServiceConfigT.configJSON - " <> show serviceName)) return $ case serviceName of
    Domain.MapsService Maps.Google -> Domain.MapsServiceConfig . Maps.GoogleConfig <$> valueToMaybe configJSON
    Domain.MapsService Maps.OSRM -> Domain.MapsServiceConfig . Maps.OSRMConfig <$> valueToMaybe configJSON
    Domain.MapsService Maps.Disha -> Domain.MapsServiceConfig . Maps.DishaConfig <$> valueToMaybe configJSON
    Domain.MapsService Maps.MMI -> Domain.MapsServiceConfig . Maps.MMIConfig <$> valueToMaybe configJSON
    Domain.MapsService Maps.NextBillion -> Domain.MapsServiceConfig . Maps.NextBillionConfig <$> valueToMaybe configJSON
    Domain.MapsService Maps.SelfTuned -> Nothing
    Domain.SmsService Sms.ExotelSms -> Domain.SmsServiceConfig . Sms.ExotelSmsConfig <$> valueToMaybe configJSON
    Domain.SmsService Sms.MyValueFirst -> Domain.SmsServiceConfig . Sms.MyValueFirstConfig <$> valueToMaybe configJSON
    Domain.SmsService Sms.GupShup -> Domain.SmsServiceConfig . Sms.GupShupConfig <$> valueToMaybe configJSON
    Domain.SmsService Sms.TwillioSms -> Domain.SmsServiceConfig . Sms.TwillioSmsConfig <$> valueToMaybe configJSON
    Domain.SmsService Sms.DigoEngage -> Domain.SmsServiceConfig . Sms.DigoEngageSmsConfig <$> valueToMaybe configJSON
    Domain.SmsService Sms.VonageSms -> Domain.SmsServiceConfig . Sms.VonageSmsConfig <$> valueToMaybe configJSON
    Domain.SmsService Sms.KarixSms -> Domain.SmsServiceConfig . Sms.KarixSmsConfig <$> valueToMaybe configJSON
    Domain.SmsService Sms.PinbixSms -> Domain.SmsServiceConfig . Sms.PinbixSmsConfig <$> valueToMaybe configJSON
    Domain.SmsService Sms.KaleyraSms -> Domain.SmsServiceConfig . Sms.KaleyraSmsConfig <$> valueToMaybe configJSON
    Domain.SmsService Sms.CerfSms -> Domain.SmsServiceConfig . Sms.CerfSmsConfig <$> valueToMaybe configJSON
    Domain.WhatsappService Whatsapp.GupShup -> Domain.WhatsappServiceConfig . Whatsapp.GupShupConfig <$> valueToMaybe configJSON
    Domain.WhatsappService Whatsapp.TataCommunications -> Domain.WhatsappServiceConfig . Whatsapp.TataCommunicationsConfig <$> valueToMaybe configJSON
    Domain.WhatsappService Whatsapp.Karix -> Domain.WhatsappServiceConfig . Whatsapp.KarixConfig <$> valueToMaybe configJSON
    Domain.WhatsappService Whatsapp.Twilio -> Domain.WhatsappServiceConfig . Whatsapp.TwilioConfig <$> valueToMaybe configJSON
    Domain.WhatsappService Whatsapp.Cerf -> Domain.WhatsappServiceConfig . Whatsapp.CerfConfig <$> valueToMaybe configJSON
    Domain.CallService Call.Exotel -> Domain.CallServiceConfig . Call.ExotelConfig <$> valueToMaybe configJSON
    Domain.CallService Call.TwillioCall -> Domain.CallServiceConfig . Call.TwillioCallConfig <$> valueToMaybe configJSON
    Domain.CallService Call.TataClickToCall -> Domain.CallServiceConfig . Call.TataClickToCallConfig <$> valueToMaybe configJSON
    Domain.CallService Call.Ozonetel -> Domain.CallServiceConfig . Call.OzonetelConfig <$> valueToMaybe configJSON
    Domain.CallService Call.Knowlarity -> Nothing
    Domain.AadhaarVerificationService AadhaarVerification.Gridline -> Domain.AadhaarVerificationServiceConfig . AadhaarVerification.GridlineConfig <$> valueToMaybe configJSON
    Domain.NotificationService Notification.FCM -> Domain.NotificationServiceConfig . Notification.FCMConfig <$> valueToMaybe configJSON
    Domain.NotificationService Notification.PayTM -> Domain.NotificationServiceConfig . Notification.PayTMConfig <$> valueToMaybe configJSON
    Domain.NotificationService Notification.GRPC -> Domain.NotificationServiceConfig . Notification.GRPCConfig <$> valueToMaybe configJSON
    Domain.PaymentService paymentServiceName -> Domain.PaymentServiceConfig <$> mkPaymentServiceConfig configJSON paymentServiceName
    Domain.MetroPaymentService paymentServiceName -> Domain.MetroPaymentServiceConfig <$> mkPaymentServiceConfig configJSON paymentServiceName
    Domain.BusPaymentService paymentServiceName -> Domain.BusPaymentServiceConfig <$> mkPaymentServiceConfig configJSON paymentServiceName
    Domain.BbpsPaymentService paymentServiceName -> Domain.BbpsPaymentServiceConfig <$> mkPaymentServiceConfig configJSON paymentServiceName
    Domain.MultiModalPaymentService paymentServiceName -> Domain.MultiModalPaymentServiceConfig <$> mkPaymentServiceConfig configJSON paymentServiceName
    Domain.PassPaymentService paymentServiceName -> Domain.PassPaymentServiceConfig <$> mkPaymentServiceConfig configJSON paymentServiceName
    Domain.ParkingPaymentService paymentServiceName -> Domain.ParkingPaymentServiceConfig <$> mkPaymentServiceConfig configJSON paymentServiceName
    Domain.MembershipPaymentService paymentServiceName -> Domain.MembershipPaymentServiceConfig <$> mkPaymentServiceConfig configJSON paymentServiceName
    Domain.DepositPaymentService paymentServiceName -> Domain.DepositPaymentServiceConfig <$> mkPaymentServiceConfig configJSON paymentServiceName
    Domain.IssueTicketService Ticket.Kapture -> Domain.IssueTicketServiceConfig . Ticket.KaptureConfig <$> valueToMaybe configJSON
    Domain.IssueTicketService Ticket.Zendesk -> Domain.IssueTicketServiceConfig . Ticket.ZendeskConfig <$> valueToMaybe configJSON
    Domain.IssueTicketService Ticket.XyneSpaces -> Domain.IssueTicketServiceConfig . Ticket.XyneSpacesConfig <$> valueToMaybe configJSON
    Domain.IssueTicketService Ticket.RadarXyneSpaces -> Domain.IssueTicketServiceConfig . Ticket.RadarXyneSpacesConfig <$> valueToMaybe configJSON
    Domain.TokenizationService Tokenize.JourneyMonitoring -> Domain.TokenizationServiceConfig . Tokenize.JourneyMonitoringTokenizationServiceConfig <$> valueToMaybe configJSON
    Domain.TokenizationService Tokenize.HyperVerge -> Domain.TokenizationServiceConfig . Tokenize.HyperVergeTokenizationServiceConfig <$> valueToMaybe configJSON
    Domain.TokenizationService Tokenize.Gullak -> Domain.TokenizationServiceConfig . Tokenize.GullakTokenizationServiceConfig <$> valueToMaybe configJSON
    Domain.TokenizationService Tokenize.Digilocker -> Domain.TokenizationServiceConfig . Tokenize.DigilockerTokenizationServiceConfig <$> valueToMaybe configJSON
    Domain.TokenizationService Tokenize.Tten -> Domain.TokenizationServiceConfig . Tokenize.TtenTokenizationServiceConfig <$> valueToMaybe configJSON
    Domain.IncidentReportService IncidentReport.ERSS -> Domain.IncidentReportServiceConfig . IncidentReport.ERSSConfig <$> valueToMaybe configJSON
    Domain.PayoutService payoutServiceName -> Domain.PayoutServiceConfig <$> mkPayoutServiceConfig configJSON payoutServiceName
    Domain.MultiModalService MultiModal.GoogleTransit -> Domain.MultiModalServiceConfig . MultiModal.GoogleTransitConfig <$> valueToMaybe configJSON
    Domain.MultiModalService MultiModal.OTPTransit -> Domain.MultiModalServiceConfig . MultiModal.OTPTransitConfig <$> valueToMaybe configJSON
    Domain.WalletService GW.GoogleWallet -> Domain.WalletServiceConfig . GW.GoogleWalletConfig <$> valueToMaybe configJSON
    Domain.MultiModalStaticDataService MultiModal.GoogleTransit -> Domain.MultiModalStaticDataServiceConfig . MultiModal.GoogleTransitConfig <$> valueToMaybe configJSON
    Domain.MultiModalStaticDataService MultiModal.OTPTransit -> Domain.MultiModalStaticDataServiceConfig . MultiModal.OTPTransitConfig <$> valueToMaybe configJSON
    Domain.InsuranceService Insurance.Acko -> Domain.InsuranceServiceConfig . Insurance.AckoInsuranceConfig <$> valueToMaybe configJSON
    Domain.InsuranceService Insurance.IffcoTokio -> Domain.InsuranceServiceConfig . Insurance.IffcoTokioInsuranceConfig <$> valueToMaybe configJSON
    Domain.SOSService SOS.ERSS -> Domain.SOSServiceConfig . SOSInterface.ERSSConfig <$> valueToMaybe configJSON
    Domain.SOSService SOS.GJ112 -> Domain.SOSServiceConfig . SOSInterface.GJ112Config <$> valueToMaybe configJSON
    Domain.SOSService SOS.Trinity -> Domain.SOSServiceConfig . SOSInterface.TrinityConfig <$> valueToMaybe configJSON
    Domain.SettlementService svc -> case valueToMaybe @Settlement.SettlementServiceConfig configJSON of
      Just cfg | cfg.settlementService == svc -> Just $ Domain.SettlementServiceConfig cfg
      _ -> Nothing
    Domain.EventTrackingService EventTracking.Moengage -> Domain.EventTrackingServiceConfig . EventTrackingInterface.MoengageConfig <$> valueToMaybe configJSON
    Domain.EventTrackingService EventTracking.Clevertap -> Domain.EventTrackingServiceConfig . EventTrackingInterface.ClevertapConfig <$> valueToMaybe configJSON
    Domain.EventTrackingService EventTracking.FirebaseAnalytics -> Domain.EventTrackingServiceConfig . EventTrackingInterface.FirebaseAnalyticsConfig <$> valueToMaybe configJSON
    Domain.EventTrackingService EventTracking.Breeze -> Domain.EventTrackingServiceConfig . EventTrackingInterface.BreezeConfig <$> valueToMaybe configJSON
    Domain.EventTrackingService EventTracking.AppMonitor -> Domain.EventTrackingServiceConfig . EventTrackingInterface.AppMonitorConfig <$> valueToMaybe configJSON
    Domain.FleetEngineService Domain.GoogleFleetEngine -> Domain.FleetEngineServiceConfig <$> valueToMaybe configJSON
    Domain.PartnerSdkService Domain.Aarokya -> Domain.PartnerSdkServiceConfig . PartnerSdk.AarokyaPartnerSdkConfig <$> valueToMaybe configJSON
    Domain.JuspayPayoutEncryptionService -> Domain.JuspayPayoutEncryptionServiceConfig <$> valueToMaybe configJSON
    Domain.AppAttestationService AppAttestation.PlayIntegrity -> Domain.AppAttestationServiceConfig <$> valueToMaybe configJSON
    Domain.CaptchaService AppAttestation.SiteVerify -> Domain.CaptchaServiceConfig <$> valueToMaybe configJSON

mkPaymentServiceConfig :: A.Value -> Payment.PaymentService -> Maybe Payment.PaymentServiceConfig
mkPaymentServiceConfig configJSON = \case
  Payment.Juspay -> Payment.JuspayConfig <$> valueToMaybe configJSON
  Payment.AAJuspay -> Payment.JuspayConfig <$> valueToMaybe configJSON
  Payment.Stripe -> Payment.StripeConfig <$> valueToMaybe configJSON
  Payment.StripeTest -> Payment.StripeConfig <$> valueToMaybe configJSON
  Payment.PaytmEDC -> Payment.PaytmEDCConfig <$> valueToMaybe configJSON

mkPayoutServiceConfig :: A.Value -> Payout.PayoutService -> Maybe Payout.PayoutServiceConfig
mkPayoutServiceConfig configJSON = \case
  Payout.Juspay -> Payout.JuspayConfig <$> valueToMaybe configJSON
  Payout.AAJuspay -> Payout.JuspayConfig <$> valueToMaybe configJSON
  Payout.Stripe -> Payout.StripeConfig <$> valueToMaybe configJSON
  Payout.StripeTest -> Payout.StripeConfig <$> valueToMaybe configJSON
  Payout.HdfcCbx -> Payout.HdfcCbxConfig <$> valueToMaybe configJSON

getServiceNameConfigJson :: Domain.ServiceConfig -> (Domain.ServiceName, A.Value)
getServiceNameConfigJson = \case
  Domain.MapsServiceConfig mapsCfg -> case mapsCfg of
    Maps.GoogleConfig cfg -> (Domain.MapsService Maps.Google, toJSON cfg)
    Maps.OSRMConfig cfg -> (Domain.MapsService Maps.OSRM, toJSON cfg)
    Maps.DishaConfig cfg -> (Domain.MapsService Maps.Disha, toJSON cfg)
    Maps.MMIConfig cfg -> (Domain.MapsService Maps.MMI, toJSON cfg)
    Maps.NextBillionConfig cfg -> (Domain.MapsService Maps.NextBillion, toJSON cfg)
  Domain.SmsServiceConfig smsCfg -> case smsCfg of
    Sms.ExotelSmsConfig cfg -> (Domain.SmsService Sms.ExotelSms, toJSON cfg)
    Sms.MyValueFirstConfig cfg -> (Domain.SmsService Sms.MyValueFirst, toJSON cfg)
    Sms.GupShupConfig cfg -> (Domain.SmsService Sms.GupShup, toJSON cfg)
    Sms.TwillioSmsConfig cfg -> (Domain.SmsService Sms.TwillioSms, toJSON cfg)
    Sms.DigoEngageSmsConfig cfg -> (Domain.SmsService Sms.DigoEngage, toJSON cfg)
    Sms.VonageSmsConfig cfg -> (Domain.SmsService Sms.VonageSms, toJSON cfg)
    Sms.KarixSmsConfig cfg -> (Domain.SmsService Sms.KarixSms, toJSON cfg)
    Sms.PinbixSmsConfig cfg -> (Domain.SmsService Sms.PinbixSms, toJSON cfg)
    Sms.KaleyraSmsConfig cfg -> (Domain.SmsService Sms.KaleyraSms, toJSON cfg)
    Sms.CerfSmsConfig cfg -> (Domain.SmsService Sms.CerfSms, toJSON cfg)
  Domain.WhatsappServiceConfig whatsappCfg -> case whatsappCfg of
    Whatsapp.GupShupConfig cfg -> (Domain.WhatsappService Whatsapp.GupShup, toJSON cfg)
    Whatsapp.TataCommunicationsConfig cfg -> (Domain.WhatsappService Whatsapp.TataCommunications, toJSON cfg)
    Whatsapp.KarixConfig cfg -> (Domain.WhatsappService Whatsapp.Karix, toJSON cfg)
    Whatsapp.TwilioConfig cfg -> (Domain.WhatsappService Whatsapp.Twilio, toJSON cfg)
    Whatsapp.CerfConfig cfg -> (Domain.WhatsappService Whatsapp.Cerf, toJSON cfg)
  Domain.CallServiceConfig callCfg -> case callCfg of
    Call.ExotelConfig cfg -> (Domain.CallService Call.Exotel, toJSON cfg)
    Call.TwillioCallConfig cfg -> (Domain.CallService Call.TwillioCall, toJSON cfg)
    Call.TataClickToCallConfig cfg -> (Domain.CallService Call.TataClickToCall, toJSON cfg)
    Call.OzonetelConfig cfg -> (Domain.CallService Call.Ozonetel, toJSON cfg)
  Domain.NotificationServiceConfig notificationCfg -> case notificationCfg of
    Notification.FCMConfig cfg -> (Domain.NotificationService Notification.FCM, toJSON cfg)
    Notification.PayTMConfig cfg -> (Domain.NotificationService Notification.PayTM, toJSON cfg)
    Notification.GRPCConfig cfg -> (Domain.NotificationService Notification.GRPC, toJSON cfg)
  Domain.AadhaarVerificationServiceConfig aadhaarVerificationCfg -> case aadhaarVerificationCfg of
    AadhaarVerification.GridlineConfig cfg -> (Domain.AadhaarVerificationService AadhaarVerification.Gridline, toJSON cfg)
  Domain.PaymentServiceConfig paymentCfg -> first Domain.PaymentService $ getPaymentServiceConfigJson paymentCfg
  Domain.MetroPaymentServiceConfig paymentCfg -> first Domain.MetroPaymentService $ getPaymentServiceConfigJson paymentCfg
  Domain.BusPaymentServiceConfig paymentCfg -> first Domain.BusPaymentService $ getPaymentServiceConfigJson paymentCfg
  Domain.BbpsPaymentServiceConfig paymentCfg -> first Domain.BbpsPaymentService $ getPaymentServiceConfigJson paymentCfg
  Domain.MultiModalPaymentServiceConfig paymentCfg -> first Domain.MultiModalPaymentService $ getPaymentServiceConfigJson paymentCfg
  Domain.PassPaymentServiceConfig paymentCfg -> first Domain.PassPaymentService $ getPaymentServiceConfigJson paymentCfg
  Domain.ParkingPaymentServiceConfig paymentCfg -> case paymentCfg of
    Payment.JuspayConfig cfg -> (Domain.ParkingPaymentService Payment.Juspay, toJSON cfg) -- why Juspay.AA not used?
    Payment.StripeConfig cfg -> case cfg.serviceMode of
      Just Stripe.Live -> (Domain.ParkingPaymentService Payment.Stripe, toJSON cfg)
      Just Stripe.Test -> (Domain.ParkingPaymentService Payment.StripeTest, toJSON cfg)
      Nothing -> (Domain.ParkingPaymentService Payment.Stripe, toJSON cfg)
    Payment.PaytmEDCConfig cfg -> (Domain.ParkingPaymentService Payment.PaytmEDC, toJSON cfg)
  Domain.MembershipPaymentServiceConfig paymentCfg -> first Domain.MembershipPaymentService $ getPaymentServiceConfigJson paymentCfg
  Domain.DepositPaymentServiceConfig paymentCfg -> first Domain.DepositPaymentService $ getPaymentServiceConfigJson paymentCfg
  Domain.IssueTicketServiceConfig ticketCfg -> case ticketCfg of
    Ticket.KaptureConfig cfg -> (Domain.IssueTicketService Ticket.Kapture, toJSON cfg)
    Ticket.ZendeskConfig cfg -> (Domain.IssueTicketService Ticket.Zendesk, toJSON cfg)
    Ticket.XyneSpacesConfig cfg -> (Domain.IssueTicketService Ticket.XyneSpaces, toJSON cfg)
    Ticket.RadarXyneSpacesConfig cfg -> (Domain.IssueTicketService Ticket.RadarXyneSpaces, toJSON cfg)
  Domain.TokenizationServiceConfig tokenizationCfg -> case tokenizationCfg of
    Tokenize.HyperVergeTokenizationServiceConfig cfg -> (Domain.TokenizationService Tokenize.HyperVerge, toJSON cfg)
    Tokenize.GullakTokenizationServiceConfig cfg -> (Domain.TokenizationService Tokenize.Gullak, toJSON cfg)
    Tokenize.JourneyMonitoringTokenizationServiceConfig cfg -> (Domain.TokenizationService Tokenize.JourneyMonitoring, toJSON cfg)
    Tokenize.DigilockerTokenizationServiceConfig cfg -> (Domain.TokenizationService Tokenize.Digilocker, toJSON cfg)
    Tokenize.TtenTokenizationServiceConfig cfg -> (Domain.TokenizationService Tokenize.Tten, toJSON cfg)
  Domain.IncidentReportServiceConfig incidentReportCfg -> case incidentReportCfg of
    IncidentReport.ERSSConfig cfg -> (Domain.IncidentReportService IncidentReport.ERSS, toJSON cfg)
  Domain.PayoutServiceConfig payoutCfg -> first Domain.PayoutService $ getPayoutServiceConfigJson payoutCfg
  Domain.MultiModalServiceConfig multiModalCfg -> case multiModalCfg of
    MultiModal.GoogleTransitConfig cfg -> (Domain.MultiModalService MultiModal.GoogleTransit, toJSON cfg)
    MultiModal.OTPTransitConfig cfg -> (Domain.MultiModalService MultiModal.OTPTransit, toJSON cfg)
  Domain.WalletServiceConfig walletCfg -> case walletCfg of
    GW.GoogleWalletConfig cfg -> (Domain.WalletService GW.GoogleWallet, toJSON cfg)
  Domain.MultiModalStaticDataServiceConfig multiModalStaticDataCfg -> case multiModalStaticDataCfg of
    MultiModal.GoogleTransitConfig cfg -> (Domain.MultiModalStaticDataService MultiModal.GoogleTransit, toJSON cfg)
    MultiModal.OTPTransitConfig cfg -> (Domain.MultiModalStaticDataService MultiModal.OTPTransit, toJSON cfg)
  Domain.InsuranceServiceConfig insuranceCfg -> case insuranceCfg of
    Insurance.AckoInsuranceConfig cfg -> (Domain.InsuranceService Insurance.Acko, toJSON cfg)
    Insurance.IffcoTokioInsuranceConfig cfg -> (Domain.InsuranceService Insurance.IffcoTokio, toJSON cfg)
  Domain.SOSServiceConfig sosCfg -> case sosCfg of
    SOSInterface.ERSSConfig cfg -> (Domain.SOSService SOS.ERSS, toJSON cfg)
    SOSInterface.GJ112Config cfg -> (Domain.SOSService SOS.GJ112, toJSON cfg)
    SOSInterface.TrinityConfig cfg -> (Domain.SOSService SOS.Trinity, toJSON cfg)
  Domain.SettlementServiceConfig cfg -> (Domain.SettlementService cfg.settlementService, toJSON cfg)
  Domain.EventTrackingServiceConfig eventTrackingCfg -> case eventTrackingCfg of
    EventTrackingInterface.MoengageConfig cfg -> (Domain.EventTrackingService EventTracking.Moengage, toJSON cfg)
    EventTrackingInterface.ClevertapConfig cfg -> (Domain.EventTrackingService EventTracking.Clevertap, toJSON cfg)
    EventTrackingInterface.FirebaseAnalyticsConfig cfg -> (Domain.EventTrackingService EventTracking.FirebaseAnalytics, toJSON cfg)
    EventTrackingInterface.BreezeConfig cfg -> (Domain.EventTrackingService EventTracking.Breeze, toJSON cfg)
    EventTrackingInterface.AppMonitorConfig cfg -> (Domain.EventTrackingService EventTracking.AppMonitor, toJSON cfg)
  Domain.FleetEngineServiceConfig cfg -> (Domain.FleetEngineService Domain.GoogleFleetEngine, toJSON cfg)
  Domain.PartnerSdkServiceConfig partnerSdkCfg -> case partnerSdkCfg of
    PartnerSdk.AarokyaPartnerSdkConfig cfg -> (Domain.PartnerSdkService Domain.Aarokya, toJSON cfg)
  Domain.JuspayPayoutEncryptionServiceConfig cfg -> (Domain.JuspayPayoutEncryptionService, toJSON cfg)
  Domain.AppAttestationServiceConfig cfg -> (Domain.AppAttestationService AppAttestation.PlayIntegrity, toJSON cfg)
  Domain.CaptchaServiceConfig cfg -> (Domain.CaptchaService AppAttestation.SiteVerify, toJSON cfg)

getPaymentServiceConfigJson :: Payment.PaymentServiceConfig -> (Payment.PaymentService, A.Value)
getPaymentServiceConfigJson = \case
  Payment.JuspayConfig cfg -> case cfg.serviceMode of
    Just Juspay.AA -> (Payment.AAJuspay, toJSON cfg)
    _ -> (Payment.Juspay, toJSON cfg)
  Payment.StripeConfig cfg -> case cfg.serviceMode of
    Just Stripe.Live -> (Payment.Stripe, toJSON cfg)
    Just Stripe.Test -> (Payment.StripeTest, toJSON cfg)
    Nothing -> (Payment.Stripe, toJSON cfg)
  Payment.PaytmEDCConfig cfg -> (Payment.PaytmEDC, toJSON cfg)

getPayoutServiceConfigJson :: Payout.PayoutServiceConfig -> (Payout.PayoutService, A.Value)
getPayoutServiceConfigJson = \case
  Payout.JuspayConfig cfg -> (Payout.Juspay, toJSON cfg)
  Payout.StripeConfig cfg -> case cfg.serviceMode of
    Just Stripe.Live -> (Payout.Stripe, toJSON cfg)
    Just Stripe.Test -> (Payout.StripeTest, toJSON cfg)
    Nothing -> (Payout.Stripe, toJSON cfg)
  Payout.HdfcCbxConfig cfg -> (Payout.HdfcCbx, toJSON cfg)
