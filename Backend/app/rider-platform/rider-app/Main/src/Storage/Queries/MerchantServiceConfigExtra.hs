module Storage.Queries.MerchantServiceConfigExtra where

import qualified AppAttestation.Domain.Types.Common as AppAttestation
import qualified Data.Aeson as A
import Domain.Types.Merchant
import qualified Domain.Types.MerchantOperatingCity as DMOC
import Domain.Types.MerchantServiceConfig
import qualified Domain.Types.MerchantServiceConfig as Domain
import Kernel.Beam.Functions
import qualified Kernel.External.AadhaarVerification as AadhaarVerification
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
import qualified Kernel.External.Payment.Stripe.Config as Stripe
import qualified Kernel.External.Payout.Interface as Payout
import qualified Kernel.External.Payout.Stripe.Config as Fields
import qualified Kernel.External.SMS.Interface as Sms
import qualified Kernel.External.SOS.Interface.Types as SOSInterface
import qualified Kernel.External.SOS.Types as SOS
import qualified Kernel.External.Settlement.Types as Fields
import Kernel.External.Ticket.Interface.Types as Ticket
import qualified Kernel.External.Tokenize as Tokenize
import qualified Kernel.External.Whatsapp.Interface as Whatsapp
import Kernel.Prelude
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Utils.Common (CacheFlow, EsqDBFlow, MonadFlow, fromMaybeM, getCurrentTime)
import Kernel.Utils.Logging
import qualified Sequelize as Se
import qualified Storage.Beam.MerchantServiceConfig as BeamMSC
import qualified Storage.CachedQueries.Merchant as CQM
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import Storage.Queries.OrphanInstances.MerchantServiceConfig ()
import qualified Utils.Common.JWT.Config as GW

-- Extra code goes here --
findAllByMerchantId ::
  (MonadFlow m, CacheFlow m r, EsqDBFlow m r) =>
  Id Merchant ->
  m [MerchantServiceConfig]
findAllByMerchantId (Id merchantId) = findAllWithKV [Se.Is BeamMSC.merchantId $ Se.Eq merchantId]

findByMerchantOpCityIdAndService ::
  (MonadFlow m, CacheFlow m r, EsqDBFlow m r) =>
  Id Merchant ->
  Id DMOC.MerchantOperatingCity ->
  ServiceName ->
  m (Maybe MerchantServiceConfig)
findByMerchantOpCityIdAndService (Id merchantId) (Id merchantOperatingCity) serviceName = do
  resp <- findByMerchantOpCityIdAndService' (Id merchantId) (Id merchantOperatingCity) serviceName
  case resp of
    Just msc -> return $ Just msc
    Nothing -> do
      logError $ show (MerchantServiceConfigNotFound (merchantId <> "mocId" <> merchantOperatingCity) "ServiceName" (show serviceName))
      merchant <- CQM.findById (Id merchantId) >>= fromMaybeM (MerchantNotFound merchantId)
      merchantOperatingCity' <- CQMOC.findByMerchantShortIdAndCity merchant.shortId merchant.defaultCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchant-Id-" <> merchant.id.getId <> "-city-" <> show merchant.defaultCity)
      -- absent in the default city too: the function is Maybe-typed, so answer
      -- Nothing instead of throwing — an OPTIONAL service (FleetEngine etc.)
      -- missing everywhere must degrade, not 500 every read that peeks at it.
      -- Callers that REQUIRE the config already wrap with their own fromMaybeM.
      resp' <- findByMerchantOpCityIdAndService' (Id merchantId) (merchantOperatingCity'.id) serviceName
      when (isNothing resp') $
        logError $ show (MerchantServiceConfigNotFound (merchantId <> "mocId" <> merchantOperatingCity'.id.getId) "ServiceName" (show serviceName)) <> " (default-city fallback also missing; returning Nothing)"
      return resp'

findByMerchantOpCityIdAndService' ::
  (MonadFlow m, CacheFlow m r, EsqDBFlow m r) =>
  Id Merchant ->
  Id DMOC.MerchantOperatingCity ->
  ServiceName ->
  m (Maybe MerchantServiceConfig)
findByMerchantOpCityIdAndService' (Id merchantId) (Id merchantOperatingCity) serviceName = do
  findOneWithKV
    [ Se.And
        [ Se.Is BeamMSC.merchantId $ Se.Eq merchantId,
          Se.Is BeamMSC.merchantOperatingCityId $ Se.Eq merchantOperatingCity,
          Se.Is BeamMSC.serviceName $ Se.Eq serviceName
        ]
    ]

upsertMerchantServiceConfig :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => MerchantServiceConfig -> m ()
upsertMerchantServiceConfig merchantServiceConfig = do
  now <- getCurrentTime
  let (_serviceName, configJSON) = getServiceNameConfigJSON merchantServiceConfig.serviceConfig
  res <- findByMerchantOpCityIdAndService merchantServiceConfig.merchantId merchantServiceConfig.merchantOperatingCityId _serviceName
  if isJust res
    then
      updateWithKV
        [Se.Set BeamMSC.configJSON configJSON, Se.Set BeamMSC.updatedAt now]
        [ Se.And
            [ Se.Is BeamMSC.merchantId $ Se.Eq $ getId merchantServiceConfig.merchantId,
              Se.Is BeamMSC.merchantOperatingCityId $ Se.Eq $ getId merchantServiceConfig.merchantOperatingCityId,
              Se.Is BeamMSC.serviceName $ Se.Eq _serviceName
            ]
        ]
    else createWithKV merchantServiceConfig

-- | Saves the city's own row for the service. Unlike 'upsertMerchantServiceConfig',
-- it doesn't look in the merchant's default city first, so a city that uses the
-- default city's row gets a row of its own instead of the save doing nothing.
--
-- The rider keeps this table in kv_configs' disableForKV, so this writes to
-- Postgres. With KV on, a new row would also be kept in Redis under the table's
-- KV key, merchant + service, which has no city: one city's row would then
-- shadow the merchant's other cities until the drainer catches up.
upsertCityMerchantServiceConfig :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => MerchantServiceConfig -> m ()
upsertCityMerchantServiceConfig merchantServiceConfig = do
  now <- getCurrentTime
  let (serviceName, configJSON) = getServiceNameConfigJSON merchantServiceConfig.serviceConfig
      cityAndService =
        [ Se.And
            [ Se.Is BeamMSC.merchantOperatingCityId $ Se.Eq $ getId merchantServiceConfig.merchantOperatingCityId,
              Se.Is BeamMSC.serviceName $ Se.Eq serviceName
            ]
        ]
  existing <- runInMasterDb $ findOneWithKV cityAndService
  if isJust existing
    then updateWithKV [Se.Set BeamMSC.configJSON configJSON, Se.Set BeamMSC.updatedAt now] cityAndService
    else createWithKV merchantServiceConfig

-- | The city's own rows for these services, without the default city's. Read from
-- the master database, so a dashboard read right after a save sees it.
findAllByCityAndServices :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id DMOC.MerchantOperatingCity -> [ServiceName] -> m [MerchantServiceConfig]
findAllByCityAndServices merchantOperatingCityId serviceNames =
  runInMasterDb $
    findAllWithKV
      [ Se.And
          [ Se.Is BeamMSC.merchantOperatingCityId $ Se.Eq merchantOperatingCityId.getId,
            Se.Is BeamMSC.serviceName $ Se.In serviceNames
          ]
      ]

getServiceNameConfigJSON :: Domain.ServiceConfig -> (Domain.ServiceName, A.Value)
getServiceNameConfigJSON = \case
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
  Domain.PaymentServiceConfig paymentCfg -> case paymentCfg of
    Payment.JuspayConfig cfg -> (Domain.PaymentService Payment.Juspay, toJSON cfg)
    Payment.StripeConfig cfg -> (Domain.PaymentService Payment.Stripe, toJSON cfg)
    Payment.PaytmEDCConfig cfg -> (Domain.PaymentService Payment.PaytmEDC, toJSON cfg)
  Domain.MetroPaymentServiceConfig paymentCfg -> case paymentCfg of
    Payment.JuspayConfig cfg -> (Domain.MetroPaymentService Payment.Juspay, toJSON cfg)
    Payment.StripeConfig cfg -> (Domain.MetroPaymentService Payment.Stripe, toJSON cfg)
    Payment.PaytmEDCConfig cfg -> (Domain.MetroPaymentService Payment.PaytmEDC, toJSON cfg)
  Domain.BusPaymentServiceConfig paymentCfg -> case paymentCfg of
    Payment.JuspayConfig cfg -> (Domain.BusPaymentService Payment.Juspay, toJSON cfg)
    Payment.StripeConfig cfg -> (Domain.BusPaymentService Payment.Stripe, toJSON cfg)
    Payment.PaytmEDCConfig cfg -> (Domain.BusPaymentService Payment.PaytmEDC, toJSON cfg)
  Domain.BbpsPaymentServiceConfig paymentCfg -> case paymentCfg of
    Payment.JuspayConfig cfg -> (Domain.BbpsPaymentService Payment.Juspay, toJSON cfg)
    Payment.StripeConfig cfg -> (Domain.BbpsPaymentService Payment.Stripe, toJSON cfg)
    Payment.PaytmEDCConfig cfg -> (Domain.BbpsPaymentService Payment.PaytmEDC, toJSON cfg)
  Domain.MultiModalPaymentServiceConfig paymentCfg -> case paymentCfg of
    Payment.JuspayConfig cfg -> (Domain.MultiModalPaymentService Payment.Juspay, toJSON cfg)
    Payment.StripeConfig cfg -> (Domain.MultiModalPaymentService Payment.Stripe, toJSON cfg)
    Payment.PaytmEDCConfig cfg -> (Domain.MultiModalPaymentService Payment.PaytmEDC, toJSON cfg)
  Domain.PassPaymentServiceConfig paymentCfg -> case paymentCfg of
    Payment.JuspayConfig cfg -> (Domain.PassPaymentService Payment.Juspay, toJSON cfg)
    Payment.StripeConfig cfg -> (Domain.PassPaymentService Payment.Stripe, toJSON cfg)
    Payment.PaytmEDCConfig cfg -> (Domain.PassPaymentService Payment.PaytmEDC, toJSON cfg)
  Domain.ParkingPaymentServiceConfig paymentCfg -> case paymentCfg of
    Payment.JuspayConfig cfg -> (Domain.ParkingPaymentService Payment.Juspay, toJSON cfg)
    Payment.StripeConfig cfg -> (Domain.ParkingPaymentService Payment.Stripe, toJSON cfg)
    Payment.PaytmEDCConfig cfg -> (Domain.ParkingPaymentService Payment.PaytmEDC, toJSON cfg)
  Domain.MembershipPaymentServiceConfig paymentCfg -> case paymentCfg of
    Payment.JuspayConfig cfg -> (Domain.MembershipPaymentService Payment.Juspay, toJSON cfg)
    Payment.StripeConfig cfg -> (Domain.MembershipPaymentService Payment.Stripe, toJSON cfg)
    Payment.PaytmEDCConfig cfg -> (Domain.MembershipPaymentService Payment.PaytmEDC, toJSON cfg)
  Domain.DepositPaymentServiceConfig paymentCfg -> case paymentCfg of
    Payment.JuspayConfig cfg -> (Domain.DepositPaymentService Payment.Juspay, toJSON cfg)
    Payment.StripeConfig cfg -> (Domain.DepositPaymentService Payment.Stripe, toJSON cfg)
    Payment.PaytmEDCConfig cfg -> (Domain.DepositPaymentService Payment.PaytmEDC, toJSON cfg)
  Domain.IssueTicketServiceConfig ticketCfg -> case ticketCfg of
    Ticket.KaptureConfig cfg -> (Domain.IssueTicketService Ticket.Kapture, toJSON cfg)
    Ticket.ZendeskConfig cfg -> (Domain.IssueTicketService Ticket.Zendesk, toJSON cfg)
    Ticket.XyneSpacesConfig cfg -> (Domain.IssueTicketService Ticket.XyneSpaces, toJSON cfg)
    Ticket.RadarXyneSpacesConfig cfg -> (Domain.IssueTicketService Ticket.RadarXyneSpaces, toJSON cfg)
  Domain.IncidentReportServiceConfig incidentReportCfg -> case incidentReportCfg of
    IncidentReport.ERSSConfig cfg -> (Domain.IncidentReportService IncidentReport.ERSS, toJSON cfg)
  Domain.TokenizationServiceConfig tokenizationCfg -> case tokenizationCfg of
    Tokenize.JourneyMonitoringTokenizationServiceConfig cfg -> (Domain.TokenizationService Tokenize.JourneyMonitoring, toJSON cfg)
    Tokenize.GullakTokenizationServiceConfig cfg -> (Domain.TokenizationService Tokenize.Gullak, toJSON cfg)
    Tokenize.HyperVergeTokenizationServiceConfig cfg -> (Domain.TokenizationService Tokenize.HyperVerge, toJSON cfg)
    Tokenize.DigilockerTokenizationServiceConfig cfg -> (Domain.TokenizationService Tokenize.Digilocker, toJSON cfg)
    Tokenize.TtenTokenizationServiceConfig cfg -> (Domain.TokenizationService Tokenize.Tten, toJSON cfg)
  Domain.PayoutServiceConfig payoutCfg -> case payoutCfg of
    Payout.JuspayConfig cfg -> (Domain.PayoutService Payout.Juspay, toJSON cfg)
    Payout.StripeConfig cfg -> do
      let service = Domain.PayoutService $
            case cfg.serviceMode of
              Just Stripe.Live -> Payout.Stripe
              Just Stripe.Test -> Payout.StripeTest
              Nothing -> Payout.Stripe
      (service, toJSON cfg)
    Payout.HdfcCbxConfig cfg -> (Domain.PayoutService Payout.HdfcCbx, toJSON cfg)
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
