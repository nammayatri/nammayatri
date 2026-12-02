{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}
{-# OPTIONS_GHC -Wno-deprecations #-}

module Storage.CachedQueries.Merchant.MerchantServiceConfig
  ( create,
    findByMerchantOpCityIdAndService,
    clearCache,
    cacheMerchantServiceConfig,
    upsertMerchantServiceConfig,
  )
where

import qualified AppAttestation.Domain.Types.Common as AppAttestation
import Data.Coerce (coerce)
import Domain.Types.Common
import Domain.Types.Merchant (Merchant)
import qualified Domain.Types.MerchantOperatingCity as DMOC
import Domain.Types.MerchantServiceConfig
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
import qualified Kernel.External.Payout.Stripe.Config as StripePayout
import qualified Kernel.External.SMS.Interface as Sms
import qualified Kernel.External.SOS.Interface.Types as SOSInterface
import qualified Kernel.External.SOS.Types as SOS
import qualified Kernel.External.Settlement.Types as Fields
import Kernel.External.Ticket.Interface.Types as Ticket
import qualified Kernel.External.Tokenize as Tokenize
import qualified Kernel.External.Whatsapp.Interface as Whatsapp
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Hedis
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified Storage.Queries.MerchantServiceConfig as Queries
import qualified Utils.Common.JWT.Config as GW

create :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => MerchantServiceConfig -> m ()
create val = do
  Queries.create val
  clearCache val.merchantId val.merchantOperatingCityId (getServiceName val)

findByMerchantOpCityIdAndService :: (CacheFlow m r, EsqDBFlow m r) => Id Merchant -> Id DMOC.MerchantOperatingCity -> ServiceName -> m (Maybe MerchantServiceConfig)
findByMerchantOpCityIdAndService id mocId serviceName =
  logDebug ("findByMerchantOpCityIdAndService: " <> show id <> " " <> show mocId <> " " <> show serviceName)
    >> Hedis.safeGet (makeMerchantIdAndServiceKey id mocId serviceName)
    >>= \case
      Just a -> return . Just $ coerce @(MerchantServiceConfigD 'Unsafe) @MerchantServiceConfig a
      Nothing -> flip whenJust cacheMerchantServiceConfig /=<< Queries.findByMerchantOpCityIdAndService id mocId serviceName

cacheMerchantServiceConfig :: CacheFlow m r => MerchantServiceConfig -> m ()
cacheMerchantServiceConfig merchantServiceConfig = do
  expTime <- fromIntegral <$> asks (.cacheConfig.configsExpTime)
  let idKey = makeMerchantIdAndServiceKey merchantServiceConfig.merchantId merchantServiceConfig.merchantOperatingCityId (getServiceName merchantServiceConfig)
  logDebug ("cacheMerchantServiceConfig: setting idKey=" <> idKey <> " expTime=" <> show expTime)
  Hedis.setExp idKey (coerce @MerchantServiceConfig @(MerchantServiceConfigD 'Unsafe) merchantServiceConfig) expTime

makeMerchantIdAndServiceKey :: Id Merchant -> Id DMOC.MerchantOperatingCity -> ServiceName -> Text
makeMerchantIdAndServiceKey id mocId serviceName = "CachedQueries:MerchantServiceConfig:MerchantId-" <> id.getId <> ":MechantOperatingCityId:-" <> mocId.getId <> ":ServiceName-" <> show serviceName

-- Call it after any update
clearCache :: Hedis.HedisFlow m r => Id Merchant -> Id DMOC.MerchantOperatingCity -> ServiceName -> m ()
clearCache merchantId mocId serviceName = do
  Hedis.runInMultiCloudRedisWrite $ Hedis.del (makeMerchantIdAndServiceKey merchantId mocId serviceName)

stripePaymentService :: (Payment.PaymentService -> ServiceName) -> Stripe.StripeCfg -> ServiceName
stripePaymentService wrap cfg =
  wrap $ case cfg.serviceMode of
    Just Stripe.Test -> Payment.StripeTest
    _ -> Payment.Stripe

stripePayoutService :: (Payout.PayoutService -> ServiceName) -> StripePayout.StripeConfig -> ServiceName
stripePayoutService wrap cfg =
  wrap $ case cfg.serviceMode of
    Just Stripe.Test -> Payout.StripeTest
    _ -> Payout.Stripe

getServiceName :: MerchantServiceConfig -> ServiceName
getServiceName msc = case msc.serviceConfig of
  MapsServiceConfig mapsCfg -> case mapsCfg of
    Maps.GoogleConfig _ -> MapsService Maps.Google
    Maps.OSRMConfig _ -> MapsService Maps.OSRM
    Maps.DishaConfig _ -> MapsService Maps.Disha
    Maps.MMIConfig _ -> MapsService Maps.MMI
    Maps.NextBillionConfig _ -> MapsService Maps.NextBillion
  SmsServiceConfig smsCfg -> case smsCfg of
    Sms.ExotelSmsConfig _ -> SmsService Sms.ExotelSms
    Sms.MyValueFirstConfig _ -> SmsService Sms.MyValueFirst
    Sms.GupShupConfig _ -> SmsService Sms.GupShup
    Sms.TwillioSmsConfig _ -> SmsService Sms.TwillioSms
    Sms.DigoEngageSmsConfig _ -> SmsService Sms.DigoEngage
    Sms.VonageSmsConfig _ -> SmsService Sms.VonageSms
    Sms.KarixSmsConfig _ -> SmsService Sms.KarixSms
    Sms.PinbixSmsConfig _ -> SmsService Sms.PinbixSms
    Sms.KaleyraSmsConfig _ -> SmsService Sms.KaleyraSms
    Sms.CerfSmsConfig _ -> SmsService Sms.CerfSms
  WhatsappServiceConfig whatsappCfg -> case whatsappCfg of
    Whatsapp.GupShupConfig _ -> WhatsappService Whatsapp.GupShup
    Whatsapp.TataCommunicationsConfig _ -> WhatsappService Whatsapp.TataCommunications
    Whatsapp.KarixConfig _ -> WhatsappService Whatsapp.Karix
    Whatsapp.TwilioConfig _ -> WhatsappService Whatsapp.Twilio
    Whatsapp.CerfConfig _ -> WhatsappService Whatsapp.Cerf
  AadhaarVerificationServiceConfig aadhaarVerifictaionCfg -> case aadhaarVerifictaionCfg of
    AadhaarVerification.GridlineConfig _ -> AadhaarVerificationService AadhaarVerification.Gridline
  CallServiceConfig callCfg -> case callCfg of
    Call.ExotelConfig _ -> CallService Call.Exotel
    Call.TwillioCallConfig _ -> CallService Call.TwillioCall
    Call.TataClickToCallConfig _ -> CallService Call.TataClickToCall
    Call.OzonetelConfig _ -> CallService Call.Ozonetel
  NotificationServiceConfig notificationCfg -> case notificationCfg of
    Notification.FCMConfig _ -> NotificationService Notification.FCM
    Notification.PayTMConfig _ -> NotificationService Notification.PayTM
    Notification.GRPCConfig _ -> NotificationService Notification.GRPC
  PaymentServiceConfig paymentCfg -> case paymentCfg of
    Payment.JuspayConfig _ -> PaymentService Payment.Juspay
    Payment.StripeConfig stripeCfg -> stripePaymentService PaymentService stripeCfg
    Payment.PaytmEDCConfig _ -> PaymentService Payment.PaytmEDC
  MetroPaymentServiceConfig paymentCfg -> case paymentCfg of
    Payment.JuspayConfig _ -> MetroPaymentService Payment.Juspay
    Payment.StripeConfig stripeCfg -> stripePaymentService MetroPaymentService stripeCfg
    Payment.PaytmEDCConfig _ -> MetroPaymentService Payment.PaytmEDC
  BusPaymentServiceConfig paymentCfg -> case paymentCfg of
    Payment.JuspayConfig _ -> BusPaymentService Payment.Juspay
    Payment.StripeConfig stripeCfg -> stripePaymentService BusPaymentService stripeCfg
    Payment.PaytmEDCConfig _ -> BusPaymentService Payment.PaytmEDC
  BbpsPaymentServiceConfig paymentCfg -> case paymentCfg of
    Payment.JuspayConfig _ -> BbpsPaymentService Payment.Juspay
    Payment.StripeConfig stripeCfg -> stripePaymentService BbpsPaymentService stripeCfg
    Payment.PaytmEDCConfig _ -> BbpsPaymentService Payment.PaytmEDC
  MultiModalPaymentServiceConfig paymentCfg -> case paymentCfg of
    Payment.JuspayConfig _ -> MultiModalPaymentService Payment.Juspay
    Payment.StripeConfig stripeCfg -> stripePaymentService MultiModalPaymentService stripeCfg
    Payment.PaytmEDCConfig _ -> MultiModalPaymentService Payment.PaytmEDC
  PassPaymentServiceConfig paymentCfg -> case paymentCfg of
    Payment.JuspayConfig _ -> PassPaymentService Payment.Juspay
    Payment.StripeConfig stripeCfg -> stripePaymentService PassPaymentService stripeCfg
    Payment.PaytmEDCConfig _ -> PassPaymentService Payment.PaytmEDC
  ParkingPaymentServiceConfig paymentCfg -> case paymentCfg of
    Payment.JuspayConfig _ -> ParkingPaymentService Payment.Juspay
    Payment.StripeConfig stripeCfg -> stripePaymentService ParkingPaymentService stripeCfg
    Payment.PaytmEDCConfig _ -> ParkingPaymentService Payment.PaytmEDC
  MembershipPaymentServiceConfig paymentCfg -> case paymentCfg of
    Payment.JuspayConfig _ -> MembershipPaymentService Payment.Juspay
    Payment.StripeConfig stripeCfg -> stripePaymentService MembershipPaymentService stripeCfg
    Payment.PaytmEDCConfig _ -> MembershipPaymentService Payment.PaytmEDC
  DepositPaymentServiceConfig paymentCfg -> case paymentCfg of
    Payment.JuspayConfig _ -> DepositPaymentService Payment.Juspay
    Payment.StripeConfig stripeCfg -> stripePaymentService DepositPaymentService stripeCfg
    Payment.PaytmEDCConfig _ -> DepositPaymentService Payment.PaytmEDC
  IssueTicketServiceConfig ticketCfg -> case ticketCfg of
    Ticket.KaptureConfig _ -> IssueTicketService Ticket.Kapture
    Ticket.ZendeskConfig _ -> IssueTicketService Ticket.Zendesk
    Ticket.XyneSpacesConfig _ -> IssueTicketService Ticket.XyneSpaces
    Ticket.RadarXyneSpacesConfig _ -> IssueTicketService Ticket.RadarXyneSpaces
  IncidentReportServiceConfig incidentReportCfg -> case incidentReportCfg of
    IncidentReport.ERSSConfig _ -> IncidentReportService IncidentReport.ERSS
  TokenizationServiceConfig tokenizationCfg -> case tokenizationCfg of
    Tokenize.JourneyMonitoringTokenizationServiceConfig _ -> TokenizationService Tokenize.JourneyMonitoring
    Tokenize.HyperVergeTokenizationServiceConfig _ -> TokenizationService Tokenize.HyperVerge
    Tokenize.GullakTokenizationServiceConfig _ -> TokenizationService Tokenize.Gullak
    Tokenize.DigilockerTokenizationServiceConfig _ -> TokenizationService Tokenize.Digilocker
    Tokenize.TtenTokenizationServiceConfig _ -> TokenizationService Tokenize.Tten
  PayoutServiceConfig payoutCfg -> case payoutCfg of
    Payout.JuspayConfig _ -> PayoutService Payout.Juspay
    Payout.StripeConfig stripeCfg -> stripePayoutService PayoutService stripeCfg
    Payout.HdfcCbxConfig _ -> PayoutService Payout.HdfcCbx
  MultiModalServiceConfig multiModalCfg -> case multiModalCfg of
    MultiModal.GoogleTransitConfig _ -> MultiModalService MultiModal.GoogleTransit
    MultiModal.OTPTransitConfig _ -> MultiModalService MultiModal.OTPTransit
  WalletServiceConfig walletCfg -> case walletCfg of
    GW.GoogleWalletConfig _ -> WalletService GW.GoogleWallet
  JuspayWalletServiceConfig paymentCfg -> case paymentCfg of
    Payment.JuspayConfig _ -> JuspayWalletService Payment.Juspay
    Payment.StripeConfig _ -> JuspayWalletService Payment.Stripe
    Payment.PaytmEDCConfig _ -> JuspayWalletService Payment.PaytmEDC
  MultiModalStaticDataServiceConfig multiModalStaticDataCfg -> case multiModalStaticDataCfg of
    MultiModal.GoogleTransitConfig _ -> MultiModalStaticDataService MultiModal.GoogleTransit
    MultiModal.OTPTransitConfig _ -> MultiModalStaticDataService MultiModal.OTPTransit
  InsuranceServiceConfig insuranceCfg -> case insuranceCfg of
    Insurance.AckoInsuranceConfig _ -> InsuranceService Insurance.Acko
    Insurance.IffcoTokioInsuranceConfig _ -> InsuranceService Insurance.IffcoTokio
  SOSServiceConfig sosCfg -> case sosCfg of
    SOSInterface.ERSSConfig _ -> SOSService SOS.ERSS
    SOSInterface.GJ112Config _ -> SOSService SOS.GJ112
    SOSInterface.TrinityConfig _ -> SOSService SOS.Trinity
  SettlementServiceConfig cfg -> SettlementService cfg.settlementService
  EventTrackingServiceConfig eventTrackingCfg -> case eventTrackingCfg of
    EventTrackingInterface.MoengageConfig _ -> EventTrackingService EventTracking.Moengage
    EventTrackingInterface.ClevertapConfig _ -> EventTrackingService EventTracking.Clevertap
    EventTrackingInterface.FirebaseAnalyticsConfig _ -> EventTrackingService EventTracking.FirebaseAnalytics
    EventTrackingInterface.BreezeConfig _ -> EventTrackingService EventTracking.Breeze
  FleetEngineServiceConfig _ -> FleetEngineService GoogleFleetEngine
  PartnerSdkServiceConfig partnerSdkCfg -> case partnerSdkCfg of
    PartnerSdk.AarokyaPartnerSdkConfig _ -> PartnerSdkService Aarokya
  JuspayPayoutEncryptionServiceConfig _ -> JuspayPayoutEncryptionService
  AppAttestationServiceConfig _ -> AppAttestationService AppAttestation.PlayIntegrity
  CaptchaServiceConfig _ -> CaptchaService AppAttestation.SiteVerify

upsertMerchantServiceConfig :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => MerchantServiceConfig -> m ()
upsertMerchantServiceConfig cfg = do
  Queries.upsertMerchantServiceConfig cfg
  clearCache cfg.merchantId cfg.merchantOperatingCityId (getServiceName cfg)
