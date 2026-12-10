{-# LANGUAGE StandaloneKindSignatures #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Types.RiderPlatform.Management.Endpoints.Merchant where

import qualified BecknV2.OnDemand.FareBreakup.Tax
import qualified Dashboard.Common
import qualified Dashboard.Common.Merchant
import qualified Data.Aeson
import qualified Data.ByteString.Lazy
import Data.OpenApi (ToSchema)
import qualified Data.Singletons.TH
import qualified Domain.Types.PaymentChargeBearer
import EulerHS.Prelude hiding (id, state)
import qualified EulerHS.Prelude
import qualified EulerHS.Types
import qualified Kernel.External.Types
import qualified Kernel.Prelude
import qualified Kernel.ServantMultipart
import qualified Kernel.Types.APISuccess
import qualified Kernel.Types.Beckn.Context
import Kernel.Types.Common
import qualified Kernel.Types.Common
import qualified Kernel.Types.HideSecrets
import qualified Kernel.Types.Id
import qualified Lib.Queries.SpecialLocation
import qualified Lib.Types.SpecialLocation
import qualified Lib.Yudhishthira.Tools.DebugLog
import Servant
import Servant.Client
import qualified Toll.Domain.Types.Toll

data CallingMode
  = CLOUD_CALLING
  | DIRECT_CALLING_WITH_CONSENT
  | FORCED_DIRECT_CALLING
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data GeometryAPIEntity = GeometryAPIEntity
  { region :: Kernel.Prelude.Text,
    state :: Kernel.Types.Beckn.Context.IndianState,
    city :: Kernel.Types.Beckn.Context.City,
    geom :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    platform :: Platform
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

type GeometryResp = [GeometryAPIEntity]

data JobName
  = NyRegularMasterTrigger
  | PartnerInvoiceDataExportTrigger
  | DailyPassStatusUpdateTrigger
  | PassExpiryReminderMasterTrigger
  | CashRideCashbackPayoutTrigger
  | SendLegalPolicyNotificationTrigger
  | FinaliseShuttleSessionsTrigger
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data MerchantUpdateReq = MerchantUpdateReq
  { name :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    exoPhones :: Kernel.Prelude.Maybe (Kernel.Prelude.NonEmpty Dashboard.Common.Merchant.ExophoneReq),
    fcmConfig :: Kernel.Prelude.Maybe Dashboard.Common.Merchant.FCMConfigUpdateReq,
    gatewayUrl :: Kernel.Prelude.Maybe Kernel.Prelude.BaseUrl,
    registryUrl :: Kernel.Prelude.Maybe Kernel.Prelude.BaseUrl
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data PaymentMethodChargeAPIEntity = PaymentMethodChargeAPIEntity
  { id :: Kernel.Prelude.Text,
    paymentType :: Kernel.Prelude.Text,
    paymentInstrument :: Kernel.Prelude.Text,
    collectedBy :: Kernel.Prelude.Text,
    priority :: Kernel.Prelude.Int,
    paymentChargeType :: Kernel.Prelude.Maybe Domain.Types.PaymentChargeBearer.PaymentChargeType,
    paymentCharge :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    paymentChargeTax :: Kernel.Prelude.Maybe BecknV2.OnDemand.FareBreakup.Tax.TaxConfig,
    paymentChargeBearer :: Kernel.Prelude.Maybe Domain.Types.PaymentChargeBearer.PaymentChargeBearer
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data PaymentMethodChargeListRes = PaymentMethodChargeListRes {paymentMethods :: [PaymentMethodChargeAPIEntity]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data Platform
  = Rider
  | Driver
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

newtype ReviveSchedulerJobsReq = ReviveSchedulerJobsReq {jobIds :: [Kernel.Prelude.Text]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets ReviveSchedulerJobsReq where
  hideSecrets = Kernel.Prelude.identity

newtype ReviveSchedulerJobsRes = ReviveSchedulerJobsRes {list :: [Kernel.Prelude.Either Kernel.Prelude.Text Kernel.Prelude.Text]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets ReviveSchedulerJobsRes where
  hideSecrets = Kernel.Prelude.identity

data RiderCallingConfigRes = RiderCallingConfigRes {enableShareNumberWithDriver :: Kernel.Prelude.Bool, pushConsentToBpp :: Kernel.Prelude.Bool}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data RiderConfigEstimatesOrderRes = RiderConfigEstimatesOrderRes
  { userServiceTierOrderConfig :: [Dashboard.Common.VehicleServiceTierOrderConfig],
    defaultServiceTierOrderConfig :: [Dashboard.Common.ServiceTierType],
    noOfRideRequestsConfig :: Kernel.Prelude.Int
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data RiderMerchantMessageCatalogResp = RiderMerchantMessageCatalogResp {values :: [Kernel.Prelude.Text]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data SchedulerTriggerReq = SchedulerTriggerReq {scheduledAt :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime, jobName :: Kernel.Prelude.Maybe JobName, jobData :: Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets SchedulerTriggerReq where
  hideSecrets = Kernel.Prelude.identity

type SpecialLocationResp = [SpecialLocationWithPlatform]

data SpecialLocationWithPlatform = SpecialLocationWithPlatform {location :: Lib.Queries.SpecialLocation.SpecialLocationFull, platform :: Platform}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

type TollListResp = [Dashboard.Common.Merchant.TollAPIEntity]

data UpdatePaymentMethodChargeReq = UpdatePaymentMethodChargeReq
  { paymentChargeType :: Kernel.Prelude.Maybe Domain.Types.PaymentChargeBearer.PaymentChargeType,
    paymentCharge :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    paymentChargeTax :: Kernel.Prelude.Maybe BecknV2.OnDemand.FareBreakup.Tax.TaxConfig,
    paymentChargeBearer :: Kernel.Prelude.Maybe Domain.Types.PaymentChargeBearer.PaymentChargeBearer
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets UpdatePaymentMethodChargeReq where
  hideSecrets = Kernel.Prelude.identity

data UpdateRiderCallingConfigReq = UpdateRiderCallingConfigReq {mode :: CallingMode}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets UpdateRiderCallingConfigReq where
  hideSecrets = Kernel.Prelude.identity

data UpdateRiderConfigEstimatesOrderReq = UpdateRiderConfigEstimatesOrderReq
  { userServiceTierOrderConfig :: Kernel.Prelude.Maybe [Dashboard.Common.VehicleServiceTierOrderConfig],
    defaultServiceTierOrderConfig :: Kernel.Prelude.Maybe [Dashboard.Common.ServiceTierType],
    noOfRideRequestsConfig :: Kernel.Prelude.Maybe Kernel.Prelude.Int
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets UpdateRiderConfigEstimatesOrderReq where
  hideSecrets = Kernel.Prelude.identity

data UpsertRiderMerchantMessageReq = UpsertRiderMerchantMessageReq
  { messageKey :: Kernel.Prelude.Text,
    message :: Kernel.Prelude.Text,
    templateId :: Kernel.Prelude.Text,
    containsUrlButton :: Kernel.Prelude.Bool,
    jsonData :: Kernel.Prelude.Maybe Data.Aeson.Value,
    messageType :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    senderHeader :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    mediaUrl :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    language :: Kernel.Prelude.Maybe Kernel.External.Types.Language
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets UpsertRiderMerchantMessageReq where
  hideSecrets = Kernel.Prelude.identity

newtype UpsertTicketConfigReq = UpsertTicketConfigReq {file :: EulerHS.Prelude.FilePath}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets UpsertTicketConfigReq where
  hideSecrets = Kernel.Prelude.identity

data UpsertTicketConfigResp = UpsertTicketConfigResp {unprocessedTicketConfigs :: [Kernel.Prelude.Text], success :: Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

type API = "merchant" :> (PostMerchantUpdate :<|> (GetMerchantServiceUsageConfig :<|> (PostMerchantServiceConfigMapsUpdate :<|> (PostMerchantServiceUsageConfigMapsUpdate :<|> (PostMerchantServiceConfigSmsUpdate :<|> (PostMerchantServiceUsageConfigSmsUpdate :<|> (PostMerchantConfigOperatingCityCreateHelper :<|> (PostMerchantConfigSpecialLocationUpsert :<|> (GetMerchantConfigSpecialLocationList :<|> (GetMerchantConfigGeometryList :<|> (PutMerchantConfigGeometryUpdate :<|> (PostMerchantSpecialLocationUpsertHelper :<|> (DeleteMerchantSpecialLocationDelete :<|> (PostMerchantSpecialLocationGatesUpsertHelper :<|> (DeleteMerchantSpecialLocationGatesDelete :<|> (PostMerchantConfigTollUpsert :<|> (GetMerchantConfigTollList :<|> (PostMerchantTollUpsert :<|> (DeleteMerchantTollDelete :<|> (PostMerchantConfigFailover :<|> (PostMerchantTicketConfigUpsert :<|> (PostMerchantSchedulerTrigger :<|> (PostMerchantSchedulerRevive :<|> (PostMerchantConfigOperatingCityWhiteList :<|> (GetMerchantConfigOperatingCityWhiteListList :<|> (PostMerchantConfigAllowedDestinationStates :<|> (GetMerchantConfigAllowedDestinationStates :<|> (PostMerchantConfigMerchantCreateHelper :<|> (GetMerchantRiderConfigEstimatesOrder :<|> (PostMerchantRiderConfigEstimatesOrderUpdate :<|> (GetMerchantConfigPaymentMethodList :<|> (PostMerchantConfigPaymentMethodPaymentChargeUpdate :<|> (GetMerchantRiderConfigCalling :<|> (PostMerchantRiderConfigCallingUpdate :<|> (PostMerchantConfigDebugLogUpdate :<|> (GetMerchantMerchantMessageCatalog :<|> (PostMerchantMerchantMessageUpsert :<|> (DeleteMerchantMerchantMessage :<|> (PostMerchantCloudUpdate :<|> PostMerchantCloudCityUpdate)))))))))))))))))))))))))))))))))))))))

type PostMerchantUpdate = "update" :> (ReqBody '[JSON] MerchantUpdateReq :> Post '[JSON] Kernel.Types.APISuccess.APISuccess)

type GetMerchantServiceUsageConfig = "serviceUsageConfig" :> Get '[JSON] Dashboard.Common.Merchant.ServiceUsageConfigRes

type PostMerchantServiceConfigMapsUpdate =
  "serviceConfig"
    :> ( "maps"
           :> ( "update"
                  :> ( ReqBody '[JSON] Dashboard.Common.Merchant.MapsServiceConfigUpdateReq
                         :> Post
                              '[JSON]
                              Kernel.Types.APISuccess.APISuccess
                     )
              )
       )

type PostMerchantServiceUsageConfigMapsUpdate =
  "serviceUsageConfig"
    :> ( "maps"
           :> ( "update"
                  :> ( ReqBody '[JSON] Dashboard.Common.Merchant.MapsServiceUsageConfigUpdateReq
                         :> Post
                              '[JSON]
                              Kernel.Types.APISuccess.APISuccess
                     )
              )
       )

type PostMerchantServiceConfigSmsUpdate =
  "serviceConfig"
    :> ( "sms"
           :> ( "update"
                  :> ( ReqBody '[JSON] Dashboard.Common.Merchant.SmsServiceConfigUpdateReq
                         :> Post
                              '[JSON]
                              Kernel.Types.APISuccess.APISuccess
                     )
              )
       )

type PostMerchantServiceUsageConfigSmsUpdate =
  "serviceUsageConfig"
    :> ( "sms"
           :> ( "update"
                  :> ( ReqBody '[JSON] Dashboard.Common.Merchant.SmsServiceUsageConfigUpdateReq
                         :> Post
                              '[JSON]
                              Kernel.Types.APISuccess.APISuccess
                     )
              )
       )

type PostMerchantConfigOperatingCityCreate =
  "config"
    :> ( "operatingCity"
           :> ( "create"
                  :> ( Kernel.ServantMultipart.MultipartForm
                         Kernel.ServantMultipart.Tmp
                         Dashboard.Common.Merchant.CreateMerchantOperatingCityReq
                         :> Post '[JSON] Dashboard.Common.Merchant.CreateMerchantOperatingCityRes
                     )
              )
       )

type PostMerchantConfigOperatingCityCreateHelper =
  "config"
    :> ( "operatingCity"
           :> ( "create"
                  :> ( ReqBody '[JSON] Dashboard.Common.Merchant.CreateMerchantOperatingCityReqT
                         :> Post
                              '[JSON]
                              Dashboard.Common.Merchant.CreateMerchantOperatingCityRes
                     )
              )
       )

type PostMerchantConfigSpecialLocationUpsert =
  "config"
    :> ( "specialLocation"
           :> ( "upsert"
                  :> ( Kernel.ServantMultipart.MultipartForm
                         Kernel.ServantMultipart.Tmp
                         Dashboard.Common.Merchant.UpsertSpecialLocationCsvReq
                         :> Post '[JSON] Dashboard.Common.Merchant.APISuccessWithUnprocessedEntities
                     )
              )
       )

type GetMerchantConfigSpecialLocationList =
  "config"
    :> ( "specialLocation"
           :> ( "list"
                  :> ( QueryParam "limit" Kernel.Prelude.Int
                         :> ( QueryParam "offset" Kernel.Prelude.Int
                                :> ( QueryParam
                                       "locationType"
                                       Lib.Types.SpecialLocation.SpecialLocationType
                                       :> ( QueryParam
                                              "locationTypes"
                                              [Lib.Types.SpecialLocation.SpecialLocationType]
                                              :> Get
                                                   '[JSON]
                                                   SpecialLocationResp
                                          )
                                   )
                            )
                     )
              )
       )

type GetMerchantConfigGeometryList =
  "config"
    :> ( "geometry"
           :> ( "list"
                  :> ( QueryParam "limit" Kernel.Prelude.Int
                         :> ( QueryParam "offset" Kernel.Prelude.Int
                                :> ( QueryParam
                                       "allCities"
                                       Kernel.Prelude.Bool
                                       :> Get '[JSON] GeometryResp
                                   )
                            )
                     )
              )
       )

type PutMerchantConfigGeometryUpdate =
  "config"
    :> ( "geometry"
           :> ( "update"
                  :> ( Kernel.ServantMultipart.MultipartForm
                         Kernel.ServantMultipart.Tmp
                         Dashboard.Common.Merchant.UpdateGeometryReq
                         :> Put '[JSON] Kernel.Types.APISuccess.APISuccess
                     )
              )
       )

type PostMerchantSpecialLocationUpsert =
  "specialLocation"
    :> ( "upsert"
           :> ( QueryParam
                  "specialLocationId"
                  (Kernel.Types.Id.Id Lib.Types.SpecialLocation.SpecialLocation)
                  :> ( Kernel.ServantMultipart.MultipartForm
                         Kernel.ServantMultipart.Tmp
                         Dashboard.Common.Merchant.UpsertSpecialLocationReq
                         :> Post '[JSON] Kernel.Types.APISuccess.APISuccess
                     )
              )
       )

type PostMerchantSpecialLocationUpsertHelper =
  "specialLocation"
    :> ( "upsert"
           :> ( QueryParam "specialLocationId" (Kernel.Types.Id.Id Lib.Types.SpecialLocation.SpecialLocation)
                  :> ( ReqBody
                         '[JSON]
                         Dashboard.Common.Merchant.UpsertSpecialLocationReqT
                         :> Post '[JSON] Kernel.Types.APISuccess.APISuccess
                     )
              )
       )

type DeleteMerchantSpecialLocationDelete =
  "specialLocation"
    :> ( Capture "specialLocationId" (Kernel.Types.Id.Id Lib.Types.SpecialLocation.SpecialLocation)
           :> ( "delete"
                  :> Delete
                       '[JSON]
                       Kernel.Types.APISuccess.APISuccess
              )
       )

type PostMerchantSpecialLocationGatesUpsert =
  "specialLocation"
    :> ( Capture
           "specialLocationId"
           (Kernel.Types.Id.Id Lib.Types.SpecialLocation.SpecialLocation)
           :> ( "gates"
                  :> ( "upsert"
                         :> ( Kernel.ServantMultipart.MultipartForm
                                Kernel.ServantMultipart.Tmp
                                Dashboard.Common.Merchant.UpsertSpecialLocationGateReq
                                :> Post
                                     '[JSON]
                                     Kernel.Types.APISuccess.APISuccess
                            )
                     )
              )
       )

type PostMerchantSpecialLocationGatesUpsertHelper =
  "specialLocation"
    :> ( Capture
           "specialLocationId"
           (Kernel.Types.Id.Id Lib.Types.SpecialLocation.SpecialLocation)
           :> ( "gates"
                  :> ( "upsert"
                         :> ( ReqBody '[JSON] Dashboard.Common.Merchant.UpsertSpecialLocationGateReqT
                                :> Post
                                     '[JSON]
                                     Kernel.Types.APISuccess.APISuccess
                            )
                     )
              )
       )

type DeleteMerchantSpecialLocationGatesDelete =
  "specialLocation"
    :> ( Capture
           "specialLocationId"
           (Kernel.Types.Id.Id Lib.Types.SpecialLocation.SpecialLocation)
           :> ("gates" :> ("delete" :> (Capture "gateName" Kernel.Prelude.Text :> Delete '[JSON] Kernel.Types.APISuccess.APISuccess)))
       )

type PostMerchantConfigTollUpsert =
  "config"
    :> ( "toll"
           :> ( "upsert"
                  :> ( Kernel.ServantMultipart.MultipartForm Kernel.ServantMultipart.Tmp Dashboard.Common.Merchant.UpsertTollCsvReq
                         :> Post
                              '[JSON]
                              Dashboard.Common.Merchant.APISuccessWithUnprocessedEntities
                     )
              )
       )

type GetMerchantConfigTollList = "config" :> ("toll" :> ("list" :> (QueryParam "limit" Kernel.Prelude.Int :> (QueryParam "offset" Kernel.Prelude.Int :> Get '[JSON] TollListResp))))

type PostMerchantTollUpsert =
  "toll"
    :> ( "upsert"
           :> ( QueryParam "tollId" (Kernel.Types.Id.Id Toll.Domain.Types.Toll.Toll)
                  :> ( ReqBody
                         '[JSON]
                         Dashboard.Common.Merchant.UpsertTollReq
                         :> Post '[JSON] Kernel.Types.APISuccess.APISuccess
                     )
              )
       )

type DeleteMerchantTollDelete = "toll" :> (Capture "tollId" (Kernel.Types.Id.Id Toll.Domain.Types.Toll.Toll) :> ("delete" :> Delete '[JSON] Kernel.Types.APISuccess.APISuccess))

type PostMerchantConfigFailover =
  "config"
    :> ( Capture "configName" Dashboard.Common.Merchant.ConfigNames
           :> ( "failover"
                  :> ( ReqBody
                         '[JSON]
                         Dashboard.Common.Merchant.ConfigFailoverReq
                         :> Post '[JSON] Kernel.Types.APISuccess.APISuccess
                     )
              )
       )

type PostMerchantTicketConfigUpsert =
  "ticket"
    :> ( "config"
           :> ( "upsert"
                  :> ( Kernel.ServantMultipart.MultipartForm Kernel.ServantMultipart.Tmp UpsertTicketConfigReq
                         :> Post
                              '[JSON]
                              UpsertTicketConfigResp
                     )
              )
       )

type PostMerchantSchedulerTrigger = "scheduler" :> ("trigger" :> (ReqBody '[JSON] SchedulerTriggerReq :> Post '[JSON] Kernel.Types.APISuccess.APISuccess))

type PostMerchantSchedulerRevive = "scheduler" :> ("revive" :> (ReqBody '[JSON] ReviveSchedulerJobsReq :> Post '[JSON] ReviveSchedulerJobsRes))

type PostMerchantConfigOperatingCityWhiteList =
  "config"
    :> ( "operatingCity"
           :> ( "whiteList"
                  :> ( ReqBody '[JSON] Dashboard.Common.Merchant.WhiteListOperatingCityReq
                         :> Post
                              '[JSON]
                              Dashboard.Common.Merchant.WhiteListOperatingCityRes
                     )
              )
       )

type GetMerchantConfigOperatingCityWhiteListList =
  "config"
    :> ( "operatingCity"
           :> ( "whiteList"
                  :> ( "list"
                         :> ( QueryParam "limit" Kernel.Prelude.Int
                                :> ( QueryParam
                                       "offset"
                                       Kernel.Prelude.Int
                                       :> Get '[JSON] Dashboard.Common.Merchant.WhiteListOrgListRes
                                   )
                            )
                     )
              )
       )

type PostMerchantConfigAllowedDestinationStates =
  "config"
    :> ( "allowedDestinationStates"
           :> ( ReqBody '[JSON] Dashboard.Common.Merchant.UpsertAllowedDestinationStatesReq
                  :> Post
                       '[JSON]
                       Kernel.Types.APISuccess.APISuccess
              )
       )

type GetMerchantConfigAllowedDestinationStates =
  "config"
    :> ( "allowedDestinationStates"
           :> ( MandatoryQueryParam "stateName" Kernel.Prelude.Text
                  :> Get
                       '[JSON]
                       Dashboard.Common.Merchant.AllowedDestinationStatesResp
              )
       )

type PostMerchantConfigMerchantCreate =
  "config"
    :> ( "merchant"
           :> ( "create"
                  :> ( Kernel.ServantMultipart.MultipartForm
                         Kernel.ServantMultipart.Tmp
                         Dashboard.Common.Merchant.CreateMerchantOperatingCityReq
                         :> Post '[JSON] Dashboard.Common.Merchant.CreateMerchantOperatingCityRes
                     )
              )
       )

type PostMerchantConfigMerchantCreateHelper =
  "config"
    :> ( "merchant"
           :> ( "create"
                  :> ( ReqBody '[JSON] Dashboard.Common.Merchant.CreateMerchantOperatingCityReqT
                         :> Post
                              '[JSON]
                              Dashboard.Common.Merchant.CreateMerchantOperatingCityRes
                     )
              )
       )

type GetMerchantRiderConfigEstimatesOrder = "riderConfig" :> ("estimatesOrder" :> Get '[JSON] RiderConfigEstimatesOrderRes)

type PostMerchantRiderConfigEstimatesOrderUpdate =
  "riderConfig"
    :> ( "estimatesOrder"
           :> ( "update"
                  :> ( ReqBody '[JSON] UpdateRiderConfigEstimatesOrderReq
                         :> Post
                              '[JSON]
                              Kernel.Types.APISuccess.APISuccess
                     )
              )
       )

type GetMerchantConfigPaymentMethodList = "config" :> ("paymentMethod" :> ("list" :> Get '[JSON] PaymentMethodChargeListRes))

type PostMerchantConfigPaymentMethodPaymentChargeUpdate =
  "config"
    :> ( "paymentMethod"
           :> ( Capture "paymentMethodId" Kernel.Prelude.Text
                  :> ( "paymentCharge"
                         :> ( "update"
                                :> ( ReqBody
                                       '[JSON]
                                       UpdatePaymentMethodChargeReq
                                       :> Post '[JSON] Kernel.Types.APISuccess.APISuccess
                                   )
                            )
                     )
              )
       )

type GetMerchantRiderConfigCalling = "riderConfig" :> ("calling" :> Get '[JSON] RiderCallingConfigRes)

type PostMerchantRiderConfigCallingUpdate = "riderConfig" :> ("calling" :> ("update" :> (ReqBody '[JSON] UpdateRiderCallingConfigReq :> Post '[JSON] Kernel.Types.APISuccess.APISuccess)))

type PostMerchantConfigDebugLogUpdate =
  "config"
    :> ( "debugLog"
           :> ( "update"
                  :> ( ReqBody '[JSON] Lib.Yudhishthira.Tools.DebugLog.SetJsonLogicDebugReq
                         :> Post
                              '[JSON]
                              Kernel.Types.APISuccess.APISuccess
                     )
              )
       )

type GetMerchantMerchantMessageCatalog = "merchantMessage" :> ("catalog" :> Get '[JSON] RiderMerchantMessageCatalogResp)

type PostMerchantMerchantMessageUpsert = "merchantMessage" :> ("upsert" :> (ReqBody '[JSON] UpsertRiderMerchantMessageReq :> Post '[JSON] Kernel.Types.APISuccess.APISuccess))

type DeleteMerchantMerchantMessage = "merchantMessage" :> (Capture "messageKey" Kernel.Prelude.Text :> Delete '[JSON] Kernel.Types.APISuccess.APISuccess)

type PostMerchantCloudUpdate = "cloud" :> ("update" :> (ReqBody '[JSON] Dashboard.Common.Merchant.MerchantCloudUpdateReq :> Post '[JSON] Dashboard.Common.Merchant.MerchantCloudUpdateRes))

type PostMerchantCloudCityUpdate =
  "cloud"
    :> ( "city"
           :> ( "update"
                  :> ( ReqBody '[JSON] Dashboard.Common.Merchant.MerchantOperatingCityCloudUpdateReq
                         :> Post
                              '[JSON]
                              Dashboard.Common.Merchant.MerchantOperatingCityCloudUpdateRes
                     )
              )
       )

data MerchantAPIs = MerchantAPIs
  { postMerchantUpdate :: MerchantUpdateReq -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess,
    getMerchantServiceUsageConfig :: EulerHS.Types.EulerClient Dashboard.Common.Merchant.ServiceUsageConfigRes,
    postMerchantServiceConfigMapsUpdate :: Dashboard.Common.Merchant.MapsServiceConfigUpdateReq -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess,
    postMerchantServiceUsageConfigMapsUpdate :: Dashboard.Common.Merchant.MapsServiceUsageConfigUpdateReq -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess,
    postMerchantServiceConfigSmsUpdate :: Dashboard.Common.Merchant.SmsServiceConfigUpdateReq -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess,
    postMerchantServiceUsageConfigSmsUpdate :: Dashboard.Common.Merchant.SmsServiceUsageConfigUpdateReq -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess,
    postMerchantConfigOperatingCityCreate :: Dashboard.Common.Merchant.CreateMerchantOperatingCityReqT -> EulerHS.Types.EulerClient Dashboard.Common.Merchant.CreateMerchantOperatingCityRes,
    postMerchantConfigSpecialLocationUpsert ::
      ( Data.ByteString.Lazy.ByteString,
        Dashboard.Common.Merchant.UpsertSpecialLocationCsvReq
      ) ->
      EulerHS.Types.EulerClient Dashboard.Common.Merchant.APISuccessWithUnprocessedEntities,
    getMerchantConfigSpecialLocationList :: Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Lib.Types.SpecialLocation.SpecialLocationType -> (Kernel.Prelude.Maybe [Lib.Types.SpecialLocation.SpecialLocationType] -> EulerHS.Types.EulerClient SpecialLocationResp))),
    getMerchantConfigGeometryList :: Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Bool -> EulerHS.Types.EulerClient GeometryResp)),
    putMerchantConfigGeometryUpdate :: (Data.ByteString.Lazy.ByteString, Dashboard.Common.Merchant.UpdateGeometryReq) -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess,
    postMerchantSpecialLocationUpsert :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Lib.Types.SpecialLocation.SpecialLocation) -> (Dashboard.Common.Merchant.UpsertSpecialLocationReqT -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess),
    deleteMerchantSpecialLocationDelete :: Kernel.Types.Id.Id Lib.Types.SpecialLocation.SpecialLocation -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess,
    postMerchantSpecialLocationGatesUpsert :: Kernel.Types.Id.Id Lib.Types.SpecialLocation.SpecialLocation -> (Dashboard.Common.Merchant.UpsertSpecialLocationGateReqT -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess),
    deleteMerchantSpecialLocationGatesDelete :: Kernel.Types.Id.Id Lib.Types.SpecialLocation.SpecialLocation -> (Kernel.Prelude.Text -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess),
    postMerchantConfigTollUpsert ::
      ( Data.ByteString.Lazy.ByteString,
        Dashboard.Common.Merchant.UpsertTollCsvReq
      ) ->
      EulerHS.Types.EulerClient Dashboard.Common.Merchant.APISuccessWithUnprocessedEntities,
    getMerchantConfigTollList :: Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> EulerHS.Types.EulerClient TollListResp),
    postMerchantTollUpsert :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Toll.Domain.Types.Toll.Toll) -> (Dashboard.Common.Merchant.UpsertTollReq -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess),
    deleteMerchantTollDelete :: Kernel.Types.Id.Id Toll.Domain.Types.Toll.Toll -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess,
    postMerchantConfigFailover :: Dashboard.Common.Merchant.ConfigNames -> (Dashboard.Common.Merchant.ConfigFailoverReq -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess),
    postMerchantTicketConfigUpsert :: (Data.ByteString.Lazy.ByteString, UpsertTicketConfigReq) -> EulerHS.Types.EulerClient UpsertTicketConfigResp,
    postMerchantSchedulerTrigger :: SchedulerTriggerReq -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess,
    postMerchantSchedulerRevive :: ReviveSchedulerJobsReq -> EulerHS.Types.EulerClient ReviveSchedulerJobsRes,
    postMerchantConfigOperatingCityWhiteList :: Dashboard.Common.Merchant.WhiteListOperatingCityReq -> EulerHS.Types.EulerClient Dashboard.Common.Merchant.WhiteListOperatingCityRes,
    getMerchantConfigOperatingCityWhiteListList :: Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> EulerHS.Types.EulerClient Dashboard.Common.Merchant.WhiteListOrgListRes),
    postMerchantConfigAllowedDestinationStates :: Dashboard.Common.Merchant.UpsertAllowedDestinationStatesReq -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess,
    getMerchantConfigAllowedDestinationStates :: Kernel.Prelude.Text -> EulerHS.Types.EulerClient Dashboard.Common.Merchant.AllowedDestinationStatesResp,
    postMerchantConfigMerchantCreate :: Dashboard.Common.Merchant.CreateMerchantOperatingCityReqT -> EulerHS.Types.EulerClient Dashboard.Common.Merchant.CreateMerchantOperatingCityRes,
    getMerchantRiderConfigEstimatesOrder :: EulerHS.Types.EulerClient RiderConfigEstimatesOrderRes,
    postMerchantRiderConfigEstimatesOrderUpdate :: UpdateRiderConfigEstimatesOrderReq -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess,
    getMerchantConfigPaymentMethodList :: EulerHS.Types.EulerClient PaymentMethodChargeListRes,
    postMerchantConfigPaymentMethodPaymentChargeUpdate :: Kernel.Prelude.Text -> (UpdatePaymentMethodChargeReq -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess),
    getMerchantRiderConfigCalling :: EulerHS.Types.EulerClient RiderCallingConfigRes,
    postMerchantRiderConfigCallingUpdate :: UpdateRiderCallingConfigReq -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess,
    postMerchantConfigDebugLogUpdate :: Lib.Yudhishthira.Tools.DebugLog.SetJsonLogicDebugReq -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess,
    getMerchantMerchantMessageCatalog :: EulerHS.Types.EulerClient RiderMerchantMessageCatalogResp,
    postMerchantMerchantMessageUpsert :: UpsertRiderMerchantMessageReq -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess,
    deleteMerchantMerchantMessage :: Kernel.Prelude.Text -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess,
    postMerchantCloudUpdate :: Dashboard.Common.Merchant.MerchantCloudUpdateReq -> EulerHS.Types.EulerClient Dashboard.Common.Merchant.MerchantCloudUpdateRes,
    postMerchantCloudCityUpdate :: Dashboard.Common.Merchant.MerchantOperatingCityCloudUpdateReq -> EulerHS.Types.EulerClient Dashboard.Common.Merchant.MerchantOperatingCityCloudUpdateRes
  }

mkMerchantAPIs :: Client EulerHS.Types.EulerClient API -> MerchantAPIs
mkMerchantAPIs merchantClient = (MerchantAPIs {..})
  where
    postMerchantUpdate :<|> getMerchantServiceUsageConfig :<|> postMerchantServiceConfigMapsUpdate :<|> postMerchantServiceUsageConfigMapsUpdate :<|> postMerchantServiceConfigSmsUpdate :<|> postMerchantServiceUsageConfigSmsUpdate :<|> postMerchantConfigOperatingCityCreate :<|> postMerchantConfigSpecialLocationUpsert :<|> getMerchantConfigSpecialLocationList :<|> getMerchantConfigGeometryList :<|> putMerchantConfigGeometryUpdate :<|> postMerchantSpecialLocationUpsert :<|> deleteMerchantSpecialLocationDelete :<|> postMerchantSpecialLocationGatesUpsert :<|> deleteMerchantSpecialLocationGatesDelete :<|> postMerchantConfigTollUpsert :<|> getMerchantConfigTollList :<|> postMerchantTollUpsert :<|> deleteMerchantTollDelete :<|> postMerchantConfigFailover :<|> postMerchantTicketConfigUpsert :<|> postMerchantSchedulerTrigger :<|> postMerchantSchedulerRevive :<|> postMerchantConfigOperatingCityWhiteList :<|> getMerchantConfigOperatingCityWhiteListList :<|> postMerchantConfigAllowedDestinationStates :<|> getMerchantConfigAllowedDestinationStates :<|> postMerchantConfigMerchantCreate :<|> getMerchantRiderConfigEstimatesOrder :<|> postMerchantRiderConfigEstimatesOrderUpdate :<|> getMerchantConfigPaymentMethodList :<|> postMerchantConfigPaymentMethodPaymentChargeUpdate :<|> getMerchantRiderConfigCalling :<|> postMerchantRiderConfigCallingUpdate :<|> postMerchantConfigDebugLogUpdate :<|> getMerchantMerchantMessageCatalog :<|> postMerchantMerchantMessageUpsert :<|> deleteMerchantMerchantMessage :<|> postMerchantCloudUpdate :<|> postMerchantCloudCityUpdate = merchantClient

data MerchantUserActionType
  = POST_MERCHANT_UPDATE
  | GET_MERCHANT_SERVICE_USAGE_CONFIG
  | POST_MERCHANT_SERVICE_CONFIG_MAPS_UPDATE
  | POST_MERCHANT_SERVICE_USAGE_CONFIG_MAPS_UPDATE
  | POST_MERCHANT_SERVICE_CONFIG_SMS_UPDATE
  | POST_MERCHANT_SERVICE_USAGE_CONFIG_SMS_UPDATE
  | POST_MERCHANT_CONFIG_OPERATING_CITY_CREATE
  | POST_MERCHANT_CONFIG_SPECIAL_LOCATION_UPSERT
  | GET_MERCHANT_CONFIG_SPECIAL_LOCATION_LIST
  | GET_MERCHANT_CONFIG_GEOMETRY_LIST
  | PUT_MERCHANT_CONFIG_GEOMETRY_UPDATE
  | POST_MERCHANT_SPECIAL_LOCATION_UPSERT
  | DELETE_MERCHANT_SPECIAL_LOCATION_DELETE
  | POST_MERCHANT_SPECIAL_LOCATION_GATES_UPSERT
  | DELETE_MERCHANT_SPECIAL_LOCATION_GATES_DELETE
  | POST_MERCHANT_CONFIG_TOLL_UPSERT
  | GET_MERCHANT_CONFIG_TOLL_LIST
  | POST_MERCHANT_TOLL_UPSERT
  | DELETE_MERCHANT_TOLL_DELETE
  | POST_MERCHANT_CONFIG_FAILOVER
  | POST_MERCHANT_TICKET_CONFIG_UPSERT
  | POST_MERCHANT_SCHEDULER_TRIGGER
  | POST_MERCHANT_SCHEDULER_REVIVE
  | POST_MERCHANT_CONFIG_OPERATING_CITY_WHITE_LIST
  | GET_MERCHANT_CONFIG_OPERATING_CITY_WHITE_LIST_LIST
  | POST_MERCHANT_CONFIG_ALLOWED_DESTINATION_STATES
  | GET_MERCHANT_CONFIG_ALLOWED_DESTINATION_STATES
  | POST_MERCHANT_CONFIG_MERCHANT_CREATE
  | GET_MERCHANT_RIDER_CONFIG_ESTIMATES_ORDER
  | POST_MERCHANT_RIDER_CONFIG_ESTIMATES_ORDER_UPDATE
  | GET_MERCHANT_CONFIG_PAYMENT_METHOD_LIST
  | POST_MERCHANT_CONFIG_PAYMENT_METHOD_PAYMENT_CHARGE_UPDATE
  | GET_MERCHANT_RIDER_CONFIG_CALLING
  | POST_MERCHANT_RIDER_CONFIG_CALLING_UPDATE
  | POST_MERCHANT_CONFIG_DEBUG_LOG_UPDATE
  | GET_MERCHANT_MERCHANT_MESSAGE_CATALOG
  | POST_MERCHANT_MERCHANT_MESSAGE_UPSERT
  | DELETE_MERCHANT_MERCHANT_MESSAGE
  | POST_MERCHANT_CLOUD_UPDATE
  | POST_MERCHANT_CLOUD_CITY_UPDATE
  deriving stock (Show, Read, Generic, Eq, Ord)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

$(Data.Singletons.TH.genSingletons [''MerchantUserActionType])
