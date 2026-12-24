{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Tools.Payout
  ( createPayoutOrder,
    payoutOrderStatus,
    getPayoutServiceFlowForMerchant,
    getCreatePayoutServiceFlow,
    getPayoutStatusServiceFlow,
    getPayoutServiceConfig,
    getConnectedAccountAvailableBalance,
    PayoutServiceNameOption (..),
  )
where

import qualified Data.Text as T
import qualified Domain.Types.DriverBankAccount as DDBA
import qualified Domain.Types.Extra.MerchantPaymentMethod as DMPM
import qualified Domain.Types.Extra.Plan as DPlan
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.MerchantServiceConfig as DMSC
import qualified Domain.Types.MerchantServiceUsageConfig as DMSUC
import qualified Domain.Types.Person as DP
import qualified Domain.Types.SubscriptionConfig as Fields
import qualified Kernel.External.Payout.Interface as Payout
import qualified Kernel.External.Payout.Interface.Stripe as PayoutStripe
import qualified Kernel.External.Payout.Types as PT
import Kernel.External.Types (ServiceFlow)
import Kernel.Prelude
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Types.Version
import Kernel.Utils.Common
import Kernel.Utils.Version
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import qualified Lib.Payment.Domain.Action as DPayment
import qualified Lib.Payment.Domain.Types.PayoutOrder as DPayoutOrder
import qualified Storage.CachedQueries.SubscriptionConfig as CQSC
import Storage.ConfigPilot.Config.MerchantServiceConfig (MerchantServiceConfigDimensions (..))
import Storage.ConfigPilot.Config.MerchantServiceUsageConfig (MerchantServiceUsageConfigDimensions (..))
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import qualified Storage.Queries.DriverBankAccount as QDBA
import qualified Storage.Queries.FleetDriverAssociation as QFDA
import Tools.Error
import qualified Tools.Fields as Fields

data PayoutServiceNameOption = MerchantServiceUsageConfigOption | SubscriptionConfigOption DPlan.ServiceNames

createPayoutOrder ::
  (ServiceFlow m r, HasFlowEnv m r '["selfBaseUrl" ::: BaseUrl]) =>
  DMSC.ServiceName ->
  Id DMOC.MerchantOperatingCity ->
  Id DP.Person ->
  Maybe DDBA.DriverBankAccount ->
  DPayment.CreatePayoutServiceReq ->
  m Payout.CreatePayoutOrderResp
createPayoutOrder payoutServiceName merchantOperatingCityId personId mbPersonBankAccount serviceReq = do
  serviceConfig <-
    withTryCatch "createPayoutOrder:serviceConfig" (getPayoutServiceConfig payoutServiceName merchantOperatingCityId)
      >>= either (throwError . PayoutNotSent . show) pure
  case serviceConfig of
    Payout.HdfcCbxConfig _ -> throwError $ PayoutNotSent "HDFC CBX has no single-order API; use submitBulkPayout"
    Payout.JuspayConfig _ -> do
      -- Encryption is opt-in per city: only a JuspayPayoutEncryption row switches Juspay to the encrypted API.
      mbEncryptionConfig <- getJuspayPayoutEncryptionConfig merchantOperatingCityId
      callWithServiceConfig (Payout.createPayoutOrderWithEncryption mbEncryptionConfig) DPayment.mkCreatePayoutOrderReq payoutServiceName personId mbPersonBankAccount serviceConfig serviceReq
    _ -> callWithServiceConfig Payout.createPayoutOrder DPayment.mkCreatePayoutOrderReq payoutServiceName personId mbPersonBankAccount serviceConfig serviceReq

-- | The city's Juspay payout encryption config, if it has one.
getJuspayPayoutEncryptionConfig ::
  ServiceFlow m r =>
  Id DMOC.MerchantOperatingCity ->
  m (Maybe Payout.JuspayPayoutEncryptionConfig)
getJuspayPayoutEncryptionConfig merchantOperatingCityId = do
  mbMerchantServiceConfig <-
    getOneConfig (MerchantServiceConfigDimensions {merchantOperatingCityId = merchantOperatingCityId.getId, merchantId = Nothing, serviceName = Just DMSC.JuspayPayoutEncryptionService}) Nothing
  case (.serviceConfig) <$> mbMerchantServiceConfig of
    Nothing -> pure Nothing
    Just (DMSC.JuspayPayoutEncryptionServiceConfig cfg) -> pure (Just cfg)
    Just _ -> throwError $ InternalError "Unexpected service config shape for JuspayPayoutEncryptionService"

payoutOrderStatus ::
  ServiceFlow m r =>
  DMSC.ServiceName ->
  Id DMOC.MerchantOperatingCity ->
  Id DP.Person ->
  Maybe DDBA.DriverBankAccount ->
  DPayoutOrder.PayoutOrder ->
  DPayment.PayoutStatusServiceReq ->
  m Payout.PayoutOrderStatusResp
payoutOrderStatus payoutServiceName merchantOperatingCityId personId mbPersonBankAccount payoutOrder serviceReq =
  runWithServiceConfigAndName Payout.payoutOrderStatus (DPayment.mkPayoutOrderStatusReq payoutOrder) payoutServiceName merchantOperatingCityId personId mbPersonBankAccount serviceReq

runWithServiceConfigAndName ::
  ServiceFlow m r =>
  (Payout.PayoutServiceConfig -> req -> m resp) ->
  (Maybe Text -> Maybe Text -> serviceReq -> req) ->
  DMSC.ServiceName ->
  Id DMOC.MerchantOperatingCity ->
  Id DP.Person ->
  Maybe DDBA.DriverBankAccount ->
  serviceReq ->
  m resp
runWithServiceConfigAndName func mkReq payoutServiceName merchantOperatingCityId personId mbPersonBankAccount serviceReq = do
  serviceConfig <- getPayoutServiceConfig payoutServiceName merchantOperatingCityId
  callWithServiceConfig func mkReq payoutServiceName personId mbPersonBankAccount serviceConfig serviceReq

callWithServiceConfig ::
  ServiceFlow m r =>
  (Payout.PayoutServiceConfig -> req -> m resp) ->
  (Maybe Text -> Maybe Text -> serviceReq -> req) ->
  DMSC.ServiceName ->
  Id DP.Person ->
  Maybe DDBA.DriverBankAccount ->
  Payout.PayoutServiceConfig ->
  serviceReq ->
  m resp
callWithServiceConfig func mkReq payoutServiceName personId mbPersonBankAccount serviceConfig serviceReq = callFunc serviceConfig
  where
    mRoutingId = Just personId.getId

    getRoutingId = \case
      DMSC.PayoutService PT.AAJuspay -> mRoutingId
      _ -> Nothing

    callFunc vsc = case vsc of
      Payout.JuspayConfig _ -> do
        let mConnectedAccountId = Nothing
        func vsc (mkReq (getRoutingId payoutServiceName) mConnectedAccountId serviceReq)
      Payout.StripeConfig _ -> do
        let mConnectedAccountId = mbPersonBankAccount <&> (.accountId)
        func vsc (mkReq Nothing mConnectedAccountId serviceReq)
      -- HDFC CBX has no single-order API, so refuse rather than build a request that cannot succeed.
      Payout.HdfcCbxConfig _ -> throwError $ InvalidRequest "HDFC CBX has no single-order API; use submitBulkPayout"

-- | Raw payout service config for a city. The HDFC CBX bulk calls take it directly.
getPayoutServiceConfig ::
  ServiceFlow m r =>
  DMSC.ServiceName ->
  Id DMOC.MerchantOperatingCity ->
  m Payout.PayoutServiceConfig
getPayoutServiceConfig payoutServiceName merchantOperatingCityId = do
  merchantServiceConfig <-
    getOneConfig (MerchantServiceConfigDimensions {merchantOperatingCityId = merchantOperatingCityId.getId, merchantId = Nothing, serviceName = Just payoutServiceName}) Nothing
      >>= fromMaybeM (uncurry (MerchantServiceConfigNotFound merchantOperatingCityId.getId) (showPayoutServiceType payoutServiceName))
  case merchantServiceConfig.serviceConfig of
    DMSC.PayoutServiceConfig vsc -> pure vsc
    DMSC.RentalPayoutServiceConfig vsc -> pure vsc
    DMSC.RidePayoutServiceConfig vsc -> pure vsc
    _ -> throwError $ InternalError "Unknown Service Config"

getConnectedAccountAvailableBalance ::
  ServiceFlow m r =>
  DMSC.ServiceName ->
  Id DMOC.MerchantOperatingCity ->
  Text ->
  Currency ->
  m HighPrecMoney
getConnectedAccountAvailableBalance payoutServiceName merchantOperatingCityId connectedAccountId currency =
  getPayoutServiceConfig payoutServiceName merchantOperatingCityId >>= \case
    Payout.StripeConfig cfg -> PayoutStripe.getAvailableForCurrency currency <$> PayoutStripe.getBalance cfg (Just connectedAccountId)
    _ -> throwError $ InternalError "Connected account balance is only available for Stripe payouts"

showPayoutServiceType :: DMSC.ServiceName -> (Text, Text)
showPayoutServiceType serviceName = do
  case T.splitOn "_" $ show serviceName of
    a : b : _ -> (a, b)
    [a] -> (a, "Unknown")
    [] -> ("Unknown", "Unknown")

getCreatePayoutServiceFlow ::
  ServiceFlow m r =>
  PayoutServiceNameOption ->
  (PT.PayoutService -> DMSC.ServiceName) ->
  Maybe Version ->
  Id DMOC.MerchantOperatingCity ->
  Id DP.Person ->
  m (Payout.PayoutServiceFlow, DMSC.ServiceName, Maybe DDBA.DriverBankAccount)
getCreatePayoutServiceFlow = getPayoutServiceFlow (.createPayoutOrder)

getPayoutStatusServiceFlow ::
  ServiceFlow m r =>
  PayoutServiceNameOption ->
  (PT.PayoutService -> DMSC.ServiceName) ->
  Maybe Version ->
  Id DMOC.MerchantOperatingCity ->
  Id DP.Person ->
  m (Payout.PayoutServiceFlow, DMSC.ServiceName, Maybe DDBA.DriverBankAccount)
getPayoutStatusServiceFlow = getPayoutServiceFlow (.payoutOrderStatus)

getPayoutServiceFlowForMerchant ::
  ServiceFlow m r =>
  (DMSUC.MerchantServiceUsageConfig -> Payout.PayoutService) ->
  PayoutServiceNameOption ->
  (PT.PayoutService -> DMSC.ServiceName) ->
  Id DMOC.MerchantOperatingCity ->
  m (Payout.PayoutServiceFlow, DMSC.ServiceName)
getPayoutServiceFlowForMerchant getCfg payoutServiceNameOption serviceType merchantOperatingCityId = do
  payoutServiceNameRaw <- case payoutServiceNameOption of
    MerchantServiceUsageConfigOption -> do
      orgPaymentsConfig <- getOneConfig (MerchantServiceUsageConfigDimensions {merchantOperatingCityId = merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (MerchantServiceUsageConfigNotFound merchantOperatingCityId.getId)
      pure $ serviceType (getCfg orgPaymentsConfig)
    SubscriptionConfigOption serviceName -> do
      subscriptionConfig <- do
        CQSC.findSubscriptionConfigsByMerchantOpCityIdAndServiceName merchantOperatingCityId Nothing serviceName
          >>= fromMaybeM (NoSubscriptionConfigForService merchantOperatingCityId.getId $ show serviceName)
      pure $ fromMaybe (serviceType PT.Juspay) subscriptionConfig.payoutServiceName
  case payoutServiceNameRaw of
    DMSC.PayoutService payoutService -> pure (Payout.castPayoutServiceFlow payoutService, payoutServiceNameRaw)
    DMSC.RentalPayoutService payoutService -> pure (Payout.castPayoutServiceFlow payoutService, payoutServiceNameRaw)
    DMSC.RidePayoutService payoutService -> pure (Payout.castPayoutServiceFlow payoutService, payoutServiceNameRaw)
    _ -> throwError $ InternalError "Unknown Service Name"

-- flow differentiate between Stripe and Juspay
getPayoutServiceFlow ::
  ServiceFlow m r =>
  (DMSUC.MerchantServiceUsageConfig -> Payout.PayoutService) ->
  PayoutServiceNameOption ->
  (PT.PayoutService -> DMSC.ServiceName) ->
  Maybe Version ->
  Id DMOC.MerchantOperatingCity ->
  Id DP.Person ->
  m (Payout.PayoutServiceFlow, DMSC.ServiceName, Maybe DDBA.DriverBankAccount)
getPayoutServiceFlow getCfg payoutServiceNameOption serviceType clientSdkVersion merchantOperatingCityId personId = do
  payoutServiceNameRaw <- case payoutServiceNameOption of
    MerchantServiceUsageConfigOption -> do
      orgPaymentsConfig <- getOneConfig (MerchantServiceUsageConfigDimensions {merchantOperatingCityId = merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (MerchantServiceUsageConfigNotFound merchantOperatingCityId.getId)
      pure $ serviceType (getCfg orgPaymentsConfig)
    SubscriptionConfigOption serviceName -> do
      subscriptionConfig <- do
        CQSC.findSubscriptionConfigsByMerchantOpCityIdAndServiceName merchantOperatingCityId Nothing serviceName
          >>= fromMaybeM (NoSubscriptionConfigForService merchantOperatingCityId.getId $ show serviceName)
      pure $ fromMaybe (serviceType PT.Juspay) subscriptionConfig.payoutServiceName
  -- PersonBankAccount required only for the Stripe and bulk (HDFC CBX) services
  (payoutServiceFlow, mbPersonBankAccount) <- case payoutServiceNameRaw of
    DMSC.PayoutService payoutService -> fetchPersonBankAccount payoutService
    DMSC.RentalPayoutService payoutService -> fetchPersonBankAccount payoutService
    DMSC.RidePayoutService payoutService -> fetchPersonBankAccount payoutService
    _ -> throwError $ InternalError "Unknown Service Name"
  let mbPaymentMode = mbPersonBankAccount >>= (.paymentMode)
  payoutServiceName <- modifyServiceName payoutServiceNameRaw (fromMaybe DMPM.LIVE mbPaymentMode) clientSdkVersion merchantOperatingCityId
  logDebug $ "paymentMode|payout|personId=" <> personId.getId <> " mode=" <> show mbPaymentMode <> " service=" <> show payoutServiceName <> " connectedAccount=" <> show (mbPersonBankAccount <&> (.accountId))
  pure (payoutServiceFlow, payoutServiceName, mbPersonBankAccount)
  where
    -- Fleet-override: a fleet driver transacts on the fleet's account.
    fetchPersonBankAccount payoutService = do
      let payoutServiceFlow = Payout.castPayoutServiceFlow payoutService
      mbPersonBankAccount <- case payoutServiceFlow of
        Payout.StripeFlow -> do
          effectiveOwnerId <- maybe personId Id <$> QFDA.findFinanceFleetOwnerIdByDriverId personId
          Just <$> (QDBA.findByPrimaryKey effectiveOwnerId >>= fromMaybeM (InvalidRequest "Driver bank account not found"))
        -- HDFC is paid to account + IFSC, so the row must exist. Usability is checked at eligibility
        -- ('usableBankDetails'), which excludes the beneficiary instead of failing here.
        Payout.BulkFlow -> Just <$> (QDBA.findByPrimaryKey personId >>= fromMaybeM (InvalidRequest "Driver bank account not found"))
        Payout.JuspayFlow -> pure Nothing
      pure (payoutServiceFlow, mbPersonBankAccount)

modifyServiceName ::
  (ServiceFlow m r) =>
  DMSC.ServiceName ->
  DMPM.PaymentMode ->
  Maybe Version ->
  Id DMOC.MerchantOperatingCity ->
  m DMSC.ServiceName
modifyServiceName serviceName paymentMode clientSdkVersion merchantOpCityId =
  case serviceName of
    DMSC.PayoutService payoutService -> modifyPayoutService DMSC.PayoutService payoutService
    DMSC.RentalPayoutService payoutService -> modifyPayoutService DMSC.RentalPayoutService payoutService
    DMSC.RidePayoutService payoutService -> modifyPayoutService DMSC.RidePayoutService payoutService
    _ -> throwError $ InternalError "Unknown Service Name"
  where
    modifyPayoutService serviceType payoutService =
      case Payout.castPayoutServiceFlow payoutService of
        Payout.JuspayFlow -> decidePayoutService serviceName clientSdkVersion merchantOpCityId
        Payout.StripeFlow -> pure . serviceType $ modifyPayoutServiceByMode payoutService paymentMode
        -- HDFC CBX has no live/test split, so the mode does not change it.
        Payout.BulkFlow -> pure . serviceType $ payoutService

-- relevant only for Stripe
modifyPayoutServiceByMode :: PT.PayoutService -> DMPM.PaymentMode -> PT.PayoutService
modifyPayoutServiceByMode Payout.Stripe DMPM.LIVE = Payout.Stripe
modifyPayoutServiceByMode Payout.Stripe DMPM.TEST = Payout.StripeTest
modifyPayoutServiceByMode Payout.StripeTest _ = Payout.StripeTest
modifyPayoutServiceByMode Payout.Juspay _ = Payout.Juspay
modifyPayoutServiceByMode Payout.AAJuspay _ = Payout.AAJuspay
modifyPayoutServiceByMode Payout.HdfcCbx _ = Payout.HdfcCbx

-- relevant only for Juspay
decidePayoutService :: ServiceFlow m r => DMSC.ServiceName -> Maybe Version -> Id DMOC.MerchantOperatingCity -> m DMSC.ServiceName
decidePayoutService payoutServiceName clientSdkVersion merchantOpCityId = do
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  return $ case clientSdkVersion of
    Just v
      | v >= textToVersionDefault transporterConfig.aaEnabledClientSdkVersion -> DMSC.PayoutService PT.AAJuspay
    _ -> payoutServiceName
