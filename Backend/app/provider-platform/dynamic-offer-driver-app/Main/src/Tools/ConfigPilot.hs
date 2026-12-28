{-# OPTIONS_GHC -Wno-deprecations #-}

module Tools.ConfigPilot where

import qualified ConfigPilotFrontend.Types as CPT
import qualified Data.Aeson as A
import Data.List (sortOn)
import Domain.Types.MerchantOperatingCity (MerchantOperatingCity)
import qualified Domain.Types.UiDriverConfig as DTU
import Kernel.Prelude
import Kernel.Tools.Metrics.CoreMetrics (CoreMetrics)
import qualified Kernel.Types.Beckn.Context
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Getter (invalidateConfigsInMem)
import Lib.ConfigPilot.Interface.Types (getConfig, getConfigFromDB, getConfigList)
import Lib.Yudhishthira.Storage.Beam.BeamFlow
import qualified Lib.Yudhishthira.Storage.Beam.BeamFlow as LYTBF
import qualified Lib.Yudhishthira.Storage.CachedQueries.AppDynamicLogicElement as LTSCADLE
import qualified Lib.Yudhishthira.Storage.Queries.AppDynamicLogicElement as LTSQADLE
import qualified Lib.Yudhishthira.Storage.Queries.TagActionNotificationConfig as SQTANC
import qualified Lib.Yudhishthira.Tools.Utils as LYTU
import qualified Lib.Yudhishthira.Types as LYT
import qualified Lib.Yudhishthira.Types.AppDynamicLogicElement as LYTADLE
import qualified Lib.Yudhishthira.Types.ConfigPilot as LYTC
import Storage.Beam.SchedulerJob ()
import qualified Storage.CachedQueries.Merchant.MerchantPushNotification as SCMMPN
import qualified Storage.CachedQueries.Merchant.TransporterConfig as SCMTC
import qualified Storage.CachedQueries.UiDriverConfig as SCU
import Storage.ConfigPilot.Config.CoinsConfig (CoinsConfigDimensions (..))
import Storage.ConfigPilot.Config.DocumentVerificationConfig (DocumentVerificationConfigDimensions (..))
import Storage.ConfigPilot.Config.DocumentVerificationStagesConfig (DocumentVerificationStagesConfigDimensions (..))
import Storage.ConfigPilot.Config.DriverPoolConfig (DriverPoolConfigDimensions (..))
import Storage.ConfigPilot.Config.Exophone (ExophoneDimensions (..))
import Storage.ConfigPilot.Config.FinanceAccountConfig (FinanceAccountConfigDimensions (..))
import qualified Storage.ConfigPilot.Config.FinanceAccountConfig as FACC
import Storage.ConfigPilot.Config.FleetOwnerDocumentVerificationConfig (FleetOwnerDocumentVerificationConfigDimensions (..), fleetConfigsLiveInDvc)
import Storage.ConfigPilot.Config.GoHomeConfig (GoHomeConfigDimensions (..))
import Storage.ConfigPilot.Config.IssueConfig (IssueConfigDimensions (..))
import Storage.ConfigPilot.Config.LeaderBoardConfigs (LeaderBoardConfigsDimensions (..))
import Storage.ConfigPilot.Config.MerchantMessage (MerchantMessageDimensions (..))
import Storage.ConfigPilot.Config.MerchantPushNotification (MerchantPushNotificationDimensions (..))
import Storage.ConfigPilot.Config.MerchantServiceConfig (MerchantServiceConfigDimensions (..))
import Storage.ConfigPilot.Config.MerchantServiceUsageConfig (MerchantServiceUsageConfigDimensions (..))
import Storage.ConfigPilot.Config.Overlay (OverlayDimensions (..))
import Storage.ConfigPilot.Config.PayoutConfig (PayoutConfigDimensions (..))
import Storage.ConfigPilot.Config.ReminderConfig (ReminderConfigDimensions (..))
import Storage.ConfigPilot.Config.RideEditChargeConfig (RideEditChargeConfigDimensions (..))
import qualified Storage.ConfigPilot.Config.RideEditChargeConfig as RECC
import qualified Storage.ConfigPilot.Config.RideFeedbackConfig as RFC
import Storage.ConfigPilot.Config.RideRelatedNotificationConfig (RideRelatedNotificationConfigDimensions (..))
import Storage.ConfigPilot.Config.ScheduledPayoutConfig (ScheduledPayoutConfigDimensions (..))
import Storage.ConfigPilot.Config.TagActionNotificationConfig (TagActionNotificationConfigDimensions (..))
import Storage.ConfigPilot.Config.Translation (TranslationDimensions (..))
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import qualified Storage.Queries.Coins.CoinsConfig as SQCC
import qualified Storage.Queries.DocumentVerificationConfig as SQDVC
import qualified Storage.Queries.DocumentVerificationStagesConfig as SQDVSC
import qualified Storage.Queries.DriverPoolConfig as SCMD
import qualified Storage.Queries.FleetOwnerDocumentVerificationConfig as SQFODVC
import qualified Storage.Queries.GoHomeConfig as SQGHC
import qualified Storage.Queries.LeaderBoardConfigs as SQLBC
import qualified Storage.Queries.MerchantMessage as SQM
import qualified Storage.Queries.MerchantPushNotification as SQMPN
import qualified Storage.Queries.MerchantServiceUsageConfig as SQMSUC
import qualified Storage.Queries.PayoutConfig as SCP
import qualified Storage.Queries.ReminderConfig as SQRMC
import qualified Storage.Queries.RideEditChargeConfig as SQRECC
import qualified Storage.Queries.RideFeedbackConfig as SQRFC
import qualified Storage.Queries.RideRelatedNotificationConfig as SQR
import qualified Storage.Queries.ScheduledPayoutConfig as SQSPC
import qualified Storage.Queries.TransporterConfig as SCMT
import qualified Storage.Queries.UiDriverConfig as SQU
import qualified Tools.DynamicLogic as DynamicLogic

returnConfigs :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => LYT.LogicDomain -> Id LYT.MerchantOperatingCity -> Id LYT.Merchant -> Kernel.Types.Beckn.Context.City -> m LYT.TableDataResp
returnConfigs logicDomain merchantOpCityId merchantId opCity = do
  case logicDomain of
    LYT.DRIVER_CONFIG LYT.DriverPoolConfig -> do
      driverPoolCfg <- getConfigList (DriverPoolConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId, tripDistance = Nothing, area = Nothing, vehicleVariant = Nothing, tripCategory = Nothing})
      return LYT.TableDataResp {configs = map A.toJSON driverPoolCfg}
    LYT.DRIVER_CONFIG LYT.TransporterConfig -> do
      transporterCfg <- getConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing
      return LYT.TableDataResp {configs = map A.toJSON (maybeToList transporterCfg)}
    LYT.DRIVER_CONFIG LYT.PayoutConfig -> do
      payoutCfg <- getConfigList (PayoutConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId, vehicleCategory = Nothing, isPayoutEnabled = Nothing})
      return LYT.TableDataResp {configs = map A.toJSON payoutCfg}
    LYT.DRIVER_CONFIG LYT.RideRelatedNotificationConfig -> do
      rideRelatedNotificationCfg <- getConfigList (RideRelatedNotificationConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId, timeDiffEvent = Nothing})
      return LYT.TableDataResp {configs = map A.toJSON rideRelatedNotificationCfg}
    LYT.DRIVER_CONFIG LYT.MerchantMessage -> do
      merchantMessage <- getConfigList (MerchantMessageDimensions {merchantOperatingCityId = merchantOpCityId.getId, messageKey = Nothing, vehicleCategory = Nothing})
      return LYT.TableDataResp {configs = map A.toJSON merchantMessage}
    LYT.DRIVER_CONFIG LYT.MerchantPushNotification -> do
      merchantPushNotification <- getConfig (MerchantPushNotificationDimensions {merchantOperatingCityId = merchantOpCityId.getId, key = Nothing, tripCategory = Nothing}) (Just (SCMMPN.findAllByMerchantOpCityId (cast merchantOpCityId) (Just [])))
      return LYT.TableDataResp {configs = map A.toJSON merchantPushNotification}
    LYT.DRIVER_CONFIG LYT.MerchantServiceUsageConfigDriver -> do
      msuc <- getConfig (MerchantServiceUsageConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing
      return LYT.TableDataResp {configs = map A.toJSON (maybeToList msuc)}
    LYT.DRIVER_CONFIG LYT.DocumentVerificationConfig -> do
      dvCfg <- getConfigList (DocumentVerificationConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId, documentType = Nothing, vehicleCategory = Nothing, onboardingType = Nothing, role = Nothing})
      return LYT.TableDataResp {configs = map A.toJSON dvCfg}
    LYT.DRIVER_CONFIG LYT.DocumentVerificationStagesConfig -> do
      dvsCfg <- getConfigList (DocumentVerificationStagesConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId, vehicleCategory = Nothing, applicableTo = Nothing, documentCategory = Nothing})
      return LYT.TableDataResp {configs = map A.toJSON dvsCfg}
    LYT.DRIVER_CONFIG LYT.RideFeedbackConfig -> do
      -- Uncached, so the dashboard sees a question it just created whichever pod serves the read.
      rfCfg <- RFC.findAllServedUncached merchantOpCityId
      return LYT.TableDataResp {configs = map A.toJSON rfCfg}
    LYT.DRIVER_CONFIG LYT.GoHomeConfig -> do
      goHomeCfg <- getConfig (GoHomeConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing
      return LYT.TableDataResp {configs = map A.toJSON (maybeToList goHomeCfg)}
    LYT.DRIVER_CONFIG LYT.LeaderBoardConfig -> do
      lbCfg <- getConfigList (LeaderBoardConfigsDimensions {merchantOperatingCityId = merchantOpCityId.getId, leaderBoardType = Nothing})
      return LYT.TableDataResp {configs = map A.toJSON lbCfg}
    LYT.DRIVER_CONFIG LYT.FinanceAccountConfig -> do
      facCfg <- getConfigList (FinanceAccountConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId, counterpartyType = Nothing})
      return LYT.TableDataResp {configs = map A.toJSON facCfg}
    LYT.DRIVER_CONFIG LYT.ReminderConfig -> do
      reminderCfg <- getConfigList (ReminderConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId, documentType = Nothing})
      return LYT.TableDataResp {configs = map A.toJSON reminderCfg}
    LYT.DRIVER_CONFIG LYT.RideEditChargeConfig -> do
      recCfg <- getConfigList (RideEditChargeConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId, vehicleServiceTier = Nothing})
      return LYT.TableDataResp {configs = map A.toJSON recCfg}
    LYT.DRIVER_CONFIG LYT.ScheduledPayoutConfig -> do
      spCfg <- getConfigList (ScheduledPayoutConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId, isEnabled = Nothing, payoutCategory = Nothing})
      return LYT.TableDataResp {configs = map A.toJSON spCfg}
    LYT.DRIVER_CONFIG LYT.TagActionNotificationConfig -> do
      tanCfg <- getConfigList (TagActionNotificationConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId, notificationKey = Nothing})
      return LYT.TableDataResp {configs = map A.toJSON tanCfg}
    LYT.DRIVER_CONFIG LYT.FleetOwnerDocumentVerificationConfig -> do
      fodvCfg <- getConfigList (FleetOwnerDocumentVerificationConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId, documentType = Nothing, role = Nothing})
      return LYT.TableDataResp {configs = map A.toJSON fodvCfg}
    LYT.DRIVER_CONFIG LYT.CoinsConfig -> do
      coinsCfg <- getConfigList (CoinsConfigDimensions {merchantOptCityId = merchantOpCityId.getId, eventFunction = Nothing, merchantId = Nothing, active = Nothing, vehicleCategory = Nothing, serviceTierType = Nothing, eventName = Nothing, tripCategoryType = Nothing, configId = Nothing})
      return LYT.TableDataResp {configs = map A.toJSON coinsCfg}
    LYT.DRIVER_CONFIG LYT.MerchantServiceConfig -> do
      mscCfg <- getConfigList (MerchantServiceConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId, merchantId = Nothing, serviceName = Nothing})
      return LYT.TableDataResp {configs = map A.toJSON mscCfg}
    LYT.DRIVER_CONFIG LYT.Exophone -> do
      exoCfg <- getConfigList (ExophoneDimensions {merchantOperatingCityId = merchantOpCityId.getId, phoneNumber = Nothing, callService = Nothing, exophoneType = Nothing})
      return LYT.TableDataResp {configs = map A.toJSON exoCfg}
    LYT.DRIVER_CONFIG LYT.Overlay -> do
      overlayCfg <- getConfigList (OverlayDimensions {merchantOperatingCityId = merchantOpCityId.getId, overlayKey = Nothing, language = Nothing, udf1 = Nothing, vehicleCategory = Nothing})
      return LYT.TableDataResp {configs = map A.toJSON overlayCfg}
    LYT.DRIVER_CONFIG LYT.Translation -> do
      translationCfg <- getConfigList (TranslationDimensions {merchantOperatingCityId = Just merchantOpCityId.getId, messageKey = "", language = Nothing})
      return LYT.TableDataResp {configs = map A.toJSON (maybeToList translationCfg)}
    LYT.DRIVER_CONFIG LYT.IssueConfig -> do
      issueCfg <- getConfigList (IssueConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId, identifier = ""})
      return LYT.TableDataResp {configs = map A.toJSON (maybeToList issueCfg)}
    LYT.UI_DRIVER dt pt -> do
      let uiConfigReq = LYT.UiConfigRequest {os = dt, platform = pt, merchantId = getId merchantId, city = opCity, language = Nothing, bundle = Nothing, toss = Nothing}
      mbConfigInfo <- SCU.findUIConfig uiConfigReq (cast merchantOpCityId) True
      return LYT.TableDataResp {configs = map A.toJSON (maybeToList (fst <$> mbConfigInfo))}
    _ -> throwError $ InvalidRequest "Unsupported config type."

-- | Table-level sibling of 'returnConfigs': the rows the config table actually
-- holds, read through @Storage.Queries@ (@findOneWithKV@ / @findAllWithKV@) with
-- no ConfigPilot in-mem/Redis caching and no dynamic-logic patch applied.
returnDBConfigs :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => LYT.LogicDomain -> Id LYT.MerchantOperatingCity -> Id LYT.Merchant -> Kernel.Types.Beckn.Context.City -> m LYT.TableDataResp
returnDBConfigs logicDomain merchantOpCityId merchantId opCity = do
  case logicDomain of
    LYT.DRIVER_CONFIG LYT.DriverPoolConfig -> do
      driverPoolCfg <- getConfigFromDB (DriverPoolConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId, tripDistance = Nothing, area = Nothing, vehicleVariant = Nothing, tripCategory = Nothing})
      return LYT.TableDataResp {configs = map A.toJSON driverPoolCfg}
    LYT.DRIVER_CONFIG LYT.TransporterConfig -> do
      transporterCfg <- getConfigFromDB (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId})
      return LYT.TableDataResp {configs = map A.toJSON (maybeToList transporterCfg)}
    LYT.DRIVER_CONFIG LYT.PayoutConfig -> do
      payoutCfg <- getConfigFromDB (PayoutConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId, vehicleCategory = Nothing, isPayoutEnabled = Nothing})
      return LYT.TableDataResp {configs = map A.toJSON payoutCfg}
    LYT.DRIVER_CONFIG LYT.RideRelatedNotificationConfig -> do
      rideRelatedNotificationCfg <- getConfigFromDB (RideRelatedNotificationConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId, timeDiffEvent = Nothing})
      return LYT.TableDataResp {configs = map A.toJSON rideRelatedNotificationCfg}
    LYT.DRIVER_CONFIG LYT.MerchantMessage -> do
      merchantMessage <- getConfigFromDB (MerchantMessageDimensions {merchantOperatingCityId = merchantOpCityId.getId, messageKey = Nothing, vehicleCategory = Nothing})
      return LYT.TableDataResp {configs = map A.toJSON merchantMessage}
    LYT.DRIVER_CONFIG LYT.MerchantPushNotification -> do
      merchantPushNotification <- getConfigFromDB (MerchantPushNotificationDimensions {merchantOperatingCityId = merchantOpCityId.getId, key = Nothing, tripCategory = Nothing})
      return LYT.TableDataResp {configs = map A.toJSON merchantPushNotification}
    LYT.DRIVER_CONFIG LYT.MerchantServiceUsageConfigDriver -> do
      msuc <- getConfigFromDB (MerchantServiceUsageConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId})
      return LYT.TableDataResp {configs = map A.toJSON (maybeToList msuc)}
    LYT.DRIVER_CONFIG LYT.DocumentVerificationConfig -> do
      dvCfg <- getConfigFromDB (DocumentVerificationConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId, documentType = Nothing, vehicleCategory = Nothing, onboardingType = Nothing, role = Nothing})
      return LYT.TableDataResp {configs = map A.toJSON dvCfg}
    LYT.DRIVER_CONFIG LYT.DocumentVerificationStagesConfig -> do
      dvsCfg <- getConfigFromDB (DocumentVerificationStagesConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId, vehicleCategory = Nothing, applicableTo = Nothing, documentCategory = Nothing})
      return LYT.TableDataResp {configs = map A.toJSON dvsCfg}
    LYT.DRIVER_CONFIG LYT.GoHomeConfig -> do
      goHomeCfg <- getConfigFromDB (GoHomeConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId})
      return LYT.TableDataResp {configs = map A.toJSON (maybeToList goHomeCfg)}
    LYT.DRIVER_CONFIG LYT.LeaderBoardConfig -> do
      lbCfg <- getConfigFromDB (LeaderBoardConfigsDimensions {merchantOperatingCityId = merchantOpCityId.getId, leaderBoardType = Nothing})
      return LYT.TableDataResp {configs = map A.toJSON lbCfg}
    LYT.DRIVER_CONFIG LYT.FinanceAccountConfig -> do
      facCfg <- getConfigFromDB (FinanceAccountConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId, counterpartyType = Nothing})
      return LYT.TableDataResp {configs = map A.toJSON facCfg}
    LYT.DRIVER_CONFIG LYT.ReminderConfig -> do
      reminderCfg <- getConfigFromDB (ReminderConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId, documentType = Nothing})
      return LYT.TableDataResp {configs = map A.toJSON reminderCfg}
    LYT.DRIVER_CONFIG LYT.RideEditChargeConfig -> do
      recCfg <- getConfigFromDB (RideEditChargeConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId, vehicleServiceTier = Nothing})
      return LYT.TableDataResp {configs = map A.toJSON recCfg}
    LYT.DRIVER_CONFIG LYT.ScheduledPayoutConfig -> do
      spCfg <- getConfigFromDB (ScheduledPayoutConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId, isEnabled = Nothing, payoutCategory = Nothing})
      return LYT.TableDataResp {configs = map A.toJSON spCfg}
    LYT.DRIVER_CONFIG LYT.TagActionNotificationConfig -> do
      tanCfg <- getConfigFromDB (TagActionNotificationConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId, notificationKey = Nothing})
      return LYT.TableDataResp {configs = map A.toJSON tanCfg}
    LYT.DRIVER_CONFIG LYT.FleetOwnerDocumentVerificationConfig -> do
      fodvCfg <- getConfigFromDB (FleetOwnerDocumentVerificationConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId, documentType = Nothing, role = Nothing})
      return LYT.TableDataResp {configs = map A.toJSON fodvCfg}
    LYT.DRIVER_CONFIG LYT.CoinsConfig -> do
      coinsCfg <- getConfigFromDB (CoinsConfigDimensions {merchantOptCityId = merchantOpCityId.getId, eventFunction = Nothing, merchantId = Nothing, active = Nothing, vehicleCategory = Nothing, serviceTierType = Nothing, eventName = Nothing, tripCategoryType = Nothing, configId = Nothing})
      return LYT.TableDataResp {configs = map A.toJSON coinsCfg}
    LYT.DRIVER_CONFIG LYT.MerchantServiceConfig -> do
      mscCfg <- getConfigFromDB (MerchantServiceConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId, merchantId = Nothing, serviceName = Nothing})
      return LYT.TableDataResp {configs = map A.toJSON mscCfg}
    LYT.DRIVER_CONFIG LYT.Exophone -> do
      exoCfg <- getConfigFromDB (ExophoneDimensions {merchantOperatingCityId = merchantOpCityId.getId, phoneNumber = Nothing, callService = Nothing, exophoneType = Nothing})
      return LYT.TableDataResp {configs = map A.toJSON exoCfg}
    LYT.DRIVER_CONFIG LYT.Overlay -> do
      overlayCfg <- getConfigFromDB (OverlayDimensions {merchantOperatingCityId = merchantOpCityId.getId, overlayKey = Nothing, language = Nothing, udf1 = Nothing, vehicleCategory = Nothing})
      return LYT.TableDataResp {configs = map A.toJSON overlayCfg}
    LYT.DRIVER_CONFIG LYT.Translation -> do
      translationCfg <- getConfigFromDB (TranslationDimensions {merchantOperatingCityId = Just merchantOpCityId.getId, messageKey = "", language = Nothing})
      return LYT.TableDataResp {configs = map A.toJSON (maybeToList translationCfg)}
    LYT.DRIVER_CONFIG LYT.IssueConfig -> do
      issueCfg <- getConfigFromDB (IssueConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId, identifier = ""})
      return LYT.TableDataResp {configs = map A.toJSON (maybeToList issueCfg)}
    LYT.UI_DRIVER dt pt -> do
      let uiConfigReq = LYT.UiConfigRequest {os = dt, platform = pt, merchantId = getId merchantId, city = opCity, language = Nothing, bundle = Nothing, toss = Nothing}
      mbUiConfig <- SQU.findUIConfig uiConfigReq (cast merchantOpCityId)
      return LYT.TableDataResp {configs = map A.toJSON (maybeToList mbUiConfig)}
    _ -> throwError $ InvalidRequest "Unsupported config type."

handleConfigDBUpdate :: (BeamFlow m r, EsqDBFlow m r, CacheFlow m r) => Id LYT.MerchantOperatingCity -> LYT.ConcludeReq -> [A.Value] -> Maybe (Id LYT.Merchant) -> Kernel.Types.Beckn.Context.City -> m ()
handleConfigDBUpdate merchantOpCityId concludeReq baseLogics mbMerchantId opCity = do
  case concludeReq.domain of
    LYT.DRIVER_CONFIG LYT.DriverPoolConfig -> do
      handleConfigUpdateWithExtraDimensions SCMD.findAllByMerchantOpCityId (DynamicLogic.deleteConfigHashKey (cast merchantOpCityId) (LYT.DRIVER_CONFIG LYT.DriverPoolConfig)) SCMD.updateByPrimaryKey (cast merchantOpCityId)
    LYT.DRIVER_CONFIG LYT.TransporterConfig -> do
      handleConfigUpdate (normalizeMaybeFetch SCMT.findByMerchantOpCityId) (SCMTC.clearCache (cast merchantOpCityId)) SCMT.updateByPrimaryKey (cast merchantOpCityId)
    LYT.DRIVER_CONFIG LYT.PayoutConfig -> do
      handleConfigUpdate SCP.findAllByMerchantOpCityId (DynamicLogic.deleteConfigHashKey (cast merchantOpCityId) (LYT.DRIVER_CONFIG LYT.PayoutConfig)) SCP.updateByPrimaryKey (cast merchantOpCityId)
    LYT.DRIVER_CONFIG LYT.RideRelatedNotificationConfig -> do
      handleConfigUpdate SQR.findAllByMerchantOperatingCityId (DynamicLogic.deleteConfigHashKey (cast merchantOpCityId) (LYT.DRIVER_CONFIG LYT.RideRelatedNotificationConfig)) SQR.updateByPrimaryKey (cast merchantOpCityId)
    LYT.DRIVER_CONFIG LYT.MerchantMessage -> do
      handleConfigUpdate SQM.findAllByMerchantOpCityId (DynamicLogic.deleteConfigHashKey (cast merchantOpCityId) (LYT.DRIVER_CONFIG LYT.MerchantMessage)) SQM.updateByPrimaryKey (cast merchantOpCityId)
    LYT.DRIVER_CONFIG LYT.MerchantPushNotification -> do
      handleConfigUpdate SQMPN.findAllByMerchantOpCityId (DynamicLogic.deleteConfigHashKey (cast merchantOpCityId) (LYT.DRIVER_CONFIG LYT.MerchantPushNotification)) SQMPN.updateByPrimaryKey (cast merchantOpCityId)
    LYT.DRIVER_CONFIG LYT.MerchantServiceUsageConfigDriver -> do
      handleConfigUpdateViaJson (\mocId' -> maybeToList <$> SQMSUC.findByMerchantOpCityId mocId') (DynamicLogic.deleteConfigHashKey (cast merchantOpCityId) (LYT.DRIVER_CONFIG LYT.MerchantServiceUsageConfigDriver)) SQMSUC.updateByPrimaryKey (cast merchantOpCityId)
    LYT.DRIVER_CONFIG LYT.DocumentVerificationConfig -> do
      handleConfigUpdateViaJson (\mocId' -> SQDVC.findAllByMerchantOpCityId Nothing Nothing mocId') (DynamicLogic.deleteConfigHashKey (cast merchantOpCityId) (LYT.DRIVER_CONFIG LYT.DocumentVerificationConfig)) SQDVC.updateByPrimaryKey (cast merchantOpCityId)
    LYT.DRIVER_CONFIG LYT.DocumentVerificationStagesConfig -> do
      handleConfigUpdateViaJson (\mocId' -> SQDVSC.findAllByMerchantOpCityId Nothing Nothing mocId') (DynamicLogic.deleteConfigHashKey (cast merchantOpCityId) (LYT.DRIVER_CONFIG LYT.DocumentVerificationStagesConfig)) SQDVSC.updateByPrimaryKey (cast merchantOpCityId)
    LYT.DRIVER_CONFIG LYT.RideFeedbackConfig -> do
      handleConfigUpdateViaJson RFC.findAllCurrent (DynamicLogic.deleteConfigHashKey (cast merchantOpCityId) (LYT.DRIVER_CONFIG LYT.RideFeedbackConfig)) SQRFC.updateByPrimaryKey (cast merchantOpCityId)
    LYT.DRIVER_CONFIG LYT.GoHomeConfig -> do
      handleConfigUpdateViaJson (\mocId' -> maybeToList <$> SQGHC.findByMerchantOpCityId mocId') (DynamicLogic.deleteConfigHashKey (cast merchantOpCityId) (LYT.DRIVER_CONFIG LYT.GoHomeConfig)) SQGHC.updateByPrimaryKey (cast merchantOpCityId)
    LYT.DRIVER_CONFIG LYT.LeaderBoardConfig -> do
      handleConfigUpdateViaJson SQLBC.findAllByMerchantOpCityId (DynamicLogic.deleteConfigHashKey (cast merchantOpCityId) (LYT.DRIVER_CONFIG LYT.LeaderBoardConfig)) SQLBC.updateByPrimaryKey (cast merchantOpCityId)
    LYT.DRIVER_CONFIG LYT.ScheduledPayoutConfig -> do
      handleConfigUpdate SQSPC.findAllByMerchantOpCityId (DynamicLogic.deleteConfigHashKey (cast merchantOpCityId) (LYT.DRIVER_CONFIG LYT.ScheduledPayoutConfig)) SQSPC.updateByPrimaryKey (cast merchantOpCityId)
    LYT.DRIVER_CONFIG LYT.TagActionNotificationConfig -> do
      handleConfigUpdateViaJson (\mocId' -> SQTANC.findAllByMerchantOperatingCityId (cast mocId')) (DynamicLogic.deleteConfigHashKey (cast merchantOpCityId) (LYT.DRIVER_CONFIG LYT.TagActionNotificationConfig)) SQTANC.updateByPrimaryKey (cast merchantOpCityId)
    LYT.DRIVER_CONFIG LYT.FleetOwnerDocumentVerificationConfig -> do
      whenM (fleetConfigsLiveInDvc (cast merchantOpCityId)) $
        throwError $ InvalidRequest "Fleet document configs of this city are in DocumentVerificationConfig; conclude the change there."
      handleConfigUpdateViaJson (\mocId' -> SQFODVC.findAllByMerchantOpCityId Nothing Nothing mocId') (DynamicLogic.deleteConfigHashKey (cast merchantOpCityId) (LYT.DRIVER_CONFIG LYT.FleetOwnerDocumentVerificationConfig)) SQFODVC.updateByPrimaryKey (cast merchantOpCityId)
    LYT.DRIVER_CONFIG LYT.FinanceAccountConfig -> do
      -- The runtime reads the stored rows through the finance kernel (its own per-merchant cache), never through
      -- Config Pilot, so conclude stores the rows as the concluded version leaves them (other configs store the
      -- previous base and apply the promoted version when read), and each changed row clears the kernel's cache.
      concludedLogics <- map (.logic) <$> LTSCADLE.findByDomainAndVersion concludeReq.domain concludeReq.version
      configs <- FACC.findAllForCity (cast merchantOpCityId)
      let configWrapper = convertToConfigWrapper configs
      patchedConfigs <- applyLogicsToConfig concludedLogics configWrapper
      mapM_ FACC.updateAndClearCache =<< getConfigsToUpdateViaJson configWrapper patchedConfigs
      DynamicLogic.deleteConfigHashKey (cast merchantOpCityId) (LYT.DRIVER_CONFIG LYT.FinanceAccountConfig)
    LYT.DRIVER_CONFIG LYT.ReminderConfig -> do
      handleConfigUpdateViaJson SQRMC.findAllByMerchantOpCityId (DynamicLogic.deleteConfigHashKey (cast merchantOpCityId) (LYT.DRIVER_CONFIG LYT.ReminderConfig)) SQRMC.updateByPrimaryKey (cast merchantOpCityId)
    LYT.DRIVER_CONFIG LYT.RideEditChargeConfig -> do
      handleConfigUpdateViaJson RECC.findAllCurrent (DynamicLogic.deleteConfigHashKey (cast merchantOpCityId) (LYT.DRIVER_CONFIG LYT.RideEditChargeConfig)) SQRECC.updateByPrimaryKey (cast merchantOpCityId)
    LYT.DRIVER_CONFIG LYT.CoinsConfig -> do
      handleConfigUpdateViaJson SQCC.findAllByMerchantOptCityId (DynamicLogic.deleteConfigHashKey (cast merchantOpCityId) (LYT.DRIVER_CONFIG LYT.CoinsConfig)) SQCC.updateByPrimaryKey (cast merchantOpCityId)
    LYT.UI_DRIVER dt pt -> do
      let uiConfigReq = LYT.UiConfigRequest {os = dt, platform = pt, merchantId = maybe "" getId mbMerchantId, city = opCity, language = Nothing, bundle = Nothing, toss = Nothing}
      handleConfigUpdateWithExtraDimensionsUi SQU.findUIConfig (SCU.clearCache (cast merchantOpCityId) dt pt) SCU.updateByPrimaryKey (cast merchantOpCityId) uiConfigReq concludeReq.version concludeReq.domain
    _ -> throwError $ InvalidRequest $ "Logic Domain not supported" <> show concludeReq.domain
  where
    convertToConfigWrapper :: [a] -> [LYT.Config a]
    convertToConfigWrapper configs =
      zipWith
        (\id cfg -> cfg {LYT.identifier = id})
        [0 ..]
        (map (\cfg -> LYT.Config {config = cfg, extraDimensions = Nothing, identifier = 0}) configs)

    applyPatchToConfig :: forall b m. (FromJSON b, MonadFlow m, ToJSON b) => [LYT.Config b] -> m [LYT.Config b]
    applyPatchToConfig = applyLogicsToConfig baseLogics

    applyLogicsToConfig :: forall b m. (FromJSON b, MonadFlow m, ToJSON b) => [A.Value] -> [LYT.Config b] -> m [LYT.Config b]
    applyLogicsToConfig logics configWrapper = do
      patchedConfigs <- mapM (LYTU.runLogics logics) configWrapper
      mapM
        ( \resp ->
            case (A.fromJSON (resp.result) :: A.Result (LYT.Config b)) of
              A.Success cfg -> do
                logDebug $ "ConfigPilot write path: successfully applied JSON patch to config. Output: " <> decodeUtf8 (A.encode cfg.config)
                pure cfg
              A.Error e -> do
                logDebug $ "ConfigPilot write path: error applying JSON patch to config. Error: " <> show e
                throwError $ InvalidRequest $ "Error occurred while applying JSON patch to the config. " <> show e
        )
        patchedConfigs

    getConfigsToUpdate :: (MonadFlow m, Eq a, Show a, FromJSON a, ToJSON a) => [LYT.Config a] -> [LYT.Config a] -> m [a]
    getConfigsToUpdate configWrapper cfgs = do
      let sortedCfgs = sortOn LYT.identifier cfgs
      pure $
        catMaybes $
          zipWith
            ( \cfg1 cfg2 ->
                if cfg1.identifier == cfg2.identifier && cfg1.config /= cfg2.config
                  then Just cfg2.config
                  else Nothing
            )
            configWrapper
            sortedCfgs

    handleConfigUpdate ::
      (MonadFlow m, FromJSON a, ToJSON a, Eq a, Show a) =>
      (Id MerchantOperatingCity -> m [a]) -> -- Fetch function
      m () -> -- Cache clearing function
      (a -> m ()) -> -- Update function
      Id MerchantOperatingCity ->
      m ()
    handleConfigUpdate fetchFunc clearCacheFunc updateFunc merchantOpCityId' = do
      configs <- fetchFunc merchantOpCityId'
      let configWrapper = convertToConfigWrapper configs
      patchedConfigs <- applyPatchToConfig configWrapper
      configsToUpdate <- getConfigsToUpdate configWrapper patchedConfigs
      mapM_ updateFunc configsToUpdate
      clearCacheFunc

    handleConfigUpdateWithExtraDimensions ::
      (MonadFlow m, FromJSON a, ToJSON a, Eq a, Show a) =>
      (Maybe Int -> Maybe Int -> Id MerchantOperatingCity -> m [a]) -> -- Fetch function
      m () -> -- Cache clearing function
      (a -> m ()) -> -- Update function
      Id MerchantOperatingCity ->
      m ()
    handleConfigUpdateWithExtraDimensions fetchFunc clearCacheFunc updateFunc merchantOpCityId' = do
      configs <- fetchFunc Nothing Nothing merchantOpCityId'
      let configWrapper = convertToConfigWrapper configs
      patchedConfigs <- applyPatchToConfig configWrapper
      configsToUpdate <- getConfigsToUpdate configWrapper patchedConfigs
      mapM_ updateFunc configsToUpdate
      clearCacheFunc

    handleConfigUpdateWithExtraDimensionsUi ::
      (MonadFlow m, LYTBF.BeamFlow m r) =>
      (LYT.UiConfigRequest -> Id MerchantOperatingCity -> m (Maybe DTU.UiDriverConfig)) -> -- Fetch function
      m () -> -- Cache clearing function
      (DTU.UiDriverConfig -> m ()) -> -- Update function
      Id MerchantOperatingCity ->
      LYT.UiConfigRequest ->
      Kernel.Prelude.Int ->
      LYT.LogicDomain ->
      m ()
    handleConfigUpdateWithExtraDimensionsUi fetchFunc clearCacheFunc updateFunc merchantOpCityId' uiConfigReq' version domain = do
      uiConfig :: DTU.UiDriverConfig <- fetchFunc uiConfigReq' merchantOpCityId' >>= fromMaybeM (InvalidRequest "No default found for UiDriverConfig")
      let configWrapper = convertToConfigWrapper [uiConfig.config]
      patchedConfigs <- applyPatchToConfig configWrapper
      let extractedPatchedConfigElement :: [Value] = fmap LYTC.config patchedConfigs
      appDynamicLogicElement <- LTSQADLE.findByPrimaryKey domain 0 version >>= fromMaybeM (InvalidRequest $ "No AppDynamicLogicElement found for domain " <> show domain <> " and version " <> show version)
      let updatedAppDynamicLogicElement :: LYTADLE.AppDynamicLogicElement = appDynamicLogicElement {LYTADLE.patchedElement = listToMaybe extractedPatchedConfigElement}
      configsToUpdate <- getConfigsToUpdate configWrapper patchedConfigs
      let configsToUpdate' :: [DTU.UiDriverConfig] = zipWith (\cfg newConfig -> cfg {DTU.config = newConfig}) [uiConfig] configsToUpdate
      LTSQADLE.updateByPrimaryKey updatedAppDynamicLogicElement
      LTSCADLE.clearCache domain
      mapM_ updateFunc configsToUpdate'
      clearCacheFunc

    normalizeMaybeFetch :: (MonadFlow m, FromJSON a, ToJSON a, Eq a, Show a) => (Id MerchantOperatingCity -> m (Maybe a)) -> Id MerchantOperatingCity -> m [a]
    normalizeMaybeFetch fetchFunc merchantOpCityId' = do
      result <- fetchFunc merchantOpCityId'
      pure $ maybeToList result

    -- For configs that do not derive Eq (compared via their JSON encoding instead).
    handleConfigUpdateViaJson ::
      (MonadFlow m, FromJSON a, ToJSON a) =>
      (Id MerchantOperatingCity -> m [a]) ->
      m () ->
      (a -> m ()) ->
      Id MerchantOperatingCity ->
      m ()
    handleConfigUpdateViaJson fetchFunc clearCacheFunc updateFunc merchantOpCityId' = do
      configs <- fetchFunc merchantOpCityId'
      let configWrapper = convertToConfigWrapper configs
      patchedConfigs <- applyPatchToConfig configWrapper
      configsToUpdateRes <- getConfigsToUpdateViaJson configWrapper patchedConfigs
      mapM_ updateFunc configsToUpdateRes
      clearCacheFunc

    getConfigsToUpdateViaJson :: (MonadFlow m, FromJSON a, ToJSON a) => [LYT.Config a] -> [LYT.Config a] -> m [a]
    getConfigsToUpdateViaJson configWrapper cfgs = do
      let sortedCfgs = sortOn LYT.identifier cfgs
      pure $
        catMaybes $
          zipWith
            ( \cfg1 cfg2 ->
                if cfg1.identifier == cfg2.identifier && A.toJSON cfg1.config /= A.toJSON cfg2.config
                  then Just cfg2.config
                  else Nothing
            )
            configWrapper
            sortedCfgs

getTSServiceUrl :: (CoreMetrics m, MonadFlow m, CPT.HasTSServiceConfig m r) => m BaseUrl
getTSServiceUrl = do
  tsServiceConfig <- asks (.tsServiceConfig)
  pure tsServiceConfig.url

-- | Map a LogicDomain's generic inner ConfigType to the driver-specific config-pilot cache
-- ConfigType (i.e. what 'getConfigType' returns for that config's dimensions). Identity for
-- configs whose cache type is already un-suffixed. Used at the dynamic invalidation sites in
-- Domain.Action.Dashboard.Management.NammaTag, where only the generic runtime ConfigType is
-- available; passing the generic value straight to invalidateConfigInMem misses the suffixed
-- Redis bucket.
toCacheConfigType :: LYT.ConfigType -> LYT.ConfigType
toCacheConfigType cfgType = case cfgType of
  LYT.Translation -> LYT.TranslationDriver
  LYT.IssueConfig -> LYT.IssueConfigDriver
  LYT.MerchantServiceUsageConfig -> LYT.MerchantServiceUsageConfigDriver
  LYT.MerchantServiceConfig -> LYT.MerchantServiceConfigDriver
  other -> other

invalidateConfigCaches :: (MonadFlow m, CacheFlow m r, CoreMetrics m, HasInMemEnv r) => LYT.ConfigType -> m ()
invalidateConfigCaches cfgType = invalidateConfigsInMem (cacheConfigTypesToInvalidate cfgType)

cacheConfigTypesToInvalidate :: LYT.ConfigType -> [LYT.ConfigType]
cacheConfigTypesToInvalidate cfgType = case toCacheConfigType cfgType of
  LYT.DocumentVerificationConfig -> [LYT.DocumentVerificationConfig, LYT.FleetOwnerDocumentVerificationConfig]
  other -> [other]
