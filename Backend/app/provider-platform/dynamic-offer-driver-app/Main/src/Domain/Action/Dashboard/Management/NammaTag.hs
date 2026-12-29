{-# OPTIONS_GHC -O0 #-}
{-# OPTIONS_GHC -Wno-deprecations #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Domain.Action.Dashboard.Management.NammaTag
  ( postNammaTagTagCreate,
    postNammaTagTagVerify,
    postNammaTagTagUpdate,
    deleteNammaTagTagDelete,
    getNammaTagTagAll,
    getNammaTagTagDetails,
    getNammaTagQueryDetails,
    postNammaTagQueryCreate,
    postNammaTagQueryUpdate,
    deleteNammaTagQueryDelete,
    postNammaTagAppDynamicLogicVerify,
    getNammaTagAppDynamicLogic,
    postNammaTagRunJob,
    postNammaTagTimeBoundsCreate,
    deleteNammaTagTimeBoundsDelete,
    getNammaTagAppDynamicLogicGetLogicRollout,
    postNammaTagAppDynamicLogicUpsertLogicRollout,
    postNammaTagAppDynamicLogicBulkUpsertLogicRollout,
    postNammaTagAppDynamicLogicUpdateExperimentGroup,
    getNammaTagAppDynamicLogicExperimentGroups,
    getNammaTagTimeBounds,
    getNammaTagAppDynamicLogicVersions,
    getNammaTagAppDynamicLogicWindowConfig,
    getNammaTagAppDynamicLogicDomains,
    getNammaTagAppDynamicLogicDomainsAndEvents,
    getNammaTagAppDynamicLogicGetDomainSchema,
    getNammaTagQueryAll,
    postNammaTagConfigPilotGetVersion,
    postNammaTagConfigPilotGetConfig,
    postNammaTagConfigPilotCreateUiConfig,
    getNammaTagConfigPilotAllConfigs,
    getNammaTagConfigPilotConfigDetails,
    getNammaTagConfigPilotGetTableData,
    getNammaTagConfigPilotGetTableDataFromDB,
    getNammaTagConfigPilotAlwaysOnList,
    postNammaTagConfigPilotActionChange,
    getNammaTagConfigPilotAllUiConfigs,
    getNammaTagConfigPilotUiConfigDetails,
    getNammaTagConfigPilotGetUiTableData,
    postNammaTagConfigPilotGetPatchedElement,
    postNammaTagConfigPilotGetConfigWithDimensions,
    getNammaTagConfigPilotGetDimensionSchema,
    postNammaTagConfigPilotCreateRow,
    postNammaTagConfigPilotVerify,
    postNammaTagConfigPilotUpsertLogicRollout,
    postNammaTagConfigPilotRolloutAction,
    getNammaTagBehaviorVisibility,
    getNammaTagBehaviorStatus,
    postNammaTagBehaviorEnable,
    postNammaTagBehaviorDisable,
    postNammaTagBehaviorMarkCanonical,
    getNammaTagChakraRuns,
    getNammaTagChakraRun,
    postNammaTagChakraJobsReschedule,
    postNammaTagChakraJobsCancel,
    postNammaTagChakraJobsDelete,
    getNammaTagChakraJobsUpcoming,
  )
where

import qualified ConfigPilotFrontend.Flow as CPF
import qualified ConfigPilotFrontend.Types as CPT
import qualified Data.Aeson as A
import qualified Data.Aeson.Key as AK
import qualified Data.Aeson.KeyMap as AKM
import qualified Data.Aeson.Types as AT
import qualified Data.ByteString.Lazy as BSL
import Data.Default.Class (Default (..))
import qualified Data.List as DL
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as Map
import Data.Singletons
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TE
import Data.Time (UTCTime (..), fromGregorian)
import qualified Domain.Types.Coins.CoinsConfig as DCC
import qualified Domain.Types.DocumentFieldConstraints as DDFC
import qualified Domain.Types.DocumentVerificationConfig as DDVC
import qualified Domain.Types.DocumentVerificationStagesConfig as DDVSC
import qualified Domain.Types.DriverBlockReason as DDBR
import qualified Domain.Types.DriverPoolConfig as DTD
import qualified Domain.Types.Exophone as DTEXO
import qualified Domain.Types.FleetOwnerDocumentVerificationConfig as DFODVC
import qualified Domain.Types.FleetOwnership as DFO
import qualified Domain.Types.GoHomeConfig as DGHC
import qualified "beckn-spec" Domain.Types.Invoice as DTI
import qualified Domain.Types.LeaderBoardConfigs as DLBC
import qualified Domain.Types.Merchant
import qualified Domain.Types.MerchantMessage as DTM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.MerchantPushNotification as DTPN
import qualified Domain.Types.MerchantServiceUsageConfig as DMSUC
import qualified Domain.Types.Overlay as DTOVL
import qualified Domain.Types.PayoutConfig as DTP
import qualified Domain.Types.Person as DP
import qualified Domain.Types.ReminderConfig as DRMC
import qualified Domain.Types.RideEditChargeConfig as DRECC
import qualified Domain.Types.RideFeedbackConfig as DRFCfg
import qualified Domain.Types.RideRelatedNotificationConfig as DTRN
import qualified Domain.Types.ScheduledPayoutConfig as DSPC
import qualified Domain.Types.Translations as DTTR
import qualified Domain.Types.TransporterConfig as DTT
import Domain.Types.UiDriverConfig (UiDriverConfig (..))
import qualified Domain.Types.UiDriverConfig as DTDC
import qualified Domain.Types.VehicleCategory as DVehCat
import qualified Domain.Types.Yudhishthira
import qualified Environment
import EulerHS.Prelude hiding (id)
import qualified "shared-services" IssueManagement.Domain.Types.Issue.IssueConfig as DIC
import qualified "shared-services" IssueManagement.Storage.Queries.Issue.IssueConfig as SQICfg
import Kernel.External.Types (Language (ENGLISH))
import qualified Kernel.Prelude as Prelude
import qualified Kernel.Storage.InMem as IM
import qualified Kernel.Types.APISuccess
import qualified Kernel.Types.Beckn.Context
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified Lib.BehaviorEngine.Types as BET
import qualified Lib.BehaviorTracker.Types as BTT
import Lib.ConfigPilot.Interface.Getter (invalidateConfigInMem)
import Lib.ConfigPilot.Interface.Types (getConfig, getOneConfig)
import qualified Lib.Finance.Domain.Types.Account as FAccount
import qualified Lib.Finance.Domain.Types.FinanceAccountConfig as DFAC
import qualified Lib.Finance.Invoice.RenderTemplate as FRT
import qualified Lib.Finance.Storage.Queries.FinanceAccountConfig as QFAC
import qualified Lib.Scheduler.JobStorageType.DB.Queries as QDBJ
import Lib.Scheduler.Types (AnyJob (..))
import qualified Lib.Scheduler.Types as Fields
import qualified Lib.Yudhishthira.Event.KaalChakra.Internal as Fields
import qualified Lib.Yudhishthira.Event.KaalChakra.JobControl as ChakraJobControl
import qualified Lib.Yudhishthira.Flow.Dashboard as YudhishthiraFlow
import Lib.Yudhishthira.SchemaTH
import Lib.Yudhishthira.SchemaUtils
import qualified Lib.Yudhishthira.Storage.CachedQueries.AppDynamicLogicElement as CADLE
import qualified Lib.Yudhishthira.Storage.CachedQueries.AppDynamicLogicRollout as CADLR
import qualified Lib.Yudhishthira.Storage.Queries.NammaTagTriggerV2 as QNammaTagTriggerV2
import qualified Lib.Yudhishthira.Storage.Queries.NammaTagV2 as QNammaTagV2
import qualified Lib.Yudhishthira.Storage.Queries.TagActionNotificationConfig as SQTANC
import qualified Lib.Yudhishthira.Tools.Utils as LYTU
import qualified Lib.Yudhishthira.Types as AppDynamicLogicResp (AppDynamicLogicResp (..))
import qualified Lib.Yudhishthira.Types as LYT
import qualified Lib.Yudhishthira.Types.AppDynamicLogicElement as Fields
import qualified Lib.Yudhishthira.Types.AppDynamicLogicRollout as LYTADLR
import qualified Lib.Yudhishthira.Types.Common as C
import qualified Lib.Yudhishthira.Types.KaalChakraJobRun as DKCJR
import qualified Lib.Yudhishthira.Types.NammaTagTriggerV2 as Fields
import qualified Lib.Yudhishthira.Types.NammaTagV2
import qualified Lib.Yudhishthira.Types.TagActionNotificationConfig as DTANC
import qualified Lib.Yudhishthira.TypesTH as YTH
import SharedLogic.Allocator (AllocatorJobType (..))
import qualified SharedLogic.BehaviourManagement.EventsWindow as BEWindow
import qualified SharedLogic.BehaviourManagement.LowRating as BLowRating
import qualified SharedLogic.BehaviourManagement.Packs as BPacks
import qualified SharedLogic.BehaviourManagement.Visibility as BehaviorVisibility
import SharedLogic.CancellationFault (FaultVerdict, FaultVerdictData)
import SharedLogic.DriverOnboarding.DocConfigs (rejectTakeoverPhotoConfig)
import SharedLogic.DriverPool.Config (Config (..))
import SharedLogic.DriverPool.Types
import SharedLogic.DynamicPricing
import qualified SharedLogic.Finance.AccountConfigRules as SFAR
import qualified SharedLogic.Finance.Wallet as Wallet
import qualified SharedLogic.Finance.WalletAccount as WalletAccount
import qualified SharedLogic.KaalChakra.Chakras as Chakras
import SharedLogic.Merchant
import qualified SharedLogic.RideEditCharge as SREC
import qualified SharedLogic.RideFeedback.Context as SRFC
import qualified SharedLogic.RideFeedback.Selection as SRFS
import qualified SharedLogic.RideFeedback.Validation as SRFV
import Storage.Beam.SchedulerJob ()
import qualified Storage.CachedQueries.DocumentVerificationConfig as CQDVC
import qualified Storage.CachedQueries.DriverBlockReason as CQDBR
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import qualified Storage.CachedQueries.Merchant.MerchantPushNotification as CQMPN
import qualified Storage.CachedQueries.Merchant.Overlay as CQOverlay
import qualified Storage.CachedQueries.UiDriverConfig as QUiConfig
import qualified Storage.CachedQueries.VehicleServiceTier as CQVST
import Storage.ConfigPilot.Config.CoinsConfig (CoinsConfigDimensions (..))
import Storage.ConfigPilot.Config.DocumentVerificationConfig (DocumentVerificationConfigDimensions (..))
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
import Storage.ConfigPilot.Config.RideFeedbackConfig (RideFeedbackConfigDimensions (..), findAllCurrent)
import Storage.ConfigPilot.Config.RideRelatedNotificationConfig (RideRelatedNotificationConfigDimensions (..))
import Storage.ConfigPilot.Config.ScheduledPayoutConfig (ScheduledPayoutConfigDimensions (..))
import Storage.ConfigPilot.Config.TagActionNotificationConfig (TagActionNotificationConfigDimensions (..))
import Storage.ConfigPilot.Config.Translation (TranslationDimensions (..))
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import Storage.ConfigPilot.Config.UiDriverConfig (UiDriverConfigDimensions (..))
import qualified Storage.Queries.Coins.CoinsConfig as SQCCfg
import qualified Storage.Queries.DocumentVerificationConfig as SQDVC
import qualified Storage.Queries.DriverBlockReason as QDBR
import qualified Storage.Queries.DriverPoolConfig as SQDPC
import qualified Storage.Queries.Exophone as SQEXO
import qualified Storage.Queries.FleetOwnerDocumentVerificationConfig as SQFODVC
import qualified Storage.Queries.GoHomeConfig as SQGHC
import qualified Storage.Queries.LeaderBoardConfigs as SQLBC
import qualified Storage.Queries.MerchantMessage as SQMM
import qualified Storage.Queries.MerchantPushNotification as SQMPN
import qualified Storage.Queries.MerchantServiceConfigExtra as SQMSCE
import qualified Storage.Queries.MerchantServiceUsageConfig as SQMSUC
import qualified Storage.Queries.Overlay as SQOVL
import qualified Storage.Queries.PayoutConfig as SQPC
import qualified Storage.Queries.ReminderConfig as SQRMC
import qualified Storage.Queries.RideEditChargeConfig as SQRECC
import qualified Storage.Queries.RideFeedbackConfig as SQRFCfg
import qualified Storage.Queries.RideRelatedNotificationConfig as SQRRNC
import qualified Storage.Queries.ScheduledPayoutConfig as SQSPC
import qualified Storage.Queries.Translations as SQTR
import qualified Storage.Queries.TranslationsExtra as SQTRE
import qualified Storage.Queries.TransporterConfig as SQTC
import qualified Storage.Queries.UiDriverConfig as SQU
import qualified Tools.ConfigPilot as TC
import qualified Tools.DynamicLogic as TDL
import Tools.Error (RideFeedbackError (..))

instance YTH.GenericDefaults DDVC.FieldInfo where
  genDef _ =
    [ DDVC.FieldInfo
        { DDVC._type = DDVC.FieldText,
          DDVC.description = Just "defaultText",
          DDVC.descriptionUrl = Just "defaultText",
          DDVC.dropdownValues = Just ["defaultText"],
          DDVC.fields = Nothing,
          DDVC.isMandatory = True,
          DDVC.isUnique = Just False,
          DDVC.name = "defaultText",
          DDVC.placeholder = Just "defaultText",
          DDVC.regexValidation = Just "defaultText",
          DDVC.requestKey = Just "defaultText",
          DDVC.hint = Just "defaultText",
          DDVC.fieldConstraints = Just (DDFC.TextConstraints {DDFC.autoCaseCorrect = Just DDFC.Upper, DDFC.trimSpaces = Just True, DDFC.removeCharacters = Just ["defaultText"], DDFC.minLength = Just 1, DDFC.maxLength = Just 64, DDFC.partSeparator = Just "-"}),
          DDVC.images = Just [DDVC.ImageInfo {DDVC.title = "defaultText", DDVC.text = Just "defaultText", DDVC.imageUrl = Just "defaultUrl"}]
        }
    ]

instance YTH.GenericDefaults DFO.OnboardingType where
  genDef _ = [DFO.individualBaseOnboardingType]

instance YTH.GenericDefaults DDVSC.MediaInfo where
  genDef _ =
    [ DDVSC.MediaInfo
        { DDVSC.title = "defaultText",
          DDVSC.description = Just "defaultText",
          DDVSC.url = Just "defaultUrl",
          DDVSC.thumbnailUrl = Just "defaultUrl"
        }
    ]

$(YTH.generateGenericDefault ''DTP.PayoutConfig)
$(YTH.generateGenericDefault ''DTRN.RideRelatedNotificationConfig)
$(YTH.generateGenericDefault ''DTT.TransporterConfig) -- TODO ERROR
$(YTH.generateGenericDefault ''DTM.MerchantMessage) -- TODO ERROR
$(YTH.generateGenericDefault ''DTPN.MerchantPushNotification)

$(YTH.generateGenericDefault ''DTD.DriverPoolConfig)
$(YTH.generateGenericDefault ''DMSUC.MerchantServiceUsageConfig)
$(YTH.generateGenericDefault ''DDVC.DocumentVerificationConfig)
$(YTH.generateGenericDefault ''DDVSC.DocumentVerificationStagesConfig)
$(YTH.generateGenericDefault ''DGHC.GoHomeConfig)
$(YTH.generateGenericDefault ''DLBC.LeaderBoardConfigs)
$(YTH.generateGenericDefault ''DRMC.ReminderConfig)
$(YTH.generateGenericDefault ''DSPC.ScheduledPayoutConfig)
$(YTH.generateGenericDefault ''DTANC.TagActionNotificationConfig)
$(YTH.generateGenericDefault ''DFODVC.FleetOwnerDocumentVerificationConfig)
$(YTH.generateGenericDefault ''DCC.CoinsConfig)
$(YTH.generateGenericDefault ''DRFCfg.RideFeedbackConfig)
$(YTH.generateGenericDefault ''DRECC.RideEditChargeConfig)
$(YTH.generateGenericDefault ''DFAC.FinanceAccountConfig)

$(genToSchema ''DTP.PayoutConfig)
$(genToSchema ''DTRN.RideRelatedNotificationConfig)
$(genToSchema ''DTT.TransporterConfig)
$(genToSchema ''DTPN.MerchantPushNotification)
$(genToSchema ''DTD.DriverPoolConfig)
$(genToSchema ''DMSUC.MerchantServiceUsageConfig)
$(genToSchema ''DDVC.DocumentVerificationConfig)
$(genToSchema ''DDVSC.DocumentVerificationStagesConfig)
$(genToSchema ''DGHC.GoHomeConfig)
$(genToSchema ''DLBC.LeaderBoardConfigs)
$(genToSchema ''DRMC.ReminderConfig)
$(genToSchema ''DSPC.ScheduledPayoutConfig)
$(genToSchema ''DTANC.TagActionNotificationConfig)
$(genToSchema ''DFODVC.FleetOwnerDocumentVerificationConfig)
$(genToSchema ''DCC.CoinsConfig)
$(genToSchema ''DRECC.RideEditChargeConfig)
$(genToSchema ''DFAC.FinanceAccountConfig)
$(genToSchema ''MerchantServiceConfigDimensions)
$(genToSchema ''TaggedDriverPoolInput)
$(genToSchema ''FaultVerdictData)
$(genToSchema ''DynamicPricingData)
$(genToSchema ''FRT.InvoiceContext)

instance Default FRT.InvoiceContext where
  def =
    FRT.InvoiceContext
      { invoiceNumber = "",
        referenceInvoiceNumber = Nothing,
        issuedAt = UTCTime (fromGregorian 1970 1 1) 0,
        dueAt = Nothing,
        invoiceType = DTI.Ride,
        language = ENGLISH,
        currency = INR,
        currencyCode = "",
        merchantId = "",
        merchantShortId = "",
        paymentMode = Nothing,
        hasAdjustments = False,
        issuedToName = Nothing,
        issuedToAddress = Nothing,
        issuedToGstin = Nothing,
        supplierName = Nothing,
        supplierAddress = Nothing,
        supplierGSTIN = Nothing,
        supplierTaxNo = Nothing,
        issuedByName = Nothing,
        issuedByAddress = Nothing,
        merchantGstin = Nothing,
        sellerTradeName = Nothing,
        mbRecipientBusinessId = Nothing,
        mbSellerBusinessId = Nothing,
        mbSellerVatNumber = Nothing,
        logoUrl = Nothing,
        appName = Nothing,
        periodStart = Nothing,
        periodEnd = Nothing,
        taxTxnRate = Nothing,
        taxTxnGstRate = Nothing,
        taxTxnCgstRate = Nothing,
        taxTxnSgstRate = Nothing,
        taxTxnIgstRate = Nothing,
        cardBrand = Nothing,
        cardLastFour = Nothing,
        subtotal = 0,
        totalAmount = 0,
        igstAmount = Nothing,
        cgstAmount = Nothing,
        sgstAmount = Nothing,
        igstRate = Nothing,
        cgstRate = Nothing,
        sgstRate = Nothing,
        qrImageDataUri = Nothing,
        reverseCharge = Nothing,
        ecoName = Nothing,
        ecoAddress = Nothing,
        ecoGstin = Nothing,
        hsnSacCode = Nothing,
        placeOfSupply = Nothing,
        categoryOfServices = Nothing,
        signatureImageUrl = Nothing,
        cityState = Nothing,
        lineItems = []
      }

instance Default FRT.RenderLineItem where
  def =
    FRT.RenderLineItem
      { description = "",
        descriptionType = Nothing,
        amount = 0,
        taxAmount = 0,
        groupId = Nothing,
        isExternalCharge = False,
        itemType = Nothing,
        language = ENGLISH
      }

postNammaTagTagCreate :: (Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> LYT.CreateNammaTagRequest -> Environment.Flow LYT.CreateNammaTagResponse)
postNammaTagTagCreate merchantShortId opCity req = do
  merchantOperatingCity <- CQMOC.findByMerchantShortIdAndCity merchantShortId opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> merchantShortId.getShortId <> " ,city: " <> show opCity)
  defaultRunResult <- runAgainstDefault
  void $ YudhishthiraFlow.postTagCreate (cast merchantOperatingCity.id) req
  pure defaultRunResult
  where
    runAgainstDefault = do
      case req of
        LYT.ApplicationTag LYT.NammaTagApplication {..} -> do
          case tagRule of
            C.RuleEngine rule -> do
              unless (length tagStages == length (NE.nub tagStages)) $
                throwError (InvalidRequest "Tag stages should be unique")
              createTagResponses <- forM tagStages \event -> do
                let defVal = C.getLogicInputDef event
                case defVal of
                  Nothing -> throwError $ InvalidRequest "No data supplied and failed to get default for the specified event, check if `getLogicInputDef` is defined for your event in `instance YTC.LogicInputLink YA.ApplicationEvent`"
                  Just defaultVal -> do
                    result <- YudhishthiraFlow.verifyDynamicLogic tagPossibleValues [rule] defaultVal
                    pure $ LYT.ApplicationTagRes (LYT.CreateNammaApplicationTagResponse result defaultVal)
              pure $ LYT.CreateNammaTagResponse {results = createTagResponses}
            _ -> throwError $ InvalidRequest "LLMContext not supported yet"
        _ -> pure $ LYT.CreateNammaTagResponse {results = NE.singleton LYT.Success}

postNammaTagTagUpdate :: (Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> LYT.UpdateNammaTagRequest -> Environment.Flow Kernel.Types.APISuccess.APISuccess)
postNammaTagTagUpdate merchantShortId opCity req = do
  merchantOperatingCity <- CQMOC.findByMerchantShortIdAndCity merchantShortId opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> merchantShortId.getShortId <> " ,city: " <> show opCity)
  YudhishthiraFlow.postTagUpdate (cast merchantOperatingCity.id) req

postNammaTagTagVerify :: (Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> LYT.VerifyNammaTagRequest -> Environment.Flow LYT.VerifyNammaTagResponse)
postNammaTagTagVerify merchantShortId opCity LYT.VerifyNammaTagRequest {..} = do
  merchantOperatingCity <- CQMOC.findByMerchantShortIdAndCity merchantShortId opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> merchantShortId.getShortId <> " ,city: " <> show opCity)
  let merchantOpCityId = cast merchantOperatingCity.id
  case source of
    LYT.Application tagStage -> do
      let val =
            if useDefaultData
              then C.getLogicInputDef tagStage
              else logicData <|> C.getLogicInputDef tagStage
      case val of
        Just value -> do
          -- validating data provided gets parsed to Stage InputData type.
          validateInputType tagStage value
          result <- YudhishthiraFlow.verifyEventLogic merchantOpCityId tagStage [logic] value
          pure $ LYT.VerifyNammaTagResponse {executionResult = result, dataUsed = value}
        Nothing -> throwError $ InvalidRequest "No data supplied and failed to get default for the specified event, check if `getLogicInputDef` is defined for your event in `instance YTC.LogicInputLink YA.ApplicationEvent`"
    _ -> do
      throwError $ InvalidRequest $ "Available only for Application events currenlty"
  where
    validateInputType tagStage value =
      case tagStage of
        LYT.Search -> do
          _ :: Domain.Types.Yudhishthira.TagData <- parseOrThrowError value
          pure ()
        LYT.RideEnd -> do
          _ :: Domain.Types.Yudhishthira.EndRideTagData <- parseOrThrowError value
          pure ()
        _ -> throwError $ InvalidRequest $ "Only supported for Search and RideEnd events for now"

    parseOrThrowError value =
      case A.fromJSON value of
        A.Success res -> pure res
        A.Error err -> throwError $ InvalidRequest $ show err

deleteNammaTagTagDelete :: (Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> Prelude.Text -> Environment.Flow Kernel.Types.APISuccess.APISuccess)
deleteNammaTagTagDelete merchantShortId opCity tagName = do
  merchantOperatingCity <- CQMOC.findByMerchantShortIdAndCity merchantShortId opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> merchantShortId.getShortId <> " ,city: " <> show opCity)
  YudhishthiraFlow.deleteTag (cast merchantOperatingCity.id) tagName

getNammaTagTagAll :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> Environment.Flow [LYT.NammaTagDetailsResp]
getNammaTagTagAll merchantShortId opCity = do
  merchantOperatingCity <- CQMOC.findByMerchantShortIdAndCity merchantShortId opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> merchantShortId.getShortId <> " ,city: " <> show opCity)
  let mocId = cast merchantOperatingCity.id
  tags <- QNammaTagV2.findAllByMerchantOperatingCityId mocId
  allTriggers <- QNammaTagTriggerV2.findAllByMerchantOperatingCityId mocId
  let triggerMap = Map.fromListWith (++) [(t.tagName, [t.event]) | t <- allTriggers]
  return $ map (\tag -> mkNammaTagDetailsResp tag (fromMaybe [] (Map.lookup tag.name triggerMap)) Map.empty) tags

getNammaTagTagDetails :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> Prelude.Text -> Environment.Flow LYT.NammaTagDetailsResp
getNammaTagTagDetails merchantShortId opCity tagName = do
  merchantOperatingCity <- CQMOC.findByMerchantShortIdAndCity merchantShortId opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> merchantShortId.getShortId <> " ,city: " <> show opCity)
  let mocId = cast merchantOperatingCity.id
  tag <- QNammaTagV2.findByPrimaryKey mocId tagName >>= fromMaybeM (InvalidRequest $ "NammaTag not found: " <> tagName)
  triggers <- QNammaTagTriggerV2.findAllByMerchantOperatingCityIdAndTagName mocId tagName
  let events = map (.event) triggers
      inputDataMap = Map.fromList $ map (\e -> (show e, C.getLogicInputDef e)) events
  return $ mkNammaTagDetailsResp tag events inputDataMap

-- ChakraQueries are global (not merchant-scoped), so merchant/city params are intentionally unused
getNammaTagQueryDetails :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> LYT.Chakra -> Prelude.Text -> Environment.Flow LYT.ChakraQueriesAPIEntity
getNammaTagQueryDetails _merchantShortId _opCity chakra queryName = YudhishthiraFlow.getChakraQueryDetails chakra queryName

postNammaTagQueryCreate :: (Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> LYT.ChakraQueriesAPIEntity -> Environment.Flow Kernel.Types.APISuccess.APISuccess)
postNammaTagQueryCreate merchantShortId opCity req = do
  merchantOperatingCity <- CQMOC.findByMerchantShortIdAndCity merchantShortId opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> merchantShortId.getShortId <> " ,city: " <> show opCity)
  YudhishthiraFlow.postQueryCreate (cast merchantOperatingCity.id) req

postNammaTagQueryUpdate :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> LYT.ChakraQueryUpdateReq -> Environment.Flow Kernel.Types.APISuccess.APISuccess
postNammaTagQueryUpdate merchantShortId opCity req = do
  merchantOperatingCity <- CQMOC.findByMerchantShortIdAndCity merchantShortId opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> merchantShortId.getShortId <> " ,city: " <> show opCity)
  YudhishthiraFlow.postQueryUpdate (cast merchantOperatingCity.id) req

deleteNammaTagQueryDelete :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> LYT.ChakraQueryDeleteReq -> Environment.Flow Kernel.Types.APISuccess.APISuccess
deleteNammaTagQueryDelete _merchantShortId _opCity = YudhishthiraFlow.queryDelete

postNammaTagAppDynamicLogicVerify :: (Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> LYT.AppDynamicLogicReq -> Environment.Flow LYT.AppDynamicLogicResp)
postNammaTagAppDynamicLogicVerify merchantShortId opCity req = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  let mbMerchantId = Just $ cast merchant.id
  -- Behaviour rulebook settings (TIME, or EVENTS with X) are checked before anything is saved,
  -- on dry runs too, against this city's window size; the library saves it with the rules.
  BEWindow.validateWindowSettings merchantOpCityId req
  resp <- case req.domain of
    LYT.POOLING -> do
      driversData :: [DriverPoolWithActualDistResult] <- mapM (YudhishthiraFlow.createLogicData def . Just) req.inputData
      YudhishthiraFlow.verifyAndUpdateDynamicLogic mbMerchantId (cast merchantOpCityId) (Proxy :: Proxy TaggedDriverPoolInput) req (TaggedDriverPoolInput driversData False 0 (Just 0) Nothing Nothing Nothing Nothing)
    LYT.DYNAMIC_PRICING_UNIFIED -> do
      logicData :: DynamicPricingData <- YudhishthiraFlow.createLogicData def (Prelude.listToMaybe req.inputData)
      YudhishthiraFlow.verifyAndUpdateDynamicLogic mbMerchantId (cast merchantOpCityId) (Proxy :: Proxy DynamicPricingResult) req logicData
    LYT.GPS_TOLL_BEHAVIOR -> do
      logicData :: BTT.BehaviorSnapshot <- YudhishthiraFlow.createLogicData def (Prelude.listToMaybe req.inputData)
      YudhishthiraFlow.verifyAndUpdateDynamicLogic mbMerchantId (cast merchantOpCityId) (Proxy :: Proxy BET.OrchestratedOutput) req logicData
    LYT.CANCELLATION_RATE_BEHAVIOR -> do
      logicData :: BTT.BehaviorSnapshot <- YudhishthiraFlow.createLogicData def (Prelude.listToMaybe req.inputData)
      YudhishthiraFlow.verifyAndUpdateDynamicLogic mbMerchantId (cast merchantOpCityId) (Proxy :: Proxy BET.OrchestratedOutput) req logicData
    LYT.ISSUE_BREACH_BEHAVIOR -> do
      logicData :: BTT.BehaviorSnapshot <- YudhishthiraFlow.createLogicData def (Prelude.listToMaybe req.inputData)
      YudhishthiraFlow.verifyAndUpdateDynamicLogic mbMerchantId (cast merchantOpCityId) (Proxy :: Proxy BET.OrchestratedOutput) req logicData
    LYT.DRUNK_DRIVE_BEHAVIOR -> do
      logicData :: BTT.BehaviorSnapshot <- YudhishthiraFlow.createLogicData def (Prelude.listToMaybe req.inputData)
      YudhishthiraFlow.verifyAndUpdateDynamicLogic mbMerchantId (cast merchantOpCityId) (Proxy :: Proxy BET.OrchestratedOutput) req logicData
    LYT.TOLL_ISSUE_BEHAVIOR -> do
      logicData :: BTT.BehaviorSnapshot <- YudhishthiraFlow.createLogicData def (Prelude.listToMaybe req.inputData)
      YudhishthiraFlow.verifyAndUpdateDynamicLogic mbMerchantId (cast merchantOpCityId) (Proxy :: Proxy BET.OrchestratedOutput) req logicData
    LYT.AC_RESTRICTION_BEHAVIOR -> do
      logicData :: BTT.BehaviorSnapshot <- YudhishthiraFlow.createLogicData def (Prelude.listToMaybe req.inputData)
      YudhishthiraFlow.verifyAndUpdateDynamicLogic mbMerchantId (cast merchantOpCityId) (Proxy :: Proxy BET.OrchestratedOutput) req logicData
    LYT.PICKUP_STALL_BEHAVIOR -> do
      logicData :: BTT.BehaviorSnapshot <- YudhishthiraFlow.createLogicData def (Prelude.listToMaybe req.inputData)
      YudhishthiraFlow.verifyAndUpdateDynamicLogic mbMerchantId (cast merchantOpCityId) (Proxy :: Proxy BET.OrchestratedOutput) req logicData
    LYT.QUOTE_RESPONSE_BEHAVIOR -> do
      logicData :: BTT.BehaviorSnapshot <- YudhishthiraFlow.createLogicData def (Prelude.listToMaybe req.inputData)
      YudhishthiraFlow.verifyAndUpdateDynamicLogic mbMerchantId (cast merchantOpCityId) (Proxy :: Proxy BET.OrchestratedOutput) req logicData
    LYT.AUTO_ACCEPT_CANCELLATION_BEHAVIOR -> do
      logicData :: BTT.BehaviorSnapshot <- YudhishthiraFlow.createLogicData def (Prelude.listToMaybe req.inputData)
      YudhishthiraFlow.verifyAndUpdateDynamicLogic mbMerchantId (cast merchantOpCityId) (Proxy :: Proxy BET.OrchestratedOutput) req logicData
    LYT.RATING_BEHAVIOR -> do
      logicData :: BTT.BehaviorSnapshot <- YudhishthiraFlow.createLogicData def (Prelude.listToMaybe req.inputData)
      YudhishthiraFlow.verifyAndUpdateDynamicLogic mbMerchantId (cast merchantOpCityId) (Proxy :: Proxy BET.OrchestratedOutput) req logicData
    LYT.CANCELLATION_FAULT_VERDICT -> do
      logicData :: FaultVerdictData <- YudhishthiraFlow.createLogicData def (Prelude.listToMaybe req.inputData)
      YudhishthiraFlow.verifyAndUpdateDynamicLogic mbMerchantId (cast merchantOpCityId) (Proxy :: Proxy FaultVerdict) req logicData
    LYT.CONFIG LYT.DriverPoolConfig -> do
      logicData :: Config <- YudhishthiraFlow.createLogicData def (Prelude.listToMaybe req.inputData)
      YudhishthiraFlow.verifyAndUpdateDynamicLogic mbMerchantId (cast merchantOpCityId) (Proxy :: Proxy Config) req logicData
    LYT.DRIVER_CONFIG LYT.DriverPoolConfig -> do
      defaultConfig <- fromMaybeM (InvalidRequest "DriverPoolConfig config not found") (Prelude.listToMaybe $ YTH.genDef (Proxy @DTD.DriverPoolConfig))
      let configWrap = LYT.Config defaultConfig Nothing 1
      logicData :: (LYT.Config DTD.DriverPoolConfig) <- YudhishthiraFlow.createLogicData configWrap (Prelude.listToMaybe req.inputData)
      YudhishthiraFlow.verifyAndUpdateDynamicLogic mbMerchantId (cast merchantOpCityId) (Proxy :: Proxy (LYT.Config DTD.DriverPoolConfig)) req logicData
    LYT.UI_DRIVER dt pt -> do
      let uiConfigReq = LYT.UiConfigRequest {os = dt, platform = pt, merchantId = getId merchant.id, city = opCity, language = Nothing, bundle = Nothing, toss = Nothing}
      defaultConfig <- SQU.findUIConfig uiConfigReq merchantOpCityId >>= fromMaybeM (InvalidRequest "No default found for UiDriverConfig")
      let configWrap = LYT.Config defaultConfig.config Nothing 1
      logicData :: (LYT.Config Value) <- YudhishthiraFlow.createLogicData configWrap (Prelude.listToMaybe req.inputData)
      url <- TC.getTSServiceUrl
      YudhishthiraFlow.verifyAndUpdateUIDynamicLogic mbMerchantId (cast merchantOpCityId) (Proxy :: Proxy (LYT.Config Value)) req logicData url
    LYT.DRIVER_CONFIG LYT.PayoutConfig -> do
      defaultConfig <- fromMaybeM (InvalidRequest "PayoutConfig config not found") (Prelude.listToMaybe $ YTH.genDef (Proxy @DTP.PayoutConfig))
      let configWrap = LYT.Config defaultConfig Nothing 1
      logicData :: (LYT.Config DTP.PayoutConfig) <- YudhishthiraFlow.createLogicData configWrap (Prelude.listToMaybe req.inputData)
      YudhishthiraFlow.verifyAndUpdateDynamicLogic mbMerchantId (cast merchantOpCityId) (Proxy :: Proxy (LYT.Config DTP.PayoutConfig)) req logicData
    LYT.DRIVER_CONFIG LYT.RideRelatedNotificationConfig -> do
      defaultConfig <- fromMaybeM (InvalidRequest "RideRelatedNotificationConfig config not found") (Prelude.listToMaybe $ YTH.genDef (Proxy @DTRN.RideRelatedNotificationConfig))
      let configWrap = LYT.Config defaultConfig Nothing 1
      logicData :: (LYT.Config DTRN.RideRelatedNotificationConfig) <- YudhishthiraFlow.createLogicData configWrap (Prelude.listToMaybe req.inputData)
      YudhishthiraFlow.verifyAndUpdateDynamicLogic mbMerchantId (cast merchantOpCityId) (Proxy :: Proxy (LYT.Config DTRN.RideRelatedNotificationConfig)) req logicData
    -- LYT.DRIVER_CONFIG LYT.MerchantMessage -> do
    --   defaultConfig <- (pure $ Prelude.listToMaybe $ YTH.genDef (Proxy @DTM.MerchantMessage)) >>= fromMaybeM (InvalidRequest "MerchantMessage config not found")
    --   let configWrap = LYT.Config defaultConfig Nothing 1
    --   logicData :: (LYT.Config DTM.MerchantMessage) <- YudhishthiraFlow.createLogicData configWrap (Prelude.listToMaybe req.inputData)
    --   YudhishthiraFlow.verifyAndUpdateDynamicLogic mbMerchantId (Proxy :: Proxy DTM.MerchantMessage) req logicData
    LYT.DRIVER_CONFIG LYT.MerchantPushNotification -> do
      defaultConfig <- fromMaybeM (InvalidRequest "MerchantPushNotification config not found") (Prelude.listToMaybe $ YTH.genDef (Proxy @DTPN.MerchantPushNotification))
      let configWrap = LYT.Config defaultConfig Nothing 1
      logicData :: (LYT.Config DTPN.MerchantPushNotification) <- YudhishthiraFlow.createLogicData configWrap (Prelude.listToMaybe req.inputData)
      YudhishthiraFlow.verifyAndUpdateDynamicLogic mbMerchantId (cast merchantOpCityId) (Proxy :: Proxy (LYT.Config DTPN.MerchantPushNotification)) req logicData
    LYT.DRIVER_CONFIG LYT.TransporterConfig -> do
      -- The generic check only parses the patch output on a default row. A change to the city's wallet
      -- settings must also leave them consistent on its stored row (base patch, then this patch), and a
      -- change to its events window size must stay in range.
      walletErrors <- transporterConfigPatchErrors merchantOpCityId req.rules
      when (fromMaybe False req.shouldUpdateRule && not (null walletErrors)) $
        throwError $ InvalidRequest $ Text.intercalate "; " walletErrors
      defaultConfig <- (pure $ Prelude.listToMaybe $ YTH.genDef (Proxy @DTT.TransporterConfig)) >>= fromMaybeM (InvalidRequest "Transporter config not found")
      let configWrap = LYT.Config defaultConfig Nothing 1
      logicData :: (LYT.Config DTT.TransporterConfig) <- YudhishthiraFlow.createLogicData configWrap (Prelude.listToMaybe req.inputData)
      verified <- YudhishthiraFlow.verifyAndUpdateDynamicLogic mbMerchantId (cast merchantOpCityId) (Proxy :: Proxy (LYT.Config DTT.TransporterConfig)) req logicData
      pure (verified :: LYT.AppDynamicLogicResp) {AppDynamicLogicResp.errors = verified.errors <> map Text.unpack walletErrors}
    LYT.INVOICE_TEMPLATE _scope -> do
      logicData :: FRT.InvoiceContext <- YudhishthiraFlow.createLogicData def (Prelude.listToMaybe req.inputData)
      YudhishthiraFlow.verifyAndUpdateDynamicLogic mbMerchantId (cast merchantOpCityId) (Proxy :: Proxy A.Value) req logicData
    LYT.RIDE_FEEDBACK -> do
      logicData :: SRFC.RideFeedbackContext <- YudhishthiraFlow.createLogicData def (Prelude.listToMaybe req.inputData)
      YudhishthiraFlow.verifyAndUpdateDynamicLogic mbMerchantId (cast merchantOpCityId) (Proxy :: Proxy SRFS.RideFeedbackSelection) req logicData
    LYT.RIDE_FOOTNOTES_DISPLAY -> do
      logicData :: A.Value <- YudhishthiraFlow.createLogicData (A.object []) (Prelude.listToMaybe req.inputData)
      YudhishthiraFlow.verifyAndUpdateDynamicLogic mbMerchantId (cast merchantOpCityId) (Proxy :: Proxy A.Value) req logicData
    LYT.DRIVER_CONFIG LYT.MerchantServiceUsageConfigDriver -> do
      defaultConfig <- fromMaybeM (InvalidRequest "MerchantServiceUsageConfig config not found") (Prelude.listToMaybe $ YTH.genDef (Proxy @DMSUC.MerchantServiceUsageConfig))
      let configWrap = LYT.Config defaultConfig Nothing 1
      logicData :: (LYT.Config DMSUC.MerchantServiceUsageConfig) <- YudhishthiraFlow.createLogicData configWrap (Prelude.listToMaybe req.inputData)
      YudhishthiraFlow.verifyAndUpdateDynamicLogic mbMerchantId (cast merchantOpCityId) (Proxy :: Proxy (LYT.Config DMSUC.MerchantServiceUsageConfig)) req logicData
    LYT.DRIVER_CONFIG LYT.DocumentVerificationConfig -> do
      defaultConfig <- fromMaybeM (InvalidRequest "DocumentVerificationConfig config not found") (Prelude.listToMaybe $ YTH.genDef (Proxy @DDVC.DocumentVerificationConfig))
      -- A rule can change a row's documentType: refuse one that turns any row of the city into an RC takeover
      -- photo config, the same as create does.
      cityErrors <- documentVerificationConfigPatchErrors merchantOpCityId defaultConfig req.rules
      when (fromMaybe False req.shouldUpdateRule && not (null cityErrors)) $
        throwError $ InvalidRequest (Text.intercalate "; " cityErrors)
      let configWrap = LYT.Config defaultConfig Nothing 1
      logicData :: (LYT.Config DDVC.DocumentVerificationConfig) <- YudhishthiraFlow.createLogicData configWrap (Prelude.listToMaybe req.inputData)
      verified <- YudhishthiraFlow.verifyAndUpdateDynamicLogic mbMerchantId (cast merchantOpCityId) (Proxy :: Proxy (LYT.Config DDVC.DocumentVerificationConfig)) req logicData
      pure (verified :: LYT.AppDynamicLogicResp) {AppDynamicLogicResp.errors = verified.errors <> map Text.unpack cityErrors}
    LYT.DRIVER_CONFIG LYT.GoHomeConfig -> do
      defaultConfig <- fromMaybeM (InvalidRequest "GoHomeConfig config not found") (Prelude.listToMaybe $ YTH.genDef (Proxy @DGHC.GoHomeConfig))
      let configWrap = LYT.Config defaultConfig Nothing 1
      logicData :: (LYT.Config DGHC.GoHomeConfig) <- YudhishthiraFlow.createLogicData configWrap (Prelude.listToMaybe req.inputData)
      YudhishthiraFlow.verifyAndUpdateDynamicLogic mbMerchantId (cast merchantOpCityId) (Proxy :: Proxy (LYT.Config DGHC.GoHomeConfig)) req logicData
    LYT.DRIVER_CONFIG LYT.LeaderBoardConfig -> do
      defaultConfig <- fromMaybeM (InvalidRequest "LeaderBoardConfigs config not found") (Prelude.listToMaybe $ YTH.genDef (Proxy @DLBC.LeaderBoardConfigs))
      let configWrap = LYT.Config defaultConfig Nothing 1
      logicData :: (LYT.Config DLBC.LeaderBoardConfigs) <- YudhishthiraFlow.createLogicData configWrap (Prelude.listToMaybe req.inputData)
      YudhishthiraFlow.verifyAndUpdateDynamicLogic mbMerchantId (cast merchantOpCityId) (Proxy :: Proxy (LYT.Config DLBC.LeaderBoardConfigs)) req logicData
    LYT.DRIVER_CONFIG LYT.ReminderConfig -> do
      defaultConfig <- fromMaybeM (InvalidRequest "ReminderConfig config not found") (Prelude.listToMaybe $ YTH.genDef (Proxy @DRMC.ReminderConfig))
      let configWrap = LYT.Config defaultConfig Nothing 1
      logicData :: (LYT.Config DRMC.ReminderConfig) <- YudhishthiraFlow.createLogicData configWrap (Prelude.listToMaybe req.inputData)
      YudhishthiraFlow.verifyAndUpdateDynamicLogic mbMerchantId (cast merchantOpCityId) (Proxy :: Proxy (LYT.Config DRMC.ReminderConfig)) req logicData
    LYT.DRIVER_CONFIG LYT.RideEditChargeConfig -> do
      -- The generic check only parses the patch output on a default row. Every row of the city must also stay
      -- valid as staged rides get it (stored rows, base patch, then this patch), before it is saved.
      cityErrors <- rideEditChargePatchErrors merchantOpCityId req.rules
      when (fromMaybe False req.shouldUpdateRule && not (null cityErrors)) $
        throwError $ InvalidRequest (Text.intercalate "; " cityErrors)
      defaultConfig <- fromMaybeM (InvalidRequest "RideEditChargeConfig config not found") (Prelude.listToMaybe $ YTH.genDef (Proxy @DRECC.RideEditChargeConfig))
      let configWrap = LYT.Config defaultConfig Nothing 1
      logicData :: (LYT.Config DRECC.RideEditChargeConfig) <- YudhishthiraFlow.createLogicData configWrap (Prelude.listToMaybe req.inputData)
      verified <- YudhishthiraFlow.verifyAndUpdateDynamicLogic mbMerchantId (cast merchantOpCityId) (Proxy :: Proxy (LYT.Config DRECC.RideEditChargeConfig)) req logicData
      pure (verified :: LYT.AppDynamicLogicResp) {AppDynamicLogicResp.errors = verified.errors <> map Text.unpack cityErrors}
    LYT.DRIVER_CONFIG LYT.FinanceAccountConfig -> do
      cityErrors <- financeAccountConfigPatchErrors merchantOpCityId req.rules
      when (fromMaybe False req.shouldUpdateRule && not (null cityErrors)) $
        throwError $ InvalidRequest (Text.intercalate "; " cityErrors)
      defaultConfig <- fromMaybeM (InvalidRequest "FinanceAccountConfig config not found") (Prelude.listToMaybe $ YTH.genDef (Proxy @DFAC.FinanceAccountConfig))
      let configWrap = LYT.Config defaultConfig Nothing 1
      logicData :: (LYT.Config DFAC.FinanceAccountConfig) <- YudhishthiraFlow.createLogicData configWrap (Prelude.listToMaybe req.inputData)
      verified <- YudhishthiraFlow.verifyAndUpdateDynamicLogic mbMerchantId (cast merchantOpCityId) (Proxy :: Proxy (LYT.Config DFAC.FinanceAccountConfig)) req logicData
      pure (verified :: LYT.AppDynamicLogicResp) {AppDynamicLogicResp.errors = verified.errors <> map Text.unpack cityErrors}
    LYT.DRIVER_CONFIG LYT.ScheduledPayoutConfig -> do
      defaultConfig <- fromMaybeM (InvalidRequest "ScheduledPayoutConfig config not found") (Prelude.listToMaybe $ YTH.genDef (Proxy @DSPC.ScheduledPayoutConfig))
      let configWrap = LYT.Config defaultConfig Nothing 1
      logicData :: (LYT.Config DSPC.ScheduledPayoutConfig) <- YudhishthiraFlow.createLogicData configWrap (Prelude.listToMaybe req.inputData)
      YudhishthiraFlow.verifyAndUpdateDynamicLogic mbMerchantId (cast merchantOpCityId) (Proxy :: Proxy (LYT.Config DSPC.ScheduledPayoutConfig)) req logicData
    LYT.DRIVER_CONFIG LYT.TagActionNotificationConfig -> do
      defaultConfig <- fromMaybeM (InvalidRequest "TagActionNotificationConfig config not found") (Prelude.listToMaybe $ YTH.genDef (Proxy @DTANC.TagActionNotificationConfig))
      let configWrap = LYT.Config defaultConfig Nothing 1
      logicData :: (LYT.Config DTANC.TagActionNotificationConfig) <- YudhishthiraFlow.createLogicData configWrap (Prelude.listToMaybe req.inputData)
      YudhishthiraFlow.verifyAndUpdateDynamicLogic mbMerchantId (cast merchantOpCityId) (Proxy :: Proxy (LYT.Config DTANC.TagActionNotificationConfig)) req logicData
    LYT.DRIVER_CONFIG LYT.FleetOwnerDocumentVerificationConfig -> do
      defaultConfig <- fromMaybeM (InvalidRequest "FleetOwnerDocumentVerificationConfig config not found") (Prelude.listToMaybe $ YTH.genDef (Proxy @DFODVC.FleetOwnerDocumentVerificationConfig))
      let configWrap = LYT.Config defaultConfig Nothing 1
      logicData :: (LYT.Config DFODVC.FleetOwnerDocumentVerificationConfig) <- YudhishthiraFlow.createLogicData configWrap (Prelude.listToMaybe req.inputData)
      YudhishthiraFlow.verifyAndUpdateDynamicLogic mbMerchantId (cast merchantOpCityId) (Proxy :: Proxy (LYT.Config DFODVC.FleetOwnerDocumentVerificationConfig)) req logicData
    LYT.DRIVER_CONFIG LYT.CoinsConfig -> do
      defaultConfig <- fromMaybeM (InvalidRequest "CoinsConfig config not found") (Prelude.listToMaybe $ YTH.genDef (Proxy @DCC.CoinsConfig))
      let configWrap = LYT.Config defaultConfig Nothing 1
      logicData :: (LYT.Config DCC.CoinsConfig) <- YudhishthiraFlow.createLogicData configWrap (Prelude.listToMaybe req.inputData)
      YudhishthiraFlow.verifyAndUpdateDynamicLogic mbMerchantId (cast merchantOpCityId) (Proxy :: Proxy (LYT.Config DCC.CoinsConfig)) req logicData
    LYT.DRIVER_CONFIG LYT.RideFeedbackConfig -> do
      -- The generic check only parses the patch output on a default row. Every question of the city must
      -- also stay valid as staged rides get it (stored rows, base patch, then this patch), before it is saved.
      (rows, patched) <- patchRideFeedbackCity merchantOpCityId req.rules
      let cityErrors = either (\errs -> errs) (SRFV.validatePatchedCity rows) patched :: [Text]
      when (fromMaybe False req.shouldUpdateRule && not (null cityErrors)) $
        throwError $ RideFeedbackInvalidConfig cityErrors
      defaultConfig <- fromMaybeM (InvalidRequest "RideFeedbackConfig config not found") (Prelude.listToMaybe $ YTH.genDef (Proxy @DRFCfg.RideFeedbackConfig))
      let configWrap = LYT.Config defaultConfig Nothing 1
      logicData :: (LYT.Config DRFCfg.RideFeedbackConfig) <- YudhishthiraFlow.createLogicData configWrap (Prelude.listToMaybe req.inputData)
      verified <- YudhishthiraFlow.verifyAndUpdateDynamicLogic mbMerchantId (cast merchantOpCityId) (Proxy :: Proxy (LYT.Config DRFCfg.RideFeedbackConfig)) req logicData
      pure (verified :: LYT.AppDynamicLogicResp) {AppDynamicLogicResp.errors = verified.errors <> map Text.unpack cityErrors}
    _ -> throwError $ InvalidRequest "Logic Domain not supported"

  when resp.isRuleUpdated $ case req.domain of
    LYT.DRIVER_CONFIG cfgType -> do
      TDL.deleteConfigHashKey (cast merchantOpCityId) req.domain
      TC.invalidateConfigCaches cfgType
      logDebug $ "CP Log: Cleared Cache for " <> show cfgType
    _ -> pure ()
  pure resp

getNammaTagAppDynamicLogicWindowConfig :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> LYT.LogicDomain -> Environment.Flow LYT.RulebookWindowConfigResp
getNammaTagAppDynamicLogicWindowConfig merchantShortId opCity domain = do
  -- versions are global; the city gives its window size (Z)
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  BEWindow.getWindowConfigs merchantOpCityId domain

getNammaTagAppDynamicLogic :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> Maybe Int -> LYT.LogicDomain -> Environment.Flow [LYT.GetLogicsResp]
getNammaTagAppDynamicLogic merchantShortId opCity mbVersion domain = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  YudhishthiraFlow.getAppDynamicLogicForDomain (cast merchantOpCityId) mbVersion domain

postNammaTagRunJob ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  LYT.RunKaalChakraJobReq ->
  Environment.Flow LYT.RunKaalChakraJobRes
postNammaTagRunJob merchantShortId opCity req = do
  mbMerchantOperatingCity <- CQMOC.findByMerchantShortIdAndCity merchantShortId opCity
  let mbMerchantOpCityId = mbMerchantOperatingCity <&> (.id)
  let mbMerchantId = mbMerchantOperatingCity <&> (.merchantId)
  -- Logic for complete old jobs works only for DbBased jobs
  whenJust req.completeOldJob $ \oldJobId -> do
    mbOldJob :: Maybe (AnyJob AllocatorJobType) <- QDBJ.findById oldJobId
    case mbOldJob of
      Nothing -> throwError (InvalidRequest "Job not found")
      Just (AnyJob oldJob) -> do
        let jobType = fromSing $ oldJob.jobInfo.jobType
        unless (castChakra jobType == Just req.chakra) do
          throwError (InvalidRequest "Invalid job type")
        QDBJ.markAsComplete oldJobId
  let kaalChakraHandle = Chakras.mkKaalChakraHandle mbMerchantId mbMerchantOpCityId
  case req.action of
    LYT.RUN -> YudhishthiraFlow.postRunKaalChakraJob kaalChakraHandle req
    LYT.SCHEDULE scheduledTime -> do
      now <- getCurrentTime
      when (scheduledTime <= now) $
        throwError (InvalidRequest "Schedule job available only for future")
      case req.usersSet of
        LYT.ALL_USERS -> pure ()
        _ -> throwError (InvalidRequest "Schedule job available only for all users")
      -- A job without a city can never apply tags, so refuse to start a chain for one
      void $ fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> merchantShortId.getShortId <> " ,city: " <> show opCity) mbMerchantOperatingCity
      let jobData = LYT.mkKaalChakraJobData req (Just scheduledTime)
      kaalChakraHandle.createFetchUserDataJob req.chakra jobData scheduledTime

      logInfo $ "Scheduled new " <> show req.chakra <> " job"
      pure $ LYT.RunKaalChakraJobRes {eventId = Nothing, tags = Nothing, users = Nothing, chakraBatchState = LYT.Completed, failedQueryName = Nothing, failureReason = Nothing, batchUsersCount = Nothing, skippedUsersCount = Nothing, failedQueries = Nothing}
  where
    castChakra :: AllocatorJobType -> Maybe LYT.Chakra
    castChakra Daily = Just LYT.Daily
    castChakra Weekly = Just LYT.Weekly
    castChakra Monthly = Just LYT.Monthly
    castChakra Quarterly = Just LYT.Quarterly
    castChakra _ = Nothing

getNammaTagTimeBounds :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> LYT.LogicDomain -> Environment.Flow LYT.TimeBoundResp
getNammaTagTimeBounds merchantShortId opCity domain = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  YudhishthiraFlow.getTimeBounds (cast merchantOpCityId) domain

postNammaTagTimeBoundsCreate :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> LYT.CreateTimeBoundRequest -> Environment.Flow Kernel.Types.APISuccess.APISuccess
postNammaTagTimeBoundsCreate merchantShortId opCity req = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  YudhishthiraFlow.createTimeBounds (cast merchantOpCityId) req

deleteNammaTagTimeBoundsDelete :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> LYT.LogicDomain -> Text -> Environment.Flow Kernel.Types.APISuccess.APISuccess
deleteNammaTagTimeBoundsDelete merchantShortId opCity domain name = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  YudhishthiraFlow.deleteTimeBounds (cast merchantOpCityId) domain name

getNammaTagAppDynamicLogicGetLogicRollout :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> Maybe Bool -> Maybe Text -> LYT.LogicDomain -> Environment.Flow [LYT.LogicRolloutObject]
getNammaTagAppDynamicLogicGetLogicRollout merchantShortId opCity activeOnly timeBound domain = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  YudhishthiraFlow.getLogicRollout (cast merchantOpCityId) timeBound activeOnly domain

postNammaTagAppDynamicLogicUpsertLogicRollout :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> [LYT.LogicRolloutObject] -> Environment.Flow Kernel.Types.APISuccess.APISuccess
postNammaTagAppDynamicLogicUpsertLogicRollout merchantShortId opCity rolloutReq = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  -- Events-window city rules, checked on the whole new live set before anything is written.
  BEWindow.validateEventsRollout merchantOpCityId rolloutReq
  result <- YudhishthiraFlow.upsertLogicRollout (Just $ cast merchant.id) (cast merchantOpCityId) rolloutReq TC.returnConfigs opCity
  forM_ rolloutReq $ \rolloutObj -> case rolloutObj.domain of
    LYT.DRIVER_CONFIG cfgType -> do
      TDL.deleteConfigHashKey (cast merchantOpCityId) rolloutObj.domain
      TC.invalidateConfigCaches cfgType
      IM.refreshInMem (CADLR.experimentRunningInMemInfix (cast merchantOpCityId) rolloutObj.domain)
      logDebug $ "CP Log: Cleared Cache for " <> show cfgType
    _ -> pure ()
  pure result

postNammaTagAppDynamicLogicBulkUpsertLogicRollout :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> LYT.BulkLogicRolloutReq -> Environment.Flow LYT.BulkLogicRolloutResult
postNammaTagAppDynamicLogicBulkUpsertLogicRollout _authMerchantShortId _authOpCity req = do
  results <- forM req.merchantsAndCities $ \entry ->
    forM entry.cities $ \city -> do
      attempt <- Prelude.try $ postNammaTagAppDynamicLogicUpsertLogicRollout (ShortId entry.merchantShortId) city req.rollout
      case attempt of
        Left (e :: SomeException) -> do
          logError $ "bulkUpsertLogicRollout failed for " <> entry.merchantShortId <> "/" <> Text.pack (show city) <> ": " <> show e
          -- A refused request (e.g. the events-window city guard) names the fix, so the city
          -- gets that message; anything else stays generic (no internal details).
          let reason = case fromException e of
                Just (InvalidRequest msg) -> Text.pack (show city) <> ": " <> msg
                _ -> "Failed to upsert rollout for this merchant and city."
          pure $ Left (LYT.BulkRolloutCityFailure entry.merchantShortId city reason)
        Right _ -> pure $ Right (entry.merchantShortId <> ":" <> Text.pack (show city))
  let flatResults = concat results
  pure $ LYT.BulkLogicRolloutResult [s | Right s <- flatResults] [f | Left f <- flatResults]

postNammaTagAppDynamicLogicUpdateExperimentGroup :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> LYT.UpdateRolloutGroupReq -> Environment.Flow Kernel.Types.APISuccess.APISuccess
postNammaTagAppDynamicLogicUpdateExperimentGroup merchantShortId opCity req = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  YudhishthiraFlow.postAppDynamicLogicUpdateExperimentGroup (cast merchantOpCityId) req

getNammaTagAppDynamicLogicExperimentGroups :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> Maybe LYT.LogicDomain -> Environment.Flow [LYT.RolloutGroupInfo]
getNammaTagAppDynamicLogicExperimentGroups merchantShortId opCity mbDomain = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  YudhishthiraFlow.getExperimentGroups (cast merchantOpCityId) mbDomain

getNammaTagAppDynamicLogicVersions :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> Prelude.Maybe Prelude.Int -> Prelude.Maybe Prelude.Int -> LYT.LogicDomain -> Environment.Flow LYT.AppDynamicLogicVersionResp
getNammaTagAppDynamicLogicVersions merchantShortId opCity mbLimit mbOffset domain = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  YudhishthiraFlow.getAppDynamicLogicVersions (cast merchantOpCityId) mbLimit mbOffset domain

getNammaTagAppDynamicLogicDomains :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> Environment.Flow LYT.AppDynamicLogicDomainResp
getNammaTagAppDynamicLogicDomains _merchantShortId _opCity = return LYT.allValues

getNammaTagAppDynamicLogicDomainsAndEvents ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Maybe Bool ->
  Environment.Flow LYT.NammaTagEventsOrNammaTagNamesResp
getNammaTagAppDynamicLogicDomainsAndEvents merchantShortId opCity mbFetchNammaTagNames =
  case mbFetchNammaTagNames of
    Just True -> do
      merchantOperatingCity <- CQMOC.findByMerchantShortIdAndCity merchantShortId opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> merchantShortId.getShortId <> " ,city: " <> show opCity)
      let mocId = cast merchantOperatingCity.id
      tags <- QNammaTagV2.findAllByMerchantOperatingCityId mocId
      return $ LYT.NammaTagNames (map (.name) tags)
    _ -> return $ LYT.NammaTagEvents LYT.allValues

getNammaTagAppDynamicLogicGetDomainSchema :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> LYT.LogicDomain -> Environment.Flow LYT.DomainSchemaResp
getNammaTagAppDynamicLogicGetDomainSchema _mrchntShortId _opCity domain = do
  case domain of
    LYT.RIDE_FEEDBACK ->
      return $
        LYT.DomainSchemaResp
          { LYT.defaultValue = A.toJSON (def :: SRFC.RideFeedbackContext),
            LYT.schema = toInlinedSchemaValue (Proxy @SRFC.RideFeedbackContext)
          }
    LYT.POOLING ->
      return $
        LYT.DomainSchemaResp
          { LYT.defaultValue = A.toJSON (def :: TaggedDriverPoolInput),
            LYT.schema = toInlinedSchemaValue (Proxy @TaggedDriverPoolInput)
          }
    LYT.DYNAMIC_PRICING_UNIFIED ->
      return $
        LYT.DomainSchemaResp
          { LYT.defaultValue = A.toJSON (def :: DynamicPricingData),
            LYT.schema = toInlinedSchemaValue (Proxy @DynamicPricingData)
          }
    LYT.GPS_TOLL_BEHAVIOR ->
      return $
        LYT.DomainSchemaResp
          { LYT.defaultValue = A.toJSON (def :: BTT.BehaviorSnapshot),
            LYT.schema = toInlinedSchemaValue (Proxy @BTT.BehaviorSnapshot)
          }
    LYT.CANCELLATION_RATE_BEHAVIOR ->
      return $
        LYT.DomainSchemaResp
          { LYT.defaultValue = A.toJSON (def :: BTT.BehaviorSnapshot),
            LYT.schema = toInlinedSchemaValue (Proxy @BTT.BehaviorSnapshot)
          }
    LYT.ISSUE_BREACH_BEHAVIOR ->
      return $
        LYT.DomainSchemaResp
          { LYT.defaultValue = A.toJSON (def :: BTT.BehaviorSnapshot),
            LYT.schema = toInlinedSchemaValue (Proxy @BTT.BehaviorSnapshot)
          }
    LYT.DRUNK_DRIVE_BEHAVIOR ->
      return $
        LYT.DomainSchemaResp
          { LYT.defaultValue = A.toJSON (def :: BTT.BehaviorSnapshot),
            LYT.schema = toInlinedSchemaValue (Proxy @BTT.BehaviorSnapshot)
          }
    LYT.TOLL_ISSUE_BEHAVIOR ->
      return $
        LYT.DomainSchemaResp
          { LYT.defaultValue = A.toJSON (def :: BTT.BehaviorSnapshot),
            LYT.schema = toInlinedSchemaValue (Proxy @BTT.BehaviorSnapshot)
          }
    LYT.AC_RESTRICTION_BEHAVIOR ->
      return $
        LYT.DomainSchemaResp
          { LYT.defaultValue = A.toJSON (def :: BTT.BehaviorSnapshot),
            LYT.schema = toInlinedSchemaValue (Proxy @BTT.BehaviorSnapshot)
          }
    LYT.PICKUP_STALL_BEHAVIOR ->
      return $
        LYT.DomainSchemaResp
          { LYT.defaultValue = A.toJSON (def :: BTT.BehaviorSnapshot),
            LYT.schema = toInlinedSchemaValue (Proxy @BTT.BehaviorSnapshot)
          }
    LYT.QUOTE_RESPONSE_BEHAVIOR ->
      return $
        LYT.DomainSchemaResp
          { LYT.defaultValue = A.toJSON (def :: BTT.BehaviorSnapshot),
            LYT.schema = toInlinedSchemaValue (Proxy @BTT.BehaviorSnapshot)
          }
    LYT.AUTO_ACCEPT_CANCELLATION_BEHAVIOR ->
      return $
        LYT.DomainSchemaResp
          { LYT.defaultValue = A.toJSON (def :: BTT.BehaviorSnapshot),
            LYT.schema = toInlinedSchemaValue (Proxy @BTT.BehaviorSnapshot)
          }
    LYT.RATING_BEHAVIOR ->
      return $
        LYT.DomainSchemaResp
          { LYT.defaultValue = A.toJSON (def :: BTT.BehaviorSnapshot),
            LYT.schema = toInlinedSchemaValue (Proxy @BTT.BehaviorSnapshot)
          }
    LYT.CANCELLATION_FAULT_VERDICT ->
      return $
        LYT.DomainSchemaResp
          { LYT.defaultValue = A.toJSON (def :: FaultVerdictData),
            LYT.schema = toInlinedSchemaValue (Proxy @FaultVerdictData)
          }
    LYT.DRIVER_CONFIG LYT.DriverPoolConfig -> do
      defaultConfig <- fromMaybeM (InvalidRequest "DriverPoolConfig default config not found") (Prelude.listToMaybe $ YTH.genDef (Proxy @DTD.DriverPoolConfig))
      return $
        LYT.DomainSchemaResp
          { LYT.defaultValue = A.toJSON (LYT.Config defaultConfig Nothing 1),
            LYT.schema = toInlinedSchemaValue (Proxy @(LYT.Config DTD.DriverPoolConfig))
          }
    LYT.DRIVER_CONFIG LYT.PayoutConfig -> do
      defaultConfig <- fromMaybeM (InvalidRequest "PayoutConfig default config not found") (Prelude.listToMaybe $ YTH.genDef (Proxy @DTP.PayoutConfig))
      return $
        LYT.DomainSchemaResp
          { LYT.defaultValue = A.toJSON (LYT.Config defaultConfig Nothing 1),
            LYT.schema = toInlinedSchemaValue (Proxy @(LYT.Config DTP.PayoutConfig))
          }
    LYT.DRIVER_CONFIG LYT.RideRelatedNotificationConfig -> do
      defaultConfig <- fromMaybeM (InvalidRequest "RideRelatedNotificationConfig default config not found") (Prelude.listToMaybe $ YTH.genDef (Proxy @DTRN.RideRelatedNotificationConfig))
      return $
        LYT.DomainSchemaResp
          { LYT.defaultValue = A.toJSON (LYT.Config defaultConfig Nothing 1),
            LYT.schema = toInlinedSchemaValue (Proxy @(LYT.Config DTRN.RideRelatedNotificationConfig))
          }
    LYT.DRIVER_CONFIG LYT.MerchantPushNotification -> do
      defaultConfig <- fromMaybeM (InvalidRequest "MerchantPushNotification default config not found") (Prelude.listToMaybe $ YTH.genDef (Proxy @DTPN.MerchantPushNotification))
      return $
        LYT.DomainSchemaResp
          { LYT.defaultValue = A.toJSON (LYT.Config defaultConfig Nothing 1),
            LYT.schema = toInlinedSchemaValue (Proxy @(LYT.Config DTPN.MerchantPushNotification))
          }
    LYT.INVOICE_TEMPLATE _scope ->
      return $
        LYT.DomainSchemaResp
          { LYT.defaultValue = A.toJSON (def :: FRT.InvoiceContext),
            LYT.schema = toInlinedSchemaValue (Proxy @FRT.InvoiceContext)
          }
    LYT.DRIVER_CONFIG LYT.MerchantServiceUsageConfigDriver -> do
      defaultConfig <- fromMaybeM (InvalidRequest "MerchantServiceUsageConfig default config not found") (Prelude.listToMaybe $ YTH.genDef (Proxy @DMSUC.MerchantServiceUsageConfig))
      return $
        LYT.DomainSchemaResp
          { LYT.defaultValue = A.toJSON (LYT.Config defaultConfig Nothing 1),
            LYT.schema = toInlinedSchemaValue (Proxy @(LYT.Config DMSUC.MerchantServiceUsageConfig))
          }
    LYT.DRIVER_CONFIG LYT.DocumentVerificationConfig -> do
      defaultConfig <- fromMaybeM (InvalidRequest "DocumentVerificationConfig default config not found") (Prelude.listToMaybe $ YTH.genDef (Proxy @DDVC.DocumentVerificationConfig))
      return $
        LYT.DomainSchemaResp
          { LYT.defaultValue = A.toJSON (LYT.Config defaultConfig Nothing 1),
            LYT.schema = toInlinedSchemaValue (Proxy @(LYT.Config DDVC.DocumentVerificationConfig))
          }
    LYT.DRIVER_CONFIG LYT.GoHomeConfig -> do
      defaultConfig <- fromMaybeM (InvalidRequest "GoHomeConfig default config not found") (Prelude.listToMaybe $ YTH.genDef (Proxy @DGHC.GoHomeConfig))
      return $
        LYT.DomainSchemaResp
          { LYT.defaultValue = A.toJSON (LYT.Config defaultConfig Nothing 1),
            LYT.schema = toInlinedSchemaValue (Proxy @(LYT.Config DGHC.GoHomeConfig))
          }
    LYT.DRIVER_CONFIG LYT.LeaderBoardConfig -> do
      defaultConfig <- fromMaybeM (InvalidRequest "LeaderBoardConfigs default config not found") (Prelude.listToMaybe $ YTH.genDef (Proxy @DLBC.LeaderBoardConfigs))
      return $
        LYT.DomainSchemaResp
          { LYT.defaultValue = A.toJSON (LYT.Config defaultConfig Nothing 1),
            LYT.schema = toInlinedSchemaValue (Proxy @(LYT.Config DLBC.LeaderBoardConfigs))
          }
    LYT.DRIVER_CONFIG LYT.ReminderConfig -> do
      defaultConfig <- fromMaybeM (InvalidRequest "ReminderConfig default config not found") (Prelude.listToMaybe $ YTH.genDef (Proxy @DRMC.ReminderConfig))
      return $
        LYT.DomainSchemaResp
          { LYT.defaultValue = A.toJSON (LYT.Config defaultConfig Nothing 1),
            LYT.schema = toInlinedSchemaValue (Proxy @(LYT.Config DRMC.ReminderConfig))
          }
    LYT.DRIVER_CONFIG LYT.RideEditChargeConfig -> do
      defaultConfig <- fromMaybeM (InvalidRequest "RideEditChargeConfig default config not found") (Prelude.listToMaybe $ YTH.genDef (Proxy @DRECC.RideEditChargeConfig))
      return $
        LYT.DomainSchemaResp
          { LYT.defaultValue = A.toJSON (LYT.Config defaultConfig Nothing 1),
            LYT.schema = toInlinedSchemaValue (Proxy @(LYT.Config DRECC.RideEditChargeConfig))
          }
    LYT.DRIVER_CONFIG LYT.FinanceAccountConfig -> do
      defaultConfig <- fromMaybeM (InvalidRequest "FinanceAccountConfig default config not found") (Prelude.listToMaybe $ YTH.genDef (Proxy @DFAC.FinanceAccountConfig))
      return $
        LYT.DomainSchemaResp
          { LYT.defaultValue = A.toJSON (LYT.Config defaultConfig Nothing 1),
            LYT.schema = toInlinedSchemaValue (Proxy @(LYT.Config DFAC.FinanceAccountConfig))
          }
    LYT.DRIVER_CONFIG LYT.ScheduledPayoutConfig -> do
      defaultConfig <- fromMaybeM (InvalidRequest "ScheduledPayoutConfig default config not found") (Prelude.listToMaybe $ YTH.genDef (Proxy @DSPC.ScheduledPayoutConfig))
      return $
        LYT.DomainSchemaResp
          { LYT.defaultValue = A.toJSON (LYT.Config defaultConfig Nothing 1),
            LYT.schema = toInlinedSchemaValue (Proxy @(LYT.Config DSPC.ScheduledPayoutConfig))
          }
    LYT.DRIVER_CONFIG LYT.TagActionNotificationConfig -> do
      defaultConfig <- fromMaybeM (InvalidRequest "TagActionNotificationConfig default config not found") (Prelude.listToMaybe $ YTH.genDef (Proxy @DTANC.TagActionNotificationConfig))
      return $
        LYT.DomainSchemaResp
          { LYT.defaultValue = A.toJSON (LYT.Config defaultConfig Nothing 1),
            LYT.schema = toInlinedSchemaValue (Proxy @(LYT.Config DTANC.TagActionNotificationConfig))
          }
    LYT.DRIVER_CONFIG LYT.FleetOwnerDocumentVerificationConfig -> do
      defaultConfig <- fromMaybeM (InvalidRequest "FleetOwnerDocumentVerificationConfig default config not found") (Prelude.listToMaybe $ YTH.genDef (Proxy @DFODVC.FleetOwnerDocumentVerificationConfig))
      return $
        LYT.DomainSchemaResp
          { LYT.defaultValue = A.toJSON (LYT.Config defaultConfig Nothing 1),
            LYT.schema = toInlinedSchemaValue (Proxy @(LYT.Config DFODVC.FleetOwnerDocumentVerificationConfig))
          }
    LYT.DRIVER_CONFIG LYT.CoinsConfig -> do
      defaultConfig <- fromMaybeM (InvalidRequest "CoinsConfig default config not found") (Prelude.listToMaybe $ YTH.genDef (Proxy @DCC.CoinsConfig))
      return $
        LYT.DomainSchemaResp
          { LYT.defaultValue = A.toJSON (LYT.Config defaultConfig Nothing 1),
            LYT.schema = toInlinedSchemaValue (Proxy @(LYT.Config DCC.CoinsConfig))
          }
    LYT.DRIVER_CONFIG LYT.RideFeedbackConfig -> do
      defaultConfig <- fromMaybeM (InvalidRequest "RideFeedbackConfig default config not found") (Prelude.listToMaybe $ YTH.genDef (Proxy @DRFCfg.RideFeedbackConfig))
      return $
        LYT.DomainSchemaResp
          { LYT.defaultValue = A.toJSON (LYT.Config defaultConfig Nothing 1),
            LYT.schema = toInlinedSchemaValue (Proxy @(LYT.Config DRFCfg.RideFeedbackConfig))
          }
    LYT.DRIVER_CONFIG LYT.TransporterConfig -> do
      defaultConfig <- fromMaybeM (InvalidRequest "TransporterConfig default config not found") (Prelude.listToMaybe $ YTH.genDef (Proxy @DTT.TransporterConfig))
      return $
        LYT.DomainSchemaResp
          { LYT.defaultValue = A.toJSON (LYT.Config defaultConfig Nothing 1),
            LYT.schema = toInlinedSchemaValue (Proxy @(LYT.Config DTT.TransporterConfig))
          }
    _ -> throwError $ InvalidRequest "Domain schema not available"

getNammaTagQueryAll :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> LYT.Chakra -> Environment.Flow LYT.ChakraQueryResp
getNammaTagQueryAll _merchantShortId _opCity = YudhishthiraFlow.getNammaTagQueryAll

postNammaTagConfigPilotGetVersion :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> LYT.UiConfigRequest -> Environment.Flow LYT.UiConfigGetVersionResponse
postNammaTagConfigPilotGetVersion _ _ uicr = do
  merchant <- findById (Id uicr.merchantId)
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just uicr.city)
  config <- QUiConfig.findUIConfig uicr merchantOpCityId False
  baseRollout <- CADLR.findBaseRolloutByMerchantOpCityAndDomain (cast merchantOpCityId) (LYT.UI_DRIVER uicr.os uicr.platform) >>= fromMaybeM (InvalidRequest "Base Rollout not found")
  let baseVersion = baseRollout.version
  case config of
    Just (_, version) -> pure $ LYT.UiConfigGetVersionResponse {version = Text.pack $ show version, baseVersion = Text.pack $ show baseVersion}
    Nothing -> throwError $ InternalError $ "No config found for merchant:" <> show uicr.merchantId <> " and city:" <> show uicr.city <> " and request:" <> show uicr

postNammaTagConfigPilotGetConfig :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> LYT.UiConfigRequest -> Environment.Flow LYT.UiConfigResponse
postNammaTagConfigPilotGetConfig _ _ uicr = do
  merchant <- findById (Id uicr.merchantId)
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just uicr.city)
  configInfo <- QUiConfig.findUIConfig uicr merchantOpCityId False
  isExp <- TDL.isExperimentRunning (cast merchantOpCityId) (LYT.UI_DRIVER uicr.os uicr.platform)
  baseRollout <- CADLR.findBaseRolloutByMerchantOpCityAndDomain (cast merchantOpCityId) (LYT.UI_DRIVER uicr.os uicr.platform) >>= fromMaybeM (InvalidRequest "Base Rollout not found")
  let baseVersion = baseRollout.version
  case configInfo of
    Just (cfg, version) -> do
      pure (LYT.UiConfigResponse cfg.config (Text.pack $ show version) (Text.pack $ show baseVersion) isExp)
    Nothing -> throwError $ InternalError $ "No config found for merchant:" <> show uicr.merchantId <> " and city:" <> show uicr.city <> " and request:" <> show uicr

postNammaTagConfigPilotCreateUiConfig :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> LYT.CreateConfigRequest -> Environment.Flow Kernel.Types.APISuccess.APISuccess
postNammaTagConfigPilotCreateUiConfig _ _ ccr = do
  url <- TC.getTSServiceUrl
  when (ccr.platform == LYT.TypeScript) $ do
    configValidateResp <- CPF.configValidate url (ccr.config)
    case configValidateResp.status of
      CPT.VALID_CONFIG -> pure ()
      CPT.INVALID_CONFIG -> throwError $ InvalidRequest "Invalid config"
      CPT.INVALID_REQUEST -> throwError $ InvalidRequest "Invalid request"
  merchant <- findById (Id ccr.merchantId)
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just ccr.city)
  now <- getCurrentTime
  id' <- generateGUID
  let uicr = LYT.UiConfigRequest {merchantId = ccr.merchantId, city = ccr.city, os = ccr.os, platform = ccr.platform, bundle = ccr.bundle, language = Nothing, toss = Nothing}
  configInfo <- QUiConfig.findUIConfig uicr merchantOpCityId False
  when (isJust configInfo) $ do
    throwError $ InvalidRequest "Config already exists"
  QUiConfig.create $ cfg merchantOpCityId now id'
  return Kernel.Types.APISuccess.Success
  where
    cfg merchantOpCityId now id' =
      DTDC.UiDriverConfig
        { platform = ccr.platform,
          config = ccr.config,
          createdAt = now,
          id = id',
          os = ccr.os,
          updatedAt = now,
          merchantOperatingCityId = merchantOpCityId
        }

getNammaTagConfigPilotAllConfigs :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> Prelude.Maybe Prelude.Bool -> Environment.Flow [LYT.ConfigType]
getNammaTagConfigPilotAllConfigs _merchantShortId _opCity mbUnderExp = do
  merchant <- findMerchantByShortId _merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just _opCity)
  YudhishthiraFlow.getNammaTagConfigPilotAllConfigs (cast merchantOpCityId) mbUnderExp LYT.DriverCfg

getNammaTagConfigPilotConfigDetails :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> LYT.ConfigType -> Environment.Flow [LYT.ConfigDetailsResp]
getNammaTagConfigPilotConfigDetails _merchantShortId _opCity configType = do
  merchant <- findMerchantByShortId _merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just _opCity)
  YudhishthiraFlow.getNammaTagConfigPilotConfigDetails (cast merchantOpCityId) (LYT.DRIVER_CONFIG configType)

getNammaTagConfigPilotAlwaysOnList :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> LYT.LogicDomain -> Environment.Flow LYT.AlwaysOnListResp
getNammaTagConfigPilotAlwaysOnList merchantShortId opCity domain = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  YudhishthiraFlow.getNammaTagConfigPilotAlwaysOnList (cast merchantOpCityId) domain

getNammaTagConfigPilotGetTableData :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> LYT.ConfigType -> Environment.Flow LYT.TableDataResp
getNammaTagConfigPilotGetTableData _merchantShortId _opCity configType = do
  LYTU.throwIfSensitiveConfigType configType
  merchant <- findMerchantByShortId _merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just _opCity)
  let domain = LYT.DRIVER_CONFIG configType
  TC.returnConfigs domain (cast merchantOpCityId) (cast merchant.id) _opCity

-- | Same shape as 'getNammaTagConfigPilotGetTableData', but reads the config
-- table directly instead of the effective (in-mem + Redis + rollout) value.
getNammaTagConfigPilotGetTableDataFromDB :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> LYT.ConfigType -> Environment.Flow LYT.TableDataResp
getNammaTagConfigPilotGetTableDataFromDB _merchantShortId _opCity configType = do
  LYTU.throwIfSensitiveConfigType configType
  merchant <- findMerchantByShortId _merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just _opCity)
  let domain = LYT.DRIVER_CONFIG configType
  TC.returnDBConfigs domain (cast merchantOpCityId) (cast merchant.id) _opCity

postNammaTagConfigPilotActionChange :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> LYT.ActionChangeRequest -> Environment.Flow Kernel.Types.APISuccess.APISuccess
postNammaTagConfigPilotActionChange _merchantShortId _opCity req = do
  merchant <- findMerchantByShortId _merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just _opCity)
  result <- YudhishthiraFlow.postNammaTagConfigPilotActionChange (Just $ cast merchant.id) (cast merchantOpCityId) req TC.handleConfigDBUpdate TC.returnConfigs _opCity
  let domain = case req of
        LYT.Conclude c -> c.domain
        LYT.Abort a -> a.domain
        LYT.Revert r -> r.domain
  case domain of
    LYT.DRIVER_CONFIG cfgType -> do
      TDL.deleteConfigHashKey (cast merchantOpCityId) domain
      TC.invalidateConfigCaches cfgType
      logDebug $ "CP Log: Cleared Cache for " <> show cfgType
    _ -> pure ()
  pure result

getNammaTagConfigPilotAllUiConfigs :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> Prelude.Maybe Prelude.Bool -> Environment.Flow [LYT.LogicDomain]
getNammaTagConfigPilotAllUiConfigs _merchantShortId _opCity mbUnderExp = do
  merchant <- findMerchantByShortId _merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just _opCity)
  YudhishthiraFlow.getNammaTagConfigPilotAllUiConfigs (cast merchantOpCityId) mbUnderExp LYT.DriverCfg

getNammaTagConfigPilotUiConfigDetails :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> LYT.UiDevicePlatformReq -> Environment.Flow [LYT.ConfigDetailsResp]
getNammaTagConfigPilotUiConfigDetails _merchantShortId _opCity req = do
  merchant <- findMerchantByShortId _merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just _opCity)
  let domain = LYT.UI_DRIVER req.deviceType req.platformType
  YudhishthiraFlow.getNammaTagConfigPilotUiConfigDetails (cast merchantOpCityId) domain

getNammaTagConfigPilotGetUiTableData :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> LYT.UiDevicePlatformReq -> Environment.Flow LYT.TableDataResp
getNammaTagConfigPilotGetUiTableData _merchantShortId _opCity req = do
  merchant <- findMerchantByShortId _merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just _opCity)
  let domain = LYT.UI_DRIVER req.deviceType req.platformType
  TC.returnConfigs domain (cast merchantOpCityId) (cast merchant.id) _opCity

postNammaTagConfigPilotGetPatchedElement :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> LYT.GetPatchedElementReq -> Environment.Flow LYT.GetPatchedElementResp
postNammaTagConfigPilotGetPatchedElement _merchantShortId _opCity req = do
  merchant <- findMerchantByShortId _merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just _opCity)
  YudhishthiraFlow.postNammaTagConfigPilotGetPatchedElement (cast merchantOpCityId) req

postNammaTagConfigPilotGetConfigWithDimensions :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> LYT.ConfigType -> LYT.ConfigPilotGetConfigRequest -> Environment.Flow LYT.TableDataResp
postNammaTagConfigPilotGetConfigWithDimensions _merchantShortId _opCity configType req = do
  unless (configType == req.configType) $
    throwError $ InvalidRequest "configType in the path does not match the request body"
  LYTU.throwIfSensitiveConfigType configType
  merchant <- findMerchantByShortId _merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just _opCity)
  let mocId = merchantOpCityId.getId
      dims = parseDims req.dimensions
  case req.configType of
    LYT.DriverPoolConfig -> do
      cfgs <- getConfig (DriverPoolConfigDimensions {merchantOperatingCityId = mocId, tripDistance = dimLookup "tripDistance" dims, area = dimLookup "area" dims, vehicleVariant = dimLookup "vehicleVariant" dims, tripCategory = dimLookup "tripCategory" dims}) (Just (SQDPC.findAllByMerchantOpCityId Nothing Nothing merchantOpCityId))
      pure LYT.TableDataResp {configs = map A.toJSON cfgs}
    LYT.TransporterConfig -> do
      cfg <- getConfig (TransporterConfigDimensions {merchantOperatingCityId = mocId}) Nothing
      pure LYT.TableDataResp {configs = map A.toJSON (maybeToList cfg)}
    LYT.PayoutConfig -> do
      cfgs <- getConfig (PayoutConfigDimensions {merchantOperatingCityId = mocId, vehicleCategory = dimLookup "vehicleCategory" dims, isPayoutEnabled = dimLookup "isPayoutEnabled" dims}) (Just (SQPC.findAllByMerchantOpCityId merchantOpCityId))
      pure LYT.TableDataResp {configs = map A.toJSON cfgs}
    LYT.RideRelatedNotificationConfig -> do
      cfgs <- getConfig (RideRelatedNotificationConfigDimensions {merchantOperatingCityId = mocId, timeDiffEvent = dimLookup "timeDiffEvent" dims}) (Just (SQRRNC.findAllByMerchantOperatingCityId merchantOpCityId))
      pure LYT.TableDataResp {configs = map A.toJSON cfgs}
    LYT.MerchantMessage -> do
      cfgs <- getConfig (MerchantMessageDimensions {merchantOperatingCityId = mocId, messageKey = dimLookup "messageKey" dims, vehicleCategory = dimLookup "vehicleCategory" dims}) (Just (SQMM.findAllByMerchantOpCityId merchantOpCityId))
      pure LYT.TableDataResp {configs = map A.toJSON cfgs}
    LYT.MerchantPushNotification -> do
      cfgs <- getConfig (MerchantPushNotificationDimensions {merchantOperatingCityId = mocId, key = dimLookup "key" dims, tripCategory = dimLookup "tripCategory" dims}) (Just (SQMPN.findAllByMerchantOpCityId merchantOpCityId))
      pure LYT.TableDataResp {configs = map A.toJSON cfgs}
    LYT.MerchantServiceUsageConfigDriver -> do
      cfg <- getConfig (MerchantServiceUsageConfigDimensions {merchantOperatingCityId = mocId}) Nothing
      pure LYT.TableDataResp {configs = map A.toJSON (maybeToList cfg)}
    LYT.DocumentVerificationConfig -> do
      cfgs <- getConfig (DocumentVerificationConfigDimensions {merchantOperatingCityId = mocId, documentType = dimLookup "documentType" dims, vehicleCategory = dimLookup "vehicleCategory" dims, onboardingType = dimLookup "onboardingType" dims, role = dimLookup "role" dims}) Nothing
      pure LYT.TableDataResp {configs = map A.toJSON cfgs}
    LYT.GoHomeConfig -> do
      cfg <- getConfig (GoHomeConfigDimensions {merchantOperatingCityId = mocId}) Nothing
      pure LYT.TableDataResp {configs = map A.toJSON (maybeToList cfg)}
    LYT.LeaderBoardConfig -> do
      cfgs <- getConfig (LeaderBoardConfigsDimensions {merchantOperatingCityId = mocId, leaderBoardType = dimLookup "leaderBoardType" dims}) (Just (SQLBC.findAllByMerchantOpCityId merchantOpCityId))
      pure LYT.TableDataResp {configs = map A.toJSON cfgs}
    LYT.ReminderConfig -> do
      cfgs <- getConfig (ReminderConfigDimensions {merchantOperatingCityId = mocId, documentType = dimLookup "documentType" dims}) (Just (SQRMC.findAllByMerchantOpCityId merchantOpCityId))
      pure LYT.TableDataResp {configs = map A.toJSON cfgs}
    LYT.RideEditChargeConfig -> do
      cfgs <- getConfig (RideEditChargeConfigDimensions {merchantOperatingCityId = mocId, vehicleServiceTier = dimLookup "vehicleServiceTier" dims}) Nothing
      pure LYT.TableDataResp {configs = map A.toJSON cfgs}
    LYT.FinanceAccountConfig -> do
      cfgs <- getConfig (FinanceAccountConfigDimensions {merchantOperatingCityId = mocId, counterpartyType = dimLookup "counterpartyType" dims}) Nothing
      pure LYT.TableDataResp {configs = map A.toJSON cfgs}
    LYT.ScheduledPayoutConfig -> do
      cfgs <- getConfig (ScheduledPayoutConfigDimensions {merchantOperatingCityId = mocId, isEnabled = dimLookup "isEnabled" dims, payoutCategory = dimLookup "payoutCategory" dims}) (Just (SQSPC.findAllByMerchantOpCityId merchantOpCityId))
      pure LYT.TableDataResp {configs = map A.toJSON cfgs}
    LYT.TagActionNotificationConfig -> do
      cfgs <- getConfig (TagActionNotificationConfigDimensions {merchantOperatingCityId = mocId, notificationKey = dimLookup "notificationKey" dims}) (Just (SQTANC.findAllByMerchantOperatingCityId (cast merchantOpCityId)))
      pure LYT.TableDataResp {configs = map A.toJSON cfgs}
    LYT.FleetOwnerDocumentVerificationConfig -> do
      cfgs <- getConfig (FleetOwnerDocumentVerificationConfigDimensions {merchantOperatingCityId = mocId, documentType = dimLookup "documentType" dims, role = dimLookup "role" dims}) Nothing
      pure LYT.TableDataResp {configs = map A.toJSON cfgs}
    LYT.RideFeedbackConfig -> do
      cfgs <- getConfig (RideFeedbackConfigDimensions {merchantOperatingCityId = mocId, enabled = dimLookup "enabled" dims, questionKey = dimLookup "questionKey" dims}) Nothing
      pure LYT.TableDataResp {configs = map A.toJSON cfgs}
    LYT.CoinsConfig -> do
      cfgs <- getConfig (CoinsConfigDimensions {merchantOptCityId = mocId, eventFunction = dimLookup "eventFunction" dims, merchantId = dimLookup "merchantId" dims, active = dimLookup "active" dims, vehicleCategory = dimLookup "vehicleCategory" dims, serviceTierType = dimLookup "serviceTierType" dims, eventName = dimLookup "eventName" dims, tripCategoryType = dimLookup "tripCategoryType" dims, configId = dimLookup "configId" dims}) (Just (SQCCfg.findAllByMerchantOptCityId merchantOpCityId))
      pure LYT.TableDataResp {configs = map A.toJSON cfgs}
    LYT.MerchantServiceConfigDriver -> do
      cfgs <- getConfig (MerchantServiceConfigDimensions {merchantOperatingCityId = mocId, merchantId = dimLookup "merchantId" dims, serviceName = dimLookup "serviceName" dims}) (Just (SQMSCE.findAllMerchantOpCityId merchantOpCityId))
      pure LYT.TableDataResp {configs = map A.toJSON cfgs}
    LYT.Exophone -> do
      cfgs <- getConfig (ExophoneDimensions {merchantOperatingCityId = mocId, phoneNumber = dimLookup "phoneNumber" dims, callService = dimLookup "callService" dims, exophoneType = dimLookup "exophoneType" dims}) (Just (SQEXO.findAllByMerchantOpCityId merchantOpCityId))
      pure LYT.TableDataResp {configs = map A.toJSON cfgs}
    LYT.Overlay -> do
      cfgs <- getConfig (OverlayDimensions {merchantOperatingCityId = mocId, overlayKey = dimLookup "overlayKey" dims, language = dimLookup "language" dims, udf1 = dimLookup "udf1" dims, vehicleCategory = dimLookup "vehicleCategory" dims}) (Just (SQOVL.findAllByMerchantOpCityId merchantOpCityId))
      pure LYT.TableDataResp {configs = map A.toJSON cfgs}
    LYT.Translation -> do
      cfg <- getConfig (TranslationDimensions {merchantOperatingCityId = Just mocId, messageKey = fromMaybe "" (dimLookup "messageKey" dims), language = dimLookup "language" dims}) (Just (Prelude.listToMaybe <$> SQTRE.findAllByMessageKey (fromMaybe "" (dimLookup "messageKey" dims))))
      pure LYT.TableDataResp {configs = map A.toJSON (maybeToList cfg)}
    LYT.IssueConfig -> do
      cfg <- getConfig (IssueConfigDimensions {merchantOperatingCityId = mocId, identifier = fromMaybe "" (dimLookup "identifier" dims)}) Nothing
      pure LYT.TableDataResp {configs = map A.toJSON (maybeToList cfg)}
    _ -> throwError $ InvalidRequest $ "Config type " <> show req.configType <> " is not supported for getConfigWithDimensions"
  where
    parseDims :: A.Value -> Maybe A.Object
    parseDims (A.Object o) = Just o
    parseDims _ = Nothing

    dimLookup :: A.FromJSON a => A.Key -> Maybe A.Object -> Maybe a
    dimLookup key obj = obj >>= AT.parseMaybe (A..: key)

getNammaTagConfigPilotGetDimensionSchema :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> LYT.ConfigType -> Environment.Flow LYT.DomainSchemaResp
getNammaTagConfigPilotGetDimensionSchema _merchantShortId _opCity configType =
  case configType of
    LYT.DriverPoolConfig -> pure $ mkDimSchema (Proxy @DriverPoolConfigDimensions)
    LYT.TransporterConfig -> pure $ mkDimSchema (Proxy @TransporterConfigDimensions)
    LYT.PayoutConfig -> pure $ mkDimSchema (Proxy @PayoutConfigDimensions)
    LYT.RideRelatedNotificationConfig -> pure $ mkDimSchema (Proxy @RideRelatedNotificationConfigDimensions)
    LYT.MerchantMessage -> pure $ mkDimSchema (Proxy @MerchantMessageDimensions)
    LYT.MerchantPushNotification -> pure $ mkDimSchema (Proxy @MerchantPushNotificationDimensions)
    LYT.MerchantServiceUsageConfigDriver -> pure $ mkDimSchema (Proxy @MerchantServiceUsageConfigDimensions)
    LYT.DocumentVerificationConfig -> pure $ mkDimSchema (Proxy @DocumentVerificationConfigDimensions)
    LYT.GoHomeConfig -> pure $ mkDimSchema (Proxy @GoHomeConfigDimensions)
    LYT.LeaderBoardConfig -> pure $ mkDimSchema (Proxy @LeaderBoardConfigsDimensions)
    LYT.ReminderConfig -> pure $ mkDimSchema (Proxy @ReminderConfigDimensions)
    LYT.RideEditChargeConfig -> pure $ mkDimSchema (Proxy @RideEditChargeConfigDimensions)
    LYT.FinanceAccountConfig -> pure $ mkDimSchema (Proxy @FinanceAccountConfigDimensions)
    LYT.ScheduledPayoutConfig -> pure $ mkDimSchema (Proxy @ScheduledPayoutConfigDimensions)
    LYT.TagActionNotificationConfig -> pure $ mkDimSchema (Proxy @TagActionNotificationConfigDimensions)
    LYT.FleetOwnerDocumentVerificationConfig -> pure $ mkDimSchema (Proxy @FleetOwnerDocumentVerificationConfigDimensions)
    LYT.CoinsConfig -> pure $ mkDimSchema (Proxy @CoinsConfigDimensions)
    LYT.RideFeedbackConfig -> pure $ mkDimSchema (Proxy @RideFeedbackConfigDimensions)
    LYT.MerchantServiceConfigDriver -> pure $ mkDimSchema (Proxy @MerchantServiceConfigDimensions)
    LYT.Exophone -> pure $ mkDimSchema (Proxy @ExophoneDimensions)
    LYT.Overlay -> pure $ mkDimSchema (Proxy @OverlayDimensions)
    LYT.Translation -> pure $ mkDimSchema (Proxy @TranslationDimensions)
    LYT.IssueConfig -> pure $ mkDimSchema (Proxy @IssueConfigDimensions)
    LYT.UiDriverConfig -> pure $ mkDimSchema (Proxy @UiDriverConfigDimensions)
    _ -> throwError $ InvalidRequest $ "Dimension schema not available for " <> show configType
  where
    mkDimSchema :: forall a. (A.ToJSON a, Prelude.ToSchema a) => Proxy a -> LYT.DomainSchemaResp
    mkDimSchema p =
      LYT.DomainSchemaResp
        { LYT.defaultValue = A.Null,
          LYT.schema = toInlinedSchemaValue p
        }

postNammaTagConfigPilotCreateRow :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> LYT.ConfigType -> LYT.ConfigPilotCreateRowRequest -> Environment.Flow Kernel.Types.APISuccess.APISuccess
postNammaTagConfigPilotCreateRow _merchantShortId _opCity configType req = do
  unless (configType == req.configType) $
    throwError $ InvalidRequest "configType in the path does not match the request body"
  merchant <- findMerchantByShortId _merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just _opCity)
  case req.configType of
    LYT.DriverPoolConfig -> do
      cfg :: DTD.DriverPoolConfig <- parseConfigData req.configData
      SQDPC.create cfg
      invalidateConfigInMem LYT.DriverPoolConfig
    LYT.TransporterConfig -> do
      cfg :: DTT.TransporterConfig <- parseConfigData req.configData
      existing <- SQTC.findByMerchantOpCityId merchantOpCityId
      when (isJust existing) $ throwError $ InvalidRequest "TransporterConfig already exists for this merchantOperatingCityId"
      SQTC.create cfg
      invalidateConfigInMem LYT.TransporterConfig
    LYT.PayoutConfig -> do
      cfg :: DTP.PayoutConfig <- parseConfigData req.configData
      SQPC.create cfg
      invalidateConfigInMem LYT.PayoutConfig
    LYT.RideRelatedNotificationConfig -> do
      cfg :: DTRN.RideRelatedNotificationConfig <- parseConfigData req.configData
      SQRRNC.create cfg
      invalidateConfigInMem LYT.RideRelatedNotificationConfig
    LYT.MerchantMessage -> do
      cfg :: DTM.MerchantMessage <- parseConfigData req.configData
      SQMM.create cfg
      invalidateConfigInMem LYT.MerchantMessage
    LYT.MerchantPushNotification -> do
      cfg :: DTPN.MerchantPushNotification <- parseConfigData req.configData
      -- Upsert on the runtime lookup slot (city + key + language + tripCategory +
      -- subCategory): a second create for the same slot would insert a duplicate row
      -- that findMatchingMerchantPNByKey resolves arbitrarily. Updating in place (id
      -- preserved) is also the dashboard's only edit path for PN content.
      existingRows <- SQMPN.findAllByMerchantOpCityIdAndMessageKey cfg.merchantOperatingCityId cfg.key
      let sameSlot r = r.language == cfg.language && r.tripCategory == cfg.tripCategory && r.fcmSubCategory == cfg.fcmSubCategory
      case find sameSlot existingRows of
        Just existing -> SQMPN.updateByPrimaryKey $ cfg {DTPN.id = existing.id, DTPN.createdAt = existing.createdAt}
        Nothing -> SQMPN.create cfg
      CQMPN.clearCache cfg.merchantOperatingCityId cfg.key cfg.tripCategory
      invalidateConfigInMem LYT.MerchantPushNotification
    LYT.MerchantServiceUsageConfigDriver -> do
      cfg :: DMSUC.MerchantServiceUsageConfig <- parseConfigData req.configData
      existing <- SQMSUC.findByMerchantOpCityId merchantOpCityId
      when (isJust existing) $ throwError $ InvalidRequest "MerchantServiceUsageConfig already exists for this merchantOperatingCityId"
      SQMSUC.create cfg
      invalidateConfigInMem LYT.MerchantServiceUsageConfigDriver
    LYT.DocumentVerificationConfig -> do
      cfg :: DDVC.DocumentVerificationConfig <- parseConfigData (withDefaultRole req.configData)
      rejectTakeoverPhotoConfig cfg.documentType
      when (cfg.role /= DP.DRIVER && not (DFO.isFleetOnboardingType cfg.onboardingType)) $
        throwError $ InvalidRequest "A non-DRIVER role needs a FleetOnboarding onboardingType"
      when (cfg.role /= DP.DRIVER && cfg.vehicleCategory /= DVehCat.CAR) $
        throwError $ InvalidRequest "Only CAR vehicleCategory is allowed for non-DRIVER roles"
      SQDVC.create cfg {DDVC.permitType = Just (fromMaybe DDVC.NONE cfg.permitType)}
      CQDVC.clearCache cfg.merchantOperatingCityId
      TC.invalidateConfigCaches LYT.DocumentVerificationConfig
    LYT.GoHomeConfig -> do
      cfg :: DGHC.GoHomeConfig <- parseConfigData req.configData
      existing <- SQGHC.findByMerchantOpCityId merchantOpCityId
      when (isJust existing) $ throwError $ InvalidRequest "GoHomeConfig already exists for this merchantOperatingCityId"
      SQGHC.create cfg
      invalidateConfigInMem LYT.GoHomeConfig
    LYT.LeaderBoardConfig -> do
      cfg :: DLBC.LeaderBoardConfigs <- parseConfigData req.configData
      SQLBC.create cfg
      invalidateConfigInMem LYT.LeaderBoardConfig
    LYT.RideFeedbackConfig -> do
      cfg :: DRFCfg.RideFeedbackConfig <- parseConfigData req.configData
      unless (cfg.merchantOperatingCityId == merchantOpCityId) $ throwError $ InvalidRequest "RideFeedbackConfig must belong to this merchantOperatingCityId"
      -- Checked against the questions as everyone gets them (stored rows with the base patch).
      cityConfigs <- patchRideFeedbackCity merchantOpCityId [] >>= either (throwError . RideFeedbackInvalidConfig) pure . snd
      when (any ((== cfg.questionKey) . (.questionKey)) cityConfigs) $ throwError $ RideFeedbackConfigAlreadyExists cfg.questionKey
      let errors = SRFV.validateConfig cityConfigs cfg
      unless (null errors) $ throwError $ RideFeedbackInvalidConfig errors
      SQRFCfg.create cfg
      invalidateConfigInMem LYT.RideFeedbackConfig
    LYT.ReminderConfig -> do
      cfg :: DRMC.ReminderConfig <- parseConfigData req.configData
      SQRMC.create cfg
      invalidateConfigInMem LYT.ReminderConfig
    LYT.RideEditChargeConfig -> do
      cfg :: DRECC.RideEditChargeConfig <- parseConfigData req.configData
      unless (cfg.merchantId == merchant.id && cfg.merchantOperatingCityId == merchantOpCityId) $
        throwError $ InvalidRequest "RideEditChargeConfig must belong to this merchant and merchantOperatingCityId"
      cityConfigs <- RECC.findAllCurrent merchantOpCityId
      when (any ((== cfg.vehicleServiceTier) . (.vehicleServiceTier)) cityConfigs) $
        throwError $ InvalidRequest "A RideEditChargeConfig already exists for this merchantOperatingCityId and vehicleServiceTier"
      let errors = SREC.rideEditChargeConfigErrors cfg
      unless (null errors) $ throwError $ InvalidRequest (Text.intercalate "; " errors)
      SQRECC.create cfg
      invalidateConfigInMem LYT.RideEditChargeConfig
    LYT.FinanceAccountConfig -> do
      cfg :: DFAC.FinanceAccountConfig <- parseConfigData req.configData
      unless (cfg.merchantId == merchant.id.getId && cfg.merchantOperatingCityId `elem` [merchantOpCityId.getId, "*"]) $
        throwError $ InvalidRequest "FinanceAccountConfig must belong to this merchant, with this merchantOperatingCityId or '*'"
      cityConfigs <- FACC.findAllForCity merchantOpCityId
      walletErrors <- driverWalletClassErrors merchantOpCityId cityConfigs (cityConfigs <> [cfg])
      let errors = SFAR.financeAccountConfigErrors cfg <> SFAR.duplicateClassErrors (cityConfigs <> [cfg]) <> walletErrors
      unless (null errors) $ throwError $ InvalidRequest (Text.intercalate "; " errors)
      QFAC.create cfg
      FACC.clearFinanceAccountConfigCache merchant.id.getId
      invalidateConfigInMem LYT.FinanceAccountConfig
    LYT.ScheduledPayoutConfig -> do
      cfg :: DSPC.ScheduledPayoutConfig <- parseConfigData req.configData
      SQSPC.create cfg
      invalidateConfigInMem LYT.ScheduledPayoutConfig
    LYT.FleetOwnerDocumentVerificationConfig -> do
      cfg :: DFODVC.FleetOwnerDocumentVerificationConfig <- parseConfigData req.configData
      rejectTakeoverPhotoConfig cfg.documentType
      whenM (fleetConfigsLiveInDvc cfg.merchantOperatingCityId) $
        throwError $ InvalidRequest "Fleet document configs of this city are in DocumentVerificationConfig; create the row there with its role."
      SQFODVC.create cfg
      invalidateConfigInMem LYT.FleetOwnerDocumentVerificationConfig
    LYT.TagActionNotificationConfig -> do
      cfg :: DTANC.TagActionNotificationConfig <- parseConfigData req.configData
      SQTANC.create cfg
      invalidateConfigInMem LYT.TagActionNotificationConfig
    LYT.Exophone -> do
      cfg :: DTEXO.Exophone <- parseConfigData req.configData
      SQEXO.create cfg
      invalidateConfigInMem LYT.Exophone
    LYT.Overlay -> do
      cfg :: DTOVL.Overlay <- parseConfigData req.configData
      SQOVL.create cfg
      invalidateConfigInMem LYT.Overlay
    LYT.Translation -> do
      cfg :: DTTR.Translations <- parseConfigData req.configData
      SQTR.create cfg
      invalidateConfigInMem LYT.TranslationDriver
    LYT.IssueConfig -> do
      cfg :: DIC.IssueConfig <- parseConfigData req.configData
      SQICfg.create cfg
      invalidateConfigInMem LYT.IssueConfigDriver
    LYT.UiDriverConfig -> do
      cfg :: DTDC.UiDriverConfig <- parseConfigData req.configData
      SQU.create cfg
      invalidateConfigInMem LYT.UiDriverConfig
    _ -> throwError $ InvalidRequest $ "Config type " <> show req.configType <> " is not supported for createRow"
  pure Kernel.Types.APISuccess.Success
  where
    withDefaultRole :: A.Value -> A.Value
    withDefaultRole (A.Object o) = A.Object (AKM.insertWith (\_ existing -> existing) "role" (A.String "DRIVER") o)
    withDefaultRole other = other
    parseConfigData :: forall a m. (A.FromJSON a, MonadFlow m) => A.Value -> m a
    parseConfigData val = case A.fromJSON val of
      A.Success cfg -> pure cfg
      A.Error err -> throwError $ InvalidRequest $ "Invalid config data: " <> show err

-- | A city's ride feedback questions: the stored rows, and the rows with the base patch and then
-- @rules@ applied (Left: the questions the patches broke). With no rules, the questions as everyone
-- is served them outside any staged change.
patchRideFeedbackCity :: Id DMOC.MerchantOperatingCity -> [A.Value] -> Environment.Flow ([DRFCfg.RideFeedbackConfig], Either [Text] [DRFCfg.RideFeedbackConfig])
patchRideFeedbackCity merchantOpCityId rules = do
  rows <- findAllCurrent merchantOpCityId
  let domain = LYT.DRIVER_CONFIG LYT.RideFeedbackConfig
  mbBase <- CADLR.findBaseRolloutByMerchantOpCityAndDomain (cast merchantOpCityId) domain
  baseLogics <- maybe (pure []) (\base -> map (.logic) <$> CADLE.findByDomainAndVersion domain base.version) mbBase
  patched <- forM (zip [0 ..] rows) $ \(identifier, row) -> do
    resp <- LYTU.runLogics (baseLogics <> rules) (LYT.Config row Nothing identifier)
    pure $ case A.fromJSON resp.result of
      A.Success (cfg :: LYT.Config DRFCfg.RideFeedbackConfig) -> Right cfg.config
      A.Error err -> Left (row.questionKey <> ": " <> Text.pack err)
  pure (rows, case partitionEithers patched of ([], ok) -> Right ok; (errs, _) -> Left errs)

-- | The rows of a city that become an RC takeover photo config once @rules@ are applied on top of the base
--   patch. With no stored rows, the default row is checked.
documentVerificationConfigPatchErrors :: Id DMOC.MerchantOperatingCity -> DDVC.DocumentVerificationConfig -> [A.Value] -> Environment.Flow [Text]
documentVerificationConfigPatchErrors merchantOpCityId defaultConfig rules = do
  stored <- SQDVC.findAllByMerchantOpCityId Nothing Nothing merchantOpCityId
  let rows = if null stored then [defaultConfig] else stored
      domain = LYT.DRIVER_CONFIG LYT.DocumentVerificationConfig
  mbBase <- CADLR.findBaseRolloutByMerchantOpCityAndDomain (cast merchantOpCityId) domain
  baseLogics <- maybe (pure []) (\base -> map (.logic) <$> CADLE.findByDomainAndVersion domain base.version) mbBase
  fmap concat . forM (zip [0 ..] rows) $ \(identifier, row) -> do
    resp <- LYTU.runLogics (baseLogics <> rules) (LYT.Config row Nothing identifier)
    pure $ case A.fromJSON resp.result of
      A.Success (cfg :: LYT.Config DDVC.DocumentVerificationConfig)
        | cfg.config.documentType == DDVC.RCTakeoverPhoto -> [show row.documentType <> ": RCTakeoverPhoto is not an onboarding document and can't have a config"]
      _ -> []

-- | What is wrong with each of a city's ride edit charge rows once @rules@ are applied on top of the base patch.
rideEditChargePatchErrors :: Id DMOC.MerchantOperatingCity -> [A.Value] -> Environment.Flow [Text]
rideEditChargePatchErrors merchantOpCityId rules = do
  rows <- RECC.findAllCurrent merchantOpCityId
  let domain = LYT.DRIVER_CONFIG LYT.RideEditChargeConfig
  mbBase <- CADLR.findBaseRolloutByMerchantOpCityAndDomain (cast merchantOpCityId) domain
  baseLogics <- maybe (pure []) (\base -> map (.logic) <$> CADLE.findByDomainAndVersion domain base.version) mbBase
  fmap concat . forM (zip [0 ..] rows) $ \(identifier, row) -> do
    resp <- LYTU.runLogics (baseLogics <> rules) (LYT.Config row Nothing identifier)
    let rowName = maybe "all tiers" show row.vehicleServiceTier <> ": "
    pure $ case A.fromJSON resp.result of
      A.Success (cfg :: LYT.Config DRECC.RideEditChargeConfig) -> map (rowName <>) (SREC.rideEditChargeConfigErrors cfg.config)
      A.Error err -> [rowName <> Text.pack err]

financeAccountConfigPatchErrors :: Id DMOC.MerchantOperatingCity -> [A.Value] -> Environment.Flow [Text]
financeAccountConfigPatchErrors merchantOpCityId rules = do
  rows <- FACC.findAllForCity merchantOpCityId
  let domain = LYT.DRIVER_CONFIG LYT.FinanceAccountConfig
  mbBase <- CADLR.findBaseRolloutByMerchantOpCityAndDomain (cast merchantOpCityId) domain
  baseLogics <- maybe (pure []) (\base -> map (.logic) <$> CADLE.findByDomainAndVersion domain base.version) mbBase
  patched <- forM (zip [0 ..] rows) $ \(identifier, row) -> do
    resp <- LYTU.runLogics (baseLogics <> rules) (LYT.Config row Nothing identifier)
    let rowName = row.merchantOperatingCityId <> " / " <> show row.accountType <> " / " <> maybe "any counterparty" show row.counterpartyType <> ": "
    pure $ case A.fromJSON resp.result of
      A.Success (cfg :: LYT.Config DFAC.FinanceAccountConfig) -> Right (cfg.config, map (rowName <>) (SFAR.financeAccountConfigErrors cfg.config))
      A.Error err -> Left (rowName <> Text.pack err)
  current <- forM (zip [0 ..] rows) $ \(identifier, row) -> do
    resp <- LYTU.runLogics baseLogics (LYT.Config row Nothing identifier)
    pure $ case A.fromJSON resp.result of
      A.Success (cfg :: LYT.Config DFAC.FinanceAccountConfig) -> cfg.config
      A.Error _ -> row
  let (parseErrors, ok) = partitionEithers patched
  walletErrors <- if null parseErrors then driverWalletClassErrors merchantOpCityId current (map fst ok) else pure []
  pure $ parseErrors <> concatMap snd ok <> SFAR.duplicateClassErrors (map fst ok) <> walletErrors

-- | What is wrong with a city's driver wallet once its account-class rows go from @before@ to @after@: the
-- checks a change to the wallet settings of its TransporterConfig runs ('WalletAccount.driverWalletConfigErrors'),
-- on the driver wallet class the rows resolve to (a merchant-wide '*' row included). Checked only when the change
-- moves that class, so an unrelated row is never blocked by settings that were already wrong.
driverWalletClassErrors :: Id DMOC.MerchantOperatingCity -> [DFAC.FinanceAccountConfig] -> [DFAC.FinanceAccountConfig] -> Environment.Flow [Text]
driverWalletClassErrors merchantOpCityId before after = do
  city <- CQMOC.findById merchantOpCityId >>= fromMaybeM (MerchantOperatingCityNotFound merchantOpCityId.getId)
  let walletClass = SFAR.driverWalletClass city.merchantId.getId merchantOpCityId.getId
      changed = walletClass after
  if changed == walletClass before
    then pure []
    else do
      transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (InvalidRequest $ "TransporterConfig not found for city: " <> merchantOpCityId.getId)
      WalletAccount.driverWalletConfigErrors transporterConfig changed <$> CQVST.findAllByMerchantOpCityId merchantOpCityId Nothing

-- | What is wrong with a city's wallet settings (driver wallet config, ride GST) or its events window
-- size once @rules@ are applied to its stored TransporterConfig on top of the base patch. Each is
-- checked only when @rules@ change it, so an unrelated patch is never blocked by settings that were
-- already wrong.
transporterConfigPatchErrors :: Id DMOC.MerchantOperatingCity -> [A.Value] -> Environment.Flow [Text]
transporterConfigPatchErrors merchantOpCityId rules = do
  mbRow <- SQTC.findByMerchantOpCityId merchantOpCityId
  case mbRow of
    Nothing -> pure []
    Just row -> do
      let domain = LYT.DRIVER_CONFIG LYT.TransporterConfig
      mbBase <- CADLR.findBaseRolloutByMerchantOpCityAndDomain (cast merchantOpCityId) domain
      baseLogics <- maybe (pure []) (\base -> map (.logic) <$> CADLE.findByDomainAndVersion domain base.version) mbBase
      let applyLogics logics = do
            resp <- LYTU.runLogics logics (LYT.Config row Nothing 0)
            pure $ case A.fromJSON resp.result of
              A.Success (cfg :: LYT.Config DTT.TransporterConfig) -> Just cfg.config
              A.Error _ -> Nothing -- a patch that does not parse is reported by the generic check
      mbCurrent <- applyLogics baseLogics
      mbPatched <- applyLogics (baseLogics <> rules)
      case (mbCurrent, mbPatched) of
        (Just current, Just patched) -> do
          walletErrors <-
            if patched.driverWalletConfig /= current.driverWalletConfig || patched.taxConfig.rideGst /= current.taxConfig.rideGst
              then
                WalletAccount.driverWalletConfigErrors patched
                  <$> Wallet.walletClassConfig patched.merchantId.getId merchantOpCityId.getId FAccount.DRIVER
                  <*> CQVST.findAllByMerchantOpCityId merchantOpCityId Nothing
              else pure []
          pure $
            walletErrors
              <> BEWindow.eventsWindowSizeErrors current.eventsWindowSize patched.eventsWindowSize
              <> BLowRating.lowRatingThresholdErrors current.lowRatingThreshold patched.lowRatingThreshold
        _ -> pure []

-- { os :: DeviceType,
--     language :: Language,
--     bundle :: Maybe Text,
--     platform :: PlatformType,
--     merchantId :: Text,
--     city :: Kernel.Types.Beckn.Context.City,
--     toss :: Maybe Int

-- LYT.UI_DRIVER dt pt -> do
--   uiDriverCfg <- QUiC.findUIConfig (LYT.UiConfigRequest dt Nothing Nothing pt (cast merchant.id.getId) (cast merchantOpCityId)) merchantOpCityId
--   let configWrapper :: [LYT.Config DTT.TransporterConfig] =
--         zipWith
--           (\id cfg -> cfg {LYT.identifier = id})
--           [0 ..]
--           [(\cfg -> LYT.Config {config = cfg, extraDimensions = Nothing, identifier = 0}) transporterCfg]
--   patchedConfigs <- mapM (LYTU.runLogics baseLogics) configWrapper
--   mbCfgs :: [Maybe (LYT.Config DTT.TransporterConfig)] <-
--     mapM
--       ( \resp ->
--           case (A.fromJSON resp.result :: A.Result (LYT.Config DTT.TransporterConfig)) of
--             A.Success tc -> pure $ Just tc
--             A.Error e -> throwError $ InvalidRequest $ "Error occurred while applying JSON patch to transporter config. " <> show e
--       )
--       patchedConfigs
--   let configsToUpdate :: [DTT.TransporterConfig] =
--         catMaybes $
--           zipWith
--             ( \cfg mbCfg ->
--                 case mbCfg of
--                   Just cfg' | cfg /= cfg' -> Just cfg'.config
--                   _ -> Nothing
--             )
--             configWrapper
--             mbCfgs
--   mapM_ SCMT.update configsToUpdate

-- | Get behavior visibility for any entity (driver/rider).
-- Returns all tracked counters, active blocks (with TTL), and active cooldowns.
-- Config-driven: no Redis SCAN, queries known action types and reason tags.
getNammaTagBehaviorVisibility ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Text -> -- entityType: "DRIVER" or "RIDER"
  Text -> -- entityId
  Environment.Flow BTT.EntityBehaviorVisibility
getNammaTagBehaviorVisibility merchantShortId opCity entityTypeText entityId = do
  entityType <- case entityTypeText of
    "DRIVER" -> pure BTT.DRIVER
    "RIDER" -> pure BTT.RIDER
    other -> throwError $ InvalidRequest $ "Invalid entityType: " <> other <> ". Expected DRIVER or RIDER."
  merchant <- findMerchantByShortId merchantShortId
  _merchantOpCityId <- CQMOC.getMerchantOpCityId Prelude.Nothing merchant (Prelude.Just opCity)
  BehaviorVisibility.getEntityBehaviorVisibility entityType entityId Prelude.Nothing

mkNammaTagDetailsResp :: Lib.Yudhishthira.Types.NammaTagV2.NammaTagV2 -> [LYT.ApplicationEvent] -> Map.Map Text (Maybe A.Value) -> LYT.NammaTagDetailsResp
mkNammaTagDetailsResp tag events inputDataMap =
  LYT.NammaTagDetailsResp
    { actionEngine = tag.actionEngine,
      category = tag.category,
      description = tag.description,
      tagInfo = TE.decodeUtf8 $ BSL.toStrict $ A.encode tag.info,
      name = tag.name,
      possibleValues = tag.possibleValues,
      rule = tag.rule,
      validity = tag.validity,
      tagStages = events,
      defaultInputDataPerEvent = inputDataMap,
      createdAt = tag.createdAt,
      updatedAt = tag.updatedAt
    }

postNammaTagConfigPilotVerify :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> LYT.ConfigType -> LYT.ConfigPilotVerifyReq -> Environment.Flow LYT.AppDynamicLogicResp
postNammaTagConfigPilotVerify merchantShortId opCity configType req =
  postNammaTagAppDynamicLogicVerify merchantShortId opCity $
    LYT.AppDynamicLogicReq
      { rules = req.rules,
        inputData = req.inputData,
        description = req.description,
        shouldUpdateRule = req.shouldUpdateRule,
        verifyOutput = req.verifyOutput,
        domain = LYT.DRIVER_CONFIG configType,
        settings = Nothing
      }

postNammaTagConfigPilotUpsertLogicRollout :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> LYT.ConfigType -> LYT.ConfigPilotRolloutReq -> Environment.Flow Kernel.Types.APISuccess.APISuccess
postNammaTagConfigPilotUpsertLogicRollout merchantShortId opCity configType req =
  postNammaTagAppDynamicLogicUpsertLogicRollout merchantShortId opCity (map toRolloutObject req)
  where
    toRolloutObject :: LYT.ConfigPilotRolloutObject -> LYT.LogicRolloutObject
    toRolloutObject r =
      LYT.LogicRolloutObject
        { domain = LYT.DRIVER_CONFIG configType,
          timeBounds = r.timeBounds,
          rollout = r.rollout,
          modifiedBy = r.modifiedBy
        }

postNammaTagConfigPilotRolloutAction :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> LYT.ConfigType -> LYT.ConfigPilotActionChangeRequest -> Environment.Flow Kernel.Types.APISuccess.APISuccess
postNammaTagConfigPilotRolloutAction merchantShortId opCity configType req =
  postNammaTagConfigPilotActionChange merchantShortId opCity actionChangeReq
  where
    logicDomain = LYT.DRIVER_CONFIG configType
    actionChangeReq = case req of
      LYT.ConfigPilotConclude c -> LYT.Conclude LYT.ConcludeReq {version = c.version, domain = logicDomain}
      LYT.ConfigPilotAbort a -> LYT.Abort LYT.AbortReq {version = a.version, domain = logicDomain}
      LYT.ConfigPilotRevert -> LYT.Revert LYT.RevertReq {domain = logicDomain}

--------------------------------------------------------------------------------------
-- Behaviour switchboard: one-call enablement of behaviour packs per city.
-- Canonical rulebooks are marked by a 0% base rollout under the reserved "default"
-- city (never selected at runtime; behaviour domains also skip the default-city
-- fallback entirely — see Tools.DynamicLogic).

getNammaTagBehaviorStatus :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> Environment.Flow LYT.BehaviourStatusRes
getNammaTagBehaviorStatus merchantShortId opCity = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (InvalidRequest $ "TransporterConfig not found for city: " <> merchantOpCityId.getId)
  cityOverlays <- SQOVL.findAllByMerchantOpCityId merchantOpCityId
  blockReasons <- CQDBR.findAll
  behaviours <- Prelude.forM BPacks.behaviourPacks $ \bPack -> do
    cityRollouts <- CADLR.findByMerchantOpCityAndDomain (cast merchantOpCityId) bPack.packDomain
    mbCanonical <- CADLR.findBaseRolloutByMerchantOpCityAndDomain (Id "default") bPack.packDomain
    let activeRollouts = filter (\r -> r.isBaseVersion /= Just True && r.timeBounds == "Unbounded") (TDL.filterActiveRollouts cityRollouts)
        mbActive = Prelude.find (\r -> r.percentageRollout > 0) activeRollouts <|> Prelude.listToMaybe activeRollouts
        isEnabled = maybe False ((> 0) . (.percentageRollout)) mbActive
        mbActiveVersion = mbActive <&> (.version)
        mbCanonicalVersion = mbCanonical <&> (.version)
        versionState
          | not isEnabled = LYT.BehaviourNotEnabled
          | mbActiveVersion == mbCanonicalVersion && Prelude.isJust mbCanonicalVersion = LYT.BehaviourCanonical
          | Just av <- mbActiveVersion, Just cv <- mbCanonicalVersion, av < cv = LYT.BehaviourStaleCanonical
          | otherwise = LYT.BehaviourCustom
    -- The pack lists the keys its seeded templates need, but the city's rulebook is
    -- free to reference others: check every NUDGE/WARN key the ACTIVE version actually
    -- uses, so a rulebook pointing at a missing overlay shows up as a failing prereq.
    rulebookKeys <- case mbActiveVersion of
      Nothing -> pure []
      Just v -> do
        elements <- CADLE.findByDomainAndVersion bPack.packDomain v
        pure $ DL.nub $ concatMap (collectOverlayKeys . (.logic)) elements
    -- An EVENTS version uses its own overlays, not the TIME template's daily/weekly ones.
    activeIsEvents <- maybe (pure False) (BEWindow.isEventsVersion bPack.packDomain) mbActiveVersion
    let packKeys = BEWindow.versionOverlayKeys bPack activeIsEvents
        overlaySatisfied key = any (\o -> o.overlayKey == key) cityOverlays
        overlayPrereqs =
          packKeys <&> \key ->
            let rows = filter (\o -> o.overlayKey == key) cityOverlays
             in LYT.BehaviourPrereqStatus {name = key, kind = LYT.OVERLAY_KEY, satisfied = not (null rows), detail = Just ("rows: " <> show (length rows))}
        rulebookOverlayPrereqs =
          filter (`notElem` packKeys) rulebookKeys <&> \key ->
            LYT.BehaviourPrereqStatus {name = key, kind = LYT.OVERLAY_KEY, satisfied = overlaySatisfied key, detail = Just "referenced by the active rulebook"}
        togglePrereqs =
          bPack.configPrereqs <&> \prereq ->
            LYT.BehaviourPrereqStatus {name = prereq.prereqName, kind = LYT.CONFIG_TOGGLE, satisfied = prereq.isSatisfied transporterConfig, detail = Nothing}
        blockReasonPrereqs =
          bPack.blockReasonSeeds <&> \seed ->
            LYT.BehaviourPrereqStatus {name = seed.seedReasonCode, kind = LYT.BLOCK_REASON, satisfied = any (\br -> br.reasonCode.getId == seed.seedReasonCode) blockReasons, detail = Nothing}
    pure $
      LYT.BehaviourDomainStatus
        { domain = bPack.packDomain,
          enabled = isEnabled,
          percentageRollout = mbActive <&> (.percentageRollout),
          activeVersion = mbActiveVersion,
          canonicalVersion = mbCanonicalVersion,
          versionState = versionState,
          prerequisites = overlayPrereqs <> rulebookOverlayPrereqs <> togglePrereqs <> blockReasonPrereqs
        }
  pure $ LYT.BehaviourStatusRes behaviours

-- | Every overlay key a rulebook's NUDGE/WARN consequences reference: any string
-- found under a "nudgeKey"/"warnKey" field, however the rule builds its objects
-- (plain object or the `cat` single-key-object idiom).
collectOverlayKeys :: A.Value -> [Text]
collectOverlayKeys = go
  where
    go (A.Object o) = concatMap goPair (AKM.toList o)
    go (A.Array a) = concatMap go (toList a)
    go _ = []
    goPair (k, A.String s) | AK.toText k `elem` ["nudgeKey", "warnKey"] = [s]
    goPair (_, v) = go v

postNammaTagBehaviorEnable :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> LYT.LogicDomain -> Text -> Text -> LYT.EnableBehaviourReq -> Environment.Flow Kernel.Types.APISuccess.APISuccess
postNammaTagBehaviorEnable merchantShortId opCity domain requestorId requestorName req = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  bPack <- BPacks.findPack domain & fromMaybeM (InvalidRequest $ "No behaviour pack registered for domain: " <> show domain)
  version <- case req.overrideVersion of
    Just v -> pure v
    Nothing -> do
      mbCanonical <- CADLR.findBaseRolloutByMerchantOpCityAndDomain (Id "default") domain
      canonical <- mbCanonical & fromMaybeM (InvalidRequest $ "No canonical rulebook marked for domain: " <> show domain <> ". Author one via the verify flow and markCanonical.")
      pure canonical.version
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (InvalidRequest $ "TransporterConfig not found for city: " <> merchantOpCityId.getId)
  let unsatisfied = filter (\prereq -> not (prereq.isSatisfied transporterConfig)) bPack.configPrereqs
  unless (null unsatisfied) $
    throwError $ InvalidRequest $ "Unsatisfied transporter_config prerequisites (set them first): " <> Text.intercalate ", " (map (.prereqName) unsatisfied)
  let percentage = fromMaybe 100 req.percentageRollout
  when (percentage < 0 || percentage > 100) $ throwError $ InvalidRequest "percentageRollout must be within [0, 100]"
  let rolloutObj =
        LYT.LogicRolloutObject
          { domain = domain,
            timeBounds = "Unbounded",
            rollout = [LYT.RolloutVersion {version = version, rolloutPercentage = percentage, versionDescription = Just ("Enabled via behaviour switchboard by " <> requestorName), experimentGroup = Nothing}],
            modifiedBy = Just (Id requestorId)
          }
  BEWindow.validateEventsRollout merchantOpCityId [rolloutObj]
  void $ YudhishthiraFlow.upsertLogicRollout (Just $ cast merchant.id) (cast merchantOpCityId) [rolloutObj] TC.returnConfigs opCity
  -- Seed the pack's template keys PLUS every NUDGE/WARN key the enabled rulebook
  -- version actually references, so a customised rulebook never points at an
  -- overlay the city doesn't have.
  elements <- CADLE.findByDomainAndVersion domain version
  let rulebookKeys = DL.nub $ concatMap (collectOverlayKeys . (.logic)) elements
  versionIsEvents <- BEWindow.isEventsVersion domain version
  let overlayKeysToSeed = DL.nub $ BEWindow.versionOverlayKeys bPack versionIsEvents <> rulebookKeys
  seedBehaviourOverlays merchant merchantOpCityId overlayKeysToSeed
  seedBehaviourBlockReasons bPack
  logInfo $ "Behaviour " <> show domain <> " enabled at " <> show percentage <> "% (version " <> show version <> ") in city " <> merchantOpCityId.getId <> " by " <> requestorId
  pure Kernel.Types.APISuccess.Success
  where
    seedBehaviourOverlays merchant merchantOpCityId overlayKeys =
      unless (null overlayKeys) $ do
        templates <- SQOVL.findAllByMerchantOpCityId (Id "default")
        cityOverlays <- SQOVL.findAllByMerchantOpCityId merchantOpCityId
        let wanted = filter (\o -> o.overlayKey `elem` overlayKeys) templates
            missingTemplateKeys = filter (\k -> not (any (\o -> o.overlayKey == k) templates)) overlayKeys
            alreadyPresent tmpl = any (\c -> c.overlayKey == tmpl.overlayKey && c.language == tmpl.language && c.udf1 == tmpl.udf1 && c.vehicleCategory == tmpl.vehicleCategory) cityOverlays
            toCopy = filter (not . alreadyPresent) wanted
        unless (null missingTemplateKeys) $
          logWarning $ "Behaviour enable: no default-city overlay templates found for keys: " <> show missingTemplateKeys <> " — seed them under the \"default\" city; nudges/warns will no-op until then."
        Prelude.forM_ toCopy $ \tmpl -> do
          newId <- Id <$> generateGUID
          SQOVL.create tmpl {DTOVL.id = newId, DTOVL.merchantId = merchant.id, DTOVL.merchantOperatingCityId = merchantOpCityId}
        unless (null toCopy) $ CQOverlay.clearCache merchantOpCityId
    seedBehaviourBlockReasons bPack =
      Prelude.forM_ bPack.blockReasonSeeds $ \seed -> do
        mbExisting <- QDBR.findByPrimaryKey (Id seed.seedReasonCode)
        when (Prelude.isNothing mbExisting) $ do
          now <- getCurrentTime
          QDBR.create $
            DDBR.DriverBlockReason
              { reasonCode = Id seed.seedReasonCode,
                blockReason = seed.seedReasonDescription,
                blockTimeInHours = seed.seedBlockTimeInHours,
                merchantId = Nothing,
                merchantOperatingCityId = Nothing,
                createdAt = now,
                updatedAt = now
              }

postNammaTagBehaviorDisable :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> LYT.LogicDomain -> Text -> Text -> Environment.Flow Kernel.Types.APISuccess.APISuccess
postNammaTagBehaviorDisable merchantShortId opCity domain requestorId requestorName = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  void $ BPacks.findPack domain & fromMaybeM (InvalidRequest $ "No behaviour pack registered for domain: " <> show domain)
  cityRollouts <- CADLR.findByMerchantOpCityAndDomain (cast merchantOpCityId) domain
  let activeRollouts = filter (\r -> r.isBaseVersion /= Just True && r.timeBounds == "Unbounded" && r.percentageRollout > 0) (TDL.filterActiveRollouts cityRollouts)
  case Prelude.listToMaybe activeRollouts of
    Nothing -> pure Kernel.Types.APISuccess.Success -- already disabled
    Just active -> do
      let rolloutObj =
            LYT.LogicRolloutObject
              { domain = domain,
                timeBounds = "Unbounded",
                rollout = [LYT.RolloutVersion {version = active.version, rolloutPercentage = 0, versionDescription = Just ("Disabled via behaviour switchboard by " <> requestorName), experimentGroup = Nothing}],
                modifiedBy = Just (Id requestorId)
              }
      void $ YudhishthiraFlow.upsertLogicRollout (Just $ cast merchant.id) (cast merchantOpCityId) [rolloutObj] TC.returnConfigs opCity
      logInfo $ "Behaviour " <> show domain <> " disabled in city " <> merchantOpCityId.getId <> " by " <> requestorId
      pure Kernel.Types.APISuccess.Success

postNammaTagBehaviorMarkCanonical :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> LYT.LogicDomain -> Text -> Text -> LYT.MarkCanonicalReq -> Environment.Flow Kernel.Types.APISuccess.APISuccess
postNammaTagBehaviorMarkCanonical merchantShortId _opCity domain requestorId _requestorName req = do
  void $ findMerchantByShortId merchantShortId
  unless (LYT.isBehaviourDomain domain) $
    throwError $ InvalidRequest "markCanonical is only supported for behaviour domains"
  elements <- CADLE.findByDomainAndVersion domain req.version
  when (null elements) $
    throwError $ InvalidRequest $ "No dynamic logic elements found for domain " <> show domain <> " version " <> show req.version
  now <- getCurrentTime
  CADLR.delete (Id "default") domain
  CADLR.create $
    LYTADLR.AppDynamicLogicRollout
      { domain = domain,
        experimentGroup = Nothing,
        experimentStatus = Just LYT.CONCLUDED,
        isBaseVersion = Just True,
        merchantId = Nothing,
        merchantOperatingCityId = Id "default",
        modifiedBy = Just (Id requestorId),
        percentageRollout = 0, -- canonical marker only: never selected, never inherited (behaviour domains skip the default-city fallback)
        timeBounds = "Unbounded",
        version = req.version,
        versionDescription = Just "Canonical behaviour rulebook marker",
        createdAt = now,
        updatedAt = now
      }
  -- the status/enable reads of the canonical marker go through the BaseRollout cache key, which clearDomainCache leaves stale
  CADLR.clearCache (Id "default") domain
  logInfo $ "Behaviour " <> show domain <> " canonical version set to " <> show req.version <> " by " <> requestorId
  pure Kernel.Types.APISuccess.Success

getNammaTagChakraRuns ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Maybe UTCTime ->
  Maybe Int ->
  Maybe Int ->
  Maybe DKCJR.KaalChakraJobRunStatus ->
  Maybe UTCTime ->
  LYT.Chakra ->
  Environment.Flow LYT.ChakraRunListRes
getNammaTagChakraRuns merchantShortId opCity from limit offset status to chakra = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  YudhishthiraFlow.getChakraRuns (cast merchantOpCityId) from limit offset status to chakra

getNammaTagChakraRun ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Text ->
  Environment.Flow LYT.ChakraRunDetailRes
getNammaTagChakraRun merchantShortId opCity eventIdText = do
  (_, merchantOpCityId) <- resolveChakraCaller merchantShortId opCity
  YudhishthiraFlow.getChakraRunDetail merchantOpCityId eventIdText

postNammaTagChakraJobsReschedule ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  LYT.ChakraJobRescheduleReq ->
  Environment.Flow Kernel.Types.APISuccess.APISuccess
postNammaTagChakraJobsReschedule merchantShortId opCity req = do
  (_, merchantOpCityId) <- resolveChakraCaller merchantShortId opCity
  ChakraJobControl.rescheduleChakraJob @AllocatorJobType merchantOpCityId (Id req.jobId) req.scheduledAt >>= chakraJobControlResult

postNammaTagChakraJobsCancel ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  LYT.ChakraJobCancelReq ->
  Environment.Flow Kernel.Types.APISuccess.APISuccess
postNammaTagChakraJobsCancel merchantShortId opCity req = do
  (merchantId, merchantOpCityId) <- resolveChakraCaller merchantShortId opCity
  ChakraJobControl.cancelChakraJob @AllocatorJobType merchantId merchantOpCityId (Id req.jobId) >>= chakraJobControlResult

postNammaTagChakraJobsDelete ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  LYT.ChakraJobDeleteReq ->
  Environment.Flow Kernel.Types.APISuccess.APISuccess
postNammaTagChakraJobsDelete merchantShortId opCity req = do
  (merchantId, merchantOpCityId) <- resolveChakraCaller merchantShortId opCity
  ChakraJobControl.deleteChakraJob @AllocatorJobType merchantId merchantOpCityId (Id req.jobId) >>= chakraJobControlResult

getNammaTagChakraJobsUpcoming ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Environment.Flow LYT.ChakraUpcomingJobsRes
getNammaTagChakraJobsUpcoming merchantShortId opCity = do
  (_, merchantOpCityId) <- resolveChakraCaller merchantShortId opCity
  ChakraJobControl.listUpcomingChakraJobs @AllocatorJobType merchantOpCityId

resolveChakraCaller ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Environment.Flow (Id LYT.Merchant, Id LYT.MerchantOperatingCity)
resolveChakraCaller merchantShortId opCity = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  pure (cast merchant.id, cast merchantOpCityId)

chakraJobControlResult :: Either Text () -> Environment.Flow Kernel.Types.APISuccess.APISuccess
chakraJobControlResult = \case
  Left err -> throwError (InvalidRequest err)
  Right () -> pure Kernel.Types.APISuccess.Success
