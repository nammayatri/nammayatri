{-# OPTIONS_GHC -Wno-deprecations #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Domain.Action.Dashboard.NammaTag
  ( postNammaTagTagCreate,
    postNammaTagTagUpdate,
    deleteNammaTagTagDelete,
    getNammaTagTagAll,
    getNammaTagTagDetails,
    getNammaTagQueryDetails,
    postNammaTagQueryCreate,
    postNammaTagQueryUpdate,
    deleteNammaTagQueryDelete,
    postNammaTagTagVerify,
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
    getNammaTagAppDynamicLogicDomains,
    getNammaTagAppDynamicLogicDomainsAndEvents,
    getNammaTagAppDynamicLogicGetDomainSchema,
    getNammaTagQueryAll,
    postNammaTagUpdateCustomerTag,
    postNammaTagBulkUpdateCustomerTag,
    postNammaTagConfigPilotGetVersion,
    postNammaTagConfigPilotGetConfig,
    postNammaTagConfigPilotCreateUiConfig,
    getNammaTagConfigPilotAllConfigs,
    getNammaTagConfigPilotConfigDetails,
    getNammaTagConfigPilotGetTableData,
    getNammaTagConfigPilotGetTableDataFromDB,
    getNammaTagConfigPilotAlwaysOnList,
    addCustomerTag,
    removeCustomerTag,
    postNammaTagConfigPilotActionChange,
    getNammaTagConfigPilotAllUiConfigs,
    getNammaTagConfigPilotUiConfigDetails,
    getNammaTagConfigPilotGetUiTableData,
    postNammaTagConfigPilotGetConfigWithDimensions,
    getNammaTagConfigPilotGetDimensionSchema,
    postNammaTagConfigPilotCreateRow,
    postNammaTagConfigPilotVerify,
    postNammaTagConfigPilotUpsertLogicRollout,
    postNammaTagConfigPilotRolloutAction,
    getNammaTagChakraRuns,
    getNammaTagChakraRun,
    postNammaTagChakraJobsReschedule,
    postNammaTagChakraJobsCancel,
    postNammaTagChakraJobsDelete,
    getNammaTagChakraJobsUpcoming,
  )
where

import qualified API.Types.RiderPlatform.Management.NammaTag
import qualified ConfigPilotFrontend.Flow as CPF
import qualified ConfigPilotFrontend.Types as CPT
import qualified Dashboard.Common as Common
import qualified Data.Aeson as A
import qualified Data.Aeson.Types as AT
import qualified Data.ByteString.Lazy as BSL
import Data.Default.Class
import qualified Data.HashMap.Strict as HM
import qualified Data.Map.Strict as Map
import Data.OpenApi (ToSchema)
import Data.Singletons
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TE
import Data.Time (UTCTime (..), fromGregorian)
import qualified Domain.Action.UI.CancelLogic as CancelLogic
import qualified Domain.Types.BecknConfig as DTBC
import qualified Domain.Types.CancellationReason as DCR
import qualified Domain.Types.DisplayTag as DDT
import qualified Domain.Types.Exophone as DTE
import qualified Domain.Types.FRFSConfig as DFRFS
import qualified Domain.Types.HotSpotConfig as DHSC
import qualified "beckn-spec" Domain.Types.Invoice as DTI
import qualified Domain.Types.Merchant
import qualified Domain.Types.MerchantConfig as DTM
import qualified Domain.Types.MerchantOperatingCity
import qualified Domain.Types.MerchantPaymentMethod as DMPM
import qualified Domain.Types.MerchantPushNotification as DTPN
import qualified Domain.Types.MerchantServiceConfig as DTMSC
import qualified Domain.Types.MerchantServiceUsageConfig as DTMSUC
import qualified Domain.Types.PassCategory as DPC
import qualified Domain.Types.PayoutConfig as DTP
import qualified Domain.Types.Person as DP
import qualified Domain.Types.RideRelatedNotificationConfig as DTRN
import qualified Domain.Types.RiderChargePolicy as DRCP
import qualified Domain.Types.RiderConfig as DTR
import qualified Domain.Types.StopFare as DSF
import qualified Domain.Types.SupportRefundConfig as DSRC
import qualified Domain.Types.Translations as DTL
import Domain.Types.UiRiderConfig (UiRiderConfig (..))
import qualified Domain.Types.UiRiderConfig as DTRC
import qualified Domain.Types.Yudhishthira
import qualified Environment
import EulerHS.Prelude hiding (id)
import qualified IssueManagement.Domain.Types.Issue.IssueConfig as DIC
import qualified IssueManagement.Storage.Queries.Issue.IssueConfig as SQIC
import Kernel.External.Types (Language (ENGLISH))
import qualified Kernel.Prelude as Prelude
import qualified Kernel.Storage.InMem as IM
import Kernel.Types.APISuccess
import qualified Kernel.Types.Beckn.Context
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Getter (invalidateConfigInMem)
import Lib.ConfigPilot.Interface.Types (getConfig)
import qualified Lib.Finance.Invoice.RenderTemplate as FRT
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
import qualified Lib.Yudhishthira.Tools.Utils as LYTU
import qualified Lib.Yudhishthira.Types
import qualified Lib.Yudhishthira.Types as AppDynamicLogicResp (AppDynamicLogicResp (..))
import qualified Lib.Yudhishthira.Types as LYTU
import qualified Lib.Yudhishthira.Types.AppDynamicLogicElement as ADLE
import qualified Lib.Yudhishthira.Types.AppDynamicLogicRollout as Fields
import qualified Lib.Yudhishthira.Types.Common as C
import qualified Lib.Yudhishthira.Types.KaalChakraJobRun as DKCJR
import qualified Lib.Yudhishthira.Types.NammaTagTriggerV2 as Fields
import qualified Lib.Yudhishthira.Types.NammaTagV2
import qualified Lib.Yudhishthira.TypesTH as YTH
import qualified SharedLogic.DisplayTag as SDisplayTag
import qualified SharedLogic.FeedbackForm as FeedbackFormLogic
import SharedLogic.JobScheduler (RiderJobType (..))
import SharedLogic.Merchant
import SharedLogic.Offer
import qualified SharedLogic.OfferSegment as SOfferSegment
import qualified SharedLogic.Pass.Eligibility as SLE
import qualified SharedLogic.PickupETA as PickupETA
import qualified SharedLogic.RiderPayment.Policy as ChargePolicy
import qualified SharedLogic.Scheduler.Jobs.Chakras as Chakras
import SharedLogic.SupportRefund.Policy (supportRefundConfigErrors)
import Storage.Beam.SchedulerJob ()
import Storage.Beam.Yudhishthira ()
import qualified Storage.CachedQueries.BecknConfig as SQBecknConfig
import qualified Storage.CachedQueries.DisplayTag as CQDT
import qualified Storage.CachedQueries.Exophone as SQExophone
import qualified Storage.CachedQueries.FRFSConfig as SQFRFSConfig
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import qualified Storage.CachedQueries.Merchant.MerchantPushNotification as SQMerchantPN
import qualified Storage.CachedQueries.Merchant.MerchantServiceConfig as SQMerchantSC
import qualified Storage.CachedQueries.Merchant.MerchantServiceUsageConfig as SQMerchantSUC
import qualified Storage.CachedQueries.Merchant.PayoutConfig as SQPayoutConfig
import qualified Storage.CachedQueries.Merchant.RiderConfig as SQRiderConfig
import qualified Storage.CachedQueries.MerchantConfig as SQMerchantConfig
import qualified Storage.CachedQueries.Person as CQPerson
import qualified Storage.CachedQueries.RideRelatedNotificationConfig as SQRRNC
import qualified Storage.CachedQueries.UiRiderConfig as UIRC
import Storage.ConfigPilot.Config.BecknConfig (BecknConfigDimensions (..))
import Storage.ConfigPilot.Config.CancellationReason ()
import Storage.ConfigPilot.Config.DisplayTag (DisplayTagDimensions (..))
import Storage.ConfigPilot.Config.Exophone (ExophoneDimensions (..))
import Storage.ConfigPilot.Config.FRFSConfig (FRFSConfigDimensions (..))
import Storage.ConfigPilot.Config.HotSpotConfig (HotSpotConfigDimensions (..))
import Storage.ConfigPilot.Config.IntegratedBPPConfig (IntegratedBPPConfigDimensions (..))
import Storage.ConfigPilot.Config.IssueConfig (IssueConfigDimensions (..))
import Storage.ConfigPilot.Config.MerchantConfig (MerchantConfigDimensions (..))
import Storage.ConfigPilot.Config.MerchantPaymentMethod (MerchantPaymentMethodDimensions (..))
import Storage.ConfigPilot.Config.MerchantPushNotification (MerchantPushNotificationDimensions (..))
import Storage.ConfigPilot.Config.MerchantServiceConfig (MerchantServiceConfigDimensions (..))
import Storage.ConfigPilot.Config.MerchantServiceUsageConfig (MerchantServiceUsageConfigDimensions (..))
import Storage.ConfigPilot.Config.PassCategory (PassCategoryDimensions (..))
import Storage.ConfigPilot.Config.PayoutConfig (PayoutConfigDimensions (..))
import Storage.ConfigPilot.Config.RideRelatedNotificationConfig (RideRelatedNotificationConfigDimensions (..))
import Storage.ConfigPilot.Config.RiderChargePolicy (RiderChargePolicyDimensions (..))
import qualified Storage.ConfigPilot.Config.RiderChargePolicy as CPRiderChargePolicy
import Storage.ConfigPilot.Config.RiderConfig (RiderConfigDimensions (..))
import Storage.ConfigPilot.Config.SupportRefundConfig (SupportRefundConfigDimensions (..))
import qualified Storage.ConfigPilot.Config.SupportRefundConfig as CPSupportRefundConfig
import Storage.ConfigPilot.Config.Translation (TranslationDimensions (..))
import qualified Storage.Queries.BecknConfig as SQBC
import qualified Storage.Queries.CancellationReason as SQCR
import qualified Storage.Queries.DisplayTag as SQDT
import qualified Storage.Queries.HotSpotConfig as SQHSC
import qualified Storage.Queries.IntegratedBPPConfig as SQIBC
import qualified Storage.Queries.MerchantPaymentMethod as SQMPM
import qualified Storage.Queries.MerchantServiceConfig as SQMSC
import qualified Storage.Queries.PassCategory as SQPC
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.RiderChargePolicy as SQRCP
import qualified Storage.Queries.SupportRefundConfig as SQSRC
import qualified Storage.Queries.Translations as SQTL
import qualified Storage.Queries.UiRiderConfig as SQU
import Storage.Queries.UiRiderConfigExtra ()
import qualified Tools.ConfigPilot as TC
import qualified Tools.DynamicLogic as TDL

$(YTH.generateGenericDefault ''DTR.RiderConfig)
$(YTH.generateGenericDefault ''CumulativeOfferReq)
$(YTH.generateGenericDefault ''OffersFraudChecksReq)
$(YTH.generateGenericDefault ''DTP.PayoutConfig)
$(YTH.generateGenericDefault ''DTRN.RideRelatedNotificationConfig)
$(YTH.generateGenericDefault ''DRCP.RiderChargePolicy)

$(YTH.generateGenericDefault ''DSRC.SupportRefundConfig)
$(YTH.generateGenericDefault ''DTM.MerchantConfig)
$(YTH.generateGenericDefault ''DTMSUC.MerchantServiceUsageConfig)
$(YTH.generateGenericDefault ''DTPN.MerchantPushNotification)
$(YTH.generateGenericDefault ''DFRFS.FRFSConfig)
$(YTH.generateGenericDefault ''DTBC.BecknConfig)
$(YTH.generateGenericDefault ''DTE.Exophone)
$(YTH.generateGenericDefault ''DHSC.HotSpotConfig)
$(YTH.generateGenericDefault ''DMPM.MerchantPaymentMethod)
$(YTH.generateGenericDefault ''DCR.CancellationReason)
$(YTH.generateGenericDefault ''DTL.Translations)

$(YTH.generateGenericDefault ''DIC.IssueConfig)

$(YTH.generateGenericDefault ''DPC.PassCategory)
$(YTH.generateGenericDefault ''DDT.DisplayTag)
$(YTH.generateGenericDefault ''DSF.StopFare)

$(genToSchema ''DTR.RiderConfig)
$(genToSchema ''CumulativeOfferReq)
$(genToSchema ''OffersFraudChecksReq)
$(genToSchema ''DTP.PayoutConfig)
$(genToSchema ''DTRN.RideRelatedNotificationConfig)
$(genToSchema ''DRCP.RiderChargePolicy)

$(genToSchema ''DSRC.SupportRefundConfig)
$(genToSchema ''DTM.MerchantConfig)
$(genToSchema ''DTPN.MerchantPushNotification)
$(genToSchema ''DFRFS.FRFSConfig)
$(genToSchema ''DTBC.BecknConfig)
$(genToSchema ''DTE.Exophone)
$(genToSchema ''DHSC.HotSpotConfig)
$(genToSchema ''DCR.CancellationReason)
$(genToSchema ''DTL.Translations)

-- IntegratedBPPConfig is skipped: its ProviderConfig sub-types contain encrypted/secret
-- fields (EncryptedField) with no ToSchema, so a config schema cannot be derived for it.
$(genToSchema ''DPC.PassCategory)
$(genToSchema ''DDT.DisplayTag)
$(genToSchema ''DSF.StopFare)
$(genToSchema ''PickupETA.PickupETAInput)
$(genToSchema ''MerchantServiceConfigDimensions)
$(genToSchema ''ExophoneDimensions)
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

postNammaTagTagCreate :: (Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> LYTU.CreateNammaTagRequest -> Environment.Flow Kernel.Types.APISuccess.APISuccess)
postNammaTagTagCreate merchantShortId opCity req = do
  merchantOperatingCity <- CQMOC.findByMerchantShortIdAndCity merchantShortId opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> merchantShortId.getShortId <> " ,city: " <> show opCity)
  YudhishthiraFlow.postTagCreate (cast merchantOperatingCity.id) req

postNammaTagTagUpdate :: (Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> LYTU.UpdateNammaTagRequest -> Environment.Flow Kernel.Types.APISuccess.APISuccess)
postNammaTagTagUpdate merchantShortId opCity req = do
  merchantOperatingCity <- CQMOC.findByMerchantShortIdAndCity merchantShortId opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> merchantShortId.getShortId <> " ,city: " <> show opCity)
  YudhishthiraFlow.postTagUpdate (cast merchantOperatingCity.id) req

deleteNammaTagTagDelete :: (Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> Prelude.Text -> Environment.Flow Kernel.Types.APISuccess.APISuccess)
deleteNammaTagTagDelete merchantShortId opCity tagName = do
  merchantOperatingCity <- CQMOC.findByMerchantShortIdAndCity merchantShortId opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> merchantShortId.getShortId <> " ,city: " <> show opCity)
  YudhishthiraFlow.deleteTag (cast merchantOperatingCity.id) tagName

getNammaTagTagAll :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> Environment.Flow [LYTU.NammaTagDetailsResp]
getNammaTagTagAll merchantShortId opCity = do
  merchantOperatingCity <- CQMOC.findByMerchantShortIdAndCity merchantShortId opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> merchantShortId.getShortId <> " ,city: " <> show opCity)
  let mocId = cast merchantOperatingCity.id
  tags <- QNammaTagV2.findAllByMerchantOperatingCityId mocId
  allTriggers <- QNammaTagTriggerV2.findAllByMerchantOperatingCityId mocId
  let triggerMap = Map.fromListWith (++) [(t.tagName, [t.event]) | t <- allTriggers]
  return $ map (\tag -> mkNammaTagDetailsResp tag (fromMaybe [] (Map.lookup tag.name triggerMap)) Map.empty) tags

getNammaTagTagDetails :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> Text -> Environment.Flow LYTU.NammaTagDetailsResp
getNammaTagTagDetails merchantShortId opCity tagName = do
  merchantOperatingCity <- CQMOC.findByMerchantShortIdAndCity merchantShortId opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> merchantShortId.getShortId <> " ,city: " <> show opCity)
  let mocId = cast merchantOperatingCity.id
  tag <- QNammaTagV2.findByPrimaryKey mocId tagName >>= fromMaybeM (InvalidRequest $ "NammaTag not found: " <> tagName)
  triggers <- QNammaTagTriggerV2.findAllByMerchantOperatingCityIdAndTagName mocId tagName
  let events = map (.event) triggers
      inputDataMap = Map.fromList $ map (\e -> (show e, C.getLogicInputDef e)) events
  return $ mkNammaTagDetailsResp tag events inputDataMap

-- ChakraQueries are global (not merchant-scoped), so merchant/city params are intentionally unused
getNammaTagQueryDetails :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> LYTU.Chakra -> Text -> Environment.Flow LYTU.ChakraQueriesAPIEntity
getNammaTagQueryDetails _merchantShortId _opCity chakra queryName = YudhishthiraFlow.getChakraQueryDetails chakra queryName

postNammaTagQueryCreate :: (Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> LYTU.ChakraQueriesAPIEntity -> Environment.Flow Kernel.Types.APISuccess.APISuccess)
postNammaTagQueryCreate merchantShortId opCity req = do
  merchantOperatingCity <- CQMOC.findByMerchantShortIdAndCity merchantShortId opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> merchantShortId.getShortId <> " ,city: " <> show opCity)
  YudhishthiraFlow.postQueryCreate (cast merchantOperatingCity.id) req

postNammaTagQueryUpdate :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> LYTU.ChakraQueryUpdateReq -> Environment.Flow Kernel.Types.APISuccess.APISuccess
postNammaTagQueryUpdate merchantShortId opCity req = do
  merchantOperatingCity <- CQMOC.findByMerchantShortIdAndCity merchantShortId opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> merchantShortId.getShortId <> " ,city: " <> show opCity)
  YudhishthiraFlow.postQueryUpdate (cast merchantOperatingCity.id) req

deleteNammaTagQueryDelete :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> LYTU.ChakraQueryDeleteReq -> Environment.Flow Kernel.Types.APISuccess.APISuccess
deleteNammaTagQueryDelete _merchantShortId _opCity = YudhishthiraFlow.queryDelete

postNammaTagTagVerify :: (Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> LYTU.VerifyNammaTagRequest -> Environment.Flow LYTU.VerifyNammaTagResponse)
postNammaTagTagVerify merchantShortId opCity LYTU.VerifyNammaTagRequest {..} = do
  merchantOperatingCity <- CQMOC.findByMerchantShortIdAndCity merchantShortId opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> merchantShortId.getShortId <> " ,city: " <> show opCity)
  let merchantOpCityId = cast merchantOperatingCity.id
  case source of
    LYTU.Application tagStage -> do
      let val =
            if useDefaultData
              then C.getLogicInputDef tagStage
              else logicData <|> C.getLogicInputDef tagStage
      case val of
        Just value -> do
          -- validating data provided gets parsed to Stage InputData type.
          validateInputType tagStage value
          result <- YudhishthiraFlow.verifyEventLogic merchantOpCityId tagStage [logic] value
          pure $ LYTU.VerifyNammaTagResponse {executionResult = result, dataUsed = value}
        Nothing -> throwError $ InvalidRequest "No data supplied and failed to get default for the specified event, check if `getLogicInputDef` is defined for your event in `instance YTC.LogicInputLink YA.ApplicationEvent`"
    _ -> do
      throwError $ InvalidRequest $ "Available only for Application events currenlty"
  where
    validateInputType tagStage value =
      case tagStage of
        LYTU.Login -> do
          _ :: Domain.Types.Yudhishthira.LoginTagData <- parseOrThrowError value
          pure ()
        LYTU.RideEndOffers -> do
          _ :: Domain.Types.Yudhishthira.EndRideOffersTagData <- parseOrThrowError value
          pure ()
        _ -> throwError $ InvalidRequest $ "Only supported for Search, Cancel and EndRide event for now"

    parseOrThrowError value =
      case A.fromJSON value of
        A.Success res -> pure res
        A.Error err -> throwError $ InvalidRequest $ show err

postNammaTagAppDynamicLogicVerify :: (Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> LYTU.AppDynamicLogicReq -> Environment.Flow LYTU.AppDynamicLogicResp)
postNammaTagAppDynamicLogicVerify merchantShortId opCity req = do
  merchant <- findMerchantByShortId merchantShortId
  let mbMerchantid = Just $ cast merchant.id
  merchantOperatingCity <- CQMOC.findByMerchantShortIdAndCity merchantShortId opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> merchantShortId.getShortId <> " ,city: " <> show opCity)
  let merchantOpCityId = merchantOperatingCity.id
  resp <- case req.domain of
    LYTU.UI_RIDER dt pt -> do
      let uiConfigReq = LYTU.UiConfigRequest {os = dt, platform = pt, merchantId = getId merchant.id, city = opCity, language = Nothing, bundle = Nothing, toss = Nothing}
      defaultConfig <- SQU.getUiConfig uiConfigReq merchantOpCityId >>= fromMaybeM (InvalidRequest "No default found for UiRiderConfig")
      let configWrap = LYTU.Config defaultConfig.config Nothing 1
      logicData :: (LYTU.Config Value) <- YudhishthiraFlow.createLogicData configWrap (Prelude.listToMaybe req.inputData)
      url <- TC.getTSServiceUrl
      YudhishthiraFlow.verifyAndUpdateUIDynamicLogic mbMerchantid (cast merchantOpCityId) (Proxy :: Proxy (LYTU.Config Value)) req logicData url
    LYTU.RIDER_CONFIG LYTU.RiderConfig -> do
      def' <- fromMaybeM (InvalidRequest "RiderConfig not found") (Prelude.listToMaybe $ YTH.genDef (Proxy @DTR.RiderConfig))
      let configWrap = LYTU.Config def' Nothing 1
      logicData :: (LYTU.Config DTR.RiderConfig) <- YudhishthiraFlow.createLogicData configWrap (Prelude.listToMaybe req.inputData)
      YudhishthiraFlow.verifyAndUpdateDynamicLogic mbMerchantid (cast merchantOpCityId) (Proxy :: Proxy (LYTU.Config DTR.RiderConfig)) req logicData
    LYTU.CUMULATIVE_OFFER_POLICY -> do
      defaultVal <- fromMaybeM (InvalidRequest "CumulativeOfferReq not found") (Prelude.listToMaybe $ YTH.genDef (Proxy @CumulativeOfferReq))
      logicData :: CumulativeOfferReq <- YudhishthiraFlow.createLogicData defaultVal (Prelude.listToMaybe req.inputData)
      YudhishthiraFlow.verifyAndUpdateDynamicLogic mbMerchantid (cast merchantOpCityId) (Proxy :: Proxy CumulativeOfferRespI) req logicData
    LYTU.FRFS_OFFER_SEGMENT_POLICY -> do
      defaultVal <- fromMaybeM (InvalidRequest "OfferSegmentInput not found") (Prelude.listToMaybe $ YTH.genDef (Proxy @SOfferSegment.OfferSegmentInput))
      logicData :: SOfferSegment.OfferSegmentInput <- YudhishthiraFlow.createLogicData defaultVal (Prelude.listToMaybe req.inputData)
      YudhishthiraFlow.verifyAndUpdateDynamicLogic mbMerchantid (cast merchantOpCityId) (Proxy :: Proxy SOfferSegment.OfferSegmentResp) req logicData
    LYTU.OFFERS_FRAUD_CHECKS -> do
      defaultVal <- fromMaybeM (InvalidRequest "OffersFraudChecksReq not found") (Prelude.listToMaybe $ YTH.genDef (Proxy @OffersFraudChecksReq))
      logicData :: OffersFraudChecksReq <- YudhishthiraFlow.createLogicData defaultVal (Prelude.listToMaybe req.inputData)
      YudhishthiraFlow.verifyAndUpdateDynamicLogic mbMerchantid (cast merchantOpCityId) (Proxy :: Proxy OffersFraudChecksResp) req logicData
    LYTU.PICKUP_ETA_CALCULATION -> do
      logicData :: PickupETA.PickupETAInput <- YudhishthiraFlow.createLogicData def (Prelude.listToMaybe req.inputData)
      YudhishthiraFlow.verifyAndUpdateDynamicLogic mbMerchantid (cast merchantOpCityId) (Proxy :: Proxy PickupETA.PickupETAResult) req logicData
    LYTU.RIDER_CONFIG LYTU.PayoutConfigRider -> do
      def' <- fromMaybeM (InvalidRequest "PayoutConfig not found") (Prelude.listToMaybe $ YTH.genDef (Proxy @DTP.PayoutConfig))
      let configWrap = LYTU.Config def' Nothing 1
      logicData :: (LYTU.Config DTP.PayoutConfig) <- YudhishthiraFlow.createLogicData configWrap (Prelude.listToMaybe req.inputData)
      YudhishthiraFlow.verifyAndUpdateDynamicLogic mbMerchantid (cast merchantOpCityId) (Proxy :: Proxy (LYTU.Config DTP.PayoutConfig)) req logicData
    LYTU.RIDER_CONFIG LYTU.RideRelatedNotificationConfigRider -> do
      def' <- fromMaybeM (InvalidRequest "RideRelatedNotificationConfig not found") (Prelude.listToMaybe $ YTH.genDef (Proxy @DTRN.RideRelatedNotificationConfig))
      let configWrap = LYTU.Config def' Nothing 1
      logicData :: (LYTU.Config DTRN.RideRelatedNotificationConfig) <- YudhishthiraFlow.createLogicData configWrap (Prelude.listToMaybe req.inputData)
      YudhishthiraFlow.verifyAndUpdateDynamicLogic mbMerchantid (cast merchantOpCityId) (Proxy :: Proxy (LYTU.Config DTRN.RideRelatedNotificationConfig)) req logicData
    LYTU.RIDER_CONFIG LYTU.RiderChargePolicy -> do
      -- Every row of the city must stay valid as the staged rules would leave it (stored rows, base patch,
      -- then these rules), before the change is saved.
      cityErrors <- riderChargePolicyPatchErrors merchantOpCityId req.rules
      when (fromMaybe False req.shouldUpdateRule && not (null cityErrors)) $
        throwError $ InvalidRequest (Text.intercalate "; " cityErrors)
      def' <- fromMaybeM (InvalidRequest "RiderChargePolicy not found") (Prelude.listToMaybe $ YTH.genDef (Proxy @DRCP.RiderChargePolicy))
      let configWrap = LYTU.Config def' Nothing 1
      logicData :: (LYTU.Config DRCP.RiderChargePolicy) <- YudhishthiraFlow.createLogicData configWrap (Prelude.listToMaybe req.inputData)
      verified <- YudhishthiraFlow.verifyAndUpdateDynamicLogic mbMerchantid (cast merchantOpCityId) (Proxy :: Proxy (LYTU.Config DRCP.RiderChargePolicy)) req logicData
      -- a construction, not an update: two response records in the types module share the errors field
      pure
        LYTU.AppDynamicLogicResp
          { result = verified.result,
            isRuleUpdated = verified.isRuleUpdated,
            domain = verified.domain,
            version = verified.version,
            errors = verified.errors <> map Text.unpack cityErrors
          }
    LYTU.RIDER_CONFIG LYTU.SupportRefundConfig -> do
      cityErrors <- supportRefundConfigPatchErrors merchantOpCityId req.rules
      when (fromMaybe False req.shouldUpdateRule && not (null cityErrors)) $
        throwError $ InvalidRequest (Text.intercalate "; " cityErrors)
      def' <- fromMaybeM (InvalidRequest "SupportRefundConfig not found") (Prelude.listToMaybe $ YTH.genDef (Proxy @DSRC.SupportRefundConfig))
      let configWrap = LYTU.Config def' Nothing 1
      logicData :: (LYTU.Config DSRC.SupportRefundConfig) <- YudhishthiraFlow.createLogicData configWrap (Prelude.listToMaybe req.inputData)
      verified <- YudhishthiraFlow.verifyAndUpdateDynamicLogic mbMerchantid (cast merchantOpCityId) (Proxy :: Proxy (LYTU.Config DSRC.SupportRefundConfig)) req logicData
      pure
        LYTU.AppDynamicLogicResp
          { result = verified.result,
            isRuleUpdated = verified.isRuleUpdated,
            domain = verified.domain,
            version = verified.version,
            errors = verified.errors <> map Text.unpack cityErrors
          }
    LYTU.RIDER_CONFIG LYTU.MerchantConfig -> do
      def' <- fromMaybeM (InvalidRequest "MerchantConfig not found") (Prelude.listToMaybe $ YTH.genDef (Proxy @DTM.MerchantConfig))
      let configWrap = LYTU.Config def' Nothing 1
      logicData :: (LYTU.Config DTM.MerchantConfig) <- YudhishthiraFlow.createLogicData configWrap (Prelude.listToMaybe req.inputData)
      YudhishthiraFlow.verifyAndUpdateDynamicLogic mbMerchantid (cast merchantOpCityId) (Proxy :: Proxy (LYTU.Config DTM.MerchantConfig)) req logicData
    LYTU.RIDER_CONFIG LYTU.MerchantServiceUsageConfigRider -> do
      def' <- fromMaybeM (InvalidRequest "MerchantServiceUsageConfig not found") (Prelude.listToMaybe $ YTH.genDef (Proxy @DTMSUC.MerchantServiceUsageConfig))
      let configWrap = LYTU.Config def' Nothing 1
      logicData :: (LYTU.Config DTMSUC.MerchantServiceUsageConfig) <- YudhishthiraFlow.createLogicData configWrap (Prelude.listToMaybe req.inputData)
      YudhishthiraFlow.verifyAndUpdateDynamicLogic mbMerchantid (cast merchantOpCityId) (Proxy :: Proxy (LYTU.Config DTMSUC.MerchantServiceUsageConfig)) req logicData
    LYTU.RIDER_CONFIG LYTU.MerchantPushNotificationRider -> do
      def' <- fromMaybeM (InvalidRequest "MerchantPushNotification not found") (Prelude.listToMaybe $ YTH.genDef (Proxy @DTPN.MerchantPushNotification))
      let configWrap = LYTU.Config def' Nothing 1
      logicData :: (LYTU.Config DTPN.MerchantPushNotification) <- YudhishthiraFlow.createLogicData configWrap (Prelude.listToMaybe req.inputData)
      YudhishthiraFlow.verifyAndUpdateDynamicLogic mbMerchantid (cast merchantOpCityId) (Proxy :: Proxy (LYTU.Config DTPN.MerchantPushNotification)) req logicData
    LYTU.RIDER_CONFIG LYTU.FRFSConfig -> do
      def' <- fromMaybeM (InvalidRequest "FRFSConfig not found") (Prelude.listToMaybe $ YTH.genDef (Proxy @DFRFS.FRFSConfig))
      let configWrap = LYTU.Config def' Nothing 1
      logicData :: (LYTU.Config DFRFS.FRFSConfig) <- YudhishthiraFlow.createLogicData configWrap (Prelude.listToMaybe req.inputData)
      YudhishthiraFlow.verifyAndUpdateDynamicLogic mbMerchantid (cast merchantOpCityId) (Proxy :: Proxy (LYTU.Config DFRFS.FRFSConfig)) req logicData
    LYTU.RIDER_CONFIG LYTU.BecknConfig -> do
      def' <- fromMaybeM (InvalidRequest "BecknConfig not found") (Prelude.listToMaybe $ YTH.genDef (Proxy @DTBC.BecknConfig))
      let configWrap = LYTU.Config def' Nothing 1
      logicData :: (LYTU.Config DTBC.BecknConfig) <- YudhishthiraFlow.createLogicData configWrap (Prelude.listToMaybe req.inputData)
      YudhishthiraFlow.verifyAndUpdateDynamicLogic mbMerchantid (cast merchantOpCityId) (Proxy :: Proxy (LYTU.Config DTBC.BecknConfig)) req logicData
    LYTU.RIDER_CONFIG LYTU.ExophoneRider -> do
      def' <- fromMaybeM (InvalidRequest "Exophone not found") (Prelude.listToMaybe $ YTH.genDef (Proxy @DTE.Exophone))
      let configWrap = LYTU.Config def' Nothing 1
      logicData :: (LYTU.Config DTE.Exophone) <- YudhishthiraFlow.createLogicData configWrap (Prelude.listToMaybe req.inputData)
      YudhishthiraFlow.verifyAndUpdateDynamicLogic mbMerchantid (cast merchantOpCityId) (Proxy :: Proxy (LYTU.Config DTE.Exophone)) req logicData
    LYTU.CANCELLATION_REASONS -> do
      let defaultInput = CancelLogic.CancellationReasonInput {hasRideAssigned = False, isAirConditioned = False}
      logicData :: CancelLogic.CancellationReasonInput <- YudhishthiraFlow.createLogicData defaultInput (Prelude.listToMaybe req.inputData)
      YudhishthiraFlow.verifyAndUpdateDynamicLogic mbMerchantid (cast merchantOpCityId) (Proxy :: Proxy (HM.HashMap Text [CancelLogic.CancellationReasonConfig])) req logicData
    LYTU.FEEDBACK_FORM -> do
      logicData :: FeedbackFormLogic.FeedbackFormLogicInput <- YudhishthiraFlow.createLogicData FeedbackFormLogic.defaultFeedbackFormLogicInput (Prelude.listToMaybe req.inputData)
      YudhishthiraFlow.verifyAndUpdateDynamicLogic mbMerchantid (cast merchantOpCityId) (Proxy :: Proxy FeedbackFormLogic.FeedbackFormLogicOutput) req logicData
    LYTU.PASS_PURCHASE_ELIGIBILITY -> do
      logicData :: SLE.PassEligibilityData <- YudhishthiraFlow.createLogicData def (Prelude.listToMaybe req.inputData)
      YudhishthiraFlow.verifyAndUpdateDynamicLogic mbMerchantid (cast merchantOpCityId) (Proxy :: Proxy SLE.PassEligibilityResult) req logicData
    LYTU.INVOICE_TEMPLATE _scope -> do
      logicData :: FRT.InvoiceContext <- YudhishthiraFlow.createLogicData def (Prelude.listToMaybe req.inputData)
      YudhishthiraFlow.verifyAndUpdateDynamicLogic mbMerchantid (cast merchantOpCityId) (Proxy :: Proxy A.Value) req logicData
    LYTU.RIDER_CONFIG LYTU.HotSpotConfig -> do
      def' <- fromMaybeM (InvalidRequest "HotSpotConfig not found") (Prelude.listToMaybe $ YTH.genDef (Proxy @DHSC.HotSpotConfig))
      let configWrap = LYTU.Config def' Nothing 1
      logicData :: (LYTU.Config DHSC.HotSpotConfig) <- YudhishthiraFlow.createLogicData configWrap (Prelude.listToMaybe req.inputData)
      YudhishthiraFlow.verifyAndUpdateDynamicLogic mbMerchantid (cast merchantOpCityId) (Proxy :: Proxy (LYTU.Config DHSC.HotSpotConfig)) req logicData
    LYTU.RIDER_CONFIG LYTU.MerchantPaymentMethod -> do
      def' <- fromMaybeM (InvalidRequest "MerchantPaymentMethod not found") (Prelude.listToMaybe $ YTH.genDef (Proxy @DMPM.MerchantPaymentMethod))
      let configWrap = LYTU.Config def' Nothing 1
      logicData :: (LYTU.Config DMPM.MerchantPaymentMethod) <- YudhishthiraFlow.createLogicData configWrap (Prelude.listToMaybe req.inputData)
      YudhishthiraFlow.verifyAndUpdateDynamicLogic mbMerchantid (cast merchantOpCityId) (Proxy :: Proxy (LYTU.Config DMPM.MerchantPaymentMethod)) req logicData
    LYTU.RIDER_CONFIG LYTU.CancellationReason -> do
      def' <- fromMaybeM (InvalidRequest "CancellationReason not found") (Prelude.listToMaybe $ YTH.genDef (Proxy @DCR.CancellationReason))
      let configWrap = LYTU.Config def' Nothing 1
      logicData :: (LYTU.Config DCR.CancellationReason) <- YudhishthiraFlow.createLogicData configWrap (Prelude.listToMaybe req.inputData)
      YudhishthiraFlow.verifyAndUpdateDynamicLogic mbMerchantid (cast merchantOpCityId) (Proxy :: Proxy (LYTU.Config DCR.CancellationReason)) req logicData
    LYTU.RIDER_CONFIG LYTU.Translation -> do
      def' <- fromMaybeM (InvalidRequest "Translations not found") (Prelude.listToMaybe $ YTH.genDef (Proxy @DTL.Translations))
      let configWrap = LYTU.Config def' Nothing 1
      logicData :: (LYTU.Config DTL.Translations) <- YudhishthiraFlow.createLogicData configWrap (Prelude.listToMaybe req.inputData)
      YudhishthiraFlow.verifyAndUpdateDynamicLogic mbMerchantid (cast merchantOpCityId) (Proxy :: Proxy (LYTU.Config DTL.Translations)) req logicData
    LYTU.RIDER_CONFIG LYTU.IssueConfig -> do
      def' <- fromMaybeM (InvalidRequest "IssueConfig not found") (Prelude.listToMaybe $ YTH.genDef (Proxy @DIC.IssueConfig))
      let configWrap = LYTU.Config def' Nothing 1
      logicData :: (LYTU.Config DIC.IssueConfig) <- YudhishthiraFlow.createLogicData configWrap (Prelude.listToMaybe req.inputData)
      YudhishthiraFlow.verifyAndUpdateDynamicLogic mbMerchantid (cast merchantOpCityId) (Proxy :: Proxy (LYTU.Config DIC.IssueConfig)) req logicData
    LYTU.RIDER_CONFIG LYTU.PassCategory -> do
      def' <- fromMaybeM (InvalidRequest "PassCategory not found") (Prelude.listToMaybe $ YTH.genDef (Proxy @DPC.PassCategory))
      let configWrap = LYTU.Config def' Nothing 1
      logicData :: (LYTU.Config DPC.PassCategory) <- YudhishthiraFlow.createLogicData configWrap (Prelude.listToMaybe req.inputData)
      YudhishthiraFlow.verifyAndUpdateDynamicLogic mbMerchantid (cast merchantOpCityId) (Proxy :: Proxy (LYTU.Config DPC.PassCategory)) req logicData
    LYTU.RIDER_CONFIG LYTU.DisplayTag -> do
      cityErrors <- displayTagPatchErrors merchantOpCityId req.rules
      when (fromMaybe False req.shouldUpdateRule && not (null cityErrors)) $
        throwError $
          InvalidRequest (Text.intercalate "; " cityErrors)
      def' <- fromMaybeM (InvalidRequest "DisplayTag not found") (Prelude.listToMaybe $ YTH.genDef (Proxy @DDT.DisplayTag))
      let configWrap = LYTU.Config def' Nothing 1
      logicData :: (LYTU.Config DDT.DisplayTag) <- YudhishthiraFlow.createLogicData configWrap (Prelude.listToMaybe req.inputData)
      verified <- YudhishthiraFlow.verifyAndUpdateDynamicLogic mbMerchantid (cast merchantOpCityId) (Proxy :: Proxy (LYTU.Config DDT.DisplayTag)) req logicData
      pure (verified :: LYTU.AppDynamicLogicResp) {AppDynamicLogicResp.errors = verified.errors <> map Text.unpack cityErrors}
    _ -> throwError $ InvalidRequest "Logic Domain not supported"

  when resp.isRuleUpdated $ case req.domain of
    LYTU.RIDER_CONFIG cfgType -> do
      TDL.deleteConfigHashKey (cast merchantOpCityId) req.domain
      invalidateConfigInMem (TC.toCacheConfigType cfgType)
      logDebug $ "CP Log: Cleared Cache for " <> show cfgType
    _ -> pure ()
  pure resp

getNammaTagAppDynamicLogic :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> Maybe Int -> LYTU.LogicDomain -> Environment.Flow [LYTU.GetLogicsResp]
getNammaTagAppDynamicLogic merchantShortId opCity mbVersion domain = do
  merchantOperatingCity <- CQMOC.findByMerchantShortIdAndCity merchantShortId opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> merchantShortId.getShortId <> " ,city: " <> show opCity)
  YudhishthiraFlow.getAppDynamicLogicForDomain (cast merchantOperatingCity.id) mbVersion domain

postNammaTagRunJob ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  LYTU.RunKaalChakraJobReq ->
  Environment.Flow LYTU.RunKaalChakraJobRes
postNammaTagRunJob merchantShortId opCity req = do
  mbMerchantOperatingCity <- CQMOC.findByMerchantShortIdAndCity merchantShortId opCity
  let mbMerchantOpCityId = mbMerchantOperatingCity <&> (.id)
  let mbMerchantId = mbMerchantOperatingCity <&> (.merchantId)
  -- Logic for complete old jobs works only for DbBased jobs
  whenJust req.completeOldJob $ \oldJobId -> do
    mbOldJob :: Maybe (AnyJob RiderJobType) <- QDBJ.findById oldJobId
    case mbOldJob of
      Nothing -> throwError (InvalidRequest "Job not found")
      Just (AnyJob oldJob) -> do
        let jobType = fromSing $ oldJob.jobInfo.jobType
        unless (castChakra jobType == Just req.chakra) do
          throwError (InvalidRequest "Invalid job type")
        QDBJ.markAsComplete oldJobId
  let kaalChakraHandle = Chakras.mkKaalChakraHandle mbMerchantId mbMerchantOpCityId
  case req.action of
    LYTU.RUN -> YudhishthiraFlow.postRunKaalChakraJob kaalChakraHandle req
    LYTU.SCHEDULE scheduledTime -> do
      now <- getCurrentTime
      when (scheduledTime <= now) $
        throwError (InvalidRequest "Schedule job available only for future")
      case req.usersSet of
        LYTU.ALL_USERS -> pure ()
        _ -> throwError (InvalidRequest "Schedule job available only for all users")
      -- A job without a city can never apply tags, so refuse to start a chain for one
      void $ fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> merchantShortId.getShortId <> " ,city: " <> show opCity) mbMerchantOperatingCity
      let jobData = LYTU.mkKaalChakraJobData req (Just scheduledTime)
      kaalChakraHandle.createFetchUserDataJob req.chakra jobData scheduledTime

      logInfo $ "Scheduled new " <> show req.chakra <> " job"
      pure $ LYTU.RunKaalChakraJobRes {eventId = Nothing, tags = Nothing, users = Nothing, chakraBatchState = LYTU.Completed, failedQueryName = Nothing, failureReason = Nothing, batchUsersCount = Nothing, skippedUsersCount = Nothing, failedQueries = Nothing}
  where
    castChakra :: RiderJobType -> Maybe LYTU.Chakra
    castChakra Daily = Just LYTU.Daily
    castChakra Weekly = Just LYTU.Weekly
    castChakra Monthly = Just LYTU.Monthly
    castChakra Quarterly = Just LYTU.Quarterly
    castChakra _ = Nothing

getNammaTagTimeBounds :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> LYTU.LogicDomain -> Environment.Flow LYTU.TimeBoundResp
getNammaTagTimeBounds merchantShortId opCity domain = do
  merchantOperatingCity <- CQMOC.findByMerchantShortIdAndCity merchantShortId opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> merchantShortId.getShortId <> " ,city: " <> show opCity)
  let merchantOpCityId = merchantOperatingCity.id
  YudhishthiraFlow.getTimeBounds (cast merchantOpCityId) domain

postNammaTagTimeBoundsCreate :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> LYTU.CreateTimeBoundRequest -> Environment.Flow Kernel.Types.APISuccess.APISuccess
postNammaTagTimeBoundsCreate merchantShortId opCity req = do
  merchantOperatingCity <- CQMOC.findByMerchantShortIdAndCity merchantShortId opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> merchantShortId.getShortId <> " ,city: " <> show opCity)
  let merchantOpCityId = merchantOperatingCity.id
  YudhishthiraFlow.createTimeBounds (cast merchantOpCityId) req

deleteNammaTagTimeBoundsDelete :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> LYTU.LogicDomain -> Text -> Environment.Flow Kernel.Types.APISuccess.APISuccess
deleteNammaTagTimeBoundsDelete merchantShortId opCity domain name = do
  merchantOperatingCity <- CQMOC.findByMerchantShortIdAndCity merchantShortId opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> merchantShortId.getShortId <> " ,city: " <> show opCity)
  let merchantOpCityId = merchantOperatingCity.id
  YudhishthiraFlow.deleteTimeBounds (cast merchantOpCityId) domain name

getNammaTagAppDynamicLogicGetLogicRollout :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> Maybe Bool -> Maybe Text -> LYTU.LogicDomain -> Environment.Flow [LYTU.LogicRolloutObject]
getNammaTagAppDynamicLogicGetLogicRollout merchantShortId opCity activeOnly timeBound domain = do
  merchantOperatingCity <- CQMOC.findByMerchantShortIdAndCity merchantShortId opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> merchantShortId.getShortId <> " ,city: " <> show opCity)
  let merchantOpCityId = merchantOperatingCity.id
  YudhishthiraFlow.getLogicRollout (cast merchantOpCityId) timeBound activeOnly domain

postNammaTagAppDynamicLogicUpsertLogicRollout :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> [LYTU.LogicRolloutObject] -> Environment.Flow Kernel.Types.APISuccess.APISuccess
postNammaTagAppDynamicLogicUpsertLogicRollout merchantShortId opCity rolloutReq = do
  merchantOperatingCity <- CQMOC.findByMerchantShortIdAndCity merchantShortId opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> merchantShortId.getShortId <> " ,city: " <> show opCity)
  result <- YudhishthiraFlow.upsertLogicRollout (Just $ cast merchantOperatingCity.merchantId) (cast merchantOperatingCity.id) rolloutReq TC.returnConfigs opCity
  forM_ rolloutReq $ \rolloutObj -> case rolloutObj.domain of
    LYTU.RIDER_CONFIG cfgType -> do
      TDL.deleteConfigHashKey (cast merchantOperatingCity.id) rolloutObj.domain
      invalidateConfigInMem (TC.toCacheConfigType cfgType)
      IM.refreshInMem (CADLR.experimentRunningInMemInfix (cast merchantOperatingCity.id) rolloutObj.domain)
      logDebug $ "CP Log: Cleared Cache for " <> show cfgType
    _ -> pure ()
  pure result

postNammaTagAppDynamicLogicBulkUpsertLogicRollout :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> LYTU.BulkLogicRolloutReq -> Environment.Flow LYTU.BulkLogicRolloutResult
postNammaTagAppDynamicLogicBulkUpsertLogicRollout _authMerchantShortId _authOpCity req = do
  results <- forM req.merchantsAndCities $ \entry ->
    forM entry.cities $ \city -> do
      attempt <- Prelude.try $ postNammaTagAppDynamicLogicUpsertLogicRollout (ShortId entry.merchantShortId) city req.rollout
      case attempt of
        Left (e :: SomeException) -> do
          logError $ "bulkUpsertLogicRollout failed for " <> entry.merchantShortId <> "/" <> Text.pack (show city) <> ": " <> show e
          pure $ Left (LYTU.BulkRolloutCityFailure entry.merchantShortId city "Failed to upsert rollout for this merchant and city.")
        Right _ -> pure $ Right (entry.merchantShortId <> ":" <> Text.pack (show city))
  let flatResults = concat results
  pure $ LYTU.BulkLogicRolloutResult [s | Right s <- flatResults] [f | Left f <- flatResults]

postNammaTagAppDynamicLogicUpdateExperimentGroup :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> LYTU.UpdateRolloutGroupReq -> Environment.Flow Kernel.Types.APISuccess.APISuccess
postNammaTagAppDynamicLogicUpdateExperimentGroup merchantShortId opCity req = do
  merchantOperatingCity <- CQMOC.findByMerchantShortIdAndCity merchantShortId opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> merchantShortId.getShortId <> " ,city: " <> show opCity)
  YudhishthiraFlow.postAppDynamicLogicUpdateExperimentGroup (cast merchantOperatingCity.id) req

getNammaTagAppDynamicLogicExperimentGroups :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> Maybe LYTU.LogicDomain -> Environment.Flow [LYTU.RolloutGroupInfo]
getNammaTagAppDynamicLogicExperimentGroups merchantShortId opCity mbDomain = do
  merchantOperatingCity <- CQMOC.findByMerchantShortIdAndCity merchantShortId opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> merchantShortId.getShortId <> " ,city: " <> show opCity)
  YudhishthiraFlow.getExperimentGroups (cast merchantOperatingCity.id) mbDomain

getNammaTagAppDynamicLogicVersions :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> Prelude.Maybe Prelude.Int -> Prelude.Maybe Prelude.Int -> LYTU.LogicDomain -> Environment.Flow LYTU.AppDynamicLogicVersionResp
getNammaTagAppDynamicLogicVersions merchantShortId opCity mbLimit mbOffset domain = do
  merchantOperatingCity <- CQMOC.findByMerchantShortIdAndCity merchantShortId opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> merchantShortId.getShortId <> " ,city: " <> show opCity)
  YudhishthiraFlow.getAppDynamicLogicVersions (cast merchantOperatingCity.id) mbLimit mbOffset domain

getNammaTagAppDynamicLogicDomains :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> Environment.Flow LYTU.AppDynamicLogicDomainResp
getNammaTagAppDynamicLogicDomains _merchantShortId _opCity = return LYTU.allValues

getNammaTagAppDynamicLogicDomainsAndEvents ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Maybe Bool ->
  Environment.Flow LYTU.NammaTagEventsOrNammaTagNamesResp
getNammaTagAppDynamicLogicDomainsAndEvents merchantShortId opCity mbFetchNammaTagNames =
  case mbFetchNammaTagNames of
    Just True -> do
      merchantOperatingCity <- CQMOC.findByMerchantShortIdAndCity merchantShortId opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> merchantShortId.getShortId <> " ,city: " <> show opCity)
      let mocId = cast merchantOperatingCity.id
      tags <- QNammaTagV2.findAllByMerchantOperatingCityId mocId
      return $ LYTU.NammaTagNames (map (.name) tags)
    _ -> return $ LYTU.NammaTagEvents LYTU.allValues

getNammaTagQueryAll :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> LYTU.Chakra -> Environment.Flow LYTU.ChakraQueryResp
getNammaTagQueryAll _merchantShortId _opCity = YudhishthiraFlow.getNammaTagQueryAll

getNammaTagAppDynamicLogicGetDomainSchema :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> LYTU.LogicDomain -> Environment.Flow LYTU.DomainSchemaResp
getNammaTagAppDynamicLogicGetDomainSchema _mrchntShortId _opCity domain = do
  case domain of
    LYTU.UI_RIDER {} -> do
      defaultConfig <- fromMaybeM (InvalidRequest "UiRiderConfig default config not found") (Prelude.listToMaybe $ YTH.genDef (Proxy @UiRiderConfig))
      return $
        LYTU.DomainSchemaResp
          { LYTU.defaultValue = A.toJSON defaultConfig,
            LYTU.schema = toInlinedSchemaValue (Proxy @UiRiderConfig)
          }
    LYTU.RIDER_CONFIG LYTU.RiderConfig -> do
      def' <- fromMaybeM (InvalidRequest "RiderConfig not found") (Prelude.listToMaybe $ YTH.genDef (Proxy @DTR.RiderConfig))
      return $
        LYTU.DomainSchemaResp
          { LYTU.defaultValue = A.toJSON (LYTU.Config def' Nothing 1),
            LYTU.schema = toInlinedSchemaValue (Proxy @(LYTU.Config DTR.RiderConfig))
          }
    LYTU.CUMULATIVE_OFFER_POLICY -> do
      defaultVal <- fromMaybeM (InvalidRequest "CumulativeOfferReq not found") (Prelude.listToMaybe $ YTH.genDef (Proxy @CumulativeOfferReq))
      return $
        LYTU.DomainSchemaResp
          { LYTU.defaultValue = A.toJSON defaultVal,
            LYTU.schema = toInlinedSchemaValue (Proxy @CumulativeOfferReq)
          }
    LYTU.FRFS_OFFER_SEGMENT_POLICY -> do
      defaultVal <- fromMaybeM (InvalidRequest "OfferSegmentInput not found") (Prelude.listToMaybe $ YTH.genDef (Proxy @SOfferSegment.OfferSegmentInput))
      return $
        LYTU.DomainSchemaResp
          { LYTU.defaultValue = A.toJSON defaultVal,
            LYTU.schema = toInlinedSchemaValue (Proxy @SOfferSegment.OfferSegmentInput)
          }
    LYTU.OFFERS_FRAUD_CHECKS -> do
      defaultVal <- fromMaybeM (InvalidRequest "OffersFraudChecksReq not found") (Prelude.listToMaybe $ YTH.genDef (Proxy @OffersFraudChecksReq))
      return $
        LYTU.DomainSchemaResp
          { LYTU.defaultValue = A.toJSON defaultVal,
            LYTU.schema = toInlinedSchemaValue (Proxy @OffersFraudChecksReq)
          }
    LYTU.PICKUP_ETA_CALCULATION ->
      return $
        LYTU.DomainSchemaResp
          { LYTU.defaultValue = A.toJSON (def :: PickupETA.PickupETAInput),
            LYTU.schema = toInlinedSchemaValue (Proxy @PickupETA.PickupETAInput)
          }
    LYTU.RIDER_CONFIG LYTU.PayoutConfigRider -> do
      def' <- fromMaybeM (InvalidRequest "PayoutConfig not found") (Prelude.listToMaybe $ YTH.genDef (Proxy @DTP.PayoutConfig))
      return $
        LYTU.DomainSchemaResp
          { LYTU.defaultValue = A.toJSON (LYTU.Config def' Nothing 1),
            LYTU.schema = toInlinedSchemaValue (Proxy @(LYTU.Config DTP.PayoutConfig))
          }
    LYTU.RIDER_CONFIG LYTU.RideRelatedNotificationConfigRider -> do
      def' <- fromMaybeM (InvalidRequest "RideRelatedNotificationConfig not found") (Prelude.listToMaybe $ YTH.genDef (Proxy @DTRN.RideRelatedNotificationConfig))
      return $
        LYTU.DomainSchemaResp
          { LYTU.defaultValue = A.toJSON (LYTU.Config def' Nothing 1),
            LYTU.schema = toInlinedSchemaValue (Proxy @(LYTU.Config DTRN.RideRelatedNotificationConfig))
          }
    LYTU.RIDER_CONFIG LYTU.RiderChargePolicy -> do
      def' <- fromMaybeM (InvalidRequest "RiderChargePolicy not found") (Prelude.listToMaybe $ YTH.genDef (Proxy @DRCP.RiderChargePolicy))
      return $
        LYTU.DomainSchemaResp
          { LYTU.defaultValue = A.toJSON (LYTU.Config def' Nothing 1),
            LYTU.schema = toInlinedSchemaValue (Proxy @(LYTU.Config DRCP.RiderChargePolicy))
          }
    LYTU.RIDER_CONFIG LYTU.SupportRefundConfig -> do
      def' <- fromMaybeM (InvalidRequest "SupportRefundConfig not found") (Prelude.listToMaybe $ YTH.genDef (Proxy @DSRC.SupportRefundConfig))
      return $
        LYTU.DomainSchemaResp
          { LYTU.defaultValue = A.toJSON (LYTU.Config def' Nothing 1),
            LYTU.schema = toInlinedSchemaValue (Proxy @(LYTU.Config DSRC.SupportRefundConfig))
          }
    LYTU.RIDER_CONFIG LYTU.MerchantConfig -> do
      def' <- fromMaybeM (InvalidRequest "MerchantConfig not found") (Prelude.listToMaybe $ YTH.genDef (Proxy @DTM.MerchantConfig))
      return $
        LYTU.DomainSchemaResp
          { LYTU.defaultValue = A.toJSON (LYTU.Config def' Nothing 1),
            LYTU.schema = toInlinedSchemaValue (Proxy @(LYTU.Config DTM.MerchantConfig))
          }
    LYTU.RIDER_CONFIG LYTU.MerchantPushNotificationRider -> do
      def' <- fromMaybeM (InvalidRequest "MerchantPushNotification not found") (Prelude.listToMaybe $ YTH.genDef (Proxy @DTPN.MerchantPushNotification))
      return $
        LYTU.DomainSchemaResp
          { LYTU.defaultValue = A.toJSON (LYTU.Config def' Nothing 1),
            LYTU.schema = toInlinedSchemaValue (Proxy @(LYTU.Config DTPN.MerchantPushNotification))
          }
    LYTU.RIDER_CONFIG LYTU.FRFSConfig -> do
      def' <- fromMaybeM (InvalidRequest "FRFSConfig not found") (Prelude.listToMaybe $ YTH.genDef (Proxy @DFRFS.FRFSConfig))
      return $
        LYTU.DomainSchemaResp
          { LYTU.defaultValue = A.toJSON (LYTU.Config def' Nothing 1),
            LYTU.schema = toInlinedSchemaValue (Proxy @(LYTU.Config DFRFS.FRFSConfig))
          }
    LYTU.RIDER_CONFIG LYTU.BecknConfig -> do
      def' <- fromMaybeM (InvalidRequest "BecknConfig not found") (Prelude.listToMaybe $ YTH.genDef (Proxy @DTBC.BecknConfig))
      return $
        LYTU.DomainSchemaResp
          { LYTU.defaultValue = A.toJSON (LYTU.Config def' Nothing 1),
            LYTU.schema = toInlinedSchemaValue (Proxy @(LYTU.Config DTBC.BecknConfig))
          }
    LYTU.RIDER_CONFIG LYTU.ExophoneRider -> do
      def' <- fromMaybeM (InvalidRequest "Exophone not found") (Prelude.listToMaybe $ YTH.genDef (Proxy @DTE.Exophone))
      return $
        LYTU.DomainSchemaResp
          { LYTU.defaultValue = A.toJSON (LYTU.Config def' Nothing 1),
            LYTU.schema = toInlinedSchemaValue (Proxy @(LYTU.Config DTE.Exophone))
          }
    LYTU.CANCELLATION_REASONS -> do
      let defaultInput = CancelLogic.CancellationReasonInput {hasRideAssigned = False, isAirConditioned = False}
      return $
        LYTU.DomainSchemaResp
          { LYTU.defaultValue = A.toJSON defaultInput,
            LYTU.schema = toInlinedSchemaValue (Proxy @CancelLogic.CancellationReasonInput)
          }
    LYTU.FEEDBACK_FORM ->
      return $
        LYTU.DomainSchemaResp
          { LYTU.defaultValue = A.toJSON FeedbackFormLogic.defaultFeedbackFormLogicInput,
            LYTU.schema = toInlinedSchemaValue (Proxy @FeedbackFormLogic.FeedbackFormLogicInput)
          }
    LYTU.PASS_PURCHASE_ELIGIBILITY ->
      return $
        LYTU.DomainSchemaResp
          { LYTU.defaultValue = A.toJSON (def :: SLE.PassEligibilityData),
            LYTU.schema = toInlinedSchemaValue (Proxy @SLE.PassEligibilityData)
          }
    LYTU.INVOICE_TEMPLATE _scope ->
      return $
        LYTU.DomainSchemaResp
          { LYTU.defaultValue = A.toJSON (def :: FRT.InvoiceContext),
            LYTU.schema = toInlinedSchemaValue (Proxy @FRT.InvoiceContext)
          }
    LYTU.RIDER_CONFIG LYTU.HotSpotConfig -> do
      def' <- fromMaybeM (InvalidRequest "HotSpotConfig not found") (Prelude.listToMaybe $ YTH.genDef (Proxy @DHSC.HotSpotConfig))
      return $
        LYTU.DomainSchemaResp
          { LYTU.defaultValue = A.toJSON (LYTU.Config def' Nothing 1),
            LYTU.schema = toInlinedSchemaValue (Proxy @(LYTU.Config DHSC.HotSpotConfig))
          }
    LYTU.RIDER_CONFIG LYTU.MerchantPaymentMethod -> do
      def' <- fromMaybeM (InvalidRequest "MerchantPaymentMethod not found") (Prelude.listToMaybe $ YTH.genDef (Proxy @DMPM.MerchantPaymentMethod))
      return $
        LYTU.DomainSchemaResp
          { LYTU.defaultValue = A.toJSON (LYTU.Config def' Nothing 1),
            LYTU.schema = toInlinedSchemaValue (Proxy @(LYTU.Config DMPM.MerchantPaymentMethod))
          }
    LYTU.RIDER_CONFIG LYTU.CancellationReason -> do
      def' <- fromMaybeM (InvalidRequest "CancellationReason not found") (Prelude.listToMaybe $ YTH.genDef (Proxy @DCR.CancellationReason))
      return $
        LYTU.DomainSchemaResp
          { LYTU.defaultValue = A.toJSON (LYTU.Config def' Nothing 1),
            LYTU.schema = toInlinedSchemaValue (Proxy @(LYTU.Config DCR.CancellationReason))
          }
    LYTU.RIDER_CONFIG LYTU.Translation -> do
      def' <- fromMaybeM (InvalidRequest "Translations not found") (Prelude.listToMaybe $ YTH.genDef (Proxy @DTL.Translations))
      return $
        LYTU.DomainSchemaResp
          { LYTU.defaultValue = A.toJSON (LYTU.Config def' Nothing 1),
            LYTU.schema = toInlinedSchemaValue (Proxy @(LYTU.Config DTL.Translations))
          }
    LYTU.RIDER_CONFIG LYTU.IssueConfig -> do
      def' <- fromMaybeM (InvalidRequest "IssueConfig not found") (Prelude.listToMaybe $ YTH.genDef (Proxy @DIC.IssueConfig))
      return $
        LYTU.DomainSchemaResp
          { LYTU.defaultValue = A.toJSON (LYTU.Config def' Nothing 1),
            LYTU.schema = toInlinedSchemaValue (Proxy @(LYTU.Config DIC.IssueConfig))
          }
    LYTU.RIDER_CONFIG LYTU.PassCategory -> do
      def' <- fromMaybeM (InvalidRequest "PassCategory not found") (Prelude.listToMaybe $ YTH.genDef (Proxy @DPC.PassCategory))
      return $
        LYTU.DomainSchemaResp
          { LYTU.defaultValue = A.toJSON (LYTU.Config def' Nothing 1),
            LYTU.schema = toInlinedSchemaValue (Proxy @(LYTU.Config DPC.PassCategory))
          }
    LYTU.RIDER_CONFIG LYTU.DisplayTag -> do
      def' <- fromMaybeM (InvalidRequest "DisplayTag not found") (Prelude.listToMaybe $ YTH.genDef (Proxy @DDT.DisplayTag))
      return $
        LYTU.DomainSchemaResp
          { LYTU.defaultValue = A.toJSON (LYTU.Config def' Nothing 1),
            LYTU.schema = toInlinedSchemaValue (Proxy @(LYTU.Config DDT.DisplayTag))
          }
    _ -> throwError $ InvalidRequest "Domain schema not available"

postNammaTagUpdateCustomerTag :: (Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> Kernel.Types.Id.Id Common.User -> LYTU.UpdateTagReq -> Environment.Flow Kernel.Types.APISuccess.APISuccess)
postNammaTagUpdateCustomerTag merchantShortId opCity userId req = do
  merchantOperatingCity <- CQMOC.findByMerchantShortIdAndCity merchantShortId opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> merchantShortId.getShortId <> " ,city: " <> show opCity)
  let merchantOpCityId = merchantOperatingCity.id
  let personId = cast @Common.User @DP.Person userId
  person <- QPerson.findById personId >>= fromMaybeM (PersonDoesNotExist personId.getId)
  when (req.isAddingTag && maybe False (LYTU.elemTagNameValue req.tag) person.customerNammaTags) $
    logInfo "Tag already exists, update expiry"
  -- merchant access checking
  unless (merchantOpCityId == person.merchantOperatingCityId) $ throwError (PersonDoesNotExist personId.getId)
  mbNammTag <- YudhishthiraFlow.verifyTag (cast merchantOpCityId) req.tag
  now <- getCurrentTime
  let tag =
        if req.isAddingTag
          then do
            let reqCustomerTagWithExpiry = LYTU.addTagExpiry req.tag (mbNammTag >>= (.validity)) now
            LYTU.replaceTagNameValue person.customerNammaTags reqCustomerTagWithExpiry
          else LYTU.removeTagNameValue person.customerNammaTags req.tag
  unless (Just (LYTU.showRawTags tag) == (LYTU.showRawTags <$> person.customerNammaTags)) $
    CQPerson.updateCustomerTags (Just tag) personId
  pure Success

postNammaTagBulkUpdateCustomerTag :: (Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> API.Types.RiderPlatform.Management.NammaTag.BulkUpdateCustomerTagReq -> Environment.Flow API.Types.RiderPlatform.Management.NammaTag.BulkUpdateCustomerTagRes)
postNammaTagBulkUpdateCustomerTag merchantShortId opCity req = do
  merchantOperatingCity <- CQMOC.findByMerchantShortIdAndCity merchantShortId opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> merchantShortId.getShortId <> " ,city: " <> show opCity)
  let merchantOpCityId = merchantOperatingCity.id
      customerIds = ordNub req.customerIds
      isInvalidTagPart tagPart = Text.null tagPart || Text.any (`elem` ['#', '&']) tagPart
  when (null customerIds) $ throwError (InvalidRequest "customerIds must not be empty")
  when (length customerIds > 500) $ throwError (InvalidRequest "Too many customers in one bulk tag update request (max 500)")
  when (isInvalidTagPart req.tagName || isInvalidTagPart req.tagValue) $
    throwError (InvalidRequest "tagName and tagValue must be non-empty and must not contain # or &")
  when (maybe False (<= 0) req.validityHours) $ throwError (InvalidRequest "validityHours must be greater than 0")
  let reqTag = LYTU.TagNameValue (req.tagName <> "#" <> req.tagValue)
  mbNammaTag <- YudhishthiraFlow.verifyTag (cast merchantOpCityId) reqTag
  now <- getCurrentTime
  let reqTagWithExpiry = LYTU.addTagExpiry reqTag ((Hours <$> req.validityHours) <|> (mbNammaTag >>= (.validity))) now
      updateTags existingTags
        | not req.isAddingTag = LYTU.removeTagNameValue (Just existingTags) reqTag
        | reqTagWithExpiry `elem` existingTags = existingTags
        | otherwise = LYTU.removeTagNameValue (Just existingTags) reqTag <> [reqTagWithExpiry]
  persons <- QPerson.findAllByIds (cast @Common.User @DP.Person <$> customerIds)
  let personById = Map.fromList [(person.id, person) | person <- persons]
  failedItems <- fmap catMaybes . forM customerIds $ \customerId -> do
    let mkFailedItem = API.Types.RiderPlatform.Management.NammaTag.BulkUpdateCustomerTagFailedItem customerId
    case Map.lookup (cast @Common.User @DP.Person customerId) personById of
      Just person | person.merchantOperatingCityId == merchantOpCityId -> do
        let existingTags = fromMaybe [] person.customerNammaTags
            newTags = updateTags existingTags
        result <-
          withTryCatch "bulkUpdateCustomerTag" $
            unless (newTags == existingTags) $
              CQPerson.updateCustomerTags (Just newTags) person.id
        pure $ either (Just . mkFailedItem . Text.pack . displayException) (const Nothing) result
      _ -> pure $ Just (mkFailedItem "Customer not found")
  let failedCount = length failedItems
      successCount = length customerIds - failedCount
  logTagInfo "dashboard -> bulkUpdateCustomerTag" $ reqTag.getTagNameValue <> " isAddingTag: " <> show req.isAddingTag <> " success: " <> show successCount <> " failed: " <> show failedCount
  pure $ API.Types.RiderPlatform.Management.NammaTag.BulkUpdateCustomerTagRes {success = successCount, failed = failedCount, failedItems}

postNammaTagConfigPilotGetVersion :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> LYTU.UiConfigRequest -> Environment.Flow LYTU.UiConfigGetVersionResponse
postNammaTagConfigPilotGetVersion _ _type uicr = do
  merchantOperatingCity <- CQMOC.findByMerchantIdAndCity (Id uicr.merchantId) uicr.city >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantId: " <> uicr.merchantId <> " ,city: " <> show uicr.city)
  let merchantOpCityId = merchantOperatingCity.id
  configInfo <- UIRC.findUiConfig uicr merchantOpCityId False -- TODO: put the latest version of config in redis and fetch from there
  baseRollout <- CADLR.findBaseRolloutByMerchantOpCityAndDomain (cast merchantOpCityId) (LYTU.UI_RIDER uicr.os uicr.platform) >>= fromMaybeM (InvalidRequest "Base Rollout not found")
  let baseVersion = baseRollout.version
  case configInfo of
    Just (_, version) -> pure $ LYTU.UiConfigGetVersionResponse (Text.pack $ show version) (Text.pack $ show baseVersion)
    Nothing -> throwError $ InternalError $ "No config found for merchant:" <> show uicr.merchantId <> " and city:" <> show uicr.city <> " and request:" <> show uicr

postNammaTagConfigPilotGetConfig :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> LYTU.UiConfigRequest -> Environment.Flow LYTU.UiConfigResponse
postNammaTagConfigPilotGetConfig _ _ uicr = do
  merchantOperatingCity <- CQMOC.findByMerchantIdAndCity (Id uicr.merchantId) uicr.city >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantId: " <> uicr.merchantId <> " ,city: " <> show uicr.city)
  let merchantOpCityId = merchantOperatingCity.id
  configInfo <- UIRC.findUiConfig uicr merchantOpCityId False
  isExp <- TDL.isExperimentRunning (cast merchantOpCityId) (LYTU.UI_RIDER uicr.os uicr.platform)
  baseRollout <- CADLR.findBaseRolloutByMerchantOpCityAndDomain (cast merchantOpCityId) (LYTU.UI_RIDER uicr.os uicr.platform) >>= fromMaybeM (InvalidRequest "Base Rollout not found")
  let baseVersion = baseRollout.version
  case configInfo of
    Just (cfg, version) -> pure (LYTU.UiConfigResponse cfg.config (Text.pack $ show version) (Text.pack $ show baseVersion) isExp)
    Nothing -> throwError $ InternalError $ "No config found for merchant:" <> show uicr.merchantId <> " and city:" <> show uicr.city <> " and request:" <> show uicr

postNammaTagConfigPilotCreateUiConfig :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> LYTU.CreateConfigRequest -> Environment.Flow Kernel.Types.APISuccess.APISuccess
postNammaTagConfigPilotCreateUiConfig _ _ ccr = do
  url <- TC.getTSServiceUrl
  when (ccr.platform == LYTU.TypeScript) $ do
    configValidateResp <- CPF.configValidate url (ccr.config)
    case configValidateResp.status of
      CPT.VALID_CONFIG -> pure ()
      CPT.INVALID_CONFIG -> throwError $ InvalidRequest "Invalid config"
      CPT.INVALID_REQUEST -> throwError $ InvalidRequest "Invalid request"
  merchantOperatingCity <- CQMOC.findByMerchantIdAndCity (Id ccr.merchantId) ccr.city >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantId: " <> ccr.merchantId <> " ,city: " <> show ccr.city)
  let merchantOpCityId = merchantOperatingCity.id
  now <- getCurrentTime
  id' <- generateGUID
  let uicr = LYTU.UiConfigRequest {merchantId = ccr.merchantId, city = ccr.city, os = ccr.os, platform = ccr.platform, bundle = ccr.bundle, language = Nothing, toss = Nothing}
  configInfo <- UIRC.findUiConfig uicr merchantOpCityId False
  when (isJust configInfo) $ do
    throwError $ InvalidRequest "Config already exists"
  UIRC.create $ cfg now merchantOpCityId id'
  return Kernel.Types.APISuccess.Success
  where
    cfg now merchantOpCityId id' =
      DTRC.UiRiderConfig
        { config = ccr.config,
          createdAt = now,
          id = id',
          os = ccr.os,
          updatedAt = now,
          merchantOperatingCityId = merchantOpCityId,
          platform = ccr.platform
        }

getNammaTagConfigPilotAllConfigs :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> Prelude.Maybe Prelude.Bool -> Environment.Flow [LYTU.ConfigType]
getNammaTagConfigPilotAllConfigs _merchantShortId _opCity mbUnderExp = do
  merchantOperatingCity <- CQMOC.findByMerchantShortIdAndCity _merchantShortId _opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> _merchantShortId.getShortId <> " ,city: " <> show _opCity)
  let merchantOpCityId = merchantOperatingCity.id
  YudhishthiraFlow.getNammaTagConfigPilotAllConfigs (cast merchantOpCityId) mbUnderExp LYTU.RiderCfg

getNammaTagConfigPilotConfigDetails :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> LYTU.ConfigType -> Environment.Flow [LYTU.ConfigDetailsResp]
getNammaTagConfigPilotConfigDetails _merchantShortId _opCity configType = do
  merchantOperatingCity <- CQMOC.findByMerchantShortIdAndCity _merchantShortId _opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> _merchantShortId.getShortId <> " ,city: " <> show _opCity)
  let merchantOpCityId = merchantOperatingCity.id
  YudhishthiraFlow.getNammaTagConfigPilotConfigDetails (cast merchantOpCityId) (LYTU.RIDER_CONFIG configType)

getNammaTagConfigPilotAlwaysOnList :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> LYTU.LogicDomain -> Environment.Flow LYTU.AlwaysOnListResp
getNammaTagConfigPilotAlwaysOnList merchantShortId opCity domain = do
  merchantOperatingCity <- CQMOC.findByMerchantShortIdAndCity merchantShortId opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> merchantShortId.getShortId <> " ,city: " <> show opCity)
  YudhishthiraFlow.getNammaTagConfigPilotAlwaysOnList (cast merchantOperatingCity.id) domain

getNammaTagConfigPilotGetTableData :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> LYTU.ConfigType -> Environment.Flow LYTU.TableDataResp
getNammaTagConfigPilotGetTableData _merchantShortId _opCity configType = do
  LYTU.throwIfSensitiveConfigType configType
  merchantOperatingCity <- CQMOC.findByMerchantShortIdAndCity _merchantShortId _opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> _merchantShortId.getShortId <> " ,city: " <> show _opCity)
  merchant <- findMerchantByShortId _merchantShortId
  let merchantOpCityId = merchantOperatingCity.id
  let domain = LYTU.RIDER_CONFIG configType
  TC.returnConfigs domain (cast merchantOpCityId) (cast merchant.id) _opCity

-- | Same shape as 'getNammaTagConfigPilotGetTableData', but reads the config
-- table directly instead of the effective (in-mem + Redis + rollout) value.
getNammaTagConfigPilotGetTableDataFromDB :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> LYTU.ConfigType -> Environment.Flow LYTU.TableDataResp
getNammaTagConfigPilotGetTableDataFromDB _merchantShortId _opCity configType = do
  LYTU.throwIfSensitiveConfigType configType
  merchantOperatingCity <- CQMOC.findByMerchantShortIdAndCity _merchantShortId _opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> _merchantShortId.getShortId <> " ,city: " <> show _opCity)
  merchant <- findMerchantByShortId _merchantShortId
  let merchantOpCityId = merchantOperatingCity.id
  let domain = LYTU.RIDER_CONFIG configType
  TC.returnDBConfigs domain (cast merchantOpCityId) (cast merchant.id) _opCity

postNammaTagConfigPilotActionChange :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> LYTU.ActionChangeRequest -> Environment.Flow Kernel.Types.APISuccess.APISuccess
postNammaTagConfigPilotActionChange _merchantShortId _opCity req = do
  merchant <- findMerchantByShortId _merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId merchant (Just _opCity)
  result <- YudhishthiraFlow.postNammaTagConfigPilotActionChange (Just $ cast merchant.id) (cast merchantOpCityId) req TC.handleConfigDBUpdate TC.returnConfigs _opCity
  let domain = case req of
        LYTU.Conclude c -> c.domain
        LYTU.Abort a -> a.domain
        LYTU.Revert r -> r.domain
  case domain of
    LYTU.RIDER_CONFIG cfgType -> do
      TDL.deleteConfigHashKey (cast merchantOpCityId) domain
      invalidateConfigInMem (TC.toCacheConfigType cfgType)
      logDebug $ "CP Log: Cleared Cache for " <> show cfgType
    _ -> pure ()
  pure result

getNammaTagConfigPilotAllUiConfigs :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> Prelude.Maybe Prelude.Bool -> Environment.Flow [LYTU.LogicDomain]
getNammaTagConfigPilotAllUiConfigs _merchantShortId _opCity mbUnderExp = do
  merchant <- findMerchantByShortId _merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId merchant (Just _opCity)
  YudhishthiraFlow.getNammaTagConfigPilotAllUiConfigs (cast merchantOpCityId) mbUnderExp LYTU.RiderCfg

getNammaTagConfigPilotUiConfigDetails :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> LYTU.UiDevicePlatformReq -> Environment.Flow [LYTU.ConfigDetailsResp]
getNammaTagConfigPilotUiConfigDetails _merchantShortId _opCity req = do
  merchant <- findMerchantByShortId _merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId merchant (Just _opCity)
  let domain = LYTU.UI_RIDER req.deviceType req.platformType
  YudhishthiraFlow.getNammaTagConfigPilotUiConfigDetails (cast merchantOpCityId) domain

getNammaTagConfigPilotGetUiTableData :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> LYTU.UiDevicePlatformReq -> Environment.Flow LYTU.TableDataResp
getNammaTagConfigPilotGetUiTableData _merchantShortId _opCity req = do
  merchant <- findMerchantByShortId _merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId merchant (Just _opCity)
  let domain = LYTU.UI_RIDER req.deviceType req.platformType
  TC.returnConfigs domain (cast merchantOpCityId) (cast merchant.id) _opCity

addCustomerTag :: Maybe [Text] -> Text -> [Text]
addCustomerTag Nothing tag = [tag]
addCustomerTag (Just tags) tag = tags ++ [tag]

removeCustomerTag :: Maybe [Text] -> Text -> [Text]
removeCustomerTag Nothing _ = []
removeCustomerTag (Just tags) tag = filter (/= tag) tags

mkNammaTagDetailsResp :: Lib.Yudhishthira.Types.NammaTagV2.NammaTagV2 -> [LYTU.ApplicationEvent] -> Map.Map Text (Maybe A.Value) -> LYTU.NammaTagDetailsResp
mkNammaTagDetailsResp tag events inputDataMap =
  LYTU.NammaTagDetailsResp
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

postNammaTagConfigPilotGetConfigWithDimensions :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> LYTU.ConfigType -> LYTU.ConfigPilotGetConfigRequest -> Environment.Flow LYTU.TableDataResp
postNammaTagConfigPilotGetConfigWithDimensions merchantShortId opCity configType req = do
  unless (configType == req.configType) $
    throwError $ InvalidRequest "configType in the path does not match the request body"
  LYTU.throwIfSensitiveConfigType configType
  merchantOperatingCity <- CQMOC.findByMerchantShortIdAndCity merchantShortId opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> merchantShortId.getShortId <> " ,city: " <> show opCity)
  let mocId = merchantOperatingCity.id.getId
      dims = parseDims req.dimensions
  case req.configType of
    LYTU.RiderConfig -> do
      cfg <- getConfig (RiderConfigDimensions {merchantOperatingCityId = mocId}) Nothing
      pure LYTU.TableDataResp {configs = map A.toJSON (maybeToList cfg)}
    LYTU.MerchantServiceUsageConfigRider -> do
      cfg <- getConfig (MerchantServiceUsageConfigDimensions {merchantOperatingCityId = mocId}) Nothing
      pure LYTU.TableDataResp {configs = map A.toJSON (maybeToList cfg)}
    LYTU.MerchantServiceConfig -> do
      cfgs <- getConfig (MerchantServiceConfigDimensions {merchantOperatingCityId = mocId, merchantId = merchantOperatingCity.merchantId.getId, serviceName = dimLookup "serviceName" dims}) (Just (SQMSC.findAllByMerchantOperatingCityId (Id mocId)))
      pure LYTU.TableDataResp {configs = map A.toJSON cfgs}
    LYTU.BecknConfig -> do
      cfgs <- getConfig (BecknConfigDimensions {merchantOperatingCityId = mocId, merchantId = merchantOperatingCity.merchantId.getId, domain = dimLookup "domain" dims, vehicleCategory = dimLookup "vehicleCategory" dims, becknProtocol = Nothing}) (Just (SQBC.findByMerchantId (Just merchantOperatingCity.merchantId)))
      pure LYTU.TableDataResp {configs = map A.toJSON cfgs}
    LYTU.MerchantPushNotificationRider -> do
      cfgs <- getConfig (MerchantPushNotificationDimensions {merchantOperatingCityId = mocId, key = dimLookup "key" dims, tripCategory = dimLookup "tripCategory" dims}) (Just (SQMerchantPN.findAllByMerchantOpCityId (Id mocId) (Just [])))
      pure LYTU.TableDataResp {configs = map A.toJSON cfgs}
    LYTU.ExophoneRider -> do
      cfgs <- getConfig (ExophoneDimensions {merchantOperatingCityId = mocId, phoneNumber = Nothing, callService = dimLookup "callService" dims}) (Just (SQExophone.findAllByMerchantOperatingCityId (Id mocId)))
      pure LYTU.TableDataResp {configs = map A.toJSON cfgs}
    LYTU.FRFSConfig -> do
      cfg <- getConfig (FRFSConfigDimensions {merchantOperatingCityId = mocId}) Nothing
      pure LYTU.TableDataResp {configs = map A.toJSON (maybeToList cfg)}
    LYTU.MerchantConfig -> do
      cfgs <- getConfig (MerchantConfigDimensions {merchantOperatingCityId = mocId}) Nothing
      pure LYTU.TableDataResp {configs = map A.toJSON cfgs}
    LYTU.RideRelatedNotificationConfigRider -> do
      cfgs <- getConfig (RideRelatedNotificationConfigDimensions {merchantOperatingCityId = mocId, timeDiffEvent = Nothing}) (Just (SQRRNC.findAllByMerchantOperatingCityId (Id mocId) (Just [])))
      pure LYTU.TableDataResp {configs = map A.toJSON cfgs}
    LYTU.RiderChargePolicy -> do
      cfgs <- getConfig (RiderChargePolicyDimensions {merchantOperatingCityId = mocId, purpose = Nothing, vehicleCategory = Nothing, isScheduled = Nothing, paymentInstrument = Nothing}) (Just (CPRiderChargePolicy.findAllCurrent (Id mocId)))
      pure LYTU.TableDataResp {configs = map A.toJSON cfgs}
    LYTU.SupportRefundConfig -> do
      cfgs <- getConfig (SupportRefundConfigDimensions {merchantOperatingCityId = mocId}) (Just (CPSupportRefundConfig.findAllCurrent (Id mocId)))
      pure LYTU.TableDataResp {configs = map A.toJSON cfgs}
    LYTU.HotSpotConfig -> do
      cfgs <- maybeToList <$> getConfig (HotSpotConfigDimensions {merchantOperatingCityId = mocId, merchantId = merchantOperatingCity.merchantId.getId}) Nothing
      pure LYTU.TableDataResp {configs = map A.toJSON cfgs}
    LYTU.MerchantPaymentMethod -> do
      cfgs <- getConfig (MerchantPaymentMethodDimensions {merchantOperatingCityId = mocId, configId = Nothing}) (Just (SQMPM.findAllByMerchantOperatingCityId (Id mocId)))
      pure LYTU.TableDataResp {configs = map A.toJSON cfgs}
    LYTU.Translation -> do
      cfgs <- maybeToList <$> getConfig (TranslationDimensions {merchantOperatingCityId = Just mocId, messageKey = "", language = Nothing}) (Just (Prelude.listToMaybe <$> SQTL.findAllByMerchantOperatingCityId (Id mocId)))
      pure LYTU.TableDataResp {configs = map A.toJSON cfgs}
    LYTU.IntegratedBPPConfig -> do
      cfgs <- getConfig (IntegratedBPPConfigDimensions {merchantOperatingCityId = mocId, configId = Nothing, agencyKey = Nothing, domain = Nothing, vehicleCategory = Nothing, platformType = Nothing}) (Just (SQIBC.findAllByMerchantOperatingCityId (Id mocId)))
      pure LYTU.TableDataResp {configs = map A.toJSON cfgs}
    LYTU.IssueConfig -> do
      cfgs <- maybeToList <$> getConfig (IssueConfigDimensions {merchantOperatingCityId = mocId, identifier = ""}) Nothing
      pure LYTU.TableDataResp {configs = map A.toJSON cfgs}
    LYTU.PassCategory -> do
      cfgs <- getConfig (PassCategoryDimensions {merchantOperatingCityId = mocId, configId = Nothing}) (Just (SQPC.findAllByMerchantOperatingCityId (Id mocId)))
      pure LYTU.TableDataResp {configs = map A.toJSON cfgs}
    LYTU.DisplayTag -> do
      cfgs <- getConfig (DisplayTagDimensions {merchantOperatingCityId = mocId, entityType = dimLookup "entityType" dims, configId = dimLookup "configId" dims}) Nothing
      pure LYTU.TableDataResp {configs = map A.toJSON cfgs}
    _ -> throwError $ InvalidRequest $ "Config type " <> show req.configType <> " is not supported for getConfigWithDimensions"
  where
    parseDims :: A.Value -> Maybe A.Object
    parseDims (A.Object o) = Just o
    parseDims _ = Nothing

    dimLookup :: A.FromJSON a => A.Key -> Maybe A.Object -> Maybe a
    dimLookup key obj = obj >>= AT.parseMaybe (A..: key)

getNammaTagConfigPilotGetDimensionSchema :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> LYTU.ConfigType -> Environment.Flow LYTU.DomainSchemaResp
getNammaTagConfigPilotGetDimensionSchema _merchantShortId _opCity configType = do
  case configType of
    LYTU.RiderConfig ->
      pure $ mkDimSchema (Proxy @RiderConfigDimensions)
    LYTU.PayoutConfigRider ->
      pure $ mkDimSchema (Proxy @PayoutConfigDimensions)
    LYTU.MerchantPushNotificationRider ->
      pure $ mkDimSchema (Proxy @MerchantPushNotificationDimensions)
    LYTU.BecknConfig ->
      pure $ mkDimSchema (Proxy @BecknConfigDimensions)
    LYTU.ExophoneRider ->
      pure $ mkDimSchema (Proxy @ExophoneDimensions)
    LYTU.MerchantServiceConfig ->
      pure $ mkDimSchema (Proxy @MerchantServiceConfigDimensions)
    LYTU.MerchantServiceUsageConfigRider ->
      pure $ mkDimSchema (Proxy @MerchantServiceUsageConfigDimensions)
    LYTU.FRFSConfig ->
      pure $ mkDimSchema (Proxy @FRFSConfigDimensions)
    LYTU.MerchantConfig ->
      pure $ mkDimSchema (Proxy @MerchantConfigDimensions)
    LYTU.RideRelatedNotificationConfigRider ->
      pure $ mkDimSchema (Proxy @RideRelatedNotificationConfigDimensions)
    LYTU.RiderChargePolicy ->
      pure $ mkDimSchema (Proxy @RiderChargePolicyDimensions)
    LYTU.SupportRefundConfig ->
      pure $ mkDimSchema (Proxy @SupportRefundConfigDimensions)
    LYTU.HotSpotConfig ->
      pure $ mkDimSchema (Proxy @HotSpotConfigDimensions)
    LYTU.MerchantPaymentMethod ->
      pure $ mkDimSchema (Proxy @MerchantPaymentMethodDimensions)
    LYTU.Translation ->
      pure $ mkDimSchema (Proxy @TranslationDimensions)
    LYTU.IntegratedBPPConfig ->
      pure $ mkDimSchema (Proxy @IntegratedBPPConfigDimensions)
    LYTU.IssueConfig ->
      pure $ mkDimSchema (Proxy @IssueConfigDimensions)
    LYTU.PassCategory ->
      pure $ mkDimSchema (Proxy @PassCategoryDimensions)
    LYTU.DisplayTag ->
      pure $ mkDimSchema (Proxy @DisplayTagDimensions)
    _ -> throwError $ InvalidRequest $ "Dimension schema not available for " <> show configType
  where
    mkDimSchema :: forall a. (A.ToJSON a, ToSchema a) => Proxy a -> LYTU.DomainSchemaResp
    mkDimSchema p =
      LYTU.DomainSchemaResp
        { LYTU.defaultValue = A.Null,
          LYTU.schema = toInlinedSchemaValue p
        }

postNammaTagConfigPilotCreateRow :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> LYTU.ConfigType -> LYTU.ConfigPilotCreateRowRequest -> Environment.Flow Kernel.Types.APISuccess.APISuccess
postNammaTagConfigPilotCreateRow merchantShortId opCity configType req = do
  unless (configType == req.configType) $
    throwError $ InvalidRequest "configType in the path does not match the request body"
  merchantOperatingCity <- CQMOC.findByMerchantShortIdAndCity merchantShortId opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> merchantShortId.getShortId <> " ,city: " <> show opCity)
  let mocId = merchantOperatingCity.id
  case req.configType of
    LYTU.RiderConfig -> do
      cfg :: DTR.RiderConfig <- parseConfigData req.configData
      existing <- SQRiderConfig.findByMerchantOperatingCityId mocId
      when (isJust existing) $ throwError $ InvalidRequest "RiderConfig already exists for this merchantOperatingCityId"
      SQRiderConfig.create cfg
      invalidateConfigInMem LYTU.RiderConfig
    LYTU.FRFSConfig -> do
      cfg :: DFRFS.FRFSConfig <- parseConfigData req.configData
      existing <- SQFRFSConfig.findByMerchantOperatingCityId mocId Nothing
      when (isJust existing) $ throwError $ InvalidRequest "FRFSConfig already exists for this merchantOperatingCityId"
      SQFRFSConfig.create cfg
      invalidateConfigInMem LYTU.FRFSConfig
    LYTU.MerchantServiceUsageConfigRider -> do
      cfg :: DTMSUC.MerchantServiceUsageConfig <- parseConfigData req.configData
      existing <- SQMerchantSUC.findByMerchantOperatingCityId mocId
      when (isJust existing) $ throwError $ InvalidRequest "MerchantServiceUsageConfig already exists for this merchantOperatingCityId"
      SQMerchantSUC.create cfg
      invalidateConfigInMem LYTU.MerchantServiceUsageConfigRider
    LYTU.PayoutConfigRider -> do
      cfg :: DTP.PayoutConfig <- parseConfigData req.configData
      SQPayoutConfig.create cfg
      invalidateConfigInMem LYTU.PayoutConfigRider
    LYTU.MerchantConfig -> do
      cfg :: DTM.MerchantConfig <- parseConfigData req.configData
      SQMerchantConfig.create cfg
      invalidateConfigInMem LYTU.MerchantConfig
    LYTU.RideRelatedNotificationConfigRider -> do
      cfg :: DTRN.RideRelatedNotificationConfig <- parseConfigData req.configData
      SQRRNC.create cfg
      invalidateConfigInMem LYTU.RideRelatedNotificationConfigRider
    LYTU.RiderChargePolicy -> do
      cfg :: DRCP.RiderChargePolicy <- parseConfigData req.configData
      unless (cfg.merchantOperatingCityId == mocId) $
        throwError $ InvalidRequest "RiderChargePolicy row must belong to this merchantOperatingCityId"
      let rowErrors = ChargePolicy.riderChargePolicyErrors cfg
      unless (null rowErrors) $
        throwError $ InvalidRequest (Text.intercalate "; " rowErrors)
      existing <- CPRiderChargePolicy.findAllCurrent mocId
      when (any (\r -> r.purpose == cfg.purpose && r.vehicleCategory == cfg.vehicleCategory && r.isScheduled == cfg.isScheduled && r.paymentInstrument == cfg.paymentInstrument) existing) $
        throwError $ InvalidRequest "A RiderChargePolicy row for this purpose, vehicle category, schedule and payment instrument already exists"
      SQRCP.create cfg
      invalidateConfigInMem LYTU.RiderChargePolicy
    LYTU.SupportRefundConfig -> do
      cfg :: DSRC.SupportRefundConfig <- parseConfigData req.configData
      mocOfConfig <- CQMOC.findById mocId >>= fromMaybeM (MerchantOperatingCityNotFound mocId.getId)
      unless (cfg.merchantOperatingCityId == mocId && cfg.merchantId == mocOfConfig.merchantId) $
        throwError $ InvalidRequest "SupportRefundConfig row must belong to this merchant and merchantOperatingCityId"
      let rowErrors = supportRefundConfigErrors cfg
      unless (null rowErrors) $
        throwError $ InvalidRequest (Text.intercalate "; " rowErrors)
      existing <- CPSupportRefundConfig.findAllCurrent mocId
      unless (null existing) $
        throwError $ InvalidRequest "This city already has a SupportRefundConfig row"
      SQSRC.create cfg
      invalidateConfigInMem LYTU.SupportRefundConfig
    LYTU.MerchantPushNotificationRider -> do
      cfg :: DTPN.MerchantPushNotification <- parseConfigData req.configData
      SQMerchantPN.create cfg
      invalidateConfigInMem LYTU.MerchantPushNotificationRider
    LYTU.BecknConfig -> do
      cfg :: DTBC.BecknConfig <- parseConfigData req.configData
      SQBecknConfig.create cfg
      invalidateConfigInMem LYTU.BecknConfig
    LYTU.ExophoneRider -> do
      cfg :: DTE.Exophone <- parseConfigData req.configData
      SQExophone.create cfg
      invalidateConfigInMem LYTU.ExophoneRider
    LYTU.MerchantServiceConfig -> do
      cfg :: DTMSC.MerchantServiceConfig <- parseConfigData req.configData
      SQMerchantSC.create cfg
      invalidateConfigInMem LYTU.MerchantServiceConfig
    LYTU.HotSpotConfig -> do
      cfg :: DHSC.HotSpotConfig <- parseConfigData req.configData
      SQHSC.create cfg
      invalidateConfigInMem LYTU.HotSpotConfig
    LYTU.MerchantPaymentMethod -> do
      cfg :: DMPM.MerchantPaymentMethod <- parseConfigData req.configData
      SQMPM.create cfg
      invalidateConfigInMem LYTU.MerchantPaymentMethod
    LYTU.CancellationReason -> do
      cfg :: DCR.CancellationReason <- parseConfigData req.configData
      SQCR.create cfg
      invalidateConfigInMem LYTU.CancellationReason
    LYTU.Translation -> do
      cfg :: DTL.Translations <- parseConfigData req.configData
      SQTL.create cfg
      invalidateConfigInMem LYTU.TranslationRider
    LYTU.IssueConfig -> do
      cfg :: DIC.IssueConfig <- parseConfigData req.configData
      SQIC.create cfg
      invalidateConfigInMem LYTU.IssueConfigRider
    LYTU.PassCategory -> do
      cfg :: DPC.PassCategory <- parseConfigData req.configData
      SQPC.create cfg
      invalidateConfigInMem LYTU.PassCategory
    LYTU.DisplayTag -> do
      rawCfg :: DDT.DisplayTag <- parseConfigData req.configData
      let cfg = rawCfg {DDT.style = SDisplayTag.normalizeDisplayTagStyle <$> rawCfg.style}
      unless (cfg.merchantId == merchantOperatingCity.merchantId && cfg.merchantOperatingCityId == mocId) $
        throwError $
          InvalidRequest "DisplayTag must belong to this merchant and merchantOperatingCityId"
      cityTags <- SQDT.findAllCurrent mocId
      when (any (\row -> row.entityType == cfg.entityType && row.tag == cfg.tag) cityTags) $
        throwError $
          InvalidRequest ("A DisplayTag " <> cfg.tag <> " already exists for this merchantOperatingCityId and entityType")
      let errors = SDisplayTag.displayTagErrors cfg
      unless (null errors) $ throwError $ InvalidRequest (Text.intercalate "; " errors)
      SQDT.create cfg
      CQDT.clearCache mocId cfg.entityType
    _ -> throwError $ InvalidRequest $ "Config type " <> show req.configType <> " is not supported for createRow"
  pure Kernel.Types.APISuccess.Success
  where
    parseConfigData :: forall a m. (A.FromJSON a, MonadFlow m) => A.Value -> m a
    parseConfigData val = case A.fromJSON val of
      A.Success cfg -> pure cfg
      A.Error err -> throwError $ InvalidRequest $ "Invalid config data: " <> show err

displayTagPatchErrors :: Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity -> [A.Value] -> Environment.Flow [Text]
displayTagPatchErrors merchantOpCityId rules = do
  rows <- SQDT.findAllCurrent merchantOpCityId
  let domain = LYTU.RIDER_CONFIG LYTU.DisplayTag
  mbBase <- CADLR.findBaseRolloutByMerchantOpCityAndDomain (cast merchantOpCityId) domain
  baseLogics <- maybe (pure []) (\base -> map (\(el :: ADLE.AppDynamicLogicElement) -> el.logic) <$> CADLE.findByDomainAndVersion domain base.version) mbBase
  fmap concat . forM (zip [0 ..] rows) $ \(identifier, row) -> do
    resp <- LYTU.runLogics (baseLogics <> rules) (LYTU.Config row Nothing identifier)
    let rowName = show row.entityType <> " " <> row.tag <> ": "
    pure $ case A.fromJSON resp.result of
      A.Success (cfg :: LYTU.Config DDT.DisplayTag) -> map (rowName <>) (SDisplayTag.displayTagChangeErrors row cfg.config)
      A.Error err -> [rowName <> Text.pack err]

postNammaTagConfigPilotVerify :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> LYTU.ConfigType -> LYTU.ConfigPilotVerifyReq -> Environment.Flow LYTU.AppDynamicLogicResp
postNammaTagConfigPilotVerify merchantShortId opCity configType req =
  postNammaTagAppDynamicLogicVerify merchantShortId opCity $
    LYTU.AppDynamicLogicReq
      { rules = req.rules,
        inputData = req.inputData,
        description = req.description,
        shouldUpdateRule = req.shouldUpdateRule,
        verifyOutput = req.verifyOutput,
        domain = LYTU.RIDER_CONFIG configType,
        settings = Nothing
      }

postNammaTagConfigPilotUpsertLogicRollout :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> LYTU.ConfigType -> LYTU.ConfigPilotRolloutReq -> Environment.Flow Kernel.Types.APISuccess.APISuccess
postNammaTagConfigPilotUpsertLogicRollout merchantShortId opCity configType req =
  postNammaTagAppDynamicLogicUpsertLogicRollout merchantShortId opCity (map toRolloutObject req)
  where
    toRolloutObject :: LYTU.ConfigPilotRolloutObject -> LYTU.LogicRolloutObject
    toRolloutObject r =
      LYTU.LogicRolloutObject
        { domain = LYTU.RIDER_CONFIG configType,
          timeBounds = r.timeBounds,
          rollout = r.rollout,
          modifiedBy = r.modifiedBy
        }

postNammaTagConfigPilotRolloutAction :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> LYTU.ConfigType -> LYTU.ConfigPilotActionChangeRequest -> Environment.Flow Kernel.Types.APISuccess.APISuccess
postNammaTagConfigPilotRolloutAction merchantShortId opCity configType req =
  postNammaTagConfigPilotActionChange merchantShortId opCity actionChangeReq
  where
    logicDomain = LYTU.RIDER_CONFIG configType
    actionChangeReq = case req of
      LYTU.ConfigPilotConclude c -> LYTU.Conclude LYTU.ConcludeReq {version = c.version, domain = logicDomain}
      LYTU.ConfigPilotAbort a -> LYTU.Abort LYTU.AbortReq {version = a.version, domain = logicDomain}
      LYTU.ConfigPilotRevert -> LYTU.Revert LYTU.RevertReq {domain = logicDomain}

getNammaTagChakraRuns ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Maybe UTCTime ->
  Maybe Int ->
  Maybe Int ->
  Maybe DKCJR.KaalChakraJobRunStatus ->
  Maybe UTCTime ->
  LYTU.Chakra ->
  Environment.Flow LYTU.ChakraRunListRes
getNammaTagChakraRuns merchantShortId opCity from limit offset status to chakra = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId merchant (Just opCity)
  YudhishthiraFlow.getChakraRuns (cast merchantOpCityId) from limit offset status to chakra

getNammaTagChakraRun ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Text ->
  Environment.Flow LYTU.ChakraRunDetailRes
getNammaTagChakraRun merchantShortId opCity eventIdText = do
  (_, merchantOpCityId) <- resolveChakraCaller merchantShortId opCity
  YudhishthiraFlow.getChakraRunDetail merchantOpCityId eventIdText

postNammaTagChakraJobsReschedule ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  LYTU.ChakraJobRescheduleReq ->
  Environment.Flow Kernel.Types.APISuccess.APISuccess
postNammaTagChakraJobsReschedule merchantShortId opCity req = do
  (_, merchantOpCityId) <- resolveChakraCaller merchantShortId opCity
  ChakraJobControl.rescheduleChakraJob @RiderJobType merchantOpCityId (Id req.jobId) req.scheduledAt >>= chakraJobControlResult

postNammaTagChakraJobsCancel ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  LYTU.ChakraJobCancelReq ->
  Environment.Flow Kernel.Types.APISuccess.APISuccess
postNammaTagChakraJobsCancel merchantShortId opCity req = do
  (merchantId, merchantOpCityId) <- resolveChakraCaller merchantShortId opCity
  ChakraJobControl.cancelChakraJob @RiderJobType merchantId merchantOpCityId (Id req.jobId) >>= chakraJobControlResult

postNammaTagChakraJobsDelete ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  LYTU.ChakraJobDeleteReq ->
  Environment.Flow Kernel.Types.APISuccess.APISuccess
postNammaTagChakraJobsDelete merchantShortId opCity req = do
  (merchantId, merchantOpCityId) <- resolveChakraCaller merchantShortId opCity
  ChakraJobControl.deleteChakraJob @RiderJobType merchantId merchantOpCityId (Id req.jobId) >>= chakraJobControlResult

getNammaTagChakraJobsUpcoming ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Environment.Flow LYTU.ChakraUpcomingJobsRes
getNammaTagChakraJobsUpcoming merchantShortId opCity = do
  (_, merchantOpCityId) <- resolveChakraCaller merchantShortId opCity
  ChakraJobControl.listUpcomingChakraJobs @RiderJobType merchantOpCityId

resolveChakraCaller ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Environment.Flow (Id LYTU.Merchant, Id LYTU.MerchantOperatingCity)
resolveChakraCaller merchantShortId opCity = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId merchant (Just opCity)
  pure (cast merchant.id, cast merchantOpCityId)

chakraJobControlResult :: Either Text () -> Environment.Flow Kernel.Types.APISuccess.APISuccess
chakraJobControlResult = \case
  Left err -> throwError (InvalidRequest err)
  Right () -> pure Kernel.Types.APISuccess.Success

-- | What is wrong with each of a city's rider Charge policy rows once @rules@ are applied on top of the
--   base patch (SharedLogic.RiderPayment.Policy.riderChargePolicyErrors).
riderChargePolicyPatchErrors :: Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity -> [A.Value] -> Environment.Flow [Text]
riderChargePolicyPatchErrors merchantOpCityId rules = do
  rows <- CPRiderChargePolicy.findAllCurrent merchantOpCityId
  let domain = LYTU.RIDER_CONFIG LYTU.RiderChargePolicy
  mbBase <- CADLR.findBaseRolloutByMerchantOpCityAndDomain (cast merchantOpCityId) domain
  baseLogics <- maybe (pure []) (\base -> map (\(el :: ADLE.AppDynamicLogicElement) -> el.logic) <$> CADLE.findByDomainAndVersion domain base.version) mbBase
  fmap concat . forM (zip [0 ..] rows) $ \(identifier, row) -> do
    resp <- LYTU.runLogics (baseLogics <> rules) (LYTU.Config row Nothing identifier)
    let rowName = show row.purpose <> maybe "" ((" / " <>) . show) row.vehicleCategory <> ": "
    pure $ case A.fromJSON resp.result of
      A.Success (cfg :: LYTU.Config DRCP.RiderChargePolicy) -> map (rowName <>) (ChargePolicy.riderChargePolicyErrors cfg.config)
      A.Error err -> [rowName <> Text.pack err]

-- | What is wrong with a city's support refund config once @rules@ are applied on top of the base patch
--   (SharedLogic.SupportRefund.Policy.supportRefundConfigErrors).
supportRefundConfigPatchErrors :: Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity -> [A.Value] -> Environment.Flow [Text]
supportRefundConfigPatchErrors merchantOpCityId rules = do
  rows <- CPSupportRefundConfig.findAllCurrent merchantOpCityId
  let domain = LYTU.RIDER_CONFIG LYTU.SupportRefundConfig
  mbBase <- CADLR.findBaseRolloutByMerchantOpCityAndDomain (cast merchantOpCityId) domain
  baseLogics <- maybe (pure []) (\base -> map (\(el :: ADLE.AppDynamicLogicElement) -> el.logic) <$> CADLE.findByDomainAndVersion domain base.version) mbBase
  fmap concat . forM (zip [0 ..] rows) $ \(identifier, row) -> do
    resp <- LYTU.runLogics (baseLogics <> rules) (LYTU.Config row Nothing identifier)
    pure $ case A.fromJSON resp.result of
      A.Success (cfg :: LYTU.Config DSRC.SupportRefundConfig) -> supportRefundConfigErrors cfg.config
      A.Error err -> [Text.pack err]
