module Domain.Action.Dashboard.Management.PlanManagement
  ( postPlanManagementCreate,
    postPlanManagementDeletePlan,
    postPlanManagementActivatePlan,
    getPlanManagementListPlans,
    getPlanManagementPlanTranslations,
    validatePlanSlabConfig,
    -- Exported for unit tests.
    containsMarkupOrTemplate,
  )
where

import qualified API.Types.ProviderPlatform.Management.Endpoints.PlanManagement as Common
import Data.Char (isAlpha)
import Data.List (sortOn)
import qualified Data.Text as T
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.Plan as DPlan
import qualified Domain.Types.PlanTranslation as DPT
import Environment
import Kernel.Prelude
import Kernel.Types.APISuccess
import Kernel.Types.Beckn.Context as Context
import Kernel.Types.Common
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Utils.Common
import SharedLogic.Merchant (findMerchantByShortId)
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import qualified Storage.CachedQueries.PlanExtra as CQPlan
import qualified Storage.Queries.Plan as QPlan
import qualified Storage.Queries.PlanExtra as QPlanExtra
import qualified Storage.Queries.PlanTranslation as QPlanTranslation
import Tools.Csv (hasCsvFormulaPrefix)

-- | Sequences a browser or template engine would interpret, as opposed to the bare characters
-- that appear legitimately in prose. "Save > 20%" and "Plans < ₹100" are valid plan copy and are
-- accepted; "<h1>x</h1>", "<button>x</button>" and "{{7*7}}" — all three observed in the wild on
-- this field — are not. Matches an opening tag ("<" immediately followed by a letter or "/") and
-- a template interpolation ("{{").
containsMarkupOrTemplate :: Text -> Bool
containsMarkupOrTemplate value =
  "{{" `T.isInfixOf` value || any opensTag (T.breakOnAll "<" value)
  where
    opensTag (_, fromAngle) = case T.uncons (T.drop 1 fromAngle) of
      Just (c, _) -> isAlpha c || c == '/'
      Nothing -> False

-- | Plan name and description are operator-authored display text that ends up in the admin UI and
-- in exported subscription CSVs. Reject the two shapes that turn a label into code:
--
--   * a leading =, +, - or @, which a spreadsheet evaluates as a formula on CSV export
--   * tag and template sequences, which render as HTML or get interpolated by the dashboard
--
-- Rejecting rather than escaping is right here: no legitimate plan is called "=(7+7)", and
-- silently rewriting an operator's input would be more surprising than refusing it. Escaping is
-- still applied independently on the export side, since rows can predate this validation.
--
-- The markup half is a stopgap, not the real control: the durable fix for rendered text is output
-- encoding in the dashboard, which lives in the frontend repo. This only narrows the input.
validatePlanDisplayText :: Text -> Text -> Flow ()
validatePlanDisplayText fieldName value = do
  when (T.null $ T.strip value) $
    throwError $ InvalidRequest $ fieldName <> " cannot be blank."
  when (hasCsvFormulaPrefix value) $
    throwError $ InvalidRequest $ fieldName <> " cannot begin with '=', '+', '-' or '@'."
  when (containsMarkupOrTemplate value) $
    throwError $ InvalidRequest $ fieldName <> " cannot contain HTML tags or template expressions."

validatePlanSlabConfig :: DPlan.Plan -> Flow ()
validatePlanSlabConfig plan = whenJust plan.slabConfig $ \config -> do
  let bands = sortOn (.minValue) config.bands
      isPerRide = case plan.planBaseAmount of
        DPlan.PERRIDE_BASE _ -> True
        _ -> False
      validBand band = maybe True (> band.minValue) band.maxValue && band.amount >= 0 && band.amount <= plan.maxAmount
      coversAllValues =
        ((.minValue) <$> listToMaybe bands) == Just 0
          && and (zipWith (\band next -> band.maxValue == Just next.minValue) bands (drop 1 bands))
          && maybe False (isNothing . (.maxValue)) (listToMaybe (reverse bands))
  unless (isPerRide && plan.serviceName == DPlan.YATRI_SUBSCRIPTION && plan.billingType /= Just DPlan.PREPAID) $
    throwError $ InvalidRequest "Slabs are supported only on postpaid per-ride YATRI_SUBSCRIPTION plans."
  unless (coversAllValues && all validBand bands) $
    throwError $ InvalidRequest "Slab bands must run from 0 to an open-ended last band without gaps or overlaps, each charging between 0 and the plan's max amount."

postPlanManagementCreate ::
  ShortId DM.Merchant ->
  Context.City ->
  Common.CreatePlanReq ->
  Flow Common.CreatePlanResp
postPlanManagementCreate merchantShortId opCity req = do
  validatePlanDisplayText "Plan name" req.name
  validatePlanDisplayText "Plan description" req.description
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  planId <- generateGUID
  airportRideSubscriptionByTier <- forM req.airportRideSubscriptionByTier $ mapM toServiceTierRideSubscription
  let plan =
        DPlan.Plan
          { id = planId,
            name = req.name,
            description = req.description,
            paymentMode = castPaymentMode req.paymentMode,
            planType = castPlanType req.planType,
            billingType = castBillingType <$> req.billingType,
            frequency = castFrequency req.frequency,
            planBaseAmount = read (toString req.planBaseAmount),
            maxAmount = req.maxAmount,
            registrationAmount = req.registrationAmount,
            originalRegistrationAmount = req.originalRegistrationAmount,
            airportRideSubscription = req.airportRideSubscription,
            airportRideSubscriptionByTier = airportRideSubscriptionByTier,
            mahilaShaktiRideSubscription = req.mahilaShaktiRideSubscription,
            maxCreditLimit = req.maxCreditLimit,
            maxMandateAmount = req.maxMandateAmount,
            productOwnershipAmount = req.productOwnershipAmount,
            cgstPercentage = req.cgstPercentage,
            sgstPercentage = req.sgstPercentage,
            freeRideCount = req.freeRideCount,
            isOfferApplicable = req.isOfferApplicable,
            eligibleForCoinDiscount = req.eligibleForCoinDiscount,
            subscribedFlagToggleAllowed = req.subscribedFlagToggleAllowed,
            isDeprecated = req.isDeprecated,
            allowStrikeOff = req.allowStrikeOff,
            -- Not on CreatePlanReq: waiving special ride charges is a billing rule, so it is set
            -- through the config-upsert path (Merchant.hs UPDATE_CONFIG PLAN) rather than the
            -- plan-creation form, which has no field for it.
            waivesSpecialRideCharges = Just False,
            basedOnEntity = castBasedOnEntity req.basedOnEntity,
            serviceName = read (toString req.serviceName),
            merchantId = merchant.id,
            merchantOpCityId = merchantOpCityId,
            vehicleVariant = read . toString <$> req.vehicleVariant,
            vehicleCategory = read (toString req.vehicleCategory),
            listingPriority = req.listingPriority,
            validityInDays = req.validityInDays,
            isFleetOwnerPlan = req.isFleetOwnerPlan,
            slabConfig = req.slabConfig
          }
  validatePlanSlabConfig plan
  QPlan.create plan
  CQPlan.clearPlanCacheForPlan plan
  pure $ Common.CreatePlanResp {planId = planId.getId}

postPlanManagementDeletePlan ::
  ShortId DM.Merchant ->
  Context.City ->
  Text ->
  Flow APISuccess
postPlanManagementDeletePlan _merchantShortId _opCity planIdText = do
  let planId = Id planIdText
  QPlanExtra.markAsDeprecated planId
  mbPlan <- QPlan.findByPrimaryKey planId
  whenJust mbPlan CQPlan.clearPlanCacheForPlan
  pure Success

postPlanManagementActivatePlan ::
  ShortId DM.Merchant ->
  Context.City ->
  Text ->
  Flow APISuccess
postPlanManagementActivatePlan _merchantShortId _opCity planIdText = do
  let planId = Id planIdText
  -- markAsActive matches WHERE id (flips every payment-mode row); cache clear is best-effort so a
  -- plan id that maps to multiple rows doesn't 404.
  QPlanExtra.markAsActive planId
  mbPlan <- QPlan.findByPrimaryKey planId
  whenJust mbPlan CQPlan.clearPlanCacheForPlan
  pure Success

getPlanManagementListPlans ::
  ShortId DM.Merchant ->
  Context.City ->
  Maybe Text ->
  Flow Common.ListPlansResp
getPlanManagementListPlans merchantShortId opCity mbServiceNameText = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  let mbServiceName = read . toString <$> mbServiceNameText
  allPlans <- QPlanExtra.fetchAllPlanByMerchantOperatingCityMbServiceName merchantOpCityId mbServiceName
  pure $ Common.ListPlansResp {plans = map toPlanAPIEntity allPlans}

getPlanManagementPlanTranslations ::
  ShortId DM.Merchant ->
  Context.City ->
  Text ->
  Flow [Common.PlanTranslationAPIEntity]
getPlanManagementPlanTranslations _merchantShortId _opCity planId = do
  translations <- QPlanTranslation.findAllByPlanId (Id planId)
  pure $ map toPlanTranslationAPIEntity translations

toPlanTranslationAPIEntity :: DPT.PlanTranslation -> Common.PlanTranslationAPIEntity
toPlanTranslationAPIEntity planTranslation =
  Common.PlanTranslationAPIEntity
    { planId = getId planTranslation.planId,
      language = planTranslation.language,
      name = planTranslation.name,
      description = planTranslation.description
    }

-- Conversion helpers

toServiceTierRideSubscription :: Common.ServiceTierRideSubscriptionAPIEntity -> Flow DPlan.ServiceTierRideSubscription
toServiceTierRideSubscription entity = do
  serviceTier <- fromMaybeM (InvalidRequest $ "Invalid service tier: " <> entity.serviceTier) (readMaybe (toString entity.serviceTier))
  pure DPlan.ServiceTierRideSubscription {serviceTier = serviceTier, serviceTierName = entity.serviceTierName, amount = entity.amount}

toPlanAPIEntity :: DPlan.Plan -> Common.PlanAPIEntity
toPlanAPIEntity plan =
  Common.PlanAPIEntity
    { id = plan.id.getId,
      name = plan.name,
      description = plan.description,
      paymentMode = toPlanPaymentMode plan.paymentMode,
      planType = toPlanType plan.planType,
      billingType = toPlanBillingType <$> plan.billingType,
      frequency = toPlanFrequency plan.frequency,
      planBaseAmount = show plan.planBaseAmount,
      maxAmount = plan.maxAmount,
      registrationAmount = plan.registrationAmount,
      originalRegistrationAmount = plan.originalRegistrationAmount,
      airportRideSubscription = plan.airportRideSubscription,
      airportRideSubscriptionByTier = map (\c -> Common.ServiceTierRideSubscriptionAPIEntity {serviceTier = show c.serviceTier, serviceTierName = c.serviceTierName, amount = c.amount}) <$> plan.airportRideSubscriptionByTier,
      mahilaShaktiRideSubscription = plan.mahilaShaktiRideSubscription,
      maxCreditLimit = plan.maxCreditLimit,
      maxMandateAmount = plan.maxMandateAmount,
      productOwnershipAmount = plan.productOwnershipAmount,
      cgstPercentage = plan.cgstPercentage,
      sgstPercentage = plan.sgstPercentage,
      freeRideCount = plan.freeRideCount,
      isOfferApplicable = plan.isOfferApplicable,
      eligibleForCoinDiscount = plan.eligibleForCoinDiscount,
      subscribedFlagToggleAllowed = plan.subscribedFlagToggleAllowed,
      isDeprecated = plan.isDeprecated,
      allowStrikeOff = plan.allowStrikeOff,
      basedOnEntity = toPlanBasedOnEntity plan.basedOnEntity,
      serviceName = show plan.serviceName,
      merchantId = plan.merchantId.getId,
      merchantOpCityId = plan.merchantOpCityId.getId,
      vehicleVariant = show <$> plan.vehicleVariant,
      vehicleCategory = show plan.vehicleCategory,
      listingPriority = plan.listingPriority,
      validityInDays = plan.validityInDays,
      isFleetOwnerPlan = plan.isFleetOwnerPlan,
      slabConfig = plan.slabConfig
    }

castPaymentMode :: Common.PlanPaymentMode -> DPlan.PaymentMode
castPaymentMode Common.MANUAL = DPlan.MANUAL
castPaymentMode Common.AUTOPAY = DPlan.AUTOPAY

toPlanPaymentMode :: DPlan.PaymentMode -> Common.PlanPaymentMode
toPlanPaymentMode DPlan.MANUAL = Common.MANUAL
toPlanPaymentMode DPlan.AUTOPAY = Common.AUTOPAY

castPlanType :: Common.PlanType -> DPlan.PlanType
castPlanType Common.DEFAULT = DPlan.DEFAULT
castPlanType Common.SUBSCRIPTION = DPlan.SUBSCRIPTION

toPlanType :: DPlan.PlanType -> Common.PlanType
toPlanType DPlan.DEFAULT = Common.DEFAULT
toPlanType DPlan.SUBSCRIPTION = Common.SUBSCRIPTION

castBillingType :: Common.PlanBillingType -> DPlan.BillingType
castBillingType Common.PREPAID = DPlan.PREPAID
castBillingType Common.POSTPAID = DPlan.POSTPAID

toPlanBillingType :: DPlan.BillingType -> Common.PlanBillingType
toPlanBillingType DPlan.PREPAID = Common.PREPAID
toPlanBillingType DPlan.POSTPAID = Common.POSTPAID

castFrequency :: Common.PlanFrequency -> DPlan.Frequency
castFrequency Common.DAILY = DPlan.DAILY
castFrequency Common.WEEKLY = DPlan.WEEKLY
castFrequency Common.MONTHLY = DPlan.MONTHLY
castFrequency Common.FLEXIBLE = DPlan.FLEXIBLE

toPlanFrequency :: DPlan.Frequency -> Common.PlanFrequency
toPlanFrequency DPlan.DAILY = Common.DAILY
toPlanFrequency DPlan.WEEKLY = Common.WEEKLY
toPlanFrequency DPlan.MONTHLY = Common.MONTHLY
toPlanFrequency DPlan.FLEXIBLE = Common.FLEXIBLE

castBasedOnEntity :: Common.PlanBasedOnEntity -> DPlan.BasedOnEntity
castBasedOnEntity Common.RIDE = DPlan.RIDE
castBasedOnEntity Common.NONE = DPlan.NONE
castBasedOnEntity Common.VEHICLE = DPlan.VEHICLE
castBasedOnEntity Common.VEHICLE_AND_RIDE = DPlan.VEHICLE_AND_RIDE

toPlanBasedOnEntity :: DPlan.BasedOnEntity -> Common.PlanBasedOnEntity
toPlanBasedOnEntity DPlan.RIDE = Common.RIDE
toPlanBasedOnEntity DPlan.NONE = Common.NONE
toPlanBasedOnEntity DPlan.VEHICLE = Common.VEHICLE
toPlanBasedOnEntity DPlan.VEHICLE_AND_RIDE = Common.VEHICLE_AND_RIDE
