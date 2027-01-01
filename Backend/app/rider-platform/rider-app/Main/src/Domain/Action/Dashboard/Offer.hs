module Domain.Action.Dashboard.Offer
  ( postOfferCreate,
    postOfferUpdate,
    getOfferList,
    postOfferToggle,
    postOfferValidateEligibility,
    getOfferEligibilitySchema,
  )
where

import qualified API.Types.RiderPlatform.Management.Offer as Common
import qualified BecknV2.OnDemand.FareBreakup.Core as FB
import Control.Applicative ((<|>))
import qualified Data.Aeson as A
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import qualified Domain.Types.Merchant as DM
import Environment
import Kernel.External.Types (Language (..))
import Kernel.Prelude
import Kernel.Types.APISuccess
import qualified Kernel.Types.Beckn.Context as Context
import Kernel.Types.Common
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified Lib.Payment.Domain.Action as DPayment
import qualified Lib.Payment.Domain.Types.Offer as DOffer
import qualified Lib.Payment.Storage.Queries.Offer as QOffer
import qualified Lib.Yudhishthira.Tools.Utils as LYUtils
import qualified Lib.Yudhishthira.Types as Fields
import qualified Lib.Yudhishthira.TypesTH as YTH
import SharedLogic.Offer (OfferEligibilityInput)
import Storage.Beam.Payment ()
import qualified Storage.CachedQueries.Merchant as QM
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import qualified Tools.Fields as Fields

postOfferCreate ::
  ShortId DM.Merchant ->
  Context.City ->
  Common.CreateOfferReq ->
  Flow APISuccess
postOfferCreate merchantShortId opCity req = do
  merchant <- QM.findByShortId merchantShortId >>= fromMaybeM (MerchantDoesNotExist merchantShortId.getShortId)
  merchantOpCity <- CQMOC.findByMerchantIdAndCity merchant.id opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchant-Id-" <> merchant.id.getId <> "-city-" <> show opCity)
  validateMinimumAmount req.minimumAmount
  validateMaxApplyCount req.maxApplyCount
  validateBudgetAmount req.budgetAmount
  validateValidityWindow req.validFrom req.validTill
  mbMinAppVersions <- mapM validateMinAppVersions req.minAppVersions
  -- offer codes are unique per city (unique_offer_code_per_city); fail here instead of in the KV drainer
  existingOffer <- QOffer.findByOfferCodeAndCity req.offerCode merchantOpCity.id.getId
  when (isJust existingOffer) $
    throwError (InvalidRequest $ "Offer code " <> req.offerCode <> " already exists in this city")
  now <- getCurrentTime
  offerId <- generateGUID
  let offer =
        DOffer.Offer
          { id = offerId,
            offerCode = req.offerCode,
            offerType = req.offerType,
            discountType = req.discountType,
            discountValue = req.discountValue,
            maxDiscount = req.maxDiscount,
            title = req.title,
            description = req.description,
            sponsoredBy = req.sponsoredBy,
            tnc = req.tnc,
            offerEligibilityJsonLogic = req.offerEligibilityJsonLogic,
            validFrom = req.validFrom,
            validTill = req.validTill,
            currency = req.currency,
            isActive = True,
            minimumAmount = req.minimumAmount,
            autoApply = req.autoApply,
            isHidden = req.isHidden,
            frequencyType = req.frequencyType,
            maxApplyCount = req.maxApplyCount,
            showMilestoneCard = req.showMilestoneCard,
            fixedPriceIncludedCharges = req.fixedPriceIncludedCharges,
            driverRedemptionMethod = req.driverRedemptionMethod,
            driverMessages = nonEmptyObject =<< req.driverMessages,
            minAppVersions = join mbMinAppVersions,
            budgetAmount = req.budgetAmount,
            merchantId = merchant.id.getId,
            merchantOperatingCityId = merchantOpCity.id.getId,
            createdAt = now,
            updatedAt = now
          }
  validateFixedPriceOffer offer
  QOffer.create offer
  pure Success

postOfferUpdate ::
  ShortId DM.Merchant ->
  Context.City ->
  Id DOffer.Offer ->
  Common.UpdateOfferReq ->
  Flow APISuccess
postOfferUpdate merchantShortId opCity offerId req = do
  offer <- findOfferInCity merchantShortId opCity offerId
  validateMinimumAmount req.minimumAmount
  validateMaxApplyCount req.maxApplyCount
  mbMinAppVersions <- mapM validateMinAppVersions req.minAppVersions
  whenJust req.budgetAmount $ \budgetAmount ->
    when (budgetAmount < 0) $ throwError (InvalidRequest "budgetAmount cannot be negative; send 0 to remove the budget")
  now <- getCurrentTime
  let updatedOffer =
        offer
          { DOffer.discountValue = fromMaybe offer.discountValue req.discountValue,
            DOffer.maxDiscount = req.maxDiscount <|> offer.maxDiscount,
            DOffer.title = req.title <|> offer.title,
            DOffer.description = req.description <|> offer.description,
            DOffer.sponsoredBy = req.sponsoredBy <|> offer.sponsoredBy,
            DOffer.tnc = req.tnc <|> offer.tnc,
            DOffer.offerEligibilityJsonLogic = req.offerEligibilityJsonLogic <|> offer.offerEligibilityJsonLogic,
            DOffer.validFrom = req.validFrom <|> offer.validFrom,
            DOffer.validTill = req.validTill <|> offer.validTill,
            DOffer.isActive = fromMaybe offer.isActive req.isActive,
            DOffer.minimumAmount = req.minimumAmount <|> offer.minimumAmount,
            DOffer.autoApply = req.autoApply <|> offer.autoApply,
            DOffer.isHidden = req.isHidden <|> offer.isHidden,
            DOffer.frequencyType = req.frequencyType <|> offer.frequencyType,
            DOffer.maxApplyCount = req.maxApplyCount <|> offer.maxApplyCount,
            DOffer.showMilestoneCard = req.showMilestoneCard <|> offer.showMilestoneCard,
            DOffer.fixedPriceIncludedCharges = req.fixedPriceIncludedCharges <|> offer.fixedPriceIncludedCharges,
            DOffer.driverRedemptionMethod = req.driverRedemptionMethod <|> offer.driverRedemptionMethod,
            -- {} removes it.
            DOffer.driverMessages = maybe offer.driverMessages nonEmptyObject req.driverMessages,
            DOffer.minAppVersions = fromMaybe offer.minAppVersions mbMinAppVersions,
            -- 0 removes the budget; null or a missing field keeps it
            DOffer.budgetAmount = case req.budgetAmount of
              Just 0 -> Nothing
              Just budgetAmount -> Just budgetAmount
              Nothing -> offer.budgetAmount,
            DOffer.updatedAt = now
          }
  validateValidityWindow updatedOffer.validFrom updatedOffer.validTill
  validateFixedPriceOffer updatedOffer
  QOffer.updateByPrimaryKey updatedOffer
  pure Success

-- | The offer, only if it belongs to the merchant and city in the URL. An offer of another city gets the
--   same error as a missing offer, so its id is not revealed.
findOfferInCity :: ShortId DM.Merchant -> Context.City -> Id DOffer.Offer -> Flow DOffer.Offer
findOfferInCity merchantShortId opCity offerId = do
  merchant <- QM.findByShortId merchantShortId >>= fromMaybeM (MerchantDoesNotExist merchantShortId.getShortId)
  merchantOpCity <- CQMOC.findByMerchantIdAndCity merchant.id opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchant-Id-" <> merchant.id.getId <> "-city-" <> show opCity)
  offer <- QOffer.findById offerId >>= fromMaybeM (InvalidRequest $ "Offer not found: " <> offerId.getId)
  unless (offer.merchantId == merchant.id.getId && offer.merchantOperatingCityId == merchantOpCity.id.getId) $
    throwError (InvalidRequest $ "Offer not found: " <> offerId.getId)
  pure offer

validateMinimumAmount :: Maybe HighPrecMoney -> Flow ()
validateMinimumAmount mbMinimumAmount =
  whenJust mbMinimumAmount $ \minimumAmount ->
    when (minimumAmount < 0) $ throwError (InvalidRequest "minimumAmount cannot be negative")

validateMaxApplyCount :: Maybe Int -> Flow ()
validateMaxApplyCount mbMaxApplyCount =
  whenJust mbMaxApplyCount $ \maxApplyCount ->
    when (maxApplyCount < 1) $ throwError (InvalidRequest "maxApplyCount must be at least 1")

validateFixedPriceOffer :: DOffer.Offer -> Flow ()
validateFixedPriceOffer offer = do
  when (offer.discountType /= DOffer.FIXED_PRICE && isJust offer.fixedPriceIncludedCharges) $ throwError (InvalidRequest "fixedPriceIncludedCharges is only for FIXED_PRICE offers")
  when (offer.discountType /= DOffer.FIXED_PRICE && (isJust offer.driverRedemptionMethod || isJust offer.driverMessages)) $
    throwError (InvalidRequest "driverRedemptionMethod and driverMessages are only for FIXED_PRICE offers")
  whenJust offer.driverMessages validateDriverMessages
  when (offer.discountType == DOffer.FIXED_PRICE) $ do
    when (offer.offerType /= DOffer.DISCOUNT) $ throwError (InvalidRequest "FIXED_PRICE offers must have offerType DISCOUNT")
    when (isNothing offer.driverRedemptionMethod) $ throwError (InvalidRequest "FIXED_PRICE offers need driverRedemptionMethod")
    when (offer.discountValue < 0) $ throwError (InvalidRequest "A FIXED_PRICE discountValue can't be negative")
    when (maybe False (<= 0) offer.maxDiscount) $ throwError (InvalidRequest "A FIXED_PRICE maxDiscount, the most the company pays per ride, must be above 0")
    includedCharges <- fromMaybeM (InvalidRequest "FIXED_PRICE offers need fixedPriceIncludedCharges") offer.fixedPriceIncludedCharges
    let unknownCharges = filter (`notElem` FB.fixedPriceChargeCodes) includedCharges
    unless (null unknownCharges) $ throwError (InvalidRequest $ "Unknown fixedPriceIncludedCharges: " <> T.intercalate ", " unknownCharges)

validateDriverMessages :: A.Value -> Flow ()
validateDriverMessages driverMessages = do
  messages <- case A.fromJSON driverMessages of
    A.Success (messages :: Map.Map Text Text) -> pure messages
    A.Error _ -> throwError (InvalidRequest "driverMessages must map a language name to its text, e.g. {\"ENGLISH\": \"...\"}")
  let languageNames = map show [minBound .. maxBound :: Language]
      unknownLanguages = filter (`notElem` languageNames) (Map.keys messages)
  unless (null unknownLanguages) $ throwError (InvalidRequest $ "Unknown languages in driverMessages: " <> T.intercalate ", " unknownLanguages)
  when (any (T.null . T.strip) (Map.elems messages)) $ throwError (InvalidRequest "driverMessages cannot have an empty text")
  unless (Map.member (show ENGLISH) messages) $ throwError (InvalidRequest "driverMessages needs an ENGLISH text")

nonEmptyObject :: A.Value -> Maybe A.Value
nonEmptyObject = \case
  A.Object o | null o -> Nothing
  value -> Just value

-- | Nothing when no version is set, which removes the limit.
validateMinAppVersions :: DOffer.MinAppVersions -> Flow (Maybe DOffer.MinAppVersions)
validateMinAppVersions DOffer.MinAppVersions {..} = do
  let minAppVersions = DOffer.MinAppVersions {androidSdkVersion = clean androidSdkVersion, androidBundleVersion = clean androidBundleVersion, iosSdkVersion = clean iosSdkVersion, iosBundleVersion = clean iosBundleVersion}
      versions = catMaybes [minAppVersions.androidSdkVersion, minAppVersions.androidBundleVersion, minAppVersions.iosSdkVersion, minAppVersions.iosBundleVersion]
  unless (all DPayment.isVersionText versions) $ throwError (InvalidRequest "minAppVersions must be in x.y.z form with up to 9 digits per part, e.g. 1.2.3")
  when (isJust minAppVersions.androidSdkVersion /= isJust minAppVersions.androidBundleVersion) $ throwError (InvalidRequest "minAppVersions needs both the Android SDK and bundle versions, or neither")
  when (isJust minAppVersions.iosSdkVersion /= isJust minAppVersions.iosBundleVersion) $ throwError (InvalidRequest "minAppVersions needs both the iOS SDK and bundle versions, or neither")
  pure $ if null versions then Nothing else Just minAppVersions
  where
    clean = mfilter (not . T.null) . fmap T.strip

validateBudgetAmount :: Maybe HighPrecMoney -> Flow ()
validateBudgetAmount mbBudgetAmount =
  whenJust mbBudgetAmount $ \budgetAmount ->
    when (budgetAmount <= 0) $ throwError (InvalidRequest "budgetAmount must be greater than 0")

validateValidityWindow :: Maybe UTCTime -> Maybe UTCTime -> Flow ()
validateValidityWindow mbValidFrom mbValidTill =
  when (fromMaybe False ((>=) <$> mbValidFrom <*> mbValidTill)) $
    throwError (InvalidRequest "validFrom must be before validTill")

getOfferList ::
  ShortId DM.Merchant ->
  Context.City ->
  Flow [Common.OfferResp]
getOfferList merchantShortId opCity = do
  merchant <- QM.findByShortId merchantShortId >>= fromMaybeM (MerchantDoesNotExist merchantShortId.getShortId)
  merchantOpCity <- CQMOC.findByMerchantIdAndCity merchant.id opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchant-Id-" <> merchant.id.getId <> "-city-" <> show opCity)
  activeOffers <- QOffer.findAllActiveByMerchant merchant.id.getId merchantOpCity.id.getId True
  inactiveOffers <- QOffer.findAllActiveByMerchant merchant.id.getId merchantOpCity.id.getId False
  let offers = activeOffers <> inactiveOffers
  spentByOffer <- DPayment.offersBudgetSpent (map (.id) offers)
  pure $ map (\offer -> mkOfferResp offer (Map.findWithDefault 0 offer.id.getId spentByOffer)) offers

mkOfferResp :: DOffer.Offer -> HighPrecMoney -> Common.OfferResp
mkOfferResp offer budgetSpent =
  Common.OfferResp
    { id = offer.id,
      offerCode = offer.offerCode,
      offerType = offer.offerType,
      discountType = offer.discountType,
      discountValue = offer.discountValue,
      maxDiscount = offer.maxDiscount,
      title = offer.title,
      description = offer.description,
      sponsoredBy = offer.sponsoredBy,
      tnc = offer.tnc,
      offerEligibilityJsonLogic = offer.offerEligibilityJsonLogic,
      validFrom = offer.validFrom,
      validTill = offer.validTill,
      currency = offer.currency,
      isActive = offer.isActive,
      minimumAmount = offer.minimumAmount,
      autoApply = offer.autoApply,
      isHidden = offer.isHidden,
      frequencyType = offer.frequencyType,
      maxApplyCount = offer.maxApplyCount,
      showMilestoneCard = offer.showMilestoneCard,
      fixedPriceIncludedCharges = offer.fixedPriceIncludedCharges,
      driverRedemptionMethod = offer.driverRedemptionMethod,
      driverMessages = offer.driverMessages,
      minAppVersions = offer.minAppVersions,
      budgetAmount = offer.budgetAmount,
      budgetSpent,
      createdAt = offer.createdAt,
      updatedAt = offer.updatedAt
    }

postOfferToggle ::
  ShortId DM.Merchant ->
  Context.City ->
  Id DOffer.Offer ->
  Flow APISuccess
postOfferToggle merchantShortId opCity offerId = do
  offer <- findOfferInCity merchantShortId opCity offerId
  now <- getCurrentTime
  QOffer.updateByPrimaryKey offer {DOffer.isActive = not offer.isActive, DOffer.updatedAt = now}
  pure Success

postOfferValidateEligibility ::
  ShortId DM.Merchant ->
  Context.City ->
  Common.ValidateOfferEligibilityReq ->
  Flow Common.ValidateOfferEligibilityResp
postOfferValidateEligibility merchantShortId opCity req = do
  _merchant <- QM.findByShortId merchantShortId >>= fromMaybeM (MerchantDoesNotExist merchantShortId.getShortId)
  _merchantOpCity <- CQMOC.findByMerchantIdAndCity _merchant.id opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchant-Id-" <> _merchant.id.getId <> "-city-" <> show opCity)
  logicResp <- LYUtils.runLogics [req.jsonLogic] req.inputData
  case logicResp.result of
    A.Bool result ->
      pure
        Common.ValidateOfferEligibilityResp
          { eligible = result,
            errors = map toText logicResp.errors
          }
    _ ->
      pure
        Common.ValidateOfferEligibilityResp
          { eligible = False,
            errors = ["Logic did not return a boolean result"] <> map toText logicResp.errors
          }

getOfferEligibilitySchema ::
  ShortId DM.Merchant ->
  Context.City ->
  Flow Common.OfferEligibilitySchemaResp
getOfferEligibilitySchema _ _ = do
  let defaultVal = maybe (A.object []) A.toJSON (listToMaybe $ YTH.genDef (Proxy @OfferEligibilityInput))
  pure Common.OfferEligibilitySchemaResp {defaultValue = defaultVal}
