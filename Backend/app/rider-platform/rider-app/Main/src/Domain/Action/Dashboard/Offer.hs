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
import Control.Applicative ((<|>))
import qualified Data.Aeson as A
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.PayoutConfig as Fields
import Environment
import Kernel.Prelude
import Kernel.Types.APISuccess
import qualified Kernel.Types.Beckn.Context as Context
import Kernel.Types.Common
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getConfigList)
import qualified Lib.Payment.Domain.Types.Offer as DOffer
import qualified Lib.Payment.Storage.Queries.Offer as QOffer
import qualified Lib.Yudhishthira.Tools.Utils as LYUtils
import qualified Lib.Yudhishthira.Types as Fields
import qualified Lib.Yudhishthira.TypesTH as YTH
import SharedLogic.Offer (OfferEligibilityInput)
import Storage.Beam.Payment ()
import qualified Storage.CachedQueries.Merchant as QM
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import Storage.ConfigPilot.Config.PayoutConfig (PayoutConfigDimensions (..))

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
  validateValidityWindow req.validFrom req.validTill
  validateCashbackRedeemWindow merchantOpCity.id req.offerType req.cashbackRedeemWindowInHours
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
            cashbackRedeemWindowInHours = req.cashbackRedeemWindowInHours,
            showMilestoneCard = req.showMilestoneCard,
            merchantId = merchant.id.getId,
            merchantOperatingCityId = merchantOpCity.id.getId,
            createdAt = now,
            updatedAt = now
          }
  QOffer.create offer
  pure Success

postOfferUpdate ::
  ShortId DM.Merchant ->
  Context.City ->
  Id DOffer.Offer ->
  Common.UpdateOfferReq ->
  Flow APISuccess
postOfferUpdate merchantShortId opCity offerId req = do
  _merchant <- QM.findByShortId merchantShortId >>= fromMaybeM (MerchantDoesNotExist merchantShortId.getShortId)
  merchantOpCity <- CQMOC.findByMerchantIdAndCity _merchant.id opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchant-Id-" <> _merchant.id.getId <> "-city-" <> show opCity)
  offer <- QOffer.findById offerId >>= fromMaybeM (InvalidRequest $ "Offer not found: " <> offerId.getId)
  validateMinimumAmount req.minimumAmount
  validateMaxApplyCount req.maxApplyCount
  validateCashbackRedeemWindow merchantOpCity.id offer.offerType req.cashbackRedeemWindowInHours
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
            DOffer.cashbackRedeemWindowInHours = req.cashbackRedeemWindowInHours <|> offer.cashbackRedeemWindowInHours,
            DOffer.showMilestoneCard = req.showMilestoneCard <|> offer.showMilestoneCard,
            DOffer.updatedAt = now
          }
  validateValidityWindow updatedOffer.validFrom updatedOffer.validTill
  QOffer.updateByPrimaryKey updatedOffer
  pure Success

validateMinimumAmount :: Maybe HighPrecMoney -> Flow ()
validateMinimumAmount mbMinimumAmount =
  whenJust mbMinimumAmount $ \minimumAmount ->
    when (minimumAmount < 0) $ throwError (InvalidRequest "minimumAmount cannot be negative")

validateMaxApplyCount :: Maybe Int -> Flow ()
validateMaxApplyCount mbMaxApplyCount =
  whenJust mbMaxApplyCount $ \maxApplyCount ->
    when (maxApplyCount < 1) $ throwError (InvalidRequest "maxApplyCount must be at least 1")

-- | A redeem window is for cashback offers only, and must outlast the delay before the city's
--   cashback payout job runs, else a rider who already has a VPA loses the cashback unpaid.
--   The delay is per vehicle category, so the longest one in the city is used.
validateCashbackRedeemWindow :: Id DMOC.MerchantOperatingCity -> DOffer.OfferType -> Maybe Int -> Flow ()
validateCashbackRedeemWindow merchantOpCityId offerType mbWindowInHours =
  whenJust mbWindowInHours $ \windowInHours -> do
    when (offerType /= DOffer.CASHBACK) $ throwError (InvalidRequest "cashbackRedeemWindowInHours is only for CASHBACK offers")
    when (windowInHours < 1) $ throwError (InvalidRequest "cashbackRedeemWindowInHours must be at least 1")
    payoutConfigs <- getConfigList (PayoutConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId, vehicleCategory = Nothing, isPayoutEnabled = Nothing, payoutEntity = Nothing})
    whenJust (foldr (max . Just . (.scheduleCashbackPayoutAfter)) Nothing payoutConfigs) $ \longestDelay ->
      when (windowInHours * 3600 <= longestDelay) $
        throwError (InvalidRequest $ "cashbackRedeemWindowInHours must be longer than the longest cashback payout delay in the city, " <> show longestDelay <> " seconds")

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
  pure $ map mkOfferResp (activeOffers <> inactiveOffers)

mkOfferResp :: DOffer.Offer -> Common.OfferResp
mkOfferResp offer =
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
      cashbackRedeemWindowInHours = offer.cashbackRedeemWindowInHours,
      showMilestoneCard = offer.showMilestoneCard,
      createdAt = offer.createdAt,
      updatedAt = offer.updatedAt
    }

postOfferToggle ::
  ShortId DM.Merchant ->
  Context.City ->
  Id DOffer.Offer ->
  Flow APISuccess
postOfferToggle merchantShortId opCity offerId = do
  _merchant <- QM.findByShortId merchantShortId >>= fromMaybeM (MerchantDoesNotExist merchantShortId.getShortId)
  _merchantOpCity <- CQMOC.findByMerchantIdAndCity _merchant.id opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchant-Id-" <> _merchant.id.getId <> "-city-" <> show opCity)
  offer <- QOffer.findById offerId >>= fromMaybeM (InvalidRequest $ "Offer not found: " <> offerId.getId)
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
