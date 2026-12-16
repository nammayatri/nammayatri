-- | Dashboard endpoints for partner organizations: list a merchant's partners, and read or
-- write a partner's offer enrollment configuration (the OFFER_ENROLLMENT partner_org_config row).
-- A partner and its configuration belong to the whole merchant, not to one city, so the
-- handlers ignore the city in the path. The dashboard checks the user's access to it.
module Domain.Action.Dashboard.PartnerOrganization
  ( getPartnerOrganizationList,
    getPartnerOrganizationOfferEnrollmentConfig,
    postPartnerOrganizationOfferEnrollmentConfig,
  )
where

import qualified "this" API.Types.RiderPlatform.Management.PartnerOrganization as Common
import qualified Data.Set as Set
import qualified Data.Text as T
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.PartnerOrgConfig as DPOC
import Domain.Types.PartnerOrganization
import Environment
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import qualified Kernel.Types.Beckn.Context as Context
import Kernel.Types.Error (GenericError (InvalidRequest))
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified Lib.Payment.Domain.Types.Offer as DOffer
import qualified Lib.Payment.Storage.Queries.Offer as QOffer
import SharedLogic.Merchant (findMerchantByShortId)
import Storage.Beam.Payment ()
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import qualified Storage.CachedQueries.PartnerOrgConfig as CQPOC
import qualified Storage.Queries.MerchantOperatingCity as QMOC
import qualified Storage.Queries.PartnerOrgConfig as QPOC
import qualified Storage.Queries.PartnerOrganization as QPO

getPartnerOrganizationList :: ShortId DM.Merchant -> Context.City -> Flow Common.PartnerOrganizationListRes
getPartnerOrganizationList merchantShortId _ = do
  merchant <- findMerchantByShortId merchantShortId
  partnerOrgs <- QPO.findAllByMerchantId merchant.id
  items <- forM partnerOrgs $ \partnerOrg -> do
    configs <- QPOC.findAllByPartnerOrgId partnerOrg.orgId
    pure
      Common.PartnerOrganizationItem
        { orgId = partnerOrg.orgId.getId,
          name = partnerOrg.name,
          configTypes = map (show . DPOC.getConfigType . (.config)) configs
        }
  pure Common.PartnerOrganizationListRes {list = items}

getPartnerOrganizationOfferEnrollmentConfig :: ShortId DM.Merchant -> Context.City -> Text -> Flow Common.OfferEnrollmentConfigRes
getPartnerOrganizationOfferEnrollmentConfig merchantShortId _ partnerOrgIdText = do
  merchant <- findMerchantByShortId merchantShortId
  partnerOrg <- findMerchantPartnerOrg merchant partnerOrgIdText
  mbConfig <- QPOC.findByPartnerOrgIdAndConfigType partnerOrg.orgId DPOC.OFFER_ENROLLMENT
  config <- forM mbConfig $ DPOC.getOfferEnrollmentConfig . (.config)
  pure $ mkConfigRes partnerOrg config

-- | Creates or replaces the partner's offer enrollment configuration. The request is the whole
-- configuration: a field left out takes its default, not the value that was stored before.
postPartnerOrganizationOfferEnrollmentConfig :: ShortId DM.Merchant -> Context.City -> Text -> Common.UpsertOfferEnrollmentConfigReq -> Flow Common.OfferEnrollmentConfigRes
postPartnerOrganizationOfferEnrollmentConfig merchantShortId _ partnerOrgIdText req = do
  merchant <- findMerchantByShortId merchantShortId
  partnerOrg <- findMerchantPartnerOrg merchant partnerOrgIdText
  let config =
        DPOC.OfferEnrollmentConfig
          { enabled = req.enabled,
            allCities = req.allCities,
            allowedCities = req.allowedCities,
            allowedOfferCodes = map T.strip req.allowedOfferCodes,
            allowedCountryCodes = req.allowedCountryCodes,
            tagName = req.tagName,
            defaultValidityHours = req.defaultValidityHours,
            maxValidityHours = req.maxValidityHours,
            maxBatchSize = req.maxBatchSize,
            allowAutoApply = req.allowAutoApply,
            allowCreate = req.allowCreate
          }
      configErrors = DPOC.offerEnrollmentConfigErrors config
  unless (null configErrors) $ throwError (InvalidRequest $ T.intercalate " " configErrors)
  cities <- enrollmentCities merchant config
  cityOfferCodes <- offerCodesInCities merchant cities
  let missingCodes = filter (`Set.notMember` cityOfferCodes) config.allowedOfferCodes
  unless (null missingCodes) $
    throwError . InvalidRequest $
      "No offer with these codes exists in the cities that this partner can use: " <> T.intercalate ", " missingCodes <> ". Create the offers first."
  -- The lock stops two saves of the same row from both creating it.
  saved <- Redis.whenWithLockRedisAndReturnValue (upsertLockKey partnerOrg.orgId) 10 $ QPOC.upsert partnerOrg.orgId (DPOC.OfferEnrollment config)
  case saved of
    Left () -> throwError (InvalidRequest "Another save of this configuration is in progress. Try again.")
    Right () -> pure ()
  -- The row is saved. If Redis fails here, the old value stays cached until it expires,
  -- so log the error instead of failing a save that worked.
  withTryCatch "offerEnrollmentConfig:clearCache" (CQPOC.clearCache partnerOrg.orgId DPOC.OFFER_ENROLLMENT) >>= \case
    Left err -> logError $ "Offer enrollment config saved, but the cache clear failed for partner " <> partnerOrg.orgId.getId <> ": " <> show err
    Right () -> pure ()
  logInfo $ "Offer enrollment config saved for partner " <> partnerOrg.orgId.getId <> ": enabled " <> show config.enabled <> ", offer codes " <> T.intercalate "," config.allowedOfferCodes
  pure $ mkConfigRes partnerOrg (Just config)

upsertLockKey :: Id PartnerOrganization -> Text
upsertLockKey partnerOrgId = "PartnerOrgConfig:Upsert:" <> partnerOrgId.getId <> ":" <> show DPOC.OFFER_ENROLLMENT

-- | A dashboard user only reaches the partners of the merchant in the path.
findMerchantPartnerOrg :: DM.Merchant -> Text -> Flow PartnerOrganization
findMerchantPartnerOrg merchant partnerOrgIdText = do
  let partnerOrgId = Id partnerOrgIdText
  mbPartnerOrg <- QPO.findByOrgId partnerOrgId
  case mbPartnerOrg of
    Just partnerOrg | partnerOrg.merchantId == merchant.id -> pure partnerOrg
    _ -> throwError . InvalidRequest $ "Partner organization " <> partnerOrgIdText <> " does not exist for this merchant."

-- | The merchant's cities where the partner can enroll riders.
enrollmentCities :: DM.Merchant -> DPOC.OfferEnrollmentConfig -> Flow [DMOC.MerchantOperatingCity]
enrollmentCities merchant config
  | DPOC.enrollmentAllCities config = QMOC.findAllByMerchantId merchant.id
  | otherwise =
    forM (fromMaybe [] config.allowedCities) $ \city ->
      CQMOC.findByMerchantIdAndCity merchant.id city
        >>= fromMaybeM (InvalidRequest $ "The merchant does not operate in " <> show city <> ".")

-- | The codes of all offers, active or not, in these cities: two queries per city, whatever
-- the number of offer codes. An offer that is not active yet still counts, so ops can set up
-- the partner before the offer starts.
offerCodesInCities :: DM.Merchant -> [DMOC.MerchantOperatingCity] -> Flow (Set.Set Text)
offerCodesInCities merchant cities = do
  offers <- forM cities $ \city ->
    concat <$> forM [True, False] (QOffer.findAllActiveByMerchant merchant.id.getId city.id.getId)
  pure . Set.fromList $ map offerCodeOf (concat offers)
  where
    offerCodeOf :: DOffer.Offer -> Text
    offerCodeOf offer = offer.offerCode

mkConfigRes :: PartnerOrganization -> Maybe DPOC.OfferEnrollmentConfig -> Common.OfferEnrollmentConfigRes
mkConfigRes partnerOrg mbConfig =
  Common.OfferEnrollmentConfigRes
    { partnerOrgId = partnerOrg.orgId.getId,
      config = mkConfigItem <$> mbConfig,
      storedConfig = mkStoredConfig <$> mbConfig
    }

-- | Shows the values as stored, so a GET, edit and POST keeps a field unset when it was unset.
mkStoredConfig :: DPOC.OfferEnrollmentConfig -> Common.OfferEnrollmentStoredConfig
mkStoredConfig config =
  Common.OfferEnrollmentStoredConfig
    { enabled = config.enabled,
      allCities = config.allCities,
      allowedCities = config.allowedCities,
      allowedOfferCodes = config.allowedOfferCodes,
      allowedCountryCodes = config.allowedCountryCodes,
      tagName = config.tagName,
      defaultValidityHours = config.defaultValidityHours,
      maxValidityHours = config.maxValidityHours,
      maxBatchSize = config.maxBatchSize,
      allowAutoApply = config.allowAutoApply,
      allowCreate = config.allowCreate
    }

-- | Shows the values that the enroll API uses, with the defaults filled in.
mkConfigItem :: DPOC.OfferEnrollmentConfig -> Common.OfferEnrollmentConfigItem
mkConfigItem config =
  Common.OfferEnrollmentConfigItem
    { enabled = config.enabled,
      allCities = DPOC.enrollmentAllCities config,
      allowedCities = fromMaybe [] config.allowedCities,
      allowedOfferCodes = config.allowedOfferCodes,
      allowedCountryCodes = DPOC.enrollmentAllowedCountryCodes config,
      tagName = DPOC.enrollmentTagName config,
      defaultValidityHours = DPOC.enrollmentDefaultValidityHours config,
      maxValidityHours = DPOC.enrollmentMaxValidityHours config,
      maxBatchSize = DPOC.enrollmentMaxBatchSize config,
      allowAutoApply = DPOC.enrollmentAllowAutoApply config,
      allowCreate = DPOC.enrollmentAllowCreate config
    }
