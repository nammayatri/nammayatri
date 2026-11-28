-- | A district's settings for one permit type: its permit_config row, how each document
-- is handled, and its rules.
module Lib.Permit.Config
  ( PermitSettings (..),
    findSettings,
    openSettings,
    settingsFor,
    clearSettingsCache,
    DocumentFact (..),
    requiredDocuments,
    checkDocuments,
    escalationEnabled,
    latestValidUntil,
  )
where

import Data.List (nub, sortOn)
import Data.Time (Day, addGregorianYearsClip)
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.Permit.Domain.Types.Common (MerchantOperatingCity)
import Lib.Permit.Domain.Types.PermitApplicationDocument (PermitDocumentType)
import Lib.Permit.Domain.Types.PermitConfig (PermitConfig)
import qualified Lib.Permit.Domain.Types.PermitConfig as Fields
import Lib.Permit.Domain.Types.PermitDocumentConfig (PermitDocumentConfig)
import qualified Lib.Permit.Domain.Types.PermitDocumentConfig as Fields
import Lib.Permit.Domain.Types.PermitRule (PermitRule)
import qualified Lib.Permit.Domain.Types.PermitRule as Fields
import Lib.Permit.Storage.Beam.BeamFlow (BeamFlow)
import qualified Lib.Permit.Storage.Queries.PermitConfig as QConfig
import qualified Lib.Permit.Storage.Queries.PermitDocumentConfig as QDocumentConfig
import qualified Lib.Permit.Storage.Queries.PermitRule as QRule
import Lib.Permit.Types

data PermitSettings = PermitSettings
  { config :: PermitConfig,
    documents :: [PermitDocumentConfig],
    rules :: [PermitRule]
  }
  deriving (Generic, ToJSON, FromJSON)

settingsKey :: Id MerchantOperatingCity -> PermitType -> Text
settingsKey cityId permitType = "permit:settings:" <> cityId.getId <> ":" <> show permitType

settingsCacheSeconds :: Int
settingsCacheSeconds = 3600

-- | The city's settings for the permit type, or Nothing where it has none. Cached for an
-- hour; 'clearSettingsCache' makes a change take effect at once.
findSettings :: BeamFlow m r => Id MerchantOperatingCity -> PermitType -> m (Maybe PermitSettings)
findSettings cityId permitType =
  Redis.safeGet (settingsKey cityId permitType) >>= \case
    Just cached -> pure (Just cached)
    Nothing -> do
      mbConfig <- QConfig.findByMerchantOpCityIdAndPermitType cityId permitType
      settings <- forM mbConfig $ \config -> do
        documents <- QDocumentConfig.findAllByMerchantOpCityIdAndPermitType cityId permitType
        rules <- QRule.findAllByMerchantOpCityIdAndPermitType cityId permitType
        pure PermitSettings {config, documents, rules}
      whenJust settings $ \found -> Redis.setExp (settingsKey cityId permitType) found settingsCacheSeconds
      pure settings

clearSettingsCache :: BeamFlow m r => Id MerchantOperatingCity -> PermitType -> m ()
clearSettingsCache cityId permitType = Redis.del (settingsKey cityId permitType)

-- | For citizens: only where the city takes applications of this type.
openSettings :: BeamFlow m r => Id MerchantOperatingCity -> PermitType -> m PermitSettings
openSettings cityId permitType =
  findSettings cityId permitType >>= \case
    Just settings | settings.config.enabled -> pure settings
    _ -> throwError $ InvalidRequest "Permits are not available in this city."

-- | Also where new applications are switched off, so applications and passes already
-- issued can still be seen, decided and checked.
settingsFor :: BeamFlow m r => Id MerchantOperatingCity -> PermitType -> m PermitSettings
settingsFor cityId permitType =
  findSettings cityId permitType >>= fromMaybeM (InvalidRequest "Permits are not set up in this city.")

data DocumentFact = DocumentFact
  { documentType :: PermitDocumentType,
    validUntil :: Maybe Day,
    lifetime :: Bool
  }

latestValidUntil :: Day -> Day
latestValidUntil = addGregorianYearsClip 30

-- | The mandatory documents and those the rules asked for, in display order.
requiredDocuments :: PermitSettings -> [PermitDocumentType] -> [PermitDocumentType]
requiredDocuments settings askedFor =
  nub $
    map (.documentType) (sortOn (.displayOrder) (filter (\d -> d.isMandatory || d.documentType `elem` askedFor) settings.documents))
      <> filter (`notElem` map (.documentType) settings.documents) askedFor

-- | Each required photo is uploaded and, where its settings ask for a date, valid on 'validOn'.
checkDocuments :: PermitSettings -> [PermitDocumentType] -> Day -> [DocumentFact] -> [RuleFinding]
checkDocuments settings required validOn facts = concatMap check required
  where
    check wanted = case find (\fact -> fact.documentType == wanted) facts of
      Nothing -> [codeFinding "DOCUMENT_MISSING" "§3.2" (show wanted <> ": photo is missing.")]
      Just fact
        | not (checksExpiry wanted) -> []
        | fact.lifetime && lifetimeAllowed wanted -> []
        | maybe False (> latestValidUntil validOn) fact.validUntil ->
          [codeFinding "DOCUMENT_EXPIRED" "§3.2" (show wanted <> ": check the year, the date is too far ahead.")]
        | maybe False (>= validOn) fact.validUntil -> []
        | otherwise -> [codeFinding "DOCUMENT_EXPIRED" "§3.2" (show wanted <> ": not valid on the travel date.")]
    setting wanted = find (\d -> d.documentType == wanted) settings.documents
    checksExpiry = maybe True (.checkExpiry) . setting
    lifetimeAllowed = maybe False (.lifetimeAllowed) . setting

-- | Whether the district still sends some applications to a higher authority.
escalationEnabled :: PermitSettings -> Bool
escalationEnabled settings = any (\rule -> rule.enabled && rule.outcome == ESCALATE) settings.rules
