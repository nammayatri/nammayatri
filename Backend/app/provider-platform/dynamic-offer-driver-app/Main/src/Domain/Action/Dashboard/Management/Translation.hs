{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | The dashboard's view of the translation keys: every domain, its keys, and the text each key
-- has per language in the selected city. Each domain reads and writes its own table.
module Domain.Action.Dashboard.Management.Translation
  ( getTranslationDomains,
    getTranslationKeys,
    postTranslationUpsert,
    getTranslationSearch,
    getTranslationAllKeys,
  )
where

import qualified API.Types.ProviderPlatform.Management.Translation as Common
import qualified API.Types.ProviderPlatform.Management.Translation as TranslationKeysResp (TranslationKeysResp (..))
import qualified Dashboard.Common
import Data.Char (isAlphaNum)
import qualified Data.List as List
import qualified Data.Map.Strict as Map
import Data.Maybe (listToMaybe)
import qualified Data.Set as Set
import qualified Data.Text as T
import Domain.Action.UI.DriverWallet (allWalletReferences)
import qualified Domain.Types.DocumentVerificationConfig as Fields
import qualified Domain.Types.FleetOwnerDocumentVerificationConfig as Fields
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantMessage as DMM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.MerchantPushNotification as DMPN
import qualified Domain.Types.Plan as DPlan
import Domain.Types.TranslationKey
import Domain.Types.TranslationKeys
import qualified Domain.Types.Translations as DT
import Domain.Types.Trip (generateTripCategoryShowInstances)
import Environment (Flow)
import qualified Environment as Fields
import EulerHS.Prelude hiding (id, readMaybe)
import qualified Kernel.External.Notification as Notification
import qualified Kernel.External.Notification.FCM.Types as FCM
import Kernel.External.Types (Language (..))
import qualified Kernel.Types.Beckn.Context as Context
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Getter (invalidateConfigInMem)
import qualified Lib.Yudhishthira.Types as LYT
import qualified SharedLogic.DriverOnboarding as SDO
import qualified Storage.CachedQueries.DocumentOnboardingFlowConfig as CQDOFC
import qualified Storage.CachedQueries.DocumentVerificationConfig as CQDVC
import qualified Storage.CachedQueries.DocumentVerificationStagesConfig as CQDVSC
import qualified Storage.CachedQueries.FleetOwnerDocumentVerificationConfig as CQFODVC
import qualified Storage.CachedQueries.Merchant.MerchantMessage as CQMM
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import qualified Storage.CachedQueries.Merchant.MerchantPushNotification as CQMPN
import qualified Storage.Queries.MerchantMessage as QMM
import qualified Storage.Queries.MerchantPushNotification as QMPN
import qualified Storage.Queries.PlanExtra as QPlanExtra
import qualified Storage.Queries.Translations as QT
import qualified Storage.Queries.TranslationsExtra as QTE
import Text.Read (readMaybe)

-- | One stored text, attributed to the key it belongs to.
data Row = Row
  { rowKey :: Text,
    -- | The (dimension, value) pairs the text is narrowed to, sorted; empty for the text the
    -- sender falls back to.
    rowVariant :: [(Text, Text)],
    rowLanguage :: Language,
    rowField :: Text,
    rowText :: Text,
    rowSource :: Common.TranslationTextSource
  }

-- | A key and the legacy name its rows may still be stored under.
data KeyRef = KeyRef {refKey :: Text, refLegacy :: Maybe Text}

-- | The table a domain's texts are stored in.
data Table = TranslationsTable | PushTable | SmsTable
  deriving (Eq)

-- | A save reads the push and SMS rows from the table it writes them to, not from the cache.
data ReadFor = ForShow | ForSave
  deriving (Eq)

-- | The rows one request reads, for every domain it covers.
data Stored = Stored
  { storedTranslations :: [DT.Translations],
    storedPushes :: [DMPN.MerchantPushNotification],
    storedMessages :: [DMM.MerchantMessage]
  }

data Domain = Domain
  { domainName :: Text,
    domainFields :: [Text],
    -- | The columns that can narrow one key's text to a variant, with every value the column takes.
    domainDimensions :: [Common.TranslationDimension],
    -- | Per city: a domain whose keys are named by config text reads them from the city's configs.
    domainKeys :: Id DMOC.MerchantOperatingCity -> Flow [KeyRef],
    domainTable :: Table,
    -- | The texts of these keys among the stored rows.
    domainRows :: [KeyRef] -> Stored -> [Row],
    -- | Saves the cells of one key, variant and language against the stored rows: one row where
    -- the domain stores them together.
    writeEntry :: Stored -> DMOC.MerchantOperatingCity -> [Common.TranslationUpsertEntry] -> Flow (),
    -- | Clears the caches readers find the saved cells' rows through, once per request.
    clearCaches :: DMOC.MerchantOperatingCity -> [Common.TranslationUpsertEntry] -> Flow ()
  }

messageField, titleField, bodyField :: Text
messageField = "message"
titleField = "title"
bodyField = "body"

-- The order the dashboard lists them in.
domains :: [Domain]
domains =
  map translationsDomain ["Document", "FleetOwnerDocument"]
    <> [onboardingStageDomain, onboardingFlowDomain]
    <> map translationsDomain ["Verification", "ServiceTier", "OnboardingAs", "FleetType", "DocumentDecision", "RcRule", "DocumentReason", "AcUsage", "PreferenceLock", "DummyRide", "Coins", "Earnings", "PushValue", "OfferRedemption", "IncentiveJourney"]
    <> [walletDomain, documentFieldDomain, planSlabDomain, pushDomain, smsDomain]

-- | Finds a domain by name: one of 'domains', or one of the two untyped groups.
findDomain :: Text -> Flow Domain
findDomain name = find ((== name) . (.domainName)) (domains <> [untypedTextDomain, untypedPushDomain]) & fromMaybeM (InvalidRequest $ "Unknown translation domain: " <> name)

keyRef :: IsTranslationKey k => k -> KeyRef
keyRef k = KeyRef {refKey = keyName k, refLegacy = legacyKeyName k}

keyDomain :: Text -> Text
keyDomain = T.takeWhile (/= '.')

-- | Picks the stored row that wins for one (key, variant, language, field): the city's own, then
-- the shared one, then one still under the legacy name.
bestRows :: [Row] -> Map.Map (Text, [(Text, Text)], Language, Text) Row
bestRows = Map.fromListWith better . map (\r -> ((r.rowKey, r.rowVariant, r.rowLanguage, r.rowField), r))
  where
    better a b = if rank a <= rank b then a else b
    rank r = case r.rowSource of
      Common.City -> 0 :: Int
      Common.Shared -> 1
      Common.Legacy -> 2

-- | An upsert entry's variant in the sorted form rows carry.
entryVariant :: Common.TranslationUpsertEntry -> [(Text, Text)]
entryVariant entry = List.sort (fromMaybe [] entry.variant)

-- | A variant's value for one dimension, parsed back into the column's type.
-- 'postTranslationUpsert' has already checked it against the dimension's values.
variantValue :: Read a => Text -> [(Text, Text)] -> Flow (Maybe a)
variantValue name variant = forM (List.lookup name variant) $ \v -> readMaybe (T.unpack v) & fromMaybeM (InvalidRequest $ "Bad " <> name <> " value: " <> v)

-- | The placeholders of a template, sorted. Three forms, one per kind of sender:
--
-- * @{#name#}@: messages and pushes
-- * @{{name}}@: the WhatsApp bot, configured fare labels
-- * @{name}@: the rider's fare-update sentences
placeholders :: Text -> [Text]
placeholders = List.nub . List.sort . go
  where
    go t
      | T.null rest = []
      | otherwise = case mapMaybe (placeholderAt rest) forms of
        (p : _) -> p : go (T.drop (T.length p) rest)
        [] -> go (T.drop 1 rest)
      where
        rest = snd (T.breakOn "{" t)
    forms = [("{#", "#}", \c -> c `notElem` ['#', '{', '}']), ("{{", "}}", isNameChar), ("{", "}", isNameChar)]
    isNameChar c = isAlphaNum c || c == '_'
    placeholderAt t (open, close, inName) = do
      name <- T.takeWhile inName <$> T.stripPrefix open t
      let p = open <> name <> close
      guard (not (T.null name) && p `T.isPrefixOf` t)
      pure p

-- | Reads the rows of the tables these domains store their texts in:
--
-- * translations: the city's and the shared rows, under every key's own and legacy name;
-- * pushes and SMS: the city's rows (for a save of a few pushes, only their rows).
readStored :: ReadFor -> Id DMOC.MerchantOperatingCity -> [(Domain, [KeyRef])] -> Flow Stored
readStored readFor cityId keyed = do
  storedTranslations <- QTE.findAllByMessageKeys cityId (namesIn TranslationsTable)
  storedPushes <- ifUsed PushTable $ if readFor == ForSave then readPushesForSave else CQMPN.findAllByMerchantOpCityId cityId Nothing
  storedMessages <- ifUsed SmsTable $ if readFor == ForSave then QMM.findAllByMerchantOpCityId cityId else CQMM.findAllByMerchantOpCityId cityId Nothing
  pure Stored {storedTranslations, storedPushes, storedMessages}
  where
    namesIn table = Set.toList (Set.fromList [name | (domain, refs) <- keyed, domain.domainTable == table, ref <- refs, name <- ref.refKey : maybeToList ref.refLegacy])
    -- A save from the page holds a few pushes, so they are read by name: a city has thousands of
    -- push rows, and decoding them all is the slower read. A file import of many reads the city once.
    readPushesForSave
      | length (namesIn PushTable) <= maxPushNamesReadByName = concat <$> mapM (QMPN.findAllByMerchantOpCityIdAndMessageKey cityId) (namesIn PushTable)
      | otherwise = QMPN.findAllByMerchantOpCityId cityId
    maxPushNamesReadByName = 10 :: Int
    ifUsed :: Table -> Flow [a] -> Flow [a]
    ifUsed table reading = if any ((== table) . (.domainTable) . fst) keyed then reading else pure []

getTranslationDomains :: ShortId DM.Merchant -> Context.City -> Flow Common.TranslationDomainsResp
getTranslationDomains merchantShortId opCity = do
  merchantOpCity <- findCity merchantShortId opCity
  (listed, untyped) <- cityKeys merchantOpCity.id
  let translated = listed <> [(untypedTextDomain, untyped)]
  stored <- readStored ForShow merchantOpCity.id translated
  let keyed = translated <> [(untypedPushDomain, untypedPushKeys stored.storedPushes)]
      summary (domain, keyRefs) =
        -- What counts as a text: one field of one key and variant that has a row in some language.
        -- A variant present in one language only is a gap in the others, because the sender reads only
        -- the matching variant. A key with no row in any language is not a text yet.
        let rows = bestRows (domain.domainRows keyRefs stored)
            texts = Set.fromList [(key, variant) | (key, variant, _, _) <- Map.keys rows]
            counts = Map.fromListWith (+) [(row.rowLanguage, 1) | row <- Map.elems rows]
         in Common.TranslationDomainSummary
              { domain = domain.domainName,
                fields = domain.domainFields,
                dimensions = domain.domainDimensions,
                keyCount = length keyRefs,
                textCount = Set.size texts * length domain.domainFields,
                filledTexts = [Common.TranslationLanguageCount {language, count} | (language, count) <- Map.toList counts]
              }
  pure Common.TranslationDomainsResp {domains = map summary keyed}

getTranslationKeys :: ShortId DM.Merchant -> Context.City -> Text -> Flow Common.TranslationKeysResp
getTranslationKeys merchantShortId opCity domainName = do
  merchantOpCity <- findCity merchantShortId opCity
  domain <- findDomain domainName
  keyRefs <- domain.domainKeys merchantOpCity.id
  keysResp domain keyRefs . bestRows . domain.domainRows keyRefs <$> readStored ForShow merchantOpCity.id [(domain, keyRefs)]

-- | A domain's keys in list order, each with the texts its rows hold.
keysResp :: Domain -> [KeyRef] -> Map.Map (Text, [(Text, Text)], Language, Text) Row -> Common.TranslationKeysResp
keysResp domain keyRefs rows =
  Common.TranslationKeysResp
    { domain = domain.domainName,
      fields = domain.domainFields,
      dimensions = domain.domainDimensions,
      entries = map entry keyRefs
    }
  where
    textsByKey = Map.fromListWith (flip (<>)) [(r.rowKey, [Common.TranslationText {language = r.rowLanguage, field = r.rowField, variant = r.rowVariant, text = r.rowText, source = r.rowSource}]) | r <- Map.elems rows]
    entry ref = Common.TranslationKeyEntry {key = ref.refKey, legacyKey = ref.refLegacy, texts = Map.findWithDefault [] ref.refKey textsByKey}

-- | Searches the city's keys for a value, ignoring case.
--
-- * By key: matches the key's name or its legacy name. Only the translation rows of matching
--   keys are read.
-- * By text: matches any text of the key, or only its texts in the given language.
--
-- Order: every listed domain, then the untyped keys. A matching key returns all its texts.
getTranslationSearch :: ShortId DM.Merchant -> Context.City -> Maybe Language -> Maybe Int -> Maybe Int -> Text -> Common.TranslationSearchType -> Flow Common.TranslationSearchResp
getTranslationSearch merchantShortId opCity mbLanguage mbLimit mbOffset searchValue searchType = do
  let needle = T.toLower (T.strip searchValue)
  when (T.length needle < 2) $ throwError $ InvalidRequest "Search text needs at least 2 characters"
  merchantOpCity <- findCity merchantShortId opCity
  let contains t = needle `T.isInfixOf` T.toLower t
      byText = searchType == Common.TEXT
      nameHit names = not byText && any contains names
      textHit language text = byText && maybe True (== language) mbLanguage && contains text
      refHit ref = nameHit (ref.refKey : maybeToList ref.refLegacy)
  responses <- domainResponses merchantOpCity (if byText then identity else filter refHit)
  let hit entry = nameHit (entry.key : maybeToList entry.legacyKey) || any (\t -> textHit t.language t.text) entry.texts
      matched = [(resp, entry) | resp <- responses, entry <- resp.entries, hit entry]
      page = take (min maxLimit (fromMaybe defaultLimit mbLimit)) (drop (fromMaybe 0 mbOffset) matched)
      sameDomain a b = (fst a).domain == (fst b).domain
  pure
    Common.TranslationSearchResp
      { results = [resp {TranslationKeysResp.entries = map snd grp} | grp@((resp, _) : _) <- List.groupBy sameDomain page],
        summary = Dashboard.Common.Summary {totalCount = length matched, count = length page}
      }
  where
    maxLimit = 200
    defaultLimit = 50

-- | Every domain of the city with its keys and their texts: the answer of 'getTranslationKeys'
-- for each domain, with one read for all of them.
getTranslationAllKeys :: ShortId DM.Merchant -> Context.City -> Flow Common.TranslationAllKeysResp
getTranslationAllKeys merchantShortId opCity = do
  merchantOpCity <- findCity merchantShortId opCity
  Common.TranslationAllKeysResp <$> domainResponses merchantOpCity identity

-- | The keys response of every domain of the city: the listed domains in order, then the untyped
-- keys. 'keep' narrows the keys whose rows are read.
domainResponses :: DMOC.MerchantOperatingCity -> ([KeyRef] -> [KeyRef]) -> Flow [Common.TranslationKeysResp]
domainResponses merchantOpCity keep = do
  (listed, untyped) <- cityKeys merchantOpCity.id
  let covered = [(domain, keep refs) | (domain, refs) <- listed <> [(untypedTextDomain, untyped)]]
  stored <- readStored ForShow merchantOpCity.id covered
  pure [keysResp domain refs (bestRows (domain.domainRows refs stored)) | (domain, refs) <- covered <> [(untypedPushDomain, untypedPushKeys stored.storedPushes)]]

postTranslationUpsert :: ShortId DM.Merchant -> Context.City -> Text -> Common.TranslationUpsertReq -> Flow Common.TranslationUpsertRes
postTranslationUpsert merchantShortId opCity domainName req = do
  merchantOpCity <- findCity merchantShortId opCity
  domain <- findDomain domainName
  keyRefs <- domain.domainKeys merchantOpCity.id
  -- Only the rows of the keys in the request are read: no check or write looks at another key's.
  let savedKeys = Set.fromList (map (.key) req.entries)
      savedRefs = filter ((`Set.member` savedKeys) . (.refKey)) keyRefs
  storedRows <- readStored ForSave merchantOpCity.id [(domain, savedRefs)]
  let stored = bestRows (domain.domainRows savedRefs storedRows)
      check entry = do
        unless (any ((== entry.key) . (.refKey)) keyRefs) $
          throwError $ InvalidRequest $ "Key " <> entry.key <> " is not in domain " <> domainName
        unless (entry.field `elem` domain.domainFields) $
          throwError $ InvalidRequest $ "Field " <> entry.field <> " is not in domain " <> domainName
        let variant = entryVariant entry
        when (List.nub (map fst variant) /= map fst variant) $
          throwError $ InvalidRequest $ "A dimension appears twice in the variant of " <> entry.key
        forM_ variant $ \(name, value) -> do
          dim <- find ((== name) . (.name)) domain.domainDimensions & fromMaybeM (InvalidRequest $ "Dimension " <> name <> " is not in domain " <> domainName)
          unless (value `elem` dim.values) $
            throwError $ InvalidRequest $ "Value " <> value <> " is not allowed for " <> name
        when (T.null (T.strip entry.text)) $
          throwError $ InvalidRequest $ "Empty text for " <> entry.key <> " " <> show entry.language
      -- Every language of a text carries the same placeholders, or the sender's substitution
      -- leaves a hole in some language. A text is one key, field and variant; a variant no other
      -- language has a row of yet is held to the key's general text. Per language the row the
      -- sender reads counts (the city's, then the shared one, then the legacy name's) as it stands
      -- after this request, so one import can change the placeholders of every language together.
      checkPlaceholders afterSave entry = do
        let otherLanguages ofVariant = [r | ((k, v, l, f), r) <- Map.toList afterSave, k == entry.key, v == ofVariant, f == entry.field, l /= entry.language]
            compared = case otherLanguages (entryVariant entry) of
              [] -> otherLanguages []
              rows -> rows
            describeSet lang txt = show lang <> ": " <> (if null (placeholders txt) then "none" else T.intercalate ", " (placeholders txt))
        unless (all ((== placeholders entry.text) . placeholders . (.rowText)) compared) $
          throwError $ InvalidRequest $ "Placeholders of " <> entry.key <> " must be the same in every language; after this save: " <> T.intercalate "; " (describeSet entry.language entry.text : [describeSet r.rowLanguage r.rowText | r <- compared])
      -- The entries of one key, variant and language stand or fall together: a push's title and
      -- body are checked together and written as one row.
      groupOf entry = (entry.key, entryVariant entry, entry.language)
      byGroup = List.groupBy (\a b -> groupOf a == groupOf b)
      failure reason entry = Common.TranslationUpsertFailure {key = entry.key, language = entry.language, field = entry.field, variant = entry.variant, reason}
      attempt trial (okCells, failed) cells =
        withTryCatch "postTranslationUpsert" (trial cells) >>= \case
          Right () -> pure (okCells <> cells, failed)
          Left exc -> pure (okCells, failed <> map (failure (failureReason exc)) cells)
  -- Every cell is tried, so a bad cell holds back its own key only, and the response names each
  -- cell that was not saved. The placeholders are compared once the other checks have passed, with
  -- the cells that passed them standing in for the stored rows.
  (checkedCells, failedChecks) <- foldM (attempt (mapM_ check)) ([], []) (byGroup (List.sortOn groupOf req.entries))
  let afterSave = Map.union (Map.fromList [((e.key, entryVariant e, e.language, e.field), Row e.key (entryVariant e) e.language e.field e.text Common.City) | e <- checkedCells]) stored
  (saved, failedWrites) <- foldM (attempt (\cells -> mapM_ (checkPlaceholders afterSave) cells >> domain.writeEntry storedRows merchantOpCity cells)) ([], []) (byGroup checkedCells)
  unless (null saved) $ domain.clearCaches merchantOpCity saved
  pure Common.TranslationUpsertRes {saved = length saved, failed = failedChecks <> failedWrites}
  where
    failureReason exc
      | Just (BaseException err) <- fromException exc = fromMaybe (show err) (toMessage err)
      | otherwise = show exc

findCity :: ShortId DM.Merchant -> Context.City -> Flow DMOC.MerchantOperatingCity
findCity merchantShortId opCity =
  CQMOC.findByMerchantShortIdAndCity merchantShortId opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> merchantShortId.getShortId <> " ,city: " <> show opCity)

-- ---------------------------------------------------------------------------
-- translations table: the city's row, then the shared row, then the legacy name
-- ---------------------------------------------------------------------------

translationsDomain :: Text -> Domain
translationsDomain name =
  Domain
    { domainName = name,
      domainFields = [messageField],
      domainDimensions = [],
      domainKeys = const (pure refs),
      domainTable = TranslationsTable,
      domainRows = translationTexts,
      writeEntry = writeTranslation,
      clearCaches = \_ _ -> invalidateConfigInMem LYT.TranslationDriver
    }
  where
    refs = [keyRef k | k <- allKeys @TranslationKey, keyDomain (keyName k) == name]

-- | Wallet item names: the keys come from the ledger reference list, not from an enum.
walletDomain :: Domain
walletDomain = (translationsDomain "Wallet") {domainKeys = const (pure (map (keyRef . Wallet_Item) allWalletReferences))}

-- | Document form fields: the keys are read off the city's document configs.
documentFieldDomain :: Domain
documentFieldDomain = (translationsDomain "DocumentField") {domainKeys = fieldKeys}
  where
    -- A driver and a fleet config of the same document type share their fields' keys.
    fieldKeys cityId = do
      driverConfigs <- CQDVC.findAllByMerchantOpCityId cityId Nothing
      fleetConfigs <- CQFODVC.findAllByMerchantOpCityId cityId Nothing
      pure . map keyRef . List.nub $
        [k | config <- driverConfigs, k <- SDO.documentFieldKeys config.documentType (fromMaybe [] config.documentFields)]
          <> [k | config <- fleetConfigs, k <- SDO.documentFieldKeys config.documentType (fromMaybe [] config.documentFields)]

-- | Plan slab band names: the keys are read off the city's plans.
planSlabDomain :: Domain
planSlabDomain = (translationsDomain "PlanSlab") {domainKeys = bandNameKeys}
  where
    bandNameKeys cityId = do
      plans <- QPlanExtra.fetchAllPlanByMerchantOperatingCityMbServiceName cityId Nothing
      pure . map (keyRef . PlanSlab_BandName) . List.nub $
        [name | (plan :: DPlan.Plan) <- plans, config <- maybeToList plan.slabConfig, band <- config.bands, name <- maybeToList band.bandName]

-- | Onboarding stages: the stage keys, plus the Do's/Don'ts and media items read off the city's
-- stage configs.
onboardingStageDomain :: Domain
onboardingStageDomain = (translationsDomain "OnboardingStage") {domainKeys = stageKeys}
  where
    stageKeys cityId = do
      stageConfigs <- CQDVSC.findAllByMerchantOpCityId cityId Nothing
      pure . map keyRef . List.nub $
        [k | k <- allKeys @TranslationKey, keyDomain (keyName k) == "OnboardingStage"]
          <> concatMap SDO.stageTextKeys stageConfigs

-- | Onboarding flow: the text keys read off the city's onboarding flow configs.
onboardingFlowDomain :: Domain
onboardingFlowDomain = (translationsDomain "OnboardingFlow") {domainKeys = \cityId -> map keyRef . concatMap SDO.onboardingFlowTextKeys <$> CQDOFC.findAllByMerchantOpCityId cityId}

-- | The listed domains with their keys in the city, and the UntypedText keys.
--
-- UntypedText = the stored names that no translations domain lists (as a key's own or legacy
-- name), in name order: the untyped keys, and rows no key reads.
cityKeys :: Id DMOC.MerchantOperatingCity -> Flow ([(Domain, [KeyRef])], [KeyRef])
cityKeys cityId = do
  listed <- forM domains $ \domain -> (domain,) <$> domain.domainKeys cityId
  names <- QTE.findNamesByCityOrShared cityId
  let listedNames = Set.fromList [name | (domain, refs) <- listed, domain.domainTable == TranslationsTable, ref <- refs, name <- ref.refKey : maybeToList ref.refLegacy]
  pure (listed, [KeyRef key Nothing | key <- Set.toAscList (Set.fromList names `Set.difference` listedNames)])

-- | The UntypedText group. Not in 'domains': its keys are whatever those domains leave, so the
-- handlers add it after them.
untypedTextDomain :: Domain
untypedTextDomain = (translationsDomain "UntypedText") {domainKeys = fmap snd . cityKeys}

translationTexts :: [KeyRef] -> Stored -> [Row]
translationTexts refs stored = mapMaybe toRow stored.storedTranslations
  where
    byNew = Map.fromList [(r.refKey, r.refKey) | r <- refs]
    byLegacy = Map.fromList [(legacy, r.refKey) | r <- refs, Just legacy <- [r.refLegacy]]
    toRow t
      | Just key <- Map.lookup t.messageKey byNew = Just (Row key [] t.language messageField t.message (maybe Common.Shared (const Common.City) t.merchantOperatingCityId))
      | Just key <- Map.lookup t.messageKey byLegacy = Just (Row key [] t.language messageField t.message Common.Legacy)
      | otherwise = Nothing

-- | Saves a key's text in one language as the city's row: updates the stored row, else creates
-- one. If a cell is sent more than once, the last wins.
writeTranslation :: Stored -> DMOC.MerchantOperatingCity -> [Common.TranslationUpsertEntry] -> Flow ()
writeTranslation stored merchantOpCity cells = whenJust (listToMaybe (reverse cells)) $ \entry -> do
  now <- getCurrentTime
  case find (\t -> t.messageKey == entry.key && t.merchantOperatingCityId == Just merchantOpCity.id && t.language == entry.language) stored.storedTranslations of
    Just t -> QT.updateByPrimaryKey t {DT.message = entry.text}
    Nothing -> do
      id <- generateGUID
      QT.create
        DT.Translations
          { id,
            messageKey = entry.key,
            language = entry.language,
            message = entry.text,
            merchantOperatingCityId = Just merchantOpCity.id,
            createdAt = now,
            updatedAt = now
          }

-- ---------------------------------------------------------------------------
-- merchant_push_notification: a row per (key, language, trip category, sub-category)
-- ---------------------------------------------------------------------------

pushDomain :: Domain
pushDomain =
  Domain
    { domainName = "DriverPush",
      domainFields = [titleField, bodyField],
      domainDimensions = pushDimensions,
      domainKeys = const (pure (map keyRef (allKeys @DriverPushKey))),
      domainTable = PushTable,
      domainRows = const (pushTexts typedPushName),
      writeEntry = writePush typedPushCode,
      clearCaches = clearPushCaches
    }

-- | The UntypedPush group: the city's push rows stored under a name that is no typed key's
-- (names held by config rows). Not in 'domains', like 'untypedTextDomain'.
untypedPushDomain :: Domain
untypedPushDomain =
  pushDomain
    { domainName = "UntypedPush",
      domainKeys = \cityId -> untypedPushKeys <$> CQMPN.findAllByMerchantOpCityId cityId Nothing,
      domainRows = const (pushTexts (\name -> maybe (Just (name, Common.City)) (const Nothing) (typedPushName name))),
      writeEntry = writePush (const (pure (Nothing, Nothing)))
    }

untypedPushKeys :: [DMPN.MerchantPushNotification] -> [KeyRef]
untypedPushKeys pns = [KeyRef name Nothing | name <- Set.toAscList (Set.fromList [pn.key | pn <- pns, isNothing (typedPushName pn.key)])]

-- | Resolves a stored push name to its typed key, and says whether the name is the key's own or
-- its legacy one.
typedPushName :: Text -> Maybe (Text, Common.TranslationTextSource)
typedPushName name = ((,Common.City) <$> Map.lookup name pushKeysByName) <|> ((,Common.Legacy) <$> Map.lookup name pushKeysByLegacyName)

-- | Every typed push key, by own name and by legacy name. Top level, so each map is built once,
-- not once per stored row.
pushKeysByName, pushKeysByLegacyName :: Map.Map Text Text
pushKeysByName = Map.fromList [(keyName k, keyName k) | k <- allKeys @DriverPushKey]
pushKeysByLegacyName = Map.fromList [(legacy, keyName k) | k <- allKeys @DriverPushKey, Just legacy <- [legacyKeyName k]]

-- | What a save needs from a typed push key's code: its legacy name, and the notification type
-- its sender sets when the key has no row yet.
typedPushCode :: Text -> Flow (Maybe Text, Maybe FCM.FCMNotificationType)
typedPushCode name = do
  key :: DriverPushKey <- parseKey name & fromMaybeM (InvalidRequest $ "Unknown push key: " <> name)
  pure (legacyKeyName key, pushNotificationType key)

tripCategoryDim, fcmSubCategoryDim :: Text
tripCategoryDim = "tripCategory"
fcmSubCategoryDim = "fcmSubCategory"

-- | The values in the text form the columns store ('show').
pushDimensions :: [Common.TranslationDimension]
pushDimensions =
  [ Common.TranslationDimension {name = tripCategoryDim, values = map T.pack generateTripCategoryShowInstances},
    Common.TranslationDimension {name = fcmSubCategoryDim, values = map show [Notification.ByUser, Notification.ByMerchant, Notification.ByDriver, Notification.ByAllocator, Notification.ByApplication]}
  ]

pushVariant :: DMPN.MerchantPushNotification -> [(Text, Text)]
pushVariant pn = List.sort $ catMaybes [(tripCategoryDim,) . show <$> pn.tripCategory, (fcmSubCategoryDim,) . show <$> pn.fcmSubCategory]

pushRows :: DMPN.MerchantPushNotification -> Text -> Common.TranslationTextSource -> [Row]
pushRows pn key source =
  [ Row key (pushVariant pn) pn.language titleField pn.title source,
    Row key (pushVariant pn) pn.language bodyField pn.body source
  ]

-- | The stored push rows that the given naming attributes to a key.
pushTexts :: (Text -> Maybe (Text, Common.TranslationTextSource)) -> Stored -> [Row]
pushTexts keyOfName stored = [row | pn <- stored.storedPushes, Just (key, source) <- [keyOfName pn.key], row <- pushRows pn key source]

writePush :: (Text -> Flow (Maybe Text, Maybe FCM.FCMNotificationType)) -> Stored -> DMOC.MerchantOperatingCity -> [Common.TranslationUpsertEntry] -> Flow ()
writePush _ _ _ [] = pure ()
writePush keyCode stored merchantOpCity cells@(entry : _) = do
  (legacyName, codeNotificationType) <- keyCode entry.key
  let variant = entryVariant entry
  tripCategory <- variantValue tripCategoryDim variant
  fcmSubCategory <- variantValue fcmSubCategoryDim variant
  let named name = filter ((== name) . (.key)) stored.storedPushes
      ownRows = named entry.key
      rows = filter ((== variant) . pushVariant) ownRows
  now <- getCurrentTime
  let setField pn cell = if cell.field == titleField then pn {DMPN.title = cell.text} else pn {DMPN.body = cell.text}
      setFields pn = List.foldl' setField pn cells
  case find ((== entry.language) . (.language)) rows of
    Just pn -> QMPN.updateByPrimaryKey (setFields pn)
    Nothing -> do
      let legacyRows = maybe [] named legacyName
          allRows = ownRows <> legacyRows
      -- A sender whose rows are all per variant reads the variant's row only, so an untagged row
      -- would never be sent. A variant no row has is not created here either: the sender would read
      -- it before the base rows of every other language, which Config Pilot owns.
      when (null variant && not (null allRows) && all (not . null . pushVariant) allRows) $
        throwError $ InvalidRequest $ entry.key <> " is stored per variant in this city; save the text of a variant"
      unless (null variant || any ((== variant) . pushVariant) allRows) $
        throwError $ InvalidRequest $ entry.key <> " has no row of this variant in this city; add the variant's row in the push notification config first"
      -- A new row under the key's name starts from the row the sender reads: the same language
      -- under the legacy name, else the English row of the same variant, else the base English row;
      -- the sender needs the notification type from it. A key with no row yet starts from the type
      -- its sender passes in code. Without a same-language row both texts have to be sent, or the
      -- new row would carry the English text in the cell that was not edited.
      let sameLanguage = find (\pn -> pn.language == entry.language && pushVariant pn == variant) legacyRows
          english ofVariant = find (\pn -> pn.language == ENGLISH && pushVariant pn == ofVariant) allRows
      when (isNothing sameLanguage) $
        forM_ [titleField, bodyField] $ \field ->
          unless (any ((== field) . (.field)) cells) $
            throwError $ InvalidRequest $ "The first " <> show entry.language <> " row of " <> entry.key <> " needs its " <> field <> " too"
      (fcmNotificationType, audioUrl, title, body) <- case sameLanguage <|> english variant <|> english [] of
        Just pn -> pure (pn.fcmNotificationType, pn.audioUrl, pn.title, pn.body)
        Nothing -> do
          fcmNotificationType <- codeNotificationType & fromMaybeM (InvalidRequest $ "The notification type of " <> entry.key <> " is set per row; add its first row with the type")
          pure (fcmNotificationType, Nothing, "", "")
      id <- generateGUID
      QMPN.create $
        setFields
          DMPN.MerchantPushNotification
            { audioUrl,
              body,
              fcmNotificationType,
              fcmSubCategory,
              id,
              key = entry.key,
              language = entry.language,
              merchantId = merchantOpCity.merchantId,
              merchantOperatingCityId = merchantOpCity.id,
              title,
              tripCategory,
              createdAt = now,
              updatedAt = now
            }

-- | Clears the cached rows of each saved key and trip category, then the city's list.
clearPushCaches :: DMOC.MerchantOperatingCity -> [Common.TranslationUpsertEntry] -> Flow ()
clearPushCaches merchantOpCity saved = do
  forM_ (List.nub [(e.key, filter ((== tripCategoryDim) . fst) (entryVariant e)) | e <- saved]) $ \(key, variant) -> do
    tripCategory <- variantValue tripCategoryDim variant
    CQMPN.clearCache merchantOpCity.id key tripCategory
  CQMPN.clearCacheById merchantOpCity.id

-- ---------------------------------------------------------------------------
-- merchant_message: a row per language. The key column is the MessageKey
-- enum, so a row stores SEND_OTP while the registry, the API and the page call the key
-- Sms.Body.SEND_OTP: the one domain whose stored name never becomes the key name. Rows are
-- therefore never tagged Legacy, and an upsert writes the same enum column.
-- ---------------------------------------------------------------------------

smsDomain :: Domain
smsDomain =
  Domain
    { domainName = "Sms",
      domainFields = [messageField],
      domainDimensions = [],
      domainKeys = const (pure (map keyRef (allKeys @SmsKey))),
      domainTable = SmsTable,
      domainRows = const smsTexts,
      writeEntry = \stored _ -> writeSms stored,
      clearCaches = clearSmsCaches
    }

-- | The page edits the general row of a key; a row stored for one vehicle category is not its text.
smsTexts :: Stored -> [Row]
smsTexts stored = [Row (keyName (Sms_Body mm.messageKey)) [] mm.language messageField mm.message Common.City | mm <- stored.storedMessages, isNothing mm.vehicleCategory]

-- | If a cell is sent more than once, the last wins.
writeSms :: Stored -> [Common.TranslationUpsertEntry] -> Flow ()
writeSms stored cells = whenJust (listToMaybe (reverse cells)) $ \entry -> do
  Sms_Body messageKey <- parseKey entry.key & fromMaybeM (InvalidRequest $ "Unknown SMS key: " <> entry.key)
  -- The page edits the text of a row that exists. Each language row carries its own provider
  -- template id (registered per text in India), which the page does not have, so a new language
  -- row comes from the merchant message upsert with that id, never as a copy of the English row.
  mm <-
    find (\m -> m.messageKey == messageKey && m.language == entry.language && isNothing m.vehicleCategory) stored.storedMessages
      & fromMaybeM (InvalidRequest $ "No " <> show entry.language <> " row of " <> entry.key <> " in this city; create it with the merchant message upsert and its template id")
  QMM.updateByPrimaryKey mm {DMM.message = entry.text}

clearSmsCaches :: DMOC.MerchantOperatingCity -> [Common.TranslationUpsertEntry] -> Flow ()
clearSmsCaches merchantOpCity saved = do
  forM_ (List.nub [messageKey | e <- saved, Just (Sms_Body messageKey) <- [parseKey e.key]]) $ \messageKey ->
    CQMM.clearCache merchantOpCity.id messageKey Nothing
  CQMM.clearCacheById merchantOpCity.id
  invalidateConfigInMem LYT.MerchantMessage
