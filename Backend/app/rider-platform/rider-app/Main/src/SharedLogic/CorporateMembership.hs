-- | Corporate shuttle: which company (pass organisation) a rider belongs to.
--
-- A company is a 'RegularPass' pass organisation with work-email domains. A rider belongs to it when their business
-- email is verified (the existing /auth/business-email OTP flow) and its domain is one of the organisation's domains.
-- Membership is derived on every call, never stored, so removing a domain from the organisation revokes access at once.
module SharedLogic.CorporateMembership
  ( emailDomain,
    normaliseEmailDomains,
    isCorporateOrg,
    findCorporateOrg,
    findCorporateOffices,
    requireCorporateOrg,
    requireCorporateOffice,
    sameCompany,
    companyKey,
    codeFromName,
    officeClusters,
    clusterIn,
    suggestCluster,
  )
where

import qualified Data.Char as Char
import Data.List (nub, sortOn)
import qualified Data.Map.Strict as Map
import Data.Ord (Down (..))
import qualified Data.Text as T
import qualified Domain.Types.PassOrganization as DPassOrganization
import qualified Domain.Types.PassType as DPassType
import qualified Domain.Types.Person as DPerson
import qualified Domain.Types.RecurringTrip as DRT
import Kernel.External.Encryption (decrypt)
import Kernel.Prelude
import Kernel.Types.Id (Id, getId)
import Kernel.Utils.Common
import qualified Storage.Queries.PassOrganization as QPassOrganization
import qualified Storage.Queries.RecurringTrip as QRT
import Tools.Error

-- | Lower-cased domain of an email, same parsing as the business-email domain in Domain.Action.UI.Search.
emailDomain :: Text -> Maybe Text
emailDomain email =
  let domain = T.toLower . T.drop 1 . T.strip . snd $ T.breakOn "@" email
   in if T.isInfixOf "@" email && not (T.null domain) then Just domain else Nothing

-- | Public mail providers: anyone can get an address there, so they never prove employment.
freeMailDomains :: [Text]
freeMailDomains =
  [ "gmail.com",
    "googlemail.com",
    "yahoo.com",
    "yahoo.co.in",
    "ymail.com",
    "rediffmail.com",
    "outlook.com",
    "hotmail.com",
    "live.com",
    "msn.com",
    "icloud.com",
    "me.com",
    "aol.com",
    "protonmail.com",
    "proton.me",
    "gmx.com",
    "mail.com",
    "yandex.com"
  ]

-- | Lower-case, strip, drop a leading @, dedupe, and reject anything that is not a plain company domain.
normaliseEmailDomains :: (MonadFlow m) => [Text] -> m [Text]
normaliseEmailDomains domains = do
  let normalised = nub . filter (not . T.null) $ map (T.dropWhile (== '@') . T.toLower . T.strip) domains
  forM_ normalised $ \domain -> do
    unless (validDomain domain) $ throwError $ InvalidRequest $ "Invalid email domain: " <> domain
    when (domain `elem` freeMailDomains) $
      throwError $
        InvalidRequest $
          "A public mail domain cannot identify a company: "
            <> domain
  pure normalised
  where
    validDomain d =
      T.isInfixOf "." d
        && T.all (\c -> Char.isAsciiLower c || Char.isDigit c || c == '.' || c == '-') d
        && not (any (\label -> T.null label || "-" `T.isPrefixOf` label || "-" `T.isSuffixOf` label) (T.splitOn "." d))

-- | A corporate organisation is a regular-pass organisation that has work-email domains.
isCorporateOrg :: DPassOrganization.PassOrganization -> Bool
isCorporateOrg org = org.passEnum == DPassType.RegularPass && not (null org.emailDomains)

-- | The rider's company and their work-email domain, when the business email is verified and its domain belongs to a
-- company in the rider's city.
findCorporateOrg ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r, EncFlow m r) =>
  DPerson.Person ->
  m (Maybe (DPassOrganization.PassOrganization, Text))
findCorporateOrg person =
  verifiedWorkEmailDomain person >>= \case
    Nothing -> pure Nothing
    Just domain -> fmap (,domain) <$> findOrgByDomain person domain

-- | 'findCorporateOrg', or the reason the rider cannot use the corporate shuttle.
requireCorporateOrg ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r, EncFlow m r) =>
  DPerson.Person ->
  m (DPassOrganization.PassOrganization, Text)
requireCorporateOrg person = do
  domain <- verifiedWorkEmailDomain person >>= fromMaybeM (InvalidRequest "Please verify your work email to continue")
  org <- findOrgByDomain person domain >>= fromMaybeM (CompanyNotOnboarded domain)
  pure (org, domain)

-- | All offices of the rider's company (oldest first) and their work-email domain; none if the email is not verified.
findCorporateOffices ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r, EncFlow m r) =>
  DPerson.Person ->
  m (Maybe ([DPassOrganization.PassOrganization], Text))
findCorporateOffices person =
  verifiedWorkEmailDomain person >>= \case
    Nothing -> pure Nothing
    Just domain -> (\offices -> if null offices then Nothing else Just (offices, domain)) <$> officesOfDomain person domain

-- | 'requireCorporateOrg' for the office the rider chose; none (old app, or one office): their own office.
requireCorporateOffice ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r, EncFlow m r) =>
  DPerson.Person ->
  Maybe (Id DPassOrganization.PassOrganization) ->
  m (DPassOrganization.PassOrganization, Text)
requireCorporateOffice person mbOfficeId = do
  (org, domain) <- requireCorporateOrg person
  case mbOfficeId of
    Nothing -> pure (org, domain)
    Just officeId -> do
      offices <- officesOfDomain person domain
      office <- find ((== officeId) . (.id)) offices & fromMaybeM (InvalidRequest "That is not an office of your company")
      pure (office, domain)

-- | Two offices of one company: the same company key.
sameCompany :: DPassOrganization.PassOrganization -> DPassOrganization.PassOrganization -> Bool
sameCompany a b = companyKey a == companyKey b

-- | What an office's company is known by: its company code, else a code made from its name (Juspay: JUSPAY).
companyKey :: DPassOrganization.PassOrganization -> Text
companyKey o = fromMaybe (codeFromName o.name) (mfilter (not . T.null) (T.toUpper . T.strip <$> o.companyCode))

-- | A company code from a name: upper case, a run of anything but letters and digits as one underscore (Juspay: JUSPAY).
codeFromName :: Text -> Text
codeFromName = T.intercalate "_" . filter (not . T.null) . T.split (not . Char.isAlphaNum) . T.toUpper . T.strip

-- | Each office's cluster by id: the one ops set, else one suggested from the offices near it (suggestCluster, within
-- this many meters). Offices ops set go first, then oldest first; one with no location is its own cluster.
officeClusters :: Double -> [DPassOrganization.PassOrganization] -> Map.Map Text Text
officeClusters withinMeters offices = Map.fromList [(o.id.getId, fromMaybe o.id.getId (codeOf o)) | o <- foldl settle [] ordered]
  where
    ordered = sortOn (\o -> (isNothing (codeOf o), o.createdAt)) offices
    settle settled o = case (codeOf o, (,) <$> o.officeLat <*> o.officeLon) of
      (Nothing, Just place) -> settled <> [o {DPassOrganization.clusterCode = Just (suggestCluster withinMeters settled place)}]
      _ -> settled <> [o]
    codeOf o = mfilter (not . T.null) (T.strip <$> o.clusterCode)

-- | The office's cluster in officeClusters (a cluster of its own when it is not there).
clusterIn :: Map.Map Text Text -> DPassOrganization.PassOrganization -> Text
clusterIn clusters o = Map.findWithDefault o.id.getId o.id.getId clusters

-- | The cluster for an office here: the one whose centre is nearest, within this many meters, else a new CLUSTER-n.
suggestCluster :: Double -> [DPassOrganization.PassOrganization] -> (Double, Double) -> Text
suggestCluster withinMeters offices here =
  case sortOn fst [(d, code) | (code, places) <- clusters, let d = metersApart here (centre places), d <= withinMeters] of
    (_, code) : _ -> code
    [] -> head' ["CLUSTER-" <> show n | n <- [1 :: Int ..], ("CLUSTER-" <> show n) `notElem` map fst clusters]
  where
    clusters = [(code, [p | (c, p) <- located, c == code]) | code <- nub (map fst located)]
    located = [(code, (lat, lon)) | o <- offices, Just code <- [mfilter (not . T.null) (T.strip <$> o.clusterCode)], Just lat <- [o.officeLat], Just lon <- [o.officeLon]]
    centre places = (avg (map fst places), avg (map snd places))
    avg xs = sum xs / fromIntegral (max 1 (length xs))
    head' = fromMaybe "CLUSTER-1" . listToMaybe

-- | Straight-line meters between two places (lat, lon).
metersApart :: (Double, Double) -> (Double, Double) -> Double
metersApart (lat1, lon1) (lat2, lon2) = 2 * 6371000 * asin (sqrt (sin (dLat / 2) ^ (2 :: Int) + cos (rad lat1) * cos (rad lat2) * sin (dLon / 2) ^ (2 :: Int)))
  where
    rad x = x * pi / 180
    dLat = rad (lat2 - lat1)
    dLon = rad (lon2 - lon1)

-- | Domain of the rider's business email, only once that email is verified.
verifiedWorkEmailDomain :: (MonadFlow m, EncFlow m r) => DPerson.Person -> m (Maybe Text)
verifiedWorkEmailDomain person
  | person.businessProfileVerified /= Just True = pure Nothing
  | otherwise = (>>= emailDomain) <$> mapM decrypt person.businessEmail

findOrgByDomain ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  DPerson.Person ->
  Text ->
  m (Maybe DPassOrganization.PassOrganization)
findOrgByDomain person domain = do
  matches <- officesOfDomain person domain
  -- a company with more offices has the domain on each: the rider's is the office their latest recurring trip names
  trips <- QRT.findAllByRiderId person.id
  let chosen = listToMaybe [o | (t :: DRT.RecurringTrip) <- sortOn (Down . (.createdAt)) trips, Just officeId <- [t.programId], o <- matches, o.id == officeId]
  case matches of
    [] -> pure Nothing
    oldest : _ -> do
      -- a domain is one company per city (the dashboard checks it); if two ever share it, the oldest wins and it is logged
      when (any (not . sameCompany oldest) matches) $
        logError $
          "Email domain "
            <> domain
            <> " is on more than one company in city "
            <> getId person.merchantOperatingCityId
            <> ": "
            <> T.intercalate ", " (map (getId . (.id)) matches)
      pure (Just (fromMaybe oldest chosen))

-- | The city's companies with the domain (a company with more offices has one for each), the oldest first.
officesOfDomain ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  DPerson.Person ->
  Text ->
  m [DPassOrganization.PassOrganization]
officesOfDomain person domain = do
  orgs <- QPassOrganization.findByMerchantOperatingCityIdAndPassEnum person.merchantOperatingCityId DPassType.RegularPass
  pure (sortOn (\org -> (org.createdAt, getId org.id)) (filter (\org -> domain `elem` org.emailDomains) orgs))
