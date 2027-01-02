{-# LANGUAGE TransformListComp #-}

module Domain.Action.Dashboard.AppManagement.PassOrganization
  ( getPassOrganizationGetPassOrganization,
    getPassOrganizationPassDetails,
    getPassOrganizationPassDetailsDepot,
    postPassOrganizationPassDetailsVerify,
    postPassOrganizationUpdate,
    getPassOrganizationGetOrganizations,
    getPassOrganizationPassDetailsDocument,
    postPassOrganizationAssignDepot,
  )
where

import qualified API.Types.Dashboard.AppManagement.PassOrganization as PassOrganizationAPI
import qualified Data.List as DL
import qualified Data.Text as T
import qualified Domain.Action.UI.PassDetails as DPassDetails
import qualified Domain.Types.Merchant as DMerchant
import qualified Domain.Types.MerchantOperatingCity as Fields
import qualified "this" Domain.Types.PassDetails as DPassDetails
import qualified "this" Domain.Types.PassOrganization as DPassOrganization
import qualified Domain.Types.PassType as DPassType
import qualified "this" Domain.Types.Person as DPerson
import Domain.Types.TranslationKey (textAsReceived)
import qualified Environment
import EulerHS.Prelude hiding (id)
import qualified IssueManagement.Domain.Types.MediaFile as DMF
import qualified IssueManagement.Storage.Queries.MediaFile as QMediaFile
import Kernel.External.Encryption (decrypt)
import qualified Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import qualified Kernel.Types.APISuccess as APISuccess
import qualified Kernel.Types.Beckn.Context as Context
import qualified Kernel.Types.Id as Id
import Kernel.Utils.Common (fromMaybeM)
import qualified Kernel.Utils.Common as Utils
import qualified SharedLogic.CorporateMembership as SCorporate
import qualified SharedLogic.CorporateShuttle.Config as SShuttleConfig
import Storage.Beam.IssueManagement ()
import qualified Storage.Queries.Merchant as QMerchant
import qualified Storage.Queries.MerchantOperatingCity as QMerchantOperatingCity
import qualified Storage.Queries.PassDetails as QPassDetails
import qualified Storage.Queries.PassOrganization as QPassOrganization
import Tools.Error

allVerificationStatuses :: [DPassDetails.VerificationStatus]
allVerificationStatuses = [DPassDetails.PENDING, DPassDetails.CLG_VERIFIED, DPassDetails.MTC_VERIFIED, DPassDetails.REJECTED, DPassDetails.EXPIRED]

getPassOrganizationGetPassOrganization :: (Id.ShortId DMerchant.Merchant -> Context.City -> Id.Id DPerson.Person -> Environment.Flow PassOrganizationAPI.GetOrganizationResp)
getPassOrganizationGetPassOrganization merchantShortId opCity personId = do
  callerMoc <- QMerchantOperatingCity.findByMerchantShortIdAndCity merchantShortId opCity >>= fromMaybeM (InvalidRequest "Merchant Operating City not found")
  passOrganization <- QPassOrganization.findByPersonId personId >>= fromMaybeM (InvalidRequest "Pass organization not found")
  unless (passOrganization.merchantOperatingCityId == callerMoc.id) $ Utils.throwError AccessDenied
  pure $ mkGetOrganizationResp passOrganization

getPassOrganizationPassDetails ::
  ( Id.ShortId DMerchant.Merchant ->
    Context.City ->
    Kernel.Prelude.Maybe (Id.Id DPassOrganization.PassOrganization) ->
    Kernel.Prelude.Maybe Kernel.Prelude.Text ->
    Kernel.Prelude.Maybe Kernel.Prelude.Int ->
    Kernel.Prelude.Maybe Kernel.Prelude.Int ->
    Kernel.Prelude.Text ->
    Environment.Flow PassOrganizationAPI.PassDetailsListResp
  )
getPassOrganizationPassDetails merchantShortId opCity mbPassOrganizationId mbStatusText limit offset passEnumText = do
  passEnum <- DPassDetails.parsePassEnum passEnumText
  mbStatus <- traverse DPassDetails.parseVerificationStatus mbStatusText
  callerMoc <- QMerchantOperatingCity.findByMerchantShortIdAndCity merchantShortId opCity >>= fromMaybeM (InvalidRequest "Merchant Operating City not found")
  let statuses = maybe allVerificationStatuses (: []) mbStatus
      effectiveLimit = min 100 (fromMaybe 10 limit)
      cappedLimit = Just effectiveLimit
  passDetails <- case mbPassOrganizationId of
    Just passOrganizationId -> do
      passOrganization <- QPassOrganization.findById passOrganizationId >>= fromMaybeM (PassOrganizationNotFound passOrganizationId.getId)
      unless (passOrganization.merchantOperatingCityId == callerMoc.id) $ Utils.throwError AccessDenied
      unless (passOrganization.passEnum == passEnum) $ Utils.throwError (InvalidRequest "Organization's passEnum does not match the path passEnum")
      QPassDetails.findAllByPassOrganizationIdAndVerificationStatus cappedLimit offset passOrganizationId statuses
    Nothing ->
      QPassDetails.findAllByMerchantIdAndMerchantOperatingCityId cappedLimit offset callerMoc.merchantId callerMoc.id passEnum statuses
  let offset' = fromMaybe 0 offset
  passDetailsInfo <- forM passDetails $ \pd -> do
    decGuardianMobile <- mapM decrypt pd.guardianMobileNumber
    org <- QPassOrganization.findById pd.passOrganizationId >>= fromMaybeM (PassOrganizationNotFound pd.passOrganizationId.getId)
    pure $ mkPassDetailsInfoResp decGuardianMobile org.name pd
  pure $
    PassOrganizationAPI.PassDetailsListResp
      { PassOrganizationAPI.passDetails = passDetailsInfo,
        PassOrganizationAPI.limit = effectiveLimit,
        PassOrganizationAPI.offset = offset'
      }

mkPassDetailsInfoResp :: Kernel.Prelude.Maybe Kernel.Prelude.Text -> Kernel.Prelude.Text -> DPassDetails.PassDetails -> PassOrganizationAPI.PassDetailsInfoResp
mkPassDetailsInfoResp decGuardianMobile organizationName passDetails =
  PassOrganizationAPI.PassDetailsInfoResp
    { PassOrganizationAPI.passDetailsId = passDetails.id,
      PassOrganizationAPI.personId = passDetails.personId,
      PassOrganizationAPI.name = passDetails.name,
      PassOrganizationAPI.idCardPicture = passDetails.idCardPicture,
      PassOrganizationAPI.selfImage = passDetails.selfImage,
      PassOrganizationAPI.verificationStatus = passDetails.verificationStatus,
      PassOrganizationAPI.validTill = passDetails.validTill,
      PassOrganizationAPI.address = passDetails.address,
      PassOrganizationAPI.gender = passDetails.gender,
      PassOrganizationAPI.pincode = passDetails.pincode,
      PassOrganizationAPI.routePairs = passDetails.routePairs,
      PassOrganizationAPI.age = passDetails.age,
      PassOrganizationAPI.guardianName = passDetails.guardianName,
      PassOrganizationAPI.guardianMobileNumber = decGuardianMobile,
      PassOrganizationAPI.department = passDetails.department,
      PassOrganizationAPI.year = passDetails.year,
      PassOrganizationAPI.academicYearStart = passDetails.academicYearStart,
      PassOrganizationAPI.academicYearEnd = passDetails.academicYearEnd,
      PassOrganizationAPI.numberOfStages = passDetails.numberOfStages,
      PassOrganizationAPI.remark = textAsReceived <$> passDetails.remark,
      PassOrganizationAPI.organizationName = organizationName,
      PassOrganizationAPI.createdAt = passDetails.createdAt,
      PassOrganizationAPI.updatedAt = passDetails.updatedAt
    }

getPassOrganizationPassDetailsDepot ::
  ( Id.ShortId DMerchant.Merchant ->
    Context.City ->
    Kernel.Prelude.Maybe Kernel.Prelude.Int ->
    Kernel.Prelude.Maybe Kernel.Prelude.Int ->
    Id.Id DPerson.Person ->
    Kernel.Prelude.Text ->
    Environment.Flow PassOrganizationAPI.PassDetailsListResp
  )
getPassOrganizationPassDetailsDepot merchantShortId opCity limit offset depotPersonId statusText = do
  status <- DPassDetails.parseVerificationStatus statusText
  callerMoc <- QMerchantOperatingCity.findByMerchantShortIdAndCity merchantShortId opCity >>= fromMaybeM (InvalidRequest "Merchant Operating City not found")
  orgs <- QPassOrganization.findByDepotPersonId (Just depotPersonId)
  let scopedOrgIds = [o.id | o <- orgs]
      effectiveLimit = min 100 (fromMaybe 10 limit)
      offset' = fromMaybe 0 offset
  passDetails <- QPassDetails.findAllByPassOrganizationIdsAndVerificationStatus (Just effectiveLimit) (Just offset') scopedOrgIds [status] callerMoc.id
  let orgNameById oid = case [o.name | o <- orgs, o.id == oid] of (n : _) -> n; [] -> ""
  passDetailsInfo <- forM passDetails $ \pd -> do
    decGuardianMobile <- mapM decrypt pd.guardianMobileNumber
    pure $ mkPassDetailsInfoResp decGuardianMobile (orgNameById pd.passOrganizationId) pd
  pure $
    PassOrganizationAPI.PassDetailsListResp
      { PassOrganizationAPI.passDetails = passDetailsInfo,
        PassOrganizationAPI.limit = effectiveLimit,
        PassOrganizationAPI.offset = offset'
      }

postPassOrganizationPassDetailsVerify :: (Id.ShortId DMerchant.Merchant -> Context.City -> PassOrganizationAPI.VerifyPassDetailsReq -> Environment.Flow APISuccess.APISuccess)
postPassOrganizationPassDetailsVerify merchantShortId opCity req = do
  callerMoc <- QMerchantOperatingCity.findByMerchantShortIdAndCity merchantShortId opCity >>= fromMaybeM (InvalidRequest "Merchant Operating City not found")
  now <- Utils.getCurrentTime
  forM_ req.verifications $ \pdV -> do
    pd <- QPassDetails.findById pdV.passDetailsId >>= fromMaybeM (PassDetailsNotFound pdV.passDetailsId.getId)
    unless (pd.merchantOperatingCityId == callerMoc.id) $ Utils.throwError AccessDenied
    let mergedRemark = pdV.remark <|> pd.remark
        mergedNumberOfStages = pdV.numberOfStages <|> pd.numberOfStages
        mergedAcademicYearStart = pdV.academicYearStart <|> pd.academicYearStart
        mergedAcademicYearEnd = pdV.academicYearEnd <|> pd.academicYearEnd
    validTill <- DPassDetails.computeValidTill now callerMoc.id
    QPassDetails.updateVerificationStatus
      pdV.verificationStatus
      validTill
      mergedRemark
      mergedNumberOfStages
      mergedAcademicYearStart
      mergedAcademicYearEnd
      [pdV.passDetailsId]
  pure APISuccess.Success

postPassOrganizationUpdate :: (Id.ShortId DMerchant.Merchant -> Context.City -> Id.Id DPerson.Person -> PassOrganizationAPI.PassOrganizationUpdateReq -> Environment.Flow APISuccess.APISuccess)
postPassOrganizationUpdate merchantShortId opCity personId req = do
  callerMoc <- QMerchantOperatingCity.findByMerchantShortIdAndCity merchantShortId opCity >>= fromMaybeM (InvalidRequest "Merchant Operating City not found")
  mbExisting <- QPassOrganization.findByPersonId personId
  mbEmailDomains <- traverse SCorporate.normaliseEmailDomains req.emailDomains
  officeLocation <- case (req.officeLat, req.officeLon) of
    (Just lat, Just lon)
      | lat >= -90 && lat <= 90 && lon >= -180 && lon <= 180 -> pure (Just (lat, lon))
      | otherwise -> Utils.throwError (InvalidRequest "Invalid office location")
    (Nothing, Nothing) -> pure Nothing
    _ -> Utils.throwError (InvalidRequest "Give both officeLat and officeLon, or neither")
  -- the domain check and the write happen under one lock per city, so two requests cannot both claim the same domain
  withEmailDomainLock callerMoc.id (Kernel.Prelude.isJust mbEmailDomains) $ do
    Kernel.Prelude.whenJust mbEmailDomains $ \emailDomains ->
      validateEmailDomains callerMoc.id (maybe req.passEnum (.passEnum) mbExisting) ((.id) <$> mbExisting) req.name (given req.companyCode <|> (mbExisting >>= (.companyCode))) emailDomains
    case mbExisting of
      Just existing -> do
        unless (existing.merchantOperatingCityId == callerMoc.id) $ Utils.throwError AccessDenied
        QPassOrganization.updatePassOrganization req.name req.address existing.id
        Kernel.Prelude.whenJust mbEmailDomains $ \emailDomains -> do
          QPassOrganization.updateEmailDomains emailDomains existing.id
          rememberDomainWrite callerMoc.id existing.id
        Kernel.Prelude.whenJust officeLocation $ \(lat, lon) -> QPassOrganization.updateOfficeLocation (Just lat) (Just lon) existing.id
        -- the company code and cluster as ops gave them; an office with no cluster is suggested one from where it is
        cluster <- maybe (clusterFor callerMoc.id existing.id (officeLocation <|> ((,) <$> existing.officeLat <*> existing.officeLon)) existing.clusterCode) (pure . Just) (given req.clusterCode)
        let company = maybe existing.companyCode Just (given req.companyCode)
        when (company /= existing.companyCode || cluster /= existing.clusterCode) $ QPassOrganization.updateCompanyAndCluster company cluster existing.id
      Nothing -> do
        newPassOrganization <- mkPassOrganization req (fromMaybe [] mbEmailDomains) officeLocation personId merchantShortId opCity
        cluster <- maybe (clusterFor callerMoc.id newPassOrganization.id officeLocation Nothing) (pure . Just) (given req.clusterCode)
        QPassOrganization.create newPassOrganization {DPassOrganization.companyCode = given req.companyCode, DPassOrganization.clusterCode = cluster}
        when (Kernel.Prelude.isJust mbEmailDomains) $ rememberDomainWrite callerMoc.id newPassOrganization.id
  pure APISuccess.Success

-- | A code as ops typed it, trimmed and upper-cased; none when blank.
given :: Kernel.Prelude.Maybe Kernel.Prelude.Text -> Kernel.Prelude.Maybe Kernel.Prelude.Text
given = Kernel.Prelude.mfilter (not . T.null) . fmap (T.toUpper . T.strip)

-- | The office's cluster when ops gave none: its current one, else one suggested from its location (suggestCluster).
clusterFor :: Id.Id Fields.MerchantOperatingCity -> Id.Id DPassOrganization.PassOrganization -> Kernel.Prelude.Maybe (Double, Double) -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Environment.Flow (Kernel.Prelude.Maybe Kernel.Prelude.Text)
clusterFor cityId selfId mbAt current = case (current, mbAt) of
  (Just code, _) -> pure (Just code)
  (Nothing, Nothing) -> pure Nothing
  (Nothing, Just place) -> do
    within <- SShuttleConfig.officeClusterMeters <$> SShuttleConfig.findShuttleConfig cityId
    -- the shuttle's offices only: one with no email domains is disabled (no riders, in no cluster)
    others <- filter (\o -> o.id /= selfId && not (null o.emailDomains)) <$> QPassOrganization.findByMerchantOperatingCityIdAndPassEnum cityId DPassType.RegularPass
    -- the clusters the offices are in now, those ops left unset too (where they are)
    let clusters = SCorporate.officeClusters within others
        settled = [o {DPassOrganization.clusterCode = Just (SCorporate.clusterIn clusters o)} | o <- others]
    pure (Just (SCorporate.suggestCluster within settled place))

-- | Email-domain writes of one city run one at a time: the check that a domain is free and the write that claims it are
-- done under this lock (other pass-organisation updates, with no domains in the request, do not take it).
withEmailDomainLock :: Id.Id Fields.MerchantOperatingCity -> Bool -> Environment.Flow a -> Environment.Flow a
withEmailDomainLock merchantOperatingCityId takeLock action
  | takeLock = Redis.withWaitAndLockRedis ("CorporateShuttle:EmailDomains:Lock:" <> merchantOperatingCityId.getId) 10 50000 action
  | otherwise = action

-- | Organisations whose domains were written recently in the city. Writes go through the KV layer and reach Postgres a
-- little later, so the next check also reads these by id (from KV) and sees a domain claimed moments ago.
recentDomainWritesKey :: Id.Id Fields.MerchantOperatingCity -> Kernel.Prelude.Text
recentDomainWritesKey merchantOperatingCityId = "CorporateShuttle:EmailDomains:RecentWrites:" <> merchantOperatingCityId.getId

rememberDomainWrite :: Id.Id Fields.MerchantOperatingCity -> Id.Id DPassOrganization.PassOrganization -> Environment.Flow ()
rememberDomainWrite merchantOperatingCityId orgId = Redis.sAddExp (recentDomainWritesKey merchantOperatingCityId) [orgId.getId] 3600

-- | Corporate shuttle: work-email domains go only on a regular-pass organisation (the company), and one domain belongs to
-- one company per city, so a verified email always resolves to one company. A company with more offices is one
-- organisation per office, all with its name: they share its domains (the rider picks their office).
validateEmailDomains :: Id.Id Fields.MerchantOperatingCity -> DPassType.PassEnum -> Kernel.Prelude.Maybe (Id.Id DPassOrganization.PassOrganization) -> Kernel.Prelude.Text -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> [Kernel.Prelude.Text] -> Environment.Flow ()
validateEmailDomains merchantOperatingCityId passEnum mbSelfId companyName mbCompanyCode emailDomains = do
  unless (null emailDomains || passEnum == DPassType.RegularPass) $
    Utils.throwError (InvalidRequest "Email domains can only be set on a RegularPass (corporate) organisation")
  listed <- QPassOrganization.findByMerchantOperatingCityIdAndPassEnum merchantOperatingCityId DPassType.RegularPass
  recent <- Redis.sMembers (recentDomainWritesKey merchantOperatingCityId)
  -- each company read again by id, so a domain written through KV but not yet in Postgres is seen too
  fresh <- Kernel.Prelude.catMaybes <$> mapM QPassOrganization.findById (DL.nub (map (.id) listed <> map Id.Id recent))
  let companies = filter (\c -> c.passEnum == DPassType.RegularPass && c.merchantOperatingCityId == merchantOperatingCityId) fresh
  forM_ companies $ \company ->
    unless (Just company.id == mbSelfId || sameCompanyAs company) $
      forM_ (filter (`elem` company.emailDomains) emailDomains) $
        \domain ->
          Utils.throwError (InvalidRequest $ "Email domain " <> domain <> " already belongs to " <> company.name)
  where
    -- another office of the same company: the same company key (its code, else the code its name makes)
    sameCompanyAs other = fromMaybe (SCorporate.codeFromName companyName) mbCompanyCode == SCorporate.companyKey other

mkPassOrganization :: PassOrganizationAPI.PassOrganizationUpdateReq -> [Kernel.Prelude.Text] -> Kernel.Prelude.Maybe (Double, Double) -> Id.Id DPerson.Person -> Id.ShortId DMerchant.Merchant -> Context.City -> Environment.Flow DPassOrganization.PassOrganization
mkPassOrganization req emailDomains officeLocation personId merchantShortId opCity = do
  now <- Utils.getCurrentTime
  newId <- Utils.generateGUID
  merchant <- QMerchant.findByShortId merchantShortId >>= fromMaybeM (InvalidRequest "Merchant not found")
  merchantOperatingCity <- QMerchantOperatingCity.findByMerchantShortIdAndCity merchantShortId opCity >>= fromMaybeM (InvalidRequest "Merchant Operating City not found")
  return $
    DPassOrganization.PassOrganization
      { DPassOrganization.name = req.name,
        DPassOrganization.address = req.address,
        DPassOrganization.merchantOperatingCityId = merchantOperatingCity.id,
        DPassOrganization.merchantId = merchant.id,
        DPassOrganization.personId = personId,
        DPassOrganization.passEnum = req.passEnum,
        DPassOrganization.id = newId,
        DPassOrganization.createdAt = now,
        DPassOrganization.updatedAt = now,
        DPassOrganization.depotPersonId = Nothing,
        DPassOrganization.depotId = Nothing,
        DPassOrganization.emailDomains = emailDomains,
        DPassOrganization.officeLat = fst <$> officeLocation,
        DPassOrganization.officeLon = snd <$> officeLocation,
        -- a new company follows the city's corporate shuttle stop mode until ops set its own
        DPassOrganization.shuttleAllowAnyLocation = Nothing,
        DPassOrganization.companyCode = Nothing,
        DPassOrganization.clusterCode = Nothing
      }

getPassOrganizationGetOrganizations ::
  ( Id.ShortId DMerchant.Merchant ->
    Context.City ->
    Kernel.Prelude.Text ->
    Kernel.Prelude.Maybe (Id.Id DPerson.Person) ->
    Environment.Flow [PassOrganizationAPI.GetOrganizationResp]
  )
getPassOrganizationGetOrganizations merchantShortId opCity passEnumText mbDepotPersonId = do
  passEnum <- DPassDetails.parsePassEnum passEnumText
  merchantOperatingCity <- QMerchantOperatingCity.findByMerchantShortIdAndCity merchantShortId opCity >>= fromMaybeM (InvalidRequest "Merchant Operating City not found")
  organizations <- case mbDepotPersonId of
    Just depotPersonId -> do
      orgs <- QPassOrganization.findByDepotPersonId (Just depotPersonId)
      pure $ filter (\o -> o.passEnum == passEnum) orgs
    Nothing ->
      QPassOrganization.findByMerchantOperatingCityIdAndPassEnum merchantOperatingCity.id passEnum
  pure $ map mkGetOrganizationResp $ filter (\o -> o.merchantOperatingCityId == merchantOperatingCity.id) organizations

mkGetOrganizationResp :: DPassOrganization.PassOrganization -> PassOrganizationAPI.GetOrganizationResp
mkGetOrganizationResp org =
  PassOrganizationAPI.GetOrganizationResp
    { PassOrganizationAPI.id = org.id,
      PassOrganizationAPI.name = org.name,
      PassOrganizationAPI.address = org.address,
      PassOrganizationAPI.depotId = org.depotId,
      PassOrganizationAPI.emailDomains = org.emailDomains,
      PassOrganizationAPI.companyCode = org.companyCode,
      PassOrganizationAPI.clusterCode = org.clusterCode,
      PassOrganizationAPI.officeLat = org.officeLat,
      PassOrganizationAPI.officeLon = org.officeLon
    }

getPassOrganizationPassDetailsDocument :: (Id.ShortId DMerchant.Merchant -> Context.City -> Id.Id DMF.MediaFile -> Environment.Flow Kernel.Prelude.Text)
getPassOrganizationPassDetailsDocument merchantShortId opCity documentId = do
  _ <- QMerchantOperatingCity.findByMerchantShortIdAndCity merchantShortId opCity >>= fromMaybeM (InvalidRequest "Merchant Operating City not found")
  mediaFile <- QMediaFile.findById documentId >>= fromMaybeM (InvalidRequest "Document not found")
  s3FilePath <- mediaFile.s3FilePath & fromMaybeM (InvalidRequest "Document has no associated S3 path")
  DPassDetails.fetchPassDocumentFromS3 s3FilePath

postPassOrganizationAssignDepot ::
  ( Id.ShortId DMerchant.Merchant ->
    Context.City ->
    PassOrganizationAPI.AssignDepotReq ->
    Environment.Flow APISuccess.APISuccess
  )
postPassOrganizationAssignDepot merchantShortId opCity req = do
  callerMoc <- QMerchantOperatingCity.findByMerchantShortIdAndCity merchantShortId opCity >>= fromMaybeM (InvalidRequest "Merchant Operating City not found")
  when (null req.passOrganizations) $ Utils.throwError (InvalidRequest "passOrganizations must not be empty")
  forM_ req.passOrganizations $ \pa -> do
    org <- QPassOrganization.findById pa.id >>= fromMaybeM (PassOrganizationNotFound pa.id.getId)
    unless (org.merchantOperatingCityId == callerMoc.id) $ Utils.throwError AccessDenied
    if pa.isAdd
      then
        unless (isNothing org.depotPersonId || org.depotPersonId == Just req.depotPersonId) $
          Utils.throwError (InvalidRequest "Already assigned to another depot person")
      else
        unless (org.depotPersonId == Just req.depotPersonId) $
          Utils.throwError (InvalidRequest "You don't own this assignment")
  let addIds = [pa.id | pa <- req.passOrganizations, pa.isAdd]
      removeIds = [pa.id | pa <- req.passOrganizations, not pa.isAdd]
  unless (null addIds) $
    QPassOrganization.updateDepotAssignment (Just req.depotPersonId) req.depotId addIds
  unless (null removeIds) $
    QPassOrganization.updateDepotAssignment Nothing Nothing removeIds
  pure APISuccess.Success
