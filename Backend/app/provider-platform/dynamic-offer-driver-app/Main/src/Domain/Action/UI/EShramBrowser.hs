-- | The steps of a UAN registration that run in the driver's browser. There is no login here: the
-- launch page opens with a one-time token, and a result counts only once eShram's signature is
-- verified. Never log the token, the state, the encrypted payloads or the UAN.
module Domain.Action.UI.EShramBrowser
  ( launchPage,
    saveCallbackResult,
  )
where

import qualified Domain.Types.DriverGovtScheme as DGS
import qualified Domain.Types.DriverPanCard as DPC
import qualified Domain.Types.EShramRegistration as DER
import qualified Domain.Types.Person as DP
import Domain.Types.TranslationKey (storedText)
import Domain.Types.TranslationKeys (EShramPageText (..), TranslationKey (EShram_Page), eshramPageEnglishText)
import Environment
import Kernel.External.Encryption (EncryptedHashed, decrypt, encrypt, getDbHash)
import qualified Kernel.External.SocialSecurity.Interface as SocialSecurity
import Kernel.External.Types (Language (ENGLISH))
import Kernel.Prelude
import qualified Kernel.Types.Documents as Documents
import Kernel.Types.Error
import Kernel.Types.Id (Id (getId))
import Kernel.Utils.Common
import qualified SharedLogic.DriverGovtScheme as SGovtScheme
import SharedLogic.EShram.Page
import SharedLogic.EShram.Registration (isLaunchLinkValid, occupationCode)
import qualified Storage.CachedQueries.Translations as CQTranslations
import qualified Storage.Queries.DriverGovtScheme as QDriverGovtScheme
import qualified Storage.Queries.DriverPanCard as QDriverPanCard
import qualified Storage.Queries.EShramRegistration as QEShramRegistration
import qualified Storage.Queries.Person as QPerson
import qualified Tools.SocialSecurity as TSocialSecurity

-- | Sends the driver to eShram. The request is signed here, not when the app starts the
-- registration, because eShram accepts it for 5 minutes only.
launchPage :: Text -> Flow Text
launchPage launchToken = do
  mbRegistration <- QEShramRegistration.findByLaunchToken launchToken
  -- The driver is looking at a browser, so an error is shown as a page. 'withTryCatch' logs it.
  either (const $ linkExpiredPage mbRegistration) pure <=< withTryCatch "eshram:launchPage" $
    case mbRegistration of
      Nothing -> linkExpiredPage Nothing
      Just registration -> do
        mbResp <- SGovtScheme.withLockedDriver registration.driverId $ \driver -> do
          latest <- findLatestVersion registration
          mbScheme <- QDriverGovtScheme.findByDriverIdAndScheme driver.id DGS.ESHRAM
          now <- getCurrentTime
          let canLaunch =
                latest.status == DER.PENDING
                  && isLaunchLinkValid now latest.createdAt latest.launchedAt
                  && isNothing (mbScheme >>= (.uanNumber))
          if canLaunch
            then do
              cfg <- TSocialSecurity.getEShramConfig latest.merchantOperatingCityId
              workerProfile <- mkWorkerProfile driver
              resp <-
                TSocialSecurity.buildEShramRegistration cfg $
                  SocialSecurity.WorkerRegistrationReq
                    { sessionId = getId latest.id,
                      state = latest.stateId,
                      workerProfile = Just workerProfile
                    }
              QEShramRegistration.updateLaunchedAt (Just now) latest.id
              pure $ Just resp
            else pure Nothing
        case mbResp of
          Nothing -> linkExpiredPage mbRegistration
          Just resp -> do
            getText <- mkTextReader mbRegistration
            title <- getText OpeningTitle
            body <- getText OpeningBody
            buttonText <- getText ContinueToEShram
            pure $
              formPostPage
                title
                body
                PageButton {text = buttonText, url = resp.actionUrl}
                [ ("client_id", resp.formFields.client_id),
                  ("state", resp.formFields.state),
                  ("request_jwe", resp.formFields.request_jwe)
                ]

-- | The details we already hold, which eShram then doesn't ask the driver for.
mkWorkerProfile :: DP.Person -> Flow SocialSecurity.WorkerProfile
mkWorkerProfile driver = do
  mobileNumber <- mapM decrypt driver.mobileNumber
  mbPanCard <- QDriverPanCard.findByDriverId driver.id
  panNumber <- mapM (\(panCard :: DPC.DriverPanCard) -> decrypt panCard.panCardNumber) $ mfilter (\(panCard :: DPC.DriverPanCard) -> panCard.verificationStatus == Documents.VALID) mbPanCard
  pure
    SocialSecurity.WorkerProfile
      { mobileNumber = mobileNumber,
        panNumber = panNumber,
        primaryOccupationCode = Just occupationCode,
        primaryOccupationLabel = Nothing,
        educationCode = Nothing,
        socialCategoryCode = Nothing,
        fullName = Nothing,
        dateOfBirth = Nothing,
        gender = Nothing,
        stateLgdCode = Nothing,
        districtLgdCode = Nothing
      }

-- | Saves the result eShram sends back through the driver's browser, and gives the app link to go to.
-- The app shows how it went, from the status API. So a result we can't accept goes to the app too: the
-- error is logged, and the registration keeps its status.
saveCallbackResult :: Maybe Text -> Maybe Text -> Flow Text
saveCallbackResult mbStateId mbResponseJwe = do
  stateId <- mbStateId & fromMaybeM (InvalidRequest "state is missing")
  registration <- QEShramRegistration.findByStateId stateId >>= fromMaybeM (InvalidRequest "No eShram registration for this state")
  void . withTryCatch "eshram:saveCallbackResult" $ do
    responseJwe <- mbResponseJwe & fromMaybeM (InvalidRequest "eShram sent no response_jwe")
    cfg <- TSocialSecurity.getEShramConfig registration.merchantOperatingCityId
    result <- TSocialSecurity.verifyEShramResult cfg responseJwe
    unless (result.sessionId == getId registration.id) $ throwError (InvalidRequest "eShram's result is for another registration")
    SGovtScheme.withLockedDriver registration.driverId $ \driver -> do
      latest <- findLatestVersion registration
      saveResult driver latest result
  TSocialSecurity.getAppReturnUrl registration.merchantOperatingCityId

-- | Called inside the driver's lock. The browser can send the same result again, so a registration
-- that has its UAN stays as it is.
saveResult :: DP.Person -> DER.EShramRegistration -> SocialSecurity.WorkerRegistrationResult -> Flow ()
saveResult driver registration result
  | registration.status == DER.REGISTERED = pure ()
  | otherwise = case result.status of
    SocialSecurity.RegistrationFailed -> failWith DER.FAILED_AT_ESHRAM
    SocialSecurity.RegistrationSuccess -> do
      uan <- result.uanNo & fromMaybeM (InternalError "eShram reported success without a UAN")
      uanHash <- getDbHash uan
      schemesWithUan <- QDriverGovtScheme.findAllByUanHash uanHash
      -- One person can drive for two merchants, with an account and the same UAN on each.
      if any (\scheme -> scheme.merchantId == driver.merchantId && scheme.driverId /= driver.id) schemesWithUan
        then failWith DER.UAN_LINKED_TO_ANOTHER_DRIVER
        else do
          encryptedUan <- encrypt uan
          mbScheme <- QDriverGovtScheme.findByDriverIdAndScheme driver.id DGS.ESHRAM
          case mbScheme of
            Just eshramScheme -> QDriverGovtScheme.updateByPrimaryKey eshramScheme {DGS.uanNumber = Just encryptedUan}
            Nothing -> createSchemeWithUan encryptedUan
          QEShramRegistration.updateResult DER.REGISTERED Nothing registration.id
  where
    failWith reason = QEShramRegistration.updateResult DER.FAILED (Just reason) registration.id

    createSchemeWithUan :: EncryptedHashed Text -> Flow ()
    createSchemeWithUan encryptedUan = do
      schemeId <- generateGUID
      now <- getCurrentTime
      QDriverGovtScheme.create
        DGS.DriverGovtScheme
          { id = schemeId,
            driverId = driver.id,
            scheme = DGS.ESHRAM,
            consentStatus = Nothing, -- we don't ask for consent for eShram; the driver gives it on eShram's site
            pranNumber = Nothing,
            uanNumber = Just encryptedUan,
            panNumber = Nothing,
            merchantId = driver.merchantId,
            merchantOperatingCityId = driver.merchantOperatingCityId,
            createdAt = now,
            updatedAt = now
          }

findLatestVersion :: DER.EShramRegistration -> Flow DER.EShramRegistration
findLatestVersion registration =
  QEShramRegistration.findByPrimaryKey registration.id >>= fromMaybeM (InternalError $ "eShram registration not found: " <> getId registration.id)

-- | Shown in place of the launch page when it can't send the driver to eShram.
linkExpiredPage :: Maybe DER.EShramRegistration -> Flow Text
linkExpiredPage mbRegistration = do
  getText <- mkTextReader mbRegistration
  title <- getText LaunchLinkExpiredTitle
  body <- getText LaunchLinkExpiredBody
  buttonText <- getText BackToApp
  mbAppReturnUrl <- forM mbRegistration $ \registration ->
    withTryCatch "eshram:appReturnUrl" (TSocialSecurity.getAppReturnUrl registration.merchantOperatingCityId)
  pure . messagePage title body $ case mbAppReturnUrl of
    Just (Right appReturnUrl) -> Just PageButton {text = buttonText, url = appReturnUrl}
    _ -> Nothing

mkTextReader :: Maybe DER.EShramRegistration -> Flow (EShramPageText -> Flow Text)
mkTextReader mbRegistration = do
  mbDriver <- maybe (pure Nothing) (QPerson.findById . (.driverId)) mbRegistration
  let language = fromMaybe ENGLISH $ mbDriver >>= (.language)
      mbCityId = (.merchantOperatingCityId) <$> mbRegistration
  pure $ \key -> fromMaybe (eshramPageEnglishText key) . storedText <$> CQTranslations.findTextByKey mbCityId language (EShram_Page key)
