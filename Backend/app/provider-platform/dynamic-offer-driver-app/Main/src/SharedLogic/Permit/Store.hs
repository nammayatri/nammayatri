-- | Helpers shared by the citizen and review operations.
module SharedLogic.Permit.Store where

import qualified Data.Aeson as A
import qualified Data.ByteString.Lazy as BSL
import qualified Data.Text.Encoding as TE
import Domain.Types.ApplicationEvent (ApplicationEvent (..))
import qualified Domain.Types.ApplicationEvent as DAE
import Domain.Types.PermitApplication
import qualified Domain.Types.PermitConfig as Fields
import qualified Domain.Types.ReviewRequest as DRR
import Kernel.External.Encryption
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Utils.Common
import SharedLogic.Permit.Api.Types
import SharedLogic.Permit.Config (DocumentFact (..), PermitSettings (..), settingsFor)
import SharedLogic.Permit.Document (PermitDocument (..))
import qualified SharedLogic.Permit.Document as Document
import qualified SharedLogic.Permit.History as History
import qualified SharedLogic.Permit.Picnic.Rules as Picnic
import SharedLogic.Permit.Picnic.Types
import SharedLogic.Permit.Types (PermitFlow)
import SharedLogic.Permit.Verification.Types (CheckSummary, forApplicant)
import qualified Storage.Queries.ApplicationEvent as QEvent
import qualified Storage.Queries.PermitApplication as QApplication
import qualified Storage.Queries.ReviewRequest as QReview

findApplication :: PermitFlow m r => Id PermitApplication -> m PermitApplication
findApplication applicationId =
  QApplication.findById applicationId >>= fromMaybeM (InvalidRequest "Application not found.")

-- | Serialises changes to one application, so it can be decided or changed only once.
withApplicationLock :: (PermitFlow m r, MonadMask m) => Id PermitApplication -> m a -> m a
withApplicationLock applicationId = withPermitLock (applicationLockKey applicationId)

-- | Runs only if no other change to the application is in progress; otherwise does nothing.
whenApplicationFree :: (PermitFlow m r, MonadMask m) => Id PermitApplication -> m () -> m ()
whenApplicationFree applicationId = Redis.whenWithLockRedis (applicationLockKey applicationId) 60

applicationLockKey :: Id PermitApplication -> Text
applicationLockKey applicationId = "permit:applicationLock:" <> applicationId.getId

withPermitLock :: (PermitFlow m r, MonadMask m) => Text -> m a -> m a
withPermitLock key action =
  Redis.whenWithLockRedisAndReturnValue key 60 action
    >>= either (const $ throwError $ InvalidRequest "Another change is in progress. Try again.") pure

encodeDetails :: PicnicDetails -> Text
encodeDetails = TE.decodeUtf8 . BSL.toStrict . A.encode

-- | The stored details for a picnic permit, as the exact JSON text and its parsed form.
loadDetails :: (PermitFlow m r, EncFlow m r) => PermitApplication -> m (Text, PicnicDetails)
loadDetails application = do
  json <- decrypt application.details
  parsed <-
    A.eitherDecodeStrict (TE.encodeUtf8 json)
      & either (const $ throwError $ InternalError $ "Unreadable details on permit application " <> application.id.getId) pure
  pure (json, parsed)

requirePicnic :: (PermitFlow m r) => PermitDetails -> m PicnicDetails
requirePicnic details = details.picnic & fromMaybeM (InvalidRequest "Picnic details are required.")

findDocuments :: PermitFlow m r => Id PermitApplication -> m [PermitDocument]
findDocuments = Document.findDocuments

documentFacts :: [PermitDocument] -> [DocumentFact]
documentFacts = map $ \document ->
  DocumentFact {documentType = document.documentType, validUntil = document.validUntil, lifetime = document.lifetime}

documentInfo, applicantDocumentInfo :: PermitDocument -> PermitDocumentInfo
documentInfo = documentInfoShowing identity
applicantDocumentInfo = documentInfoShowing forApplicant

documentInfoShowing :: (CheckSummary -> CheckSummary) -> PermitDocument -> PermitDocumentInfo
documentInfoShowing shown document =
  PermitDocumentInfo
    { documentType = document.documentType,
      validUntil = document.validUntil,
      lifetime = document.lifetime,
      uploadedAt = fromMaybe document.updatedAt document.uploadedAt,
      verificationStatus = document.verificationStatus,
      verification =
        document.verificationResult >>= \stored -> case A.fromJSON stored of
          A.Success summary -> Just (shown summary)
          A.Error _ -> Nothing
    }

listItem :: PermitApplication -> PicnicDetails -> PermitApplicationListItem
listItem application details =
  PermitApplicationListItem
    { applicationId = application.id,
      referenceNo = application.referenceNo,
      permitType = application.permitType,
      status = application.status,
      approvalLevel = application.approvalLevel,
      permitDate = application.permitDate,
      submittedAt = application.submittedAt,
      picnic =
        Just
          PicnicSummary
            { leaderFirstName = details.leaderFirstName,
              leaderLastName = details.leaderLastName,
              vehicleRegistrationNo = details.vehicle.registrationNo,
              spot = details.spot,
              endDate = lastDay details
            }
    }

passInfo :: PermitSettings -> PermitApplication -> PicnicDetails -> PermitPassInfo
passInfo settings application details =
  PermitPassInfo
    { referenceNo = application.referenceNo,
      permitType = application.permitType,
      status = application.status,
      picnic =
        Just
          PicnicPassInfo
            { vehicleRegistrationNo = details.vehicle.registrationNo,
              driverFirstName = details.driver.firstName,
              driverLastName = details.driver.lastName,
              driverLicenceNo = details.driver.licenceNo,
              leaderFirstName = details.leaderFirstName,
              leaderLastName = details.leaderLastName,
              leaderAge = details.leaderAge,
              leaderGender = details.leaderGender,
              adults = details.adults,
              children = details.children,
              handyman = details.handyman,
              travelDate = details.travelDate,
              endDate = lastDay details,
              departureTime = details.departureTime,
              returnTime = details.returnTime,
              returnDeadline = Picnic.homeByTime settings,
              startPoint = details.startPoint,
              spot = details.spot,
              destinationDistrict = details.destinationDistrict,
              routeOut = details.routeOut,
              routeBack = details.routeBack,
              emergencyContact = details.emergencyContact
            }
    }

-- | The history is only ever added to. It must not hold citizens' personal data
-- beyond their internal id. Where the city has switched events off, only the events
-- the application's state is worked out from are kept.
recordEvent :: PermitFlow m r => PermitApplication -> DAE.ActorType -> Text -> Maybe Text -> Text -> Maybe Text -> m ()
recordEvent application actorType actorId actorName action reason = do
  settings <- settingsFor application.merchantOperatingCityId application.permitType
  recordEventWith settings application actorType actorId actorName action reason

recordEventWith :: PermitFlow m r => PermitSettings -> PermitApplication -> DAE.ActorType -> Text -> Maybe Text -> Text -> Maybe Text -> m ()
recordEventWith settings application actorType actorId actorName action reason =
  when (action `elem` History.stateActions || fromMaybe True settings.config.recordEvents) $ do
    eventId <- generateGUID
    now <- getCurrentTime
    QEvent.create
      ApplicationEvent
        { id = eventId,
          entityType = DRR.PERMIT_APPLICATION,
          entityId = application.id.getId,
          eventType = action,
          actorType,
          actorId,
          actorName,
          reason,
          merchantId = application.merchantId,
          merchantOperatingCityId = application.merchantOperatingCityId,
          createdAt = now,
          updatedAt = now
        }

-- | Oldest first.
findEvents :: PermitFlow m r => Id PermitApplication -> m [ApplicationEvent]
findEvents applicationId = QEvent.findAllByEntityTypeAndEntityId Nothing Nothing DRR.PERMIT_APPLICATION applicationId.getId

wasOpenedForReview :: PermitFlow m r => Id PermitApplication -> m Bool
wasOpenedForReview applicationId = History.openedSinceSubmission <$> findEvents applicationId

-- | The review the application now waits for: the District Transport Officer's, then the DC's.
openReview :: PermitFlow m r => PermitApplication -> DRR.RequestType -> m ()
openReview application requestType = do
  requestId <- generateGUID
  now <- getCurrentTime
  QReview.create
    DRR.ReviewRequest
      { id = requestId,
        requestType,
        entityType = DRR.PERMIT_APPLICATION,
        entityId = application.id.getId,
        rcNo = Nothing,
        requestStatus = DRR.IN_PROGRESS,
        reviewerId = Nothing,
        documentDetails = Nothing,
        merchantId = application.merchantId,
        merchantOperatingCityId = application.merchantOperatingCityId,
        createdAt = now,
        updatedAt = now
      }

-- | Ends the review in progress, if there is one.
closeReview :: PermitFlow m r => PermitApplication -> DRR.RequestStatus -> Maybe Text -> m ()
closeReview application status reviewerId =
  QReview.closeInProgressByEntity application.id.getId DRR.PERMIT_APPLICATION status (Id <$> reviewerId)
