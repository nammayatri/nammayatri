-- | Helpers shared by the citizen and review operations.
module Lib.Permit.Store where

import qualified Data.Aeson as A
import qualified Data.ByteString.Lazy as BSL
import qualified Data.Text.Encoding as TE
import Kernel.External.Encryption
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.Permit.Api.Types
import Lib.Permit.Config (DocumentFact (..), PermitSettings)
import Lib.Permit.Domain.Types.PermitApplication
import Lib.Permit.Domain.Types.PermitApplicationDocument
import Lib.Permit.Domain.Types.PermitApplicationEvent
import qualified Lib.Permit.History as History
import qualified Lib.Permit.Picnic.Rules as Picnic
import Lib.Permit.Picnic.Types
import Lib.Permit.Storage.Beam.BeamFlow (BeamFlow)
import qualified Lib.Permit.Storage.Queries.PermitApplication as QApplication
import qualified Lib.Permit.Storage.Queries.PermitApplicationDocument as QDocument
import qualified Lib.Permit.Storage.Queries.PermitApplicationEvent as QEvent
import Lib.Permit.Verification.Types (CheckSummary, forApplicant)

findApplication :: BeamFlow m r => Id PermitApplication -> m PermitApplication
findApplication applicationId =
  QApplication.findById applicationId >>= fromMaybeM (InvalidRequest "Application not found.")

-- | Serialises changes to one application, so it can be decided or changed only once.
withApplicationLock :: (BeamFlow m r, MonadMask m) => Id PermitApplication -> m a -> m a
withApplicationLock applicationId = withPermitLock (applicationLockKey applicationId)

-- | Runs only if no other change to the application is in progress; otherwise does nothing.
whenApplicationFree :: (BeamFlow m r, MonadMask m) => Id PermitApplication -> m () -> m ()
whenApplicationFree applicationId = Redis.whenWithLockRedis (applicationLockKey applicationId) 60

applicationLockKey :: Id PermitApplication -> Text
applicationLockKey applicationId = "permit:applicationLock:" <> applicationId.getId

withPermitLock :: (BeamFlow m r, MonadMask m) => Text -> m a -> m a
withPermitLock key action =
  Redis.whenWithLockRedisAndReturnValue key 60 action
    >>= either (const $ throwError $ InvalidRequest "Another change is in progress. Try again.") pure

encodeDetails :: PicnicDetails -> Text
encodeDetails = TE.decodeUtf8 . BSL.toStrict . A.encode

-- | The stored details for a picnic permit, as the exact JSON text and its parsed form.
loadDetails :: (BeamFlow m r, EncFlow m r) => PermitApplication -> m (Text, PicnicDetails)
loadDetails application = do
  json <- decrypt application.details
  parsed <-
    A.eitherDecodeStrict (TE.encodeUtf8 json)
      & either (const $ throwError $ InternalError $ "Unreadable details on permit application " <> application.id.getId) pure
  pure (json, parsed)

requirePicnic :: (BeamFlow m r) => PermitDetails -> m PicnicDetails
requirePicnic details = details.picnic & fromMaybeM (InvalidRequest "Picnic details are required.")

findDocuments :: BeamFlow m r => Id PermitApplication -> m [PermitApplicationDocument]
findDocuments = QDocument.findAllByApplicationId

documentFacts :: [PermitApplicationDocument] -> [DocumentFact]
documentFacts = map $ \document ->
  DocumentFact {documentType = document.documentType, validUntil = document.validUntil, lifetime = document.lifetime}

documentInfo, applicantDocumentInfo :: PermitApplicationDocument -> PermitDocumentInfo
documentInfo = documentInfoShowing identity
applicantDocumentInfo = documentInfoShowing forApplicant

documentInfoShowing :: (CheckSummary -> CheckSummary) -> PermitApplicationDocument -> PermitDocumentInfo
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
-- beyond their internal id.
recordEvent :: BeamFlow m r => Id PermitApplication -> PermitActorType -> Text -> Maybe Text -> Text -> Maybe Text -> m ()
recordEvent applicationId actorType actorId actorName action reason = do
  eventId <- generateGUID
  now <- getCurrentTime
  QEvent.create
    PermitApplicationEvent
      { id = eventId,
        applicationId,
        actorType,
        actorId,
        actorName,
        action,
        reason,
        createdAt = now,
        updatedAt = now
      }

-- | Oldest first.
findEvents :: BeamFlow m r => Id PermitApplication -> m [PermitApplicationEvent]
findEvents = QEvent.findAllByApplicationId Nothing Nothing

wasOpenedForReview :: BeamFlow m r => Id PermitApplication -> m Bool
wasOpenedForReview applicationId = History.openedSinceSubmission <$> findEvents applicationId
