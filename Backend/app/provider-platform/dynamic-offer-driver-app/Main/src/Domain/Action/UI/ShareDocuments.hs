module Domain.Action.UI.ShareDocuments
  ( getDriverShareDocuments,
    postDriverShareDocumentsMessage,
  )
where

import qualified API.Types.UI.ShareDocuments
import qualified API.UI.Issue as AUI
import qualified Data.Text as T
import qualified Domain.Types.Merchant
import qualified Domain.Types.MerchantOperatingCity
import qualified Domain.Types.Person
import qualified Environment
import EulerHS.Prelude hiding (id)
import qualified IssueManagement.Common as Issue
import qualified IssueManagement.Common.UI.Issue as IssueUI
import qualified IssueManagement.Domain.Action.UI.Issue as IssueAction
import qualified IssueManagement.Domain.Types.Issue.IssueCategory as DIssueCategory
import qualified IssueManagement.Domain.Types.Issue.IssueReport as DIssueReport
import qualified IssueManagement.Domain.Types.MediaFile as DMediaFile
import qualified IssueManagement.Storage.CachedQueries.Issue.IssueCategory as CQIssueCategory
import qualified IssueManagement.Storage.Queries.Issue.IssueReport as QIssueReport
import qualified IssueManagement.Storage.Queries.MediaFile as QMediaFile
import Kernel.External.Types (Language (ENGLISH))
import qualified Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import qualified Kernel.Types.Id
import Kernel.Utils.Common
import Storage.Beam.IssueManagement ()
import Tools.Error

maxFilesPerMessage :: Int
maxFilesPerMessage = 10

maxMessageLength :: Int
maxMessageLength = 5000

-- A file is stored in the background after its upload call returns, so a message sent right after it waits this long for the store to finish.
uploadPollMilliSeconds :: Int
uploadPollMilliSeconds = 500

uploadPollAttempts :: Int
uploadPollAttempts = 30

getDriverShareDocuments ::
  ( ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
      Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
    ) ->
    Environment.Flow API.Types.UI.ShareDocuments.ShareDocumentsRes
  )
getDriverShareDocuments (mbDriverId, merchantId, merchantOpCityId) = do
  driverId <- fromMaybeM (PersonNotFound "driver id not present in token") mbDriverId
  mbCategory <- findShareDocumentsCategory merchantId merchantOpCityId
  mbIssueReport <- fmap join . forM mbCategory $ \category -> QIssueReport.findFirstByPersonAndCategory (Kernel.Types.Id.cast driverId) category.id
  pure
    API.Types.UI.ShareDocuments.ShareDocumentsRes
      { enabled = isJust mbCategory,
        issueReportId = (.id) <$> mbIssueReport,
        status = (.status) <$> mbIssueReport
      }

postDriverShareDocumentsMessage ::
  ( ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
      Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
    ) ->
    API.Types.UI.ShareDocuments.ShareDocumentsMessageReq ->
    Environment.Flow API.Types.UI.ShareDocuments.ShareDocumentsMessageRes
  )
postDriverShareDocumentsMessage (mbDriverId, merchantId, merchantOpCityId) req = do
  driverId <- fromMaybeM (PersonNotFound "driver id not present in token") mbDriverId
  let text = maybe "" T.strip req.text
  when (T.null text && null req.mediaFileIds) $ throwError (InvalidRequest "A message needs text or a file")
  when (T.length text > maxMessageLength) $
    throwError (InvalidRequest $ "Message cannot exceed " <> show maxMessageLength <> " characters")
  when (length req.mediaFileIds > maxFilesPerMessage) $
    throwError (InvalidRequest $ "A message cannot have more than " <> show maxFilesPerMessage <> " files")
  category <- findShareDocumentsCategory merchantId merchantOpCityId >>= fromMaybeM (InvalidRequest "Sharing documents is not enabled in this city")
  forM_ req.mediaFileIds $ waitForOwnFile (driverId, merchantId)
  issueReport <- getOrCreateIssueReport (driverId, merchantId) category
  when (issueReport.status `elem` [Issue.RESOLVED, Issue.CLOSED]) $ reopenIssueReport (driverId, merchantId, merchantOpCityId) issueReport
  message <-
    IssueAction.createChatMessage
      (Kernel.Types.Id.cast driverId)
      issueReport.id
      Issue.DRIVER
      AUI.driverIssueHandle
      IssueUI.CreateChatMessageReq
        { text,
          mediaFileIds = if null req.mediaFileIds then Nothing else Just req.mediaFileIds
        }
  pure API.Types.UI.ShareDocuments.ShareDocumentsMessageRes {issueReportId = issueReport.id, message}

-- The city's document category. There is none when the city does not use Xyne for its tickets, because the messages of a chat are sent to Xyne only.
findShareDocumentsCategory ::
  Kernel.Types.Id.Id Domain.Types.Merchant.Merchant ->
  Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity ->
  Environment.Flow (Maybe DIssueCategory.IssueCategory)
findShareDocumentsCategory merchantId merchantOpCityId = do
  usesXyne <- AUI.isXyneTicketService (Kernel.Types.Id.cast merchantId) (Kernel.Types.Id.cast merchantOpCityId)
  if usesXyne
    then find IssueAction.isShareDocumentsCategory . map fst <$> CQIssueCategory.findAllActiveByMerchantOpCityIdAndLanguage (Kernel.Types.Id.cast merchantOpCityId) ENGLISH Issue.DRIVER
    else pure Nothing

-- One report per driver. Its id is the thread id on Xyne, so all the messages sent to it land on the same ticket.
getOrCreateIssueReport ::
  (Kernel.Types.Id.Id Domain.Types.Person.Person, Kernel.Types.Id.Id Domain.Types.Merchant.Merchant) ->
  DIssueCategory.IssueCategory ->
  Environment.Flow DIssueReport.IssueReport
getOrCreateIssueReport (driverId, merchantId) category =
  findExisting >>= \case
    Just issueReport -> pure issueReport
    Nothing ->
      Redis.withWaitAndLockRedis ("ShareDocuments:Create:DriverId-" <> driverId.getId) 60 50000 $
        findExisting >>= \case
          Just issueReport -> pure issueReport
          Nothing -> do
            created <-
              IssueAction.createIssueReport
                (Kernel.Types.Id.cast driverId, Kernel.Types.Id.cast merchantId)
                Nothing
                IssueUI.IssueReportReq
                  { rideId = Nothing,
                    mediaFiles = [],
                    optionId = Nothing,
                    categoryId = Just category.id,
                    description = category.category,
                    chats = Nothing,
                    createTicket = Just True,
                    isFeedback = Nothing,
                    ticketBookingId = Nothing,
                    categoryName = Nothing,
                    subCategoryName = Nothing,
                    botLabel = Nothing,
                    triggerNotification = Nothing
                  }
                AUI.driverIssueHandle
                Issue.DRIVER
                Nothing
                Nothing
            QIssueReport.findById created.issueReportId >>= fromMaybeM (InternalError $ "Issue report not found after create: " <> created.issueReportId.getId)
  where
    findExisting = QIssueReport.findFirstByPersonAndCategory (Kernel.Types.Id.cast driverId) category.id

reopenIssueReport ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
  ) ->
  DIssueReport.IssueReport ->
  Environment.Flow ()
reopenIssueReport (driverId, merchantId, merchantOpCityId) issueReport =
  void $
    IssueAction.updateIssueStatus
      (Kernel.Types.Id.cast driverId, Kernel.Types.Id.cast merchantId, Kernel.Types.Id.cast merchantOpCityId)
      issueReport.id
      Nothing
      IssueUI.IssueStatusUpdateReq {status = Issue.REOPENED, customerResponse = Nothing, customerRating = Nothing}
      AUI.driverIssueHandle
      Issue.DRIVER

-- Only a file this driver uploaded can be sent. The row is read without the cache, which could keep it as pending after it is stored.
waitForOwnFile ::
  (Kernel.Types.Id.Id Domain.Types.Person.Person, Kernel.Types.Id.Id Domain.Types.Merchant.Merchant) ->
  Kernel.Types.Id.Id DMediaFile.MediaFile ->
  Environment.Flow ()
waitForOwnFile (driverId, merchantId) fileId = do
  mediaFile <- findFile
  filePath <- fromMaybeM (InvalidRequest "File has no stored path") mediaFile.s3FilePath
  isOwn <- IssueAction.mayFetchMedia (Kernel.Types.Id.cast driverId, Kernel.Types.Id.cast merchantId) AUI.driverIssueHandle filePath
  unless isOwn $ throwError (InvalidRequest "This file does not belong to the driver")
  waitUntilStored uploadPollAttempts mediaFile
  where
    findFile = QMediaFile.findById fileId >>= fromMaybeM (InvalidRequest $ "File not found: " <> fileId.getId)

    waitUntilStored :: Int -> DMediaFile.MediaFile -> Environment.Flow ()
    waitUntilStored attemptsLeft mediaFile
      | mediaFile.status == Just DMediaFile.COMPLETED = pure ()
      | mediaFile.status == Just DMediaFile.FAILED || attemptsLeft <= 0 = throwError (InvalidRequest "File upload did not complete, please upload it again")
      | otherwise = do
        threadDelayMilliSec (Milliseconds uploadPollMilliSeconds)
        findFile >>= waitUntilStored (attemptsLeft - 1)
