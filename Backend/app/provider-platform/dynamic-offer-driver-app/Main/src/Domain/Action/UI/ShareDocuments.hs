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
import Kernel.External.Encryption (decrypt)
import qualified Kernel.External.Ticket.Interface.Types as Ticket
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

uploadPollMilliSeconds :: Int
uploadPollMilliSeconds = 500

-- Files are stored in the background after their upload calls return, all at the same time, so a message waits this long in total for its files and not for each one.
uploadWaitSeconds :: Kernel.Prelude.NominalDiffTime
uploadWaitSeconds = 15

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
  deadline <- addUTCTime uploadWaitSeconds <$> getCurrentTime
  forM_ req.mediaFileIds $ waitForOwnFile (driverId, merchantId) deadline
  issueReport <- getOrCreateIssueReport (driverId, merchantId, merchantOpCityId) category
  when (issueReport.status `elem` [Issue.RESOLVED, Issue.CLOSED]) $ reopenIssueReport (driverId, merchantId, merchantOpCityId) issueReport
  message <-
    IssueAction.createDeliveredChatMessage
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
-- A report whose ticket could not be created gets it here before a message is sent, as the driver keeps using that report.
getOrCreateIssueReport ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
  ) ->
  DIssueCategory.IssueCategory ->
  Environment.Flow DIssueReport.IssueReport
getOrCreateIssueReport (driverId, merchantId, merchantOpCityId) category =
  findExisting >>= \case
    Just issueReport | hasTicket issueReport -> pure issueReport
    _ ->
      Redis.withWaitAndLockRedis ("ShareDocuments:Create:DriverId-" <> driverId.getId) 60 50000 $ do
        issueReport <- findExisting >>= maybe createReport pure
        if hasTicket issueReport
          then pure issueReport
          else createMissingTicket (driverId, merchantId, merchantOpCityId) category issueReport
  where
    findExisting = QIssueReport.findFirstByPersonAndCategory (Kernel.Types.Id.cast driverId) category.id

    hasTicket issueReport = isJust issueReport.ticketId

    createReport = do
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
              triggerNotification = Nothing,
              bookingId = Nothing
            }
          AUI.driverIssueHandle
          Issue.DRIVER
          Nothing
          Nothing
      QIssueReport.findById created.issueReportId >>= fromMaybeM (InternalError $ "Issue report not found after create: " <> created.issueReportId.getId)

-- Creates the ticket again for a report that has none. It sends the thread id, external id and form fields of the first try,
-- so a ticket that Xyne did open on that try is not opened twice. If it fails again the driver gets an error and the message is not saved.
createMissingTicket ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
  ) ->
  DIssueCategory.IssueCategory ->
  DIssueReport.IssueReport ->
  Environment.Flow DIssueReport.IssueReport
createMissingTicket (driverId, merchantId, merchantOpCityId) category issueReport = do
  person <- AUI.driverIssueHandle.findPersonById (Kernel.Types.Id.cast driverId) >>= fromMaybeM (PersonNotFound driverId.getId)
  merchantConfig <- AUI.driverIssueHandle.findMerchantConfig issueMerchantId issueMerchantOpCityId (Just person.id)
  phoneNo <- mapM decrypt person.mobileNumber
  let ticketReq = IssueAction.issueTicketReq issueReport category.category (Just category) person phoneNo merchantConfig Issue.DRIVER (IssueAction.xyneDescriptionExternalId issueReport.id)
  withTryCatch "createTicket:shareDocuments" (AUI.driverIssueHandle.createTicket issueMerchantId issueMerchantOpCityId ticketReq) >>= \case
    Left err -> do
      logError $ "Could not create the ticket of issue report " <> issueReport.id.getId <> ": " <> show err
      throwError (InternalError "Could not send the message to support, please try again")
    Right (ticket, _) -> do
      QIssueReport.updateTicketIds issueReport.id ticket.ticketId Nothing ticket.ticketDisplayId
      pure (issueReport :: DIssueReport.IssueReport) {DIssueReport.ticketId = Just ticket.ticketId, DIssueReport.ticketDisplayId = ticket.ticketDisplayId}
  where
    issueMerchantId = Kernel.Types.Id.cast merchantId
    issueMerchantOpCityId = Kernel.Types.Id.cast merchantOpCityId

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
  Kernel.Prelude.UTCTime ->
  Kernel.Types.Id.Id DMediaFile.MediaFile ->
  Environment.Flow ()
waitForOwnFile (driverId, merchantId) deadline fileId = do
  mediaFile <- findFile
  filePath <- fromMaybeM (InvalidRequest "File has no stored path") mediaFile.s3FilePath
  isOwn <- IssueAction.mayFetchMedia (Kernel.Types.Id.cast driverId, Kernel.Types.Id.cast merchantId) AUI.driverIssueHandle filePath
  unless isOwn $ throwError (InvalidRequest "This file does not belong to the driver")
  waitUntilStored mediaFile
  where
    findFile = QMediaFile.findById fileId >>= fromMaybeM (InvalidRequest $ "File not found: " <> fileId.getId)

    waitUntilStored :: DMediaFile.MediaFile -> Environment.Flow ()
    waitUntilStored mediaFile = do
      now <- getCurrentTime
      case mediaFile.status of
        Just DMediaFile.COMPLETED -> pure ()
        Just DMediaFile.PENDING | now < deadline -> do
          threadDelayMilliSec (Milliseconds uploadPollMilliSeconds)
          findFile >>= waitUntilStored
        _ -> throwError (InvalidRequest "File upload did not complete, please upload it again")
