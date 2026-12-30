-- | A driver's payment dispute: the customer of a completed cash ride paid less than the fare, or more (so support
--   can refund the customer). The amount received says which. The driver sends it and a base64 screenshot of the
--   payment. Grid checks the screenshot
--   against the ride; if it passes, or Grid could not run, a ticket is raised under the option the app sent
--   (the one the driver came from) with the screenshot attached. If Grid rejects it, the driver gets the reason and
--   can try again, up to the city's 'maxRejectedTries' times per ride.
--
--   Races: everything from the "already raised" check to the ticket runs under one lock per ride, so two
--   submissions for a ride (a double tap, a retry after a timeout) can't both raise a ticket or both use the
--   last try. A screenshot is claimed for one ride atomically before its ticket, so the same image can't
--   raise tickets on two rides at once.
module Domain.Action.UI.PaymentDispute
  ( postDriverRidePaymentDispute,
    RideFacts (..),
    rideFacts,
    ownRide,
    eligibleRide,
    instrumentPaidOnline,
    disputeAmountValid,
    isDisputeReport,
    defaultMaxRejectedTries,
    defaultDisputeWindow,
    maxRejectedTries,
    disputeWindow,
    triesLeft,
  )
where

import qualified API.Types.UI.PaymentDispute as API
import qualified API.UI.Issue as AUI
import qualified AWS.S3 as S3
import qualified Crypto.Hash as Hash
import qualified Data.ByteString as BS
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import qualified Domain.Types.Booking as DBooking
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.MerchantPaymentMethod as DMPM
import Domain.Types.PaymentDispute (PaymentDisputeReq (..))
import qualified Domain.Types.Person as DP
import qualified Domain.Types.Ride as DRide
import Domain.Types.TranslationKey (storedText, translatedTextWithFallback)
import qualified Domain.Types.TranslationKeys as TK
import qualified Domain.Types.TransporterConfig as DTC
import Environment
import qualified IssueManagement.Common as Issue
import qualified IssueManagement.Common.UI.Issue as IssueUI
import qualified IssueManagement.Domain.Action.UI.Issue as IssueAction
import qualified IssueManagement.Domain.Types.Issue.IssueOption as DIO
import qualified IssueManagement.Domain.Types.Issue.IssueReport as DIR
import qualified IssueManagement.Domain.Types.MediaFile as DMF
import qualified IssueManagement.Storage.CachedQueries.Issue.IssueOption as CQIO
import qualified IssueManagement.Storage.Queries.Issue.IssueReport as QIR
import qualified IssueManagement.Storage.Queries.MediaFile as QMF
import IssueManagement.Tools.Error (IssueOptionError (IssueOptionDoesNotExist))
import qualified Kernel.External.Grid.Types as Grid
import Kernel.External.Types (Language (ENGLISH))
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import SharedLogic.PaymentDisputeVerification
import Storage.Beam.IssueManagement ()
import qualified Storage.CachedQueries.Translations as CQTranslations
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import qualified Storage.Queries.Booking as QBooking
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.Ride as QRide
import Tools.Error
import qualified Tools.Grid as TGrid

-- * Limits

-- | A dispute can be raised for a ride that ended this long ago at most, when the city sets no
--   'paymentDisputeWindow'. The window is also how long a ride's rejected tries, a used screenshot and the
--   "already raised" marker are remembered: no longer than the ride stays disputable.
defaultDisputeWindow :: Seconds
defaultDisputeWindow = Seconds (7 * 24 * 60 * 60)

-- | Rejected screenshots allowed per ride, when the city sets no 'paymentDisputeMaxTries'. A Grid outage, a
--   file that isn't an image and a refused request use none.
defaultMaxRejectedTries :: Int
defaultMaxRejectedTries = 5

-- | The city's dispute window, from its TransporterConfig 'paymentDisputeWindow'.
disputeWindow :: Maybe Seconds -> Seconds
disputeWindow = fromMaybe defaultDisputeWindow

-- | The city's rejected-try limit per ride, from its TransporterConfig 'paymentDisputeMaxTries'.
maxRejectedTries :: Maybe Int -> Int
maxRejectedTries = fromMaybe defaultMaxRejectedTries

-- | Tries a ride has left. Never negative: a limit lowered below the tries a ride already used leaves none.
triesLeft :: Int -> Int -> Int
triesLeft limit used = max 0 (limit - used)

-- | Longer than the slowest submission: the Grid call (its HTTP manager times out at 30 s), the S3 upload, the
--   ticket and the Auto Check message. If it ever ran out mid-way, the "already raised" check still stops a
--   second ticket once the first exists.
lockExpirySec :: Int
lockExpirySec = 180

-- | The image size limit when the city sets no document size limit.
defaultDocLimitMB :: Int
defaultDocLimitMB = 10

-- * Redis keys

-- | One lock per ride for its payment report, so two submissions can't both pass the "already raised" check.
lockKey :: Id DRide.Ride -> Text
lockKey rideId = "PaymentDispute:Lock:" <> rideId.getId

-- | The number of rejected screenshots for a ride.
triesKey :: Id DRide.Ride -> Text
triesKey rideId = "PaymentDispute:RejectedTries:" <> rideId.getId

-- | Set once a ride's ticket exists. The issue reports are the record; this only answers quickly.
raisedKey :: Id DRide.Ride -> Text
raisedKey rideId = "PaymentDispute:Raised:" <> rideId.getId

-- | The ride a driver's screenshot was used for, by the SHA-256 of its base64.
imageKey :: Id DP.Person -> Text -> Text
imageKey driverId imageHash = "PaymentDispute:Image:" <> driverId.getId <> ":" <> imageHash

-- * The endpoint

postDriverRidePaymentDispute ::
  (Maybe (Id DP.Person), Id DM.Merchant, Id DMOC.MerchantOperatingCity) ->
  Id DRide.Ride ->
  PaymentDisputeReq ->
  Flow API.PaymentDisputeRes
postDriverRidePaymentDispute (mbDriverId, merchantId, _) rideId req = do
  driverId <- mbDriverId & fromMaybeM (PersonNotFound "No person id")
  -- Only a Xyne city's agent gets the Auto Check message (amounts, PASSED or NOT RUN); another desk would get a
  -- ticket that reads like a plain note, so the feature is off there whatever the switch says.
  let xyneOnly cityId = do
        onXyne <- AUI.isXyneTicketService (cast merchantId) (cast cityId)
        unless onXyne $ throwError PaymentDisputeNotEnabled
  CheckedRide {ride, transporterConfig, rideEndedAt, fare} <- checkRide driverId rideId xyneOnly
  let cityId = ride.merchantOperatingCityId
  unless (disputeAmountValid fare req.amountReceived) $ throwError PaymentDisputeInvalidAmount
  let ctx =
        ScreenshotContext
          { fare,
            amountReceived = req.amountReceived,
            currency = ride.currency,
            rideEndedAt,
            timeDiffFromUtc = transporterConfig.timeDiffFromUtc
          }
  description <-
    if paidMore ctx
      then do
        -- In the driver's language: they see it in their issue chat.
        language <- driverLanguage driverId
        summary <- fromMaybe TK.paymentExcessSummaryText . storedText <$> CQTranslations.findTextByKey (Just cityId) language TK.PaymentDispute_ExcessSummary
        pure $ excessDescription summary ctx req.note
      else pure $ ticketDescription ctx req.note
  -- The ticket body goes through the shared issue checks (no NUL, at most 5000 characters). Checked now, so
  -- a note they refuse fails before Grid runs, not after.
  IssueAction.validateIssueDescription description
  -- Checked before Grid too, so a bad option id spends no Grid call and no try.
  option <- findDisputeOption cityId req.optionId
  Redis.whenWithLockRedisAndReturnValue (lockKey rideId) lockExpirySec (disputeUnderLock driverId merchantId cityId transporterConfig ride ctx description option req.image)
    >>= either (const $ throwError PaymentDisputeInProgress) pure

-- | Paid less (above zero, below the fare) or paid more (above the fare). The fare alone counts: no offer, no tip.
disputeAmountValid :: HighPrecMoney -> HighPrecMoney -> Bool
disputeAmountValid fare amountReceived = amountReceived > 0 && amountReceived /= fare

-- * Ride checks

-- | A ride a payment report is raised on, once 'checkRide' passed it.
data CheckedRide = CheckedRide
  { ride :: DRide.Ride,
    transporterConfig :: DTC.TransporterConfig,
    rideEndedAt :: UTCTime,
    fare :: HighPrecMoney
  }

-- | The checks every payment report on a ride runs, in the order the driver is refused: the driver's own ride, the
--   city's 'enablePartialPaymentDispute' switch, then @cityCheck@ (the report's own condition on the city), a
--   completed ride within the city's window, and not paid online. The ride's city, not the driver's current one,
--   decides: its config, option and ticket are the ride's.
checkRide :: Id DP.Person -> Id DRide.Ride -> (Id DMOC.MerchantOperatingCity -> Flow ()) -> Flow CheckedRide
checkRide driverId rideId cityCheck = do
  ride <- QRide.findById rideId >>= fromMaybeM (RideNotFound rideId.getId)
  let facts = rideFacts ride
  -- Another driver's ride looks like no ride, so a ride id never tells who drove it.
  unless (ownRide driverId facts) $ throwError (RideNotFound rideId.getId)
  let cityId = ride.merchantOperatingCityId
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = cityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound cityId.getId)
  when (transporterConfig.enablePartialPaymentDispute == Just False) $ throwError PaymentDisputeNotEnabled
  cityCheck cityId
  now <- getCurrentTime
  (rideEndedAt, fare) <- either (throwError . PaymentDisputeRideNotEligible) pure $ eligibleRide now (disputeWindow transporterConfig.paymentDisputeWindow) facts
  booking <- QBooking.findById ride.bookingId >>= fromMaybeM (BookingNotFound ride.bookingId.getId)
  when (paidOnline booking) $ throwError (PaymentDisputeRideNotEligible RidePaidOnline)
  pure CheckedRide {ride, transporterConfig, rideEndedAt, fare}

-- | What the ride checks read from a ride.
data RideFacts = RideFacts
  { driverId :: Id DP.Person,
    status :: DRide.RideStatus,
    tripEndTime :: Maybe UTCTime,
    fare :: Maybe HighPrecMoney
  }

rideFacts :: DRide.Ride -> RideFacts
rideFacts ride = RideFacts {driverId = ride.driverId, status = ride.status, tripEndTime = ride.tripEndTime, fare = ride.fare}

ownRide :: Id DP.Person -> RideFacts -> Bool
ownRide driverId facts = facts.driverId == driverId

-- | A ride that can take a payment report: completed, with an end time and a fare, and ended within @window@.
--   Gives its end time and fare.
eligibleRide :: UTCTime -> Seconds -> RideFacts -> Either PaymentDisputeIneligibility (UTCTime, HighPrecMoney)
eligibleRide now window facts = do
  unless (facts.status == DRide.COMPLETED) $ Left RideNotCompleted
  endedAt <- maybe (Left RideNotCompleted) Right facts.tripEndTime
  fare <- maybe (Left RideNotCompleted) Right facts.fare
  when (diffUTCTime now endedAt > secondsToNominalDiffTime window) $ Left DisputeWindowOver
  pure (endedAt, fare)

-- | Only a booking that records an online instrument was paid online; cash and booth payments go to the driver.
--   No instrument counts as cash: ride.onlinePayment is the merchant's flag copied onto every ride, not how this
--   ride was paid, so it can't refuse a cash ride. An online ride that slips through is still checked by Grid and
--   the agent.
instrumentPaidOnline :: Maybe DMPM.PaymentInstrument -> Bool
instrumentPaidOnline = maybe False DMPM.isOnlinePaymentInstrument

paidOnline :: DBooking.Booking -> Bool
paidOnline booking = instrumentPaidOnline booking.paymentInstrument

-- | The option the app sent, if the ticket can be filed under it: an active option of the ride's city, with a
--   category. Anything else is the same error, before Grid runs. Which option it is isn't checked: the app sends
--   the one the driver came from, and a wrong one only files the ticket in another queue.
findDisputeOption :: Id DMOC.MerchantOperatingCity -> Id DIO.IssueOption -> Flow DIO.IssueOption
findDisputeOption cityId optionId =
  CQIO.findById optionId Issue.DRIVER >>= \case
    Just option
      | option.isActive && option.merchantOperatingCityId == cast cityId && isJust option.issueCategoryId -> pure option
    _ -> throwError $ IssueOptionDoesNotExist optionId.getId

disputeUnderLock ::
  Id DP.Person ->
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  DTC.TransporterConfig ->
  DRide.Ride ->
  ScreenshotContext ->
  Text ->
  DIO.IssueOption ->
  Text ->
  Flow API.PaymentDisputeRes
disputeUnderLock driverId merchantId cityId transporterConfig ride ctx description option rawImage = do
  alreadyRaised <- disputeAlreadyRaised driverId ride.id option
  when alreadyRaised $ throwError PaymentDisputeAlreadyRaised
  let maxTries = maxRejectedTries transporterConfig.paymentDisputeMaxTries
      window = disputeWindow transporterConfig.paymentDisputeWindow
  rejectedTries <- fromMaybe 0 <$> Redis.get @Int (triesKey ride.id)
  when (rejectedTries >= maxTries) $ throwError PaymentDisputeTryLimitReached
  mbGridCfg <- TGrid.getGridCfg merchantId cityId
  let logCtx = "rideId=" <> ride.id.getId <> ", driverId=" <> driverId.getId
  case mkScreenshotImage (imageLimitBytes transporterConfig mbGridCfg) rawImage of
    -- Not a judgment on the payment, so no try is used.
    Left err -> do
      logInfo $ "Payment dispute screenshot refused: " <> logCtx <> ", reason=" <> err
      rejected driverId cityId TK.BadImage (triesLeft maxTries rejectedTries)
    Right image -> do
      let imageHash = sha256Hex image.base64Data
      usedFor <- Redis.get @Text (imageKey driverId imageHash)
      if maybe False (/= ride.id.getId) usedFor
        then rejectCounting maxTries window driverId cityId ride.id logCtx TK.ImageReused
        else do
          result <- maybe (pure $ NotRun "Grid is not configured for the city") (\cfg -> checkScreenshot cfg ctx image) mbGridCfg
          case ticketCheck result of
            Left reason -> rejectCounting maxTries window driverId cityId ride.id logCtx reason
            Right check -> do
              case check of
                CheckNotRun why -> logWarning $ "Payment dispute screenshot not checked: " <> logCtx <> ", reason=" <> why
                CheckPassed _ -> logInfo $ "Payment dispute screenshot passed: " <> logCtx
              claimImage window driverId ride.id imageHash >>= \case
                Nothing -> rejectCounting maxTries window driverId cityId ride.id logCtx TK.ImageReused
                Just claimedNow ->
                  raiseTicket driverId merchantId transporterConfig ride ctx description option image check
                    `onException` when claimedNow (releaseClaim driverId ride.id option imageHash logCtx)

-- | After a failed ticket, gives the screenshot back so the driver can send it again, unless the ride has a
--   dispute ticket anyway (a step after the ticket service took it failed): then the screenshot stays this
--   ride's, so no other ride can raise a ticket with it. A failure here is logged, keeping the claim, and the
--   ticket's own error goes back to the driver.
releaseClaim :: Id DP.Person -> Id DRide.Ride -> DIO.IssueOption -> Text -> Text -> Flow ()
releaseClaim driverId rideId option imageHash logCtx =
  withTryCatch "paymentDispute:releaseClaim" release >>= \case
    Left err -> logError $ "Payment dispute: could not give the screenshot back: " <> logCtx <> ", error=" <> show err
    Right () -> pure ()
  where
    release = do
      ticketed <- disputeAlreadyRaised driverId rideId option
      if ticketed
        then logWarning $ "Payment dispute: failed after the ticket was raised, screenshot kept for the ride: " <> logCtx
        else Redis.del (imageKey driverId imageHash)

-- | Whether this driver already has a payment report on the ride: a dispute raised here (it has 'aiCheckField'),
--   or a report under the option the app sent, raised from Help → Fare. A ride gets one claim about its payment,
--   so a paid-less dispute refuses a paid-more one and the other way round.
disputeAlreadyRaised :: Id DP.Person -> Id DRide.Ride -> DIO.IssueOption -> Flow Bool
disputeAlreadyRaised driverId rideId option = do
  marked <- isJust <$> Redis.get @Bool (raisedKey rideId)
  if marked
    then pure True
    else any isDispute <$> QIR.findAllByPersonAndRideId (cast driverId) (cast rideId)
  where
    -- A report with no ticket reached no agent (its withdrawal may have failed), so it doesn't count.
    isDispute report =
      isJust report.ticketId
        && (report.optionId == Just option.id || isDisputeReport report.ticketFormFields)

-- | The smallest of the city's document limit, the issue media limit (the ticket's upload) and Grid's own.
imageLimitBytes :: DTC.TransporterConfig -> Maybe Grid.GridCfg -> Int
imageLimitBytes transporterConfig mbGridCfg =
  minimum (docLimitBytes : transporterConfig.mediaFileSizeUpperLimit : maybeToList (mbGridCfg >>= (.maxImageBytes)))
  where
    docLimitBytes = fromMaybe defaultDocLimitMB transporterConfig.maxAllowedDocSizeInMB * 1024 * 1024

sha256Hex :: Text -> Text
sha256Hex t = show (Hash.hashWith Hash.SHA256 (encodeUtf8 t :: BS.ByteString))

-- | Claims the screenshot for this ride: Just True when this call claimed it, Just False when it was already
--   this ride's, Nothing when another ride has it. Atomic, so two rides can't both claim one image.
claimImage :: Seconds -> Id DP.Person -> Id DRide.Ride -> Text -> Flow (Maybe Bool)
claimImage window driverId rideId imageHash = do
  let key = imageKey driverId imageHash
  claimed <- Redis.setNxExpire key window.getSeconds rideId.getId
  if claimed
    then pure (Just True)
    else
      Redis.get @Text key <&> \case
        Just owner | owner /= rideId.getId -> Nothing
        -- this ride's, or the claim expired in between: either way the image is free for this ride
        _ -> Just False

-- | A rejected screenshot: uses one of the ride's tries, out of the city's limit, kept for the city's window.
rejectCounting :: Int -> Seconds -> Id DP.Person -> Id DMOC.MerchantOperatingCity -> Id DRide.Ride -> Text -> TK.PaymentDisputeReason -> Flow API.PaymentDisputeRes
rejectCounting maxTries window driverId cityId rideId logCtx reason = do
  used <- Redis.incr Redis.StrictCounter (triesKey rideId)
  Redis.expire (triesKey rideId) window.getSeconds
  logInfo $ "Payment dispute screenshot rejected: " <> logCtx <> ", reason=" <> show reason <> ", rejectedTries=" <> show used
  rejected driverId cityId reason (triesLeft maxTries (fromInteger used))

rejected :: Id DP.Person -> Id DMOC.MerchantOperatingCity -> TK.PaymentDisputeReason -> Int -> Flow API.PaymentDisputeRes
rejected driverId cityId reason remaining = do
  language <- driverLanguage driverId
  reasonText <- translatedTextWithFallback (TK.paymentDisputeReasonText reason) <$> CQTranslations.findTextByKey (Just cityId) language (TK.PaymentDispute_Reason reason)
  pure
    API.PaymentDisputeRes
      { verdict = API.REJECTED,
        reason = Just reasonText,
        issueReportId = Nothing,
        triesLeft = Just (max 0 remaining)
      }

-- | The driver's app language; English when none is set.
driverLanguage :: Id DP.Person -> Flow Language
driverLanguage driverId = maybe ENGLISH (fromMaybe ENGLISH . (.language)) <$> QPerson.findById driverId

-- | Uploads the screenshot, raises the ticket, then adds what only the agent sees. The ticket is the result: a
--   failure after the ticket service took it is logged and the driver still gets TICKET_CREATED.
raiseTicket ::
  Id DP.Person ->
  Id DM.Merchant ->
  DTC.TransporterConfig ->
  DRide.Ride ->
  ScreenshotContext ->
  Text ->
  DIO.IssueOption ->
  Grid.GridImage ->
  TicketCheck ->
  Flow API.PaymentDisputeRes
raiseTicket driverId merchantId transporterConfig ride ctx description option image check = do
  mediaFileId <- uploadScreenshot driverId transporterConfig image
  let issueReq =
        IssueUI.IssueReportReq
          { rideId = Just (cast ride.id),
            mediaFiles = [mediaFileId],
            optionId = Just option.id,
            categoryId = option.issueCategoryId,
            description,
            chats = Nothing,
            createTicket = Just True,
            isFeedback = Nothing,
            ticketBookingId = Nothing,
            bookingId = Nothing,
            categoryName = Nothing,
            subCategoryName = Nothing,
            botLabel = Nothing,
            triggerNotification = Nothing
          }
  -- The ride lock and the "already raised" check keep a dispute from being raised twice.
  report <- createTicketedReport "Payment dispute" driverId merchantId ride.id issueReq
  let issueReportId = report.id
      logCtx = "rideId=" <> ride.id.getId <> ", issueReportId=" <> issueReportId.getId
  bestEffort logCtx "mark the ride" $ Redis.setExp (raisedKey ride.id) True (disputeWindow transporterConfig.paymentDisputeWindow).getSeconds
  -- Two separate steps, so a failed field write can't keep the Auto Check message (NOT RUN's manual-check flag)
  -- from the agent.
  bestEffort logCtx "store the AI check fields" $
    -- Merged under the ticket's own fields, which win on a clash: written by the create, never replaced.
    QIR.updateTicketFormFields issueReportId (Map.union (fromMaybe Map.empty report.ticketFormFields) (aiFormFields ctx check))
  bestEffort logCtx "send the Auto Check message" $
    -- On the ticket's thread only (not in the report's chats): the driver never sees it.
    IssueAction.forwardChatToTicketServiceAs "Auto Check" report Issue.DRIVER AUI.driverIssueHandle (aiSummary ctx check) [] (Just $ autoCheckExternalId report.id)
  pure
    API.PaymentDisputeRes
      { verdict = API.TICKET_CREATED,
        reason = Nothing,
        issueReportId = Just issueReportId,
        triesLeft = Nothing
      }
  where
    bestEffort logCtx what action =
      withTryCatch ("paymentDispute:" <> what) action >>= \case
        Left err -> logError $ "Payment dispute: could not " <> what <> ": " <> logCtx <> ", error=" <> show err
        Right () -> pure ()

-- | Creates the report and its ticket through the shared issue create, without its 60 s response cache: that
--   cache is keyed without the attachments and the label, so a Help submission on the same ride, option and text
--   would share it. The shared create only logs a ticket service failure: the report is stored with no ticket and
--   nothing retries it. Answering the driver with it would leave a report no agent sees, and block the ride for
--   good. So that report is withdrawn (soft-deleted, which the "already raised" checks skip) and the request
--   fails: the driver can send it again.
createTicketedReport :: Text -> Id DP.Person -> Id DM.Merchant -> Id DRide.Ride -> IssueUI.IssueReportReq -> Flow DIR.IssueReport
createTicketedReport what driverId merchantId rideId issueReq = do
  res <- IssueAction.createIssueReportImpl Nothing (cast driverId, cast merchantId) Nothing issueReq AUI.driverIssueHandle Issue.DRIVER Nothing Nothing
  let issueReportId = res.issueReportId
      logCtx = "rideId=" <> rideId.getId <> ", issueReportId=" <> issueReportId.getId
  report <- QIR.findById issueReportId >>= fromMaybeM (InternalError $ what <> ": report not found after create: " <> logCtx)
  when (isNothing report.ticketId) $ do
    logError $ what <> ": the ticket service did not take the ticket, report withdrawn: " <> logCtx
    QIR.updateAsDeleted issueReportId
    throwError $ InternalError "Could not raise the ticket, try again later"
  logInfo $ what <> " ticket raised: " <> logCtx
  pure report

-- | Lets the ticket service drop a repeat of the Auto Check message.
autoCheckExternalId :: Id DIR.IssueReport -> Text
autoCheckExternalId reportId = "payment-dispute-check|" <> reportId.getId

-- | Stored the way issue media uploads are (the driver's issue-media folder, so the driver and the ticket can
--   open it), but from the base64 already checked. Uploaded before the media row is marked COMPLETED, and
--   synchronously: the ticket must not point at a file that isn't there.
uploadScreenshot :: Id DP.Person -> DTC.TransporterConfig -> Grid.GridImage -> Flow (Id DMF.MediaFile)
uploadScreenshot driverId transporterConfig image = do
  filePath <- S3.createFilePath "issue-media/" ("driver-" <> driverId.getId) S3.Image (extension image.mime)
  let fileUrl =
        transporterConfig.mediaFileUrlPattern
          & T.replace "<DOMAIN>" "issue"
          & T.replace "<FILE_PATH>" filePath
  S3.put (T.unpack filePath) image.base64Data
  uploaded <- IssueAction.createMediaEntry fileUrl S3.Image filePath
  QMF.updateStatusById DMF.COMPLETED uploaded.fileId
  pure uploaded.fileId
  where
    extension = \case
      Grid.ImageJpeg -> "jpg"
      Grid.ImagePng -> "png"
      Grid.ImageWebp -> "webp"

-- | A dispute raised by this endpoint: its ticket fields carry 'aiCheckField'.
isDisputeReport :: Maybe (Map.Map Text Text) -> Bool
isDisputeReport = maybe False (Map.member aiCheckField)
