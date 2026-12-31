module IssueManagement.Domain.Action.UI.Issue where

import qualified AWS.S3 as S3
import Control.Applicative ((<|>))
import qualified Data.Aeson as A
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BSL
import Data.Char (isControl)
import qualified Data.List as DL
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Lazy as TL
import qualified Data.Text.Lazy.Encoding as TLE
import Data.Time.Clock.POSIX (posixSecondsToUTCTime, utcTimeToPOSIXSeconds)
import qualified EulerHS.Language as L
import EulerHS.Prelude (withFile)
import EulerHS.Types (base64Encode)
import GHC.IO.Handle (hFileSize)
import GHC.IO.IOMode (IOMode (..))
import IssueManagement.Common as Reexport
import qualified IssueManagement.Common.UI.Issue as Common
import qualified IssueManagement.Common.XyneFormField as XyneFormField
import qualified IssueManagement.Domain.Types.Issue.ChatMessage as DCM
import qualified IssueManagement.Domain.Types.Issue.IssueApiIntegration as DAI
import qualified IssueManagement.Domain.Types.Issue.IssueCategory as D
import qualified IssueManagement.Domain.Types.Issue.IssueCategory as DIC
import qualified IssueManagement.Domain.Types.Issue.IssueConfig as D
import qualified IssueManagement.Domain.Types.Issue.IssueMessage as D
import qualified IssueManagement.Domain.Types.Issue.IssueOption as D
import qualified IssueManagement.Domain.Types.Issue.IssueReport as D
import qualified IssueManagement.Domain.Types.Issue.IssueTranslation as D
import qualified IssueManagement.Domain.Types.MediaFile as D
import IssueManagement.Storage.BeamFlow
import qualified IssueManagement.Storage.CachedQueries.Issue.IssueCategory as CQIC
import qualified IssueManagement.Storage.CachedQueries.Issue.IssueMessage as CQIM
import qualified IssueManagement.Storage.CachedQueries.Issue.IssueOption as CQIO
import qualified IssueManagement.Storage.CachedQueries.MediaFile as CQMF
import qualified IssueManagement.Storage.Queries.Issue.ChatMessage as QCM
import qualified IssueManagement.Storage.Queries.Issue.IssueApiIntegration as QAI
import qualified IssueManagement.Storage.Queries.Issue.IssueReport as QIR
import qualified IssueManagement.Storage.Queries.Issue.IssueTranslation as QIT
import qualified IssueManagement.Storage.Queries.MediaFile as QMF
import qualified IssueManagement.Tools.ApiIntegrationExecutor as Executor
import IssueManagement.Tools.Error
import qualified IssueManagement.Tools.JsonLogic as JsonLogic
import qualified IssueManagement.Tools.LookupGuard as LookupGuard
import qualified Kernel.Beam.Functions as B
import Kernel.External.Encryption (DbHash, decrypt)
import qualified Kernel.External.Ticket.Interface.Types as TIT
import qualified Kernel.External.Ticket.Interface.XyneSpaces as XyneTicket
import qualified Kernel.External.Ticket.Types as TicketTypes
import Kernel.External.Types (Language (..))
import Kernel.Prelude
import Kernel.Storage.Esqueleto.Config (EsqDBReplicaFlow)
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Tools.Metrics.CoreMetrics
import Kernel.Types.APISuccess (APISuccess (Success))
import qualified Kernel.Types.Beckn.City as Context
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified "external" Slack.Flow as Slack
import Slack.Types (SlackNotificationConfig)
import Text.Regex.TDFA (AllTextMatches (..), getAllTextMatches, (=~))

data ServiceHandle m = ServiceHandle
  { findRideById :: Id Ride -> Id Merchant -> m (Maybe Ride),
    findByBookingId :: Id Booking -> m (Maybe Booking),
    findOneByBookingId :: Id Booking -> Id Merchant -> m (Maybe Ride),
    findByMerchantId :: Id Merchant -> m (Maybe Merchant),
    findPersonById :: Id Person -> m (Maybe Person),
    findMOCityById :: Id MerchantOperatingCity -> m (Maybe MerchantOperatingCity),
    findMOCityByMerchantShortIdAndCity :: ShortId Merchant -> Context.City -> m (Maybe MerchantOperatingCity),
    getRideInfo :: Id Merchant -> Id MerchantOperatingCity -> Id Ride -> m RideInfoRes,
    -- | Create a ticket on the primary provider and (rider-app only) on the
    -- at-most-one secondary provider configured on the merchant. The returned
    -- tuple pairs the primary provider's response with the secondary's
    -- response, if that call succeeded. Driver-app returns 'Nothing' for the
    -- secondary component.
    createTicket :: Id Merchant -> Id MerchantOperatingCity -> TIT.CreateTicketReq -> m (TIT.CreateTicketResp, Maybe TIT.CreateTicketResp),
    -- | Update the primary provider's ticket (using 'req.ticketId') and, when
    -- present, best-effort update the secondary provider's mirrored ticket
    -- using its own ticketId. Pass 'Nothing' to update only the primary —
    -- that is the driver-app default and the correct choice for chat
    -- forwarding, which targets Xyne directly via 'mbUpdateTicketOnService'
    -- rather than the secondary slot.
    updateTicket :: Id Merchant -> Id MerchantOperatingCity -> Maybe Text -> TIT.UpdateTicketReq -> m TIT.UpdateTicketResp,
    kaptureGetTicket :: Maybe (Id Merchant -> Id MerchantOperatingCity -> TIT.GetTicketReq -> m [TIT.GetTicketResp]),
    getTicketStatus :: Maybe (Id Merchant -> Id MerchantOperatingCity -> TIT.SearchTicketByIdReq -> m [TIT.GetTicketStatusResp]),
    findMerchantConfig :: Id Merchant -> Id MerchantOperatingCity -> Maybe (Id Person) -> m MerchantConfig,
    mbGetRideCardInfoByRideIds :: Maybe ([Id Ride] -> m [(Id Ride, Common.IssueReportRideInfo)]),
    -- | rider-app: resolves driver-app's base URL and the driver-side merchant
    -- short id for a merchant, so InternalDriver lookups can call driver-app's
    -- /direct-dashboard tree with the same lookup token; Nothing where
    -- unsupported (driver-app itself, or a merchant without the mapping).
    mbCounterpartDashboardInfo :: Maybe (Id Merchant -> m (Maybe (BaseUrl, Text))),
    selfLookupToken :: m (Maybe Text),
    mbReportACIssue :: Maybe (BaseUrl -> Text -> Text -> m APISuccess), -- Deprecated
    mbReportIssue :: Maybe (BaseUrl -> Text -> Text -> IssueReportType -> m APISuccess),
    mbFindLatestBookingByPersonId :: Maybe (Id Person -> m (Maybe Booking)),
    mbFindRideByBookingId :: Maybe (Id Booking -> Id Merchant -> m (Maybe Ride)),
    mbSyncRide :: Maybe (Id Merchant -> Id Ride -> m ()),
    mbSendUnattendedTicketAlert :: Maybe (Text -> m ()),
    findRideByRideShortId :: Id Merchant -> ShortId Ride -> m (Maybe Ride),
    findByMobileNumberAndMerchantId :: Text -> DbHash -> Id Merchant -> m (Maybe Person),
    mbFindFRFSTicketBookingById :: Maybe (Id FRFSTicketBooking -> m (Maybe FRFSTicketBooking)),
    mbFindStationByIdWithContext :: Maybe (Id MerchantOperatingCity -> VehicleCategory -> Text -> m (Maybe Station)),
    -- | Optional hook: when a dashboard operator posts a chat message, rider-app
    -- wires this to its FCM notification helper. Driver-app currently passes
    -- @Nothing@ because live chat is not yet exposed there.
    mbSendChatNotification :: Maybe (Id Person -> ChatNotifPayload -> m ()),
    -- | Optional gate: should a customer-side chat message be forwarded to the
    -- configured ticket service as an @updateTicket@ call? Apps typically
    -- return @True@ only when the merchant's primary is XyneSpaces — Xyne
    -- appends the message on the existing thread via @threadId@, whereas
    -- Zendesk/Kapture already receive out-of-band updates from the dashboard.
    -- Returning @Nothing@ (or @Just (\_ _ -> False)@) leaves the chat write
    -- as a purely local DB row with no upstream call.
    mbShouldForwardChatToTicketService :: Maybe (Id Merchant -> Id MerchantOperatingCity -> m Bool),
    -- | Optional S3-fetch for a MediaFile. Apps with @s3Env@ in their reader
    -- wire this to 'AWS.S3.get' so the shared handler can emit a
    -- @data:@ URI on outbound ticket requests instead of relying on a hosted
    -- URL that may be authenticated (rider-app's @/v2/issue/media@). Returns
    -- @Nothing@ when the MediaFile has no @s3FilePath@ or the app doesn't
    -- support S3 fetches (e.g. Beckn IGM flow) — the shared handler then
    -- falls back to @mediaFile.url@.
    mbFetchMediaBase64 :: Maybe (D.MediaFile -> m (Maybe Text)),
    mbProbeSupportBot :: Maybe (Id Person -> Id Merchant -> Id MerchantOperatingCity -> Maybe Language -> m Bool),
    findIssueConfig :: Id MerchantOperatingCity -> Identifier -> m (Maybe D.IssueConfig),
    -- | Optional target-a-specific-service updateTicket. Used by the chat
    -- forwarding path so we can push the comment to XyneSpaces even when
    -- Xyne runs as a secondary provider alongside a primary Zendesk (which
    -- receives dashboard-side updates and does not want duplicate comments).
    -- Bypasses the merchant's primary/secondary dispatch and calls the named
    -- service directly. Rider-app wires this; driver-app leaves it @Nothing@.
    mbUpdateTicketOnService :: Maybe (Id Merchant -> Id MerchantOperatingCity -> TIT.IssueTicketService -> TIT.UpdateTicketReq -> m TIT.UpdateTicketResp),
    -- | Optional status-only sync via XyneSpaces' @POST
    -- /api/apps/ticket/updateTicket@. Deliberately decoupled from
    -- 'updateTicket' (which posts a comment/media via @appDeskInbound@): the
    -- domain-level 'updateTicketStatus' invokes this on true status
    -- transitions (e.g. Reopened / Closed) so we do not re-sync status on
    -- every chat message. @Nothing@ makes the call a no-op. Only XyneSpaces
    -- has a matching endpoint; Kapture/Zendesk fold status into
    -- 'updateTicket' already.
    mbUpdateTicketStatus :: Maybe (Id Merchant -> Id MerchantOperatingCity -> TIT.UpdateTicketStatusReq -> m ()),
    -- | Optional CSAT-only sync via XyneSpaces' @POST
    -- /api/csat/external/:ticketId@. Decoupled from 'updateTicket' /
    -- 'mbUpdateTicketStatus' the same way those two are decoupled from each
    -- other — a satisfaction rating is a distinct event from a chat comment
    -- or a status change. The domain-level 'updateTicketCsat' invokes this
    -- when a status update carries a 'Common.CustomerRating'. @Nothing@ makes
    -- the call a no-op. Only XyneSpaces has a matching endpoint.
    mbUpdateTicketCsat :: Maybe (Id Merchant -> Id MerchantOperatingCity -> TIT.UpdateTicketCsatReq -> m ()),
    mbKapturePullTicket :: Maybe (Id Merchant -> Id MerchantOperatingCity -> TIT.KapturePullTicketReq -> m TIT.KapturePullTicketResp),
    mbUseKaptureAsSourceForOngoingIssues :: Maybe (Id MerchantOperatingCity -> m Bool),
    mbSyncChatOnResolved :: Maybe (Id MerchantOperatingCity -> m Bool),
    mbDriverPendingAsInProgress :: Maybe (Id MerchantOperatingCity -> m Bool),
    -- | The city's Xyne routing for tickets raised here. @Nothing@ keeps every
    -- ticket in its usual channel, unassigned.
    mbGetXyneTicketRouting :: Maybe (Id Merchant -> Id MerchantOperatingCity -> m XyneTicketRouting),
    -- | The person's booking, for a ticket about a booking that has no ride
    -- yet. Without it (driver-app) such a ticket is routed as a usual one.
    mbFindBookingTicketInfo :: Maybe (Id Booking -> Id Person -> m (Maybe BookingTicketInfo))
  }

data XyneTicketRouting = XyneTicketRouting
  { -- | Channel for tickets about special rides (see 'isSpecialRide' on 'Ride').
    specialRideChannelId :: Maybe Text,
    -- | Channel for the tickets of the share documents chat (see 'isShareDocumentsCategory').
    shareDocumentsChannelId :: Maybe Text,
    -- | Assignee of tickets that are closed as soon as they are created.
    autoClosedAssigneeEmail :: Maybe Text
  }

data IssueReportCreationContext = IssueReportCreationContext
  { person :: Person,
    driverId :: Maybe (Id Person),
    merchantOperatingCityId :: Id MerchantOperatingCity,
    scheduledBookingTransactionId :: Maybe Text
  }

getLanguage :: EsqDBReplicaFlow m r => Id Person -> Maybe Language -> ServiceHandle m -> m Language
getLanguage personId mbLanguage issueHandle = do
  extractLanguage <-
    if isJust mbLanguage
      then return mbLanguage
      else runMaybeT $ do
        personDetail <- MaybeT $ issueHandle.findPersonById personId
        MaybeT $ pure personDetail.language
  return $ fromMaybe ENGLISH extractLanguage

-- | The category behind the driver app's "Share Documents" chat. A city has the feature when it has an
-- active category with this label. It is opened from its own entry and not picked as an issue, so
-- 'getIssueCategory' leaves it out.
isShareDocumentsCategory :: D.IssueCategory -> Bool
isShareDocumentsCategory category = category.label == Just "SHARE_DOCUMENTS"

isShareDocumentsReport :: BeamFlow m r => Identifier -> D.IssueReport -> m Bool
isShareDocumentsReport identifier issueReport = do
  mbCategory <- join <$> forM issueReport.categoryId (`CQIC.findById` identifier)
  pure $ maybe False isShareDocumentsCategory mbCategory

getIssueCategory ::
  ( BeamFlow m r,
    EsqDBReplicaFlow m r,
    CoreMetrics m
  ) =>
  (Id Person, Id Merchant, Id MerchantOperatingCity) ->
  Maybe Language ->
  Maybe Bool ->
  ServiceHandle m ->
  Identifier ->
  m Common.IssueCategoryListRes
getIssueCategory (personId, merchantId, merchantOpCityId) mbLanguage mbEnableXyne issueHandle identifier = do
  language <- getLanguage personId mbLanguage issueHandle
  xyneEnabled <- case (mbEnableXyne, issueHandle.mbProbeSupportBot) of
    (Just True, Just probe) -> Just <$> probe personId merchantId merchantOpCityId mbLanguage
    (Just True, Nothing) -> pure (Just False)
    _ -> pure Nothing
  issueCategoryTranslationList <- do
    categoriesWithTranslations <- filter (not . isShareDocumentsCategory . fst) <$> CQIC.findAllActiveByMerchantOpCityIdAndLanguage merchantOpCityId language identifier
    case categoriesWithTranslations of
      [] -> do
        defaultMerchantOpCityId <-
          issueHandle.findMOCityByMerchantShortIdAndCity shortId (Context.City "Bangalore")
            >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchant-short-Id-" <> shortId.getShortId <> "-city-" <> show (Context.City "Bangalore")) <&> (.id)
        defaults <- filter (not . isShareDocumentsCategory . fst) <$> CQIC.findAllActiveByMerchantOpCityIdAndLanguage defaultMerchantOpCityId language identifier
        case identifier of
          CUSTOMER -> pure $ filter (\(c, _) -> c.showInDefault == Just True) defaults
          DRIVER -> pure defaults
          IGM -> pure defaults
      _ -> return categoriesWithTranslations
  let visibleIssueCategories
        | xyneEnabled == Just True = filter (\(c, _) -> c.categoryType == DIC.FAQ) issueCategoryTranslationList
        | otherwise = issueCategoryTranslationList
  pure $ Common.IssueCategoryListRes {categories = mkIssueCategory <$> visibleIssueCategories, xyneEnabled}
  where
    mkIssueCategory :: (D.IssueCategory, Maybe D.IssueTranslation) -> Common.IssueCategoryRes
    mkIssueCategory (issueCategory, issueTranslation) =
      Common.IssueCategoryRes
        { issueCategoryId = issueCategory.id,
          label = fromMaybe (issueCategory.category & T.toUpper & T.replace " " "_") issueCategory.label,
          category = fromMaybe issueCategory.category $ issueTranslation <&> (.translation),
          logoUrl = issueCategory.logoUrl,
          categoryType = issueCategory.categoryType,
          isRideRequired = issueCategory.isRideRequired,
          isTicketRequired = issueCategory.isTicketRequired,
          maxAllowedRideAge = issueCategory.maxAllowedRideAge,
          allowedRideStatuses = issueCategory.allowedRideStatuses,
          enableKapture = issueCategory.enableKapture
        }

    shortId = case identifier of
      CUSTOMER -> ShortId "NAMMA_YATRI"
      DRIVER -> ShortId "NAMMA_YATRI_PARTNER"
      IGM -> ShortId "NAMMA_YATRI_PARTNER"

getIssueOption ::
  ( BeamFlow m r,
    EsqDBReplicaFlow m r,
    EncFlow m r,
    CoreMetrics m,
    HasField "selfBaseUrl" r BaseUrl
  ) =>
  (Id Person, Id Merchant, Id MerchantOperatingCity) ->
  Id D.IssueCategory ->
  Maybe (Id D.IssueOption) ->
  Maybe (Id D.IssueReport) ->
  Maybe (Id Ride) ->
  Maybe Language ->
  ServiceHandle m ->
  Identifier ->
  m Common.IssueOptionListRes
getIssueOption (personId, merchantId, merchantOpCityId) issueCategoryId issueOptionId issueReportId mbRideId mbLanguage issueHandle identifier = do
  category <- CQIC.findById issueCategoryId identifier >>= fromMaybeM (IssueCategoryDoesNotExist issueCategoryId.getId)
  mbIssueOption <- maybe (return Nothing) (`CQIO.findById` identifier) issueOptionId
  language <- getLanguage personId mbLanguage issueHandle
  mbRideInfoRes <- mapM (getRideInfoWithFareLabels issueHandle language merchantId merchantOpCityId) mbRideId
  case (mbRideInfoRes, category.maxAllowedRideAge) of
    (Just rideInfo, Just maxAllowedRideAge) -> do
      now <- utctimeToSeconds <$> getCurrentTime
      unless (utctimeToSeconds rideInfo.rideCreatedAt > (now - maxAllowedRideAge)) $ throwError $ InvalidRequest "Invalid ride selected."
    _ -> return ()
  let adjMerchantOpCityId = maybe merchantOpCityId Id ((.merchantOperatingCityId) =<< mbRideInfoRes)
  issueConfig <- issueHandle.findIssueConfig adjMerchantOpCityId identifier >>= fromMaybeM (IssueConfigNotFound adjMerchantOpCityId.getId)
  let mbIssueReportType = mbIssueOption >>= (.label) >>= A.decode . A.encode
  processIssueReportTypeActions (personId, merchantId) mbIssueReportType Nothing Nothing False identifier issueHandle
  initialMessageTranslationList <- case issueOptionId of
    Nothing -> CQIM.findAllActiveByCategoryIdAndLanguage issueCategoryId language identifier
    Just optionId -> CQIM.findAllActiveByOptionIdAndLanguage optionId language identifier
  -- ApiCall engine: when a step's message is a lookup node, run the declared
  -- integration server-side, stash extracted fields in the per-chat flow
  -- context, and auto-descend into the branch option whose condition matches.
  -- The app only ever sees the resolved step's ordinary messages.
  mbMerchantOpCity <- issueHandle.findMOCityById adjMerchantOpCityId
  (issueMessageTranslationList, flowCtx) <-
    resolveApiCallSteps personId issueCategoryId mbRideId mbMerchantOpCity language identifier issueHandle initialMessageTranslationList (3 :: Int)
  let issueMessages = map (interpolateMessage flowCtx) $ mkIssueMessageList (Just issueMessageTranslationList) language issueConfig mbRideInfoRes
  issueOptionTranslationList <- do
    case (issueOptionId, issueReportId) of
      (Just optionId, Just iReportId) -> do
        issueReport <- QIR.findById iReportId >>= fromMaybeM (IssueReportDoesNotExist iReportId.getId)
        now <- getCurrentTime
        let updatedChats =
              issueReport.chats ++ (mkIssueChat IssueOption optionId.getId now) :
              map (\message -> mkIssueChat IssueMessage message.id.getId now) issueMessages
        QIR.updateChats iReportId updatedChats

        mbSelectedOptionTranslation <- CQIO.findByIdAndLanguage optionId language identifier
        whenJust mbSelectedOptionTranslation $ \optionTranslation ->
          forwardChatToTicketService issueReport identifier issueHandle (mkIssueOptionList issueConfig language mbRideInfoRes optionTranslation).option [] (Just $ xyneHistoricalExternalId optionId.getId issueReport.id now)
        -- Mirror the auto-generated replies shown on option selection into the
        -- ticket service, so the Xyne agent sees the same bot conversation the
        -- user does — not just the status-change replies.
        mapM_ (\message -> forwardChatToTicketServiceAs "Auto Reply" issueReport identifier issueHandle message.message [] (Just $ xyneHistoricalExternalId message.id.getId issueReport.id now)) issueMessages
      _ -> return ()
    if null issueMessages
      then pure []
      else (filterOptions mbRideInfoRes category.label issueHandle) =<< CQIO.findAllActiveByMessageAndLanguage ((.id) $ last issueMessages) language identifier
  pure $
    Common.IssueOptionListRes
      { options = map (mkIssueOptionList issueConfig language mbRideInfoRes) issueOptionTranslationList,
        messages = issueMessages
      }
  where
    utctimeToSeconds :: UTCTime -> Seconds
    utctimeToSeconds utcTime = Seconds . floor $ diffUTCTime utcTime (posixSecondsToUTCTime 0)

    filterOptions :: BeamFlow m r => Maybe RideInfoRes -> Maybe Text -> ServiceHandle m -> [(D.IssueOption, Maybe D.IssueTranslation)] -> m [(D.IssueOption, Maybe D.IssueTranslation)]
    filterOptions mbRideInfoRes mbCategoryLabel iHandle optionsWithTranslations =
      filterOptionsBasedOnVariantsAndRideStatus mbRideInfoRes
        <$> filterOptionsBasedOnCategoryLabel mbCategoryLabel iHandle mbRideInfoRes optionsWithTranslations

    filterOptionsBasedOnVariantsAndRideStatus :: Maybe RideInfoRes -> [(D.IssueOption, Maybe D.IssueTranslation)] -> [(D.IssueOption, Maybe D.IssueTranslation)]
    filterOptionsBasedOnVariantsAndRideStatus mbRideInfoRes = do
      let mbRideVariant = (.vehicleVariant) =<< mbRideInfoRes
          mbRideStatus = (.rideStatus) <$> mbRideInfoRes
      filter
        ( \optionWithTranslation ->
            (isNothing mbRideVariant || maybe True (\variant -> variant `notElem` (.restrictedVariants) (fst optionWithTranslation)) mbRideVariant)
              && (isNothing mbRideStatus || maybe True (\rideStatus -> rideStatus `notElem` (.restrictedRideStatuses) (fst optionWithTranslation)) mbRideStatus)
        )

    filterOptionsBasedOnCategoryLabel :: BeamFlow m r => Maybe Text -> ServiceHandle m -> Maybe RideInfoRes -> [(D.IssueOption, Maybe D.IssueTranslation)] -> m [(D.IssueOption, Maybe D.IssueTranslation)]
    filterOptionsBasedOnCategoryLabel mbCategoryLabel iHandle mbRideInfoRes optionsWithTranslations = case mbCategoryLabel of
      Just "APP_RELATED" -> do
        person <- iHandle.findPersonById personId >>= fromMaybeM (PersonNotFound personId.getId)
        case person.blocked of
          Just True -> return $ filterBlockOptions True optionsWithTranslations
          _ -> return $ filterBlockOptions False optionsWithTranslations
      Just "PAYMENT_AND_FARE_RELATED" ->
        return $
          bool optionsWithTranslations (filter (\(option, _) -> option.label /= Just "SHOW_FARE_BREAKUP") optionsWithTranslations) (((.computedPrice) =<< mbRideInfoRes) == ((.estimatedFare) <$> mbRideInfoRes))
      _ -> return optionsWithTranslations

    filterBlockOptions :: Bool -> [(D.IssueOption, Maybe D.IssueTranslation)] -> [(D.IssueOption, Maybe D.IssueTranslation)]
    filterBlockOptions condition = filter (\optionWithTranslation -> (.showOnlyWhenUserBlocked) (fst optionWithTranslation) == condition)

issueReportList ::
  ( BeamFlow m r,
    EncFlow m r,
    EsqDBReplicaFlow m r
  ) =>
  (Id Person, Id Merchant, Id MerchantOperatingCity) ->
  Maybe Language ->
  ServiceHandle m ->
  Identifier ->
  Maybe Common.IssueListType ->
  Maybe Int ->
  Maybe Int ->
  m Common.IssueReportListRes
issueReportList (personId, merchantId, merchantOpCityId) mbLanguage issueHandle identifier mbIssueListType mbLimit mbOffset = do
  useKaptureForOngoing <- case issueHandle.mbUseKaptureAsSourceForOngoingIssues of
    Just getFlag -> getFlag merchantOpCityId
    Nothing -> pure False
  let useKapture = useKaptureForOngoing && mbIssueListType /= Just Common.ISSUES_COMPLETED
      statusFilter
        | useKaptureForOngoing && mbIssueListType == Just Common.ISSUES_COMPLETED = Just [CLOSED, RESOLVED]
        | otherwise = Nothing
  issueConfig <- issueHandle.findIssueConfig merchantOpCityId identifier >>= fromMaybeM (IssueConfigNotFound merchantOpCityId.getId)
  now <- getCurrentTime
  let maxAgeDays = fromMaybe D.defaultIssueListMaxAgeDays issueConfig.issueListMaxAgeDays
      updatedFrom = addUTCTime (negate $ fromIntegral maxAgeDays * 86400) now
  shareDocumentsCategoryIds <- map (.id) . filter isShareDocumentsCategory . map fst <$> CQIC.findAllActiveByMerchantOpCityIdAndLanguage merchantOpCityId ENGLISH identifier
  issueReports <-
    if useKapture
      then fetchIssueReportsFromKapture shareDocumentsCategoryIds updatedFrom
      else fetchIssueReportsFromDomain shareDocumentsCategoryIds statusFilter updatedFrom
  language <- getLanguage personId mbLanguage issueHandle
  let rideIds = mapMaybe (.rideId) issueReports
  rideInfoMap <- case issueHandle.mbGetRideCardInfoByRideIds of
    Just getRideCardInfo | not (null rideIds) -> Map.fromList <$> getRideCardInfo rideIds
    _ -> pure mempty
  issues <- mapM (processIssueReport issueConfig now language rideInfoMap) issueReports
  return $ Common.IssueReportListRes {issues}
  where
    fetchIssueReportsFromKapture excludedCategoryIds updatedFrom = do
      case issueHandle.mbKapturePullTicket of
        Just pullTicket -> do
          let pullReq = TIT.KapturePullTicketReq {customerCode = personId.getId, status = "P", offset = show (fromMaybe 0 mbOffset), limit = show (fromMaybe 10 mbLimit)}
          resp <- pullTicket merchantId merchantOpCityId pullReq
          logDebug $ "Pull ticket resp: " <> show resp
          QIR.findAllByTicketIds (map (.ticketId) resp.message)
        Nothing -> fetchIssueReportsFromDomain excludedCategoryIds Nothing updatedFrom

    fetchIssueReportsFromDomain excludedCategoryIds mbStatuses updatedFrom =
      filter (\r -> isJust r.categoryId || isJust r.categoryName) <$> QIR.findAllByPerson personId excludedCategoryIds mbStatuses (Just updatedFrom) mbLimit mbOffset

    processIssueReport ::
      ( BeamFlow m r,
        EncFlow m r
      ) =>
      D.IssueConfig ->
      UTCTime ->
      Language ->
      Map.Map (Id Ride) Common.IssueReportRideInfo ->
      D.IssueReport ->
      m Common.IssueReportListItem
    processIssueReport iConfig currTime language rideInfoMap iReport = do
      let timeDiff = realToFrac (currTime `diffUTCTime` iReport.updatedAt) / 3600
      if iReport.status == RESOLVED && timeDiff > iConfig.autoMarkIssueClosedDuration
        then do
          QIR.updateStatusAssignee iReport.id (Just CLOSED) iReport.assignee
          mbIssueMessages <- mapM (`CQIM.findById` identifier) iConfig.onAutoMarkIssueClsMsgs
          let issueMessages = mapMaybe ((.id) <$>) mbIssueMessages
          let updatedChats =
                iReport.chats ++ map (\messageId -> mkIssueChat IssueMessage messageId.getId currTime) issueMessages
          QIR.updateChats iReport.id updatedChats
          mkIssueReport iReport (Just CLOSED) language rideInfoMap
        else mkIssueReport iReport Nothing language rideInfoMap

    mkIssueReport ::
      BeamFlow m r =>
      D.IssueReport ->
      Maybe IssueStatus ->
      Language ->
      Map.Map (Id Ride) Common.IssueReportRideInfo ->
      m Common.IssueReportListItem
    mkIssueReport issueReport issueStatus language rideInfoMap = do
      mbCategoryRow <- forM issueReport.categoryId $ \catId -> CQIC.findByIdAndLanguage catId language identifier >>= fromMaybeM (IssueCategoryNotFound catId.getId)
      mbIssueOption <- maybe (return Nothing) (`CQIO.findById` identifier) issueReport.optionId
      let rowCategory = mbCategoryRow <&> \(issueCategory, issueCategoryTranslation) -> fromMaybe issueCategory.category $ issueCategoryTranslation <&> (.translation)
      return $
        Common.IssueReportListItem
          { issueReportId = issueReport.id,
            issueReportShortId = issueReport.shortId,
            category = fromMaybe (fromMaybe "" rowCategory) issueReport.categoryName,
            rideId = issueReport.rideId,
            ticketBookingId = issueReport.ticketBookingId,
            ticketId = issueReport.ticketId,
            optionLabel = mbIssueOption >>= (.label),
            status = fromMaybe issueReport.status issueStatus,
            createdAt = issueReport.createdAt,
            rideInfo = issueReport.rideId >>= (`Map.lookup` rideInfoMap)
          }

createMediaEntry :: BeamFlow m r => Text -> S3.FileType -> Text -> m Common.IssueMediaUploadRes
createMediaEntry = createNamedMediaEntry Nothing

-- | The name a file had on the uploader's device, without any folders and cut to a sane length.
cleanFileName :: Text -> Maybe Text
cleanFileName rawName =
  let name = T.takeEnd 200 . T.strip . T.filter (not . isControl) $ T.takeWhileEnd (`notElem` ['/', '\\']) rawName
   in if T.null name then Nothing else Just name

createNamedMediaEntry :: BeamFlow m r => Maybe Text -> Text -> S3.FileType -> Text -> m Common.IssueMediaUploadRes
createNamedMediaEntry mbFileName url fileType filePath = do
  fileEntity <- mkFile url
  _ <- QMF.create fileEntity
  return $ Common.IssueMediaUploadRes {fileId = fileEntity.id}
  where
    mkFile fileUrl = do
      id <- generateGUID
      now <- getCurrentTime
      return $
        D.MediaFile
          { id,
            _type = fileType,
            url = fileUrl,
            s3FilePath = Just filePath,
            status = Just D.PENDING,
            fileHash = Nothing,
            name = mbFileName >>= cleanFileName,
            -- The size is already enforced by the caller's limit check.
            size = Nothing,
            createdAt = now,
            updatedAt = Just now
          }

-- | Maps an upload's MIME type to the file extension used in the S3 key,
-- rejecting anything outside the allowlist. Shared by the issue media
-- upload flows and FileManagement's upload.
validateContentType :: (MonadThrow m, Log m) => S3.FileType -> Text -> m Text
validateContentType fileType reqContentType =
  case fileType of
    -- Audio: native mobile recorders (Android mp3, iOS m4a) plus browser
    -- MediaRecorder outputs (webm on Chrome/Firefox, ogg on FF fallback).
    S3.Audio | reqContentType == "audio/wave" -> pure "wav"
    S3.Audio | reqContentType == "audio/wav" -> pure "wav"
    S3.Audio | reqContentType == "audio/mpeg" -> pure "mp3"
    S3.Audio | reqContentType == "audio/mp3" -> pure "mp3"
    S3.Audio | reqContentType == "audio/mp4" -> pure "m4a"
    S3.Audio | reqContentType == "audio/aac" -> pure "aac"
    S3.Audio | reqContentType == "audio/webm" -> pure "webm"
    S3.Audio | "audio/webm;" `T.isPrefixOf` reqContentType -> pure "webm"
    S3.Audio | reqContentType == "audio/ogg" -> pure "ogg"
    S3.Audio | "audio/ogg;" `T.isPrefixOf` reqContentType -> pure "ogg"
    -- Image: common camera/picker outputs.
    S3.Image | reqContentType == "image/png" -> pure "png"
    S3.Image | reqContentType == "image/jpeg" -> pure "jpg"
    S3.Image | reqContentType == "image/jpg" -> pure "jpg"
    S3.Image | reqContentType == "image/gif" -> pure "gif"
    S3.Image | reqContentType == "image/webp" -> pure "webp"
    S3.Image | reqContentType == "image/heic" -> pure "heic"
    S3.Image | reqContentType == "image/heif" -> pure "heif"
    -- PDF: rider chat document attachments.
    S3.PDF | reqContentType == "application/pdf" -> pure "pdf"
    -- Video: rider chat attachments — phone camera/gallery outputs. Kept small
    -- by the merchant media size cap; large clips are rejected at upload.
    S3.Video | reqContentType == "video/mp4" -> pure "mp4"
    S3.Video | reqContentType == "video/quicktime" -> pure "mov"
    S3.Video | reqContentType == "video/webm" -> pure "webm"
    _ -> throwError $ FileFormatNotSupported reqContentType

issueMediaUpload' ::
  ( BeamFlow m r,
    MonadTime m,
    MonadReader r m,
    HasField "s3Env" r (S3.S3Env m),
    EsqDBReplicaFlow m r
  ) =>
  (Id Person, Id Merchant, Id MerchantOperatingCity) ->
  ServiceHandle m ->
  Common.IssueMediaUploadReq ->
  Text ->
  Text ->
  m Common.IssueMediaUploadRes
issueMediaUpload' (personId, merchantId, merchantOperatingCityId) issueHandle req domain identifier = do
  config <- issueHandle.findMerchantConfig merchantId merchantOperatingCityId (Just personId)
  mediaUploadToS3 config.mediaFileSizeUpperLimit config.mediaFileUrlPattern req domain identifier

-- | Core S3 media upload extracted from 'issueMediaUpload''. Parameterized by
-- the media size limit and URL pattern, so callers can reuse the exact upload
-- flow without constructing a full 'ServiceHandle' / 'MerchantConfig'.
-- @domain@ scopes the S3 location (and the @<DOMAIN>@ url segment) and
-- @identifier@ is appended into the path (e.g. a person id or pass id), so
-- callers can keep their media in a separate, reusable namespace.
mediaUploadToS3 ::
  ( BeamFlow m r,
    MonadTime m,
    MonadReader r m,
    HasField "s3Env" r (S3.S3Env m)
  ) =>
  Int ->
  Text ->
  Common.IssueMediaUploadReq ->
  Text ->
  Text ->
  m Common.IssueMediaUploadRes
mediaUploadToS3 mediaFileSizeUpperLimit mediaFileUrlPattern Common.IssueMediaUploadReq {..} domain identifier = do
  contentType <- validateContentType fileType reqContentType
  fileSize <- L.runIO $ withFile file ReadMode hFileSize
  when (fileSize > fromIntegral mediaFileSizeUpperLimit) $
    throwError $ FileSizeExceededError (show fileSize)
  mediaFile <- L.runIO $ base64Encode <$> BS.readFile file
  filePath <- S3.createFilePath (domain <> "/") identifier fileType contentType
  let fileUrl =
        mediaFileUrlPattern
          & T.replace "<DOMAIN>" domain
          & T.replace "<FILE_PATH>" filePath
  uploadRes <- createNamedMediaEntry fileName fileUrl fileType filePath
  fork "S3 Put Issue Media File" $
    ( do
        S3.put (T.unpack filePath) mediaFile
        QMF.updateStatusById D.COMPLETED uploadRes.fileId
    )
      `catch` \(e :: SomeException) -> do
        logError $ "S3 upload failed for issue media file " <> uploadRes.fileId.getId <> ": " <> show e
        QMF.updateStatusById D.FAILED uploadRes.fileId
  return uploadRes

-- | Same as 'mediaUploadToS3', but the S3 put runs synchronously (not in a
-- background fork), so a failure can be reported back to the caller instead of
-- only being recorded on the media-file status. Returns the base64-encoded
-- file alongside the upload result whenever the S3 put failed — 'Nothing' on
-- success — so the caller can persist that as an inline fallback (e.g. in its
-- own row) in place of the (now-unreachable) S3 media id.
mediaUploadToS3WithFallback ::
  ( BeamFlow m r,
    MonadTime m,
    MonadReader r m,
    HasField "s3Env" r (S3.S3Env m)
  ) =>
  Int ->
  Text ->
  Common.IssueMediaUploadReq ->
  Text ->
  Text ->
  m (Maybe Common.IssueMediaUploadRes, Maybe Text)
mediaUploadToS3WithFallback mediaFileSizeUpperLimit mediaFileUrlPattern Common.IssueMediaUploadReq {..} domain identifier = do
  contentType <- validateContentType fileType reqContentType
  fileSize <- L.runIO $ withFile file ReadMode hFileSize
  when (fileSize > fromIntegral mediaFileSizeUpperLimit) $
    throwError $ FileSizeExceededError (show fileSize)
  mediaFile <- L.runIO $ base64Encode <$> BS.readFile file
  filePath <- S3.createFilePath (domain <> "/") identifier fileType contentType
  let fileUrl =
        mediaFileUrlPattern
          & T.replace "<DOMAIN>" domain
          & T.replace "<FILE_PATH>" filePath
  uploadRes <- createNamedMediaEntry fileName fileUrl fileType filePath
  ( do
      S3.put (T.unpack filePath) mediaFile
      QMF.updateStatusById D.COMPLETED uploadRes.fileId
      return (Just uploadRes, Nothing)
    )
    `catch` \(e :: SomeException) -> do
      logError $ "S3 upload failed for issue media file " <> uploadRes.fileId.getId <> ": " <> show e
      QMF.updateStatusById D.FAILED uploadRes.fileId
      return (Nothing, Just mediaFile)

issueMediaUpload ::
  ( BeamFlow m r,
    MonadTime m,
    MonadReader r m,
    HasField "s3Env" r (S3.S3Env m),
    EsqDBReplicaFlow m r
  ) =>
  (Id Person, Id Merchant) ->
  ServiceHandle m ->
  Common.IssueMediaUploadReq ->
  m Common.IssueMediaUploadRes
issueMediaUpload (personId, merchantId) issueHandle Common.IssueMediaUploadReq {..} = do
  contentType <- validateContentType fileType reqContentType
  person <- issueHandle.findPersonById personId >>= fromMaybeM (PersonNotFound personId.getId)
  config <- issueHandle.findMerchantConfig merchantId person.merchantOperatingCityId (Just personId)
  fileSize <- L.runIO $ withFile file ReadMode hFileSize
  when (fileSize > fromIntegral config.mediaFileSizeUpperLimit) $
    throwError $ FileSizeExceededError (show fileSize)
  mediaFile <- L.runIO $ base64Encode <$> BS.readFile file
  filePath <- S3.createFilePath "issue-media/" ("driver-" <> personId.getId) fileType contentType
  let fileUrl =
        config.mediaFileUrlPattern
          & T.replace "<DOMAIN>" "issue"
          & T.replace "<FILE_PATH>" filePath
  uploadRes <- createNamedMediaEntry fileName fileUrl fileType filePath
  fork "S3 Put Issue Media File" $
    ( do
        S3.put (T.unpack filePath) mediaFile
        QMF.updateStatusById D.COMPLETED uploadRes.fileId
    )
      `catch` \(e :: SomeException) -> do
        logError $ "S3 upload failed for issue media file " <> uploadRes.fileId.getId <> ": " <> show e
        QMF.updateStatusById D.FAILED uploadRes.fileId
  return uploadRes

-- | Returns a media file as base64. Stored media urls point here with the raw storage key, so the key
-- is checked against the caller before it is read; otherwise any logged-in user could read any object
-- in the bucket.
fetchMedia ::
  (HasField "s3Env" r (S3.S3Env m), MonadReader r m, BeamFlow m r) =>
  (Id Person, Id Merchant) ->
  ServiceHandle m ->
  Text ->
  m Text
fetchMedia (personId, merchantId) issueHandle filePath = do
  allowed <- mayFetchMedia (personId, merchantId) issueHandle filePath
  unless allowed $ do
    logWarning $ "fetchMedia denied for person " <> personId.getId <> ", key prefix: " <> T.takeWhile (/= '/') filePath
    throwError (InvalidRequest "This media file does not belong to the caller.")
  S3.get $ T.unpack filePath

-- | Whether the caller may read this key. Each rule matches a key family written by an upload path whose
-- urls point at 'fetchMedia' (keys are @pathPrefix <> domain <> identifier <> "/" ...@, see
-- 'S3.createFilePath'); anything else is allowed only when it is attached to one of the caller's issues.
mayFetchMedia ::
  (HasField "s3Env" r (S3.S3Env m), MonadReader r m, BeamFlow m r) =>
  (Id Person, Id Merchant) ->
  ServiceHandle m ->
  Text ->
  m Bool
mayFetchMedia (personId, merchantId) issueHandle filePath = do
  pathPrefix <- asks (.s3Env.pathPrefix)
  case T.stripPrefix pathPrefix filePath of
    Nothing -> pure False
    Just relKey
      | T.null relKey || "/" `T.isPrefixOf` relKey || ".." `elem` T.splitOn "/" relKey -> pure False
      | "issue-media/faqMedia/" `T.isPrefixOf` relKey -> pure True
      | Just ownerIdText <- idAfter relKey ["issue-media/driver-", "issue-media/xyne-", "driver-profile-images/driverId-"] ->
        pure (ownerIdText == personId.getId)
      | Just rideIdText <- idAfter relKey ["odometer-reading/rideId-", "delivery/rideId-"] -> do
        mbRide <- issueHandle.findRideById (Id rideIdText) merchantId
        pure $ (mbRide >>= (.driverId)) == Just personId
      | otherwise -> attachedToOwnIssue
  where
    idAfter k prefixes = listToMaybe [T.takeWhile (/= '/') rest | p <- prefixes, Just rest <- [T.stripPrefix p k]]
    -- e.g. an agent's chat attachment (issue-media/operator-*): its key names no owner, so look for it on
    -- the caller's own issues. Only reached for keys outside the families above.
    attachedToOwnIssue = do
      ownReports <- QIR.findAllByPerson personId [] Nothing Nothing Nothing Nothing
      ownChatMessages <- concat <$> mapM (\r -> QCM.findChatMessagesAfter r.id Nothing Nothing) ownReports
      let ownMediaIds = concatMap (.mediaFiles) ownReports <> concatMap (.mediaFileIds) ownChatMessages
      if null ownMediaIds
        then pure False
        else any ((== Just filePath) . (.s3FilePath)) <$> QMF.findAllIn ownMediaIds

-- | Presigned, time-limited link for opening a media file outside the app.
--
-- 'fetchMedia' above returns base64 behind our token auth, which works for
-- anything the app renders itself but not for handing a file to an external
-- viewer — a browser opening a PDF cannot present the token. Presigning the S3
-- object gives a url that stands on its own for a few minutes.
--
-- Rows with no @s3FilePath@ (a third-party attachment whose rehost failed, or a
-- legacy row predating rehosting) fall back to their stored url, so older
-- attachments keep opening.
--
-- The link it hands out needs no auth, so access is checked first: the caller
-- must own the issue, and the file must actually belong to that issue — either
-- as media attached to the report itself or on one of its chat messages.
-- @media_file@ carries no owner of its own, so the issue is what scopes it;
-- without that any authenticated user could presign any file by id.
mediaFileDownloadLink ::
  (HasField "s3Env" r (S3.S3Env m), MonadReader r m, BeamFlow m r) =>
  (Id Person, Id Merchant) ->
  Identifier ->
  Id D.IssueReport ->
  Text ->
  m Common.MediaFileDownloadLinkRes
mediaFileDownloadLink (personId, _merchantId) identifier issueReportId mediaFileId = do
  issueReport <-
    QIR.findById issueReportId
      >>= fromMaybeM (IssueReportDoesNotExist issueReportId.getId)
  unless (issueReport.personId == personId) $
    throwError (InvalidRequest "This issue does not belong to the caller.")
  chatMessages <- QCM.findChatMessagesAfter issueReportId Nothing Nothing
  let issueMediaIds = issueReport.mediaFiles <> concatMap (.mediaFileIds) chatMessages
  unless (Id mediaFileId `elem` issueMediaIds) $
    throwError (InvalidRequest "This media file does not belong to the issue.")
  mediaFile <-
    CQMF.findById (Id mediaFileId) identifier
      >>= fromMaybeM (FileDoesNotExist mediaFileId)
  let isReady = mediaFile.status == Just D.COMPLETED || isNothing mediaFile.status
  unless isReady . throwError $ InvalidRequest "Media file is not ready to download."
  downloadUrl <- case mediaFile.s3FilePath of
    Just s3Path -> S3.generateDownloadUrl (T.unpack s3Path) mediaFileLinkExpiry
    Nothing -> pure mediaFile.url
  pure Common.MediaFileDownloadLinkRes {downloadUrl}
  where
    mediaFileLinkExpiry = Seconds 300

-- | Picks the option that actually represents "the subcategory" out of every
-- option the customer tapped in a report's chat flow, instead of whichever
-- one they tapped LAST. Some categories ask a plain Yes/No confirmation
-- right after the real subcategory pick (e.g. "Fare discrepancy" -> "Did
-- you already raise this with support?" -> Yes/No) before the free-text
-- description step; naively using the last-tapped option (as this used to)
-- makes the subcategory show up as "Yes"/"No" for those categories.
--
-- The real subcategory is identified structurally, not by option text (a
-- text blocklist like ["Yes","No"] can't generalize across languages or
-- merchant-authored confirmatory wording): an option counts as a real
-- subcategory when its parent 'IssueMessage' is a direct child of the
-- category question, i.e. that message's own 'optionId' is 'Nothing'.
-- Anything reached through another option's follow-up question is nested
-- one level deeper and is excluded. Walks the chat history from most recent
-- to oldest so the deepest qualifying pick wins (categories can have more
-- than one meaningful subcategory-level question in sequence).
--
-- 'mbFallbackOptionId' should be the report's raw, single 'optionId' (the
-- last-tap value this function is otherwise replacing). It's used as-is
-- when no chat entry qualifies — e.g. an older client that didn't send full
-- chat history, or 'updateIssueOption' (Storage.Queries.Issue.IssueReport's
-- 'updateOption'), which sets a report's optionId directly without adding a
-- matching chat entry. Without this fallback, those cases would regress
-- from "shows the last-tapped option" to "shows nothing." The fallback is
-- still run through the same category-name guard below.
--
-- Falls back to 'Nothing' — never to the category's own name — when
-- neither the chat history nor the fallback yields a candidate, or when
-- the only candidate's text happens to match the category name verbatim,
-- so a ticket's subcategory can never silently duplicate its category.
resolveSubCategoryOptionId :: BeamFlow m r => [Chat] -> Maybe (Id D.IssueOption) -> Text -> Identifier -> m (Maybe (Id D.IssueOption))
resolveSubCategoryOptionId chats mbFallbackOptionId categoryName identifier
  -- The chat history only reflects the truth when it's actually in sync
  -- with the authoritative optionId — i.e. the report's normal creation
  -- flow, where the last tapped option in the chat IS the stored optionId.
  -- 'updateIssueOption' sets a new optionId directly without touching
  -- chats, so after a manual recategorization the two fall out of sync;
  -- walking a now-stale chat history in that case would surface whatever
  -- was picked *before* the update instead of the fresh, authoritative
  -- pick. When they disagree, trust optionId directly instead.
  | listToMaybe (reverse optionChatIds) /= mbFallbackOptionId =
    maybe (pure Nothing) withoutCategoryNameMatch mbFallbackOptionId
  | otherwise = do
    mbFromChats <- findFirstQualifying (reverse optionChatIds)
    case mbFromChats of
      Just found -> pure (Just found)
      Nothing -> maybe (pure Nothing) withoutCategoryNameMatch mbFallbackOptionId
  where
    optionChatIds = [Id item.chatId | item <- chats, item.chatType == IssueOption]

    findFirstQualifying [] = pure Nothing
    findFirstQualifying (optId : rest) = do
      isFirstLevel <- isFirstLevelOption optId
      if not isFirstLevel
        then findFirstQualifying rest
        else do
          matches <- matchesCategoryName optId
          if matches
            then findFirstQualifying rest
            else pure (Just optId)

    isFirstLevelOption optId = do
      mbOption <- CQIO.findById optId identifier
      case mbOption >>= (.issueMessageId) of
        Nothing -> pure False
        Just msgId -> do
          mbParentMessage <- CQIM.findById (Id msgId) identifier
          pure $ maybe False (isNothing . (.optionId)) mbParentMessage

    matchesCategoryName optId = do
      mbOption <- CQIO.findById optId identifier
      pure $ maybe False ((== normalize categoryName) . normalize . (.option)) mbOption

    withoutCategoryNameMatch optId = do
      matches <- matchesCategoryName optId
      pure $ if matches then Nothing else Just optId

    normalize = T.strip . T.toLower

maxIssueDescriptionLength :: Int
maxIssueDescriptionLength = 5000

validateIssueDescription :: (MonadThrow m, Log m) => Text -> m ()
validateIssueDescription desc = do
  when (T.any (== '\NUL') desc) $
    throwError $ InvalidRequest "Description contains invalid characters."
  when (T.length desc > maxIssueDescriptionLength) $
    throwError $ InvalidRequest $ "Description must not exceed " <> show maxIssueDescriptionLength <> " characters."

createIssueReport ::
  ( EsqDBReplicaFlow m r,
    EncFlow m r,
    BeamFlow m r,
    HasField "slackNotificationConfig" r SlackNotificationConfig
  ) =>
  (Id Person, Id Merchant) ->
  Maybe Language ->
  Common.IssueReportReq ->
  ServiceHandle m ->
  Identifier ->
  Maybe Text ->
  Maybe IssueFlowType ->
  m Common.IssueReportRes
createIssueReport = createIssueReportWithContext Nothing

-- | A blank or whitespace-only 'categoryName' is treated as absent, so it can
-- neither satisfy the "categoryId or categoryName" check nor title a ticket.
normalizeCategoryName :: Common.IssueReportReq -> Common.IssueReportReq
normalizeCategoryName r = (r :: Common.IssueReportReq) {Common.categoryName = r.categoryName >>= \n -> let s = T.strip n in if T.null s then Nothing else Just s}

createIssueReportWithContext ::
  ( EsqDBReplicaFlow m r,
    EncFlow m r,
    BeamFlow m r,
    HasField "slackNotificationConfig" r SlackNotificationConfig
  ) =>
  Maybe IssueReportCreationContext ->
  (Id Person, Id Merchant) ->
  Maybe Language ->
  Common.IssueReportReq ->
  ServiceHandle m ->
  Identifier ->
  Maybe Text ->
  Maybe IssueFlowType ->
  m Common.IssueReportRes
createIssueReportWithContext creationContext args@(personId, _merchantId) mbLanguage req0 issueHandle identifier becknIssueId issueFlowType = do
  let req@Common.IssueReportReq {..} = normalizeCategoryName req0
  validateIssueDescription description
  -- Guard against a client retrying the same submission (e.g. after a
  -- timeout on a request carrying an attachment) and ending up with two
  -- tickets for what the customer experienced as one submit. Keyed on the
  -- submission's stable identity, NOT mediaFiles — attachments are exactly
  -- what's likely to differ between the original attempt and a retry (a
  -- failed upload being dropped/retried), so keying on them would defeat
  -- the guard for the case it's meant to catch.

  let scheduledBookingTransactionId = creationContext >>= (.scheduledBookingTransactionId)
      dedupKey = "IssueSubmitDedup:" <> personId.getId <> ":" <> maybe "" (.getId) categoryId <> ":" <> fromMaybe "" categoryName <> ":" <> maybe "" (.getId) optionId <> ":" <> maybe "" (.getId) rideId <> ":" <> maybe "" show createTicket <> ":" <> show (fromMaybe False isFeedback) <> ":" <> maybe "" (.getId) ticketBookingId <> ":" <> maybe "" (.getId) bookingId <> ":" <> maybe "" (<> ":") scheduledBookingTransactionId <> T.take 200 description
  -- Atomic claim (SETNX-style): only the request that actually creates the
  -- key proceeds to do the work. A plain GET-then-SET has a race window —
  -- two requests that both arrive before either has written the cache can
  -- both see "no cache" and both create a ticket; setNxExpire is atomic at
  -- the Redis level, so only one of two truly concurrent requests can win.
  wonClaim <- Redis.setNxExpire dedupKey 60 (Nothing :: Maybe Common.IssueReportRes)
  if wonClaim
    then do
      result <- withTryCatch "createIssueReportImpl:dedup" (createIssueReportImpl creationContext args mbLanguage req issueHandle identifier becknIssueId issueFlowType)
      case result of
        Right response -> do
          Redis.setExp dedupKey (Just response) 60
          pure response
        Left err -> do
          Redis.del dedupKey
          throwM err
    else awaitDedupedResponse dedupKey
  where
    awaitDedupedResponse dedupKey = do
      mbVal <- Redis.get dedupKey
      case mbVal of
        Just (Just res) -> pure res
        Just Nothing -> do
          threadDelaySec $ Seconds 1
          awaitDedupedResponse dedupKey
        Nothing -> createIssueReportWithContext creationContext args mbLanguage req0 issueHandle identifier becknIssueId issueFlowType

botTranscriptHistory :: UTCTime -> Text -> Maybe ([(Chat, Either Text Text)], Maybe Text)
botTranscriptHistory now description
  | null history = Nothing
  | otherwise = Just (history, listToMaybe notes)
  where
    ls = filter (not . T.null) (map T.strip (T.lines description))
    entries = reverse (foldl' addLine [] ls)
    notes = [t | (Nothing, t) <- entries]
    history =
      [ (Chat chatType ("xyne-transcript-" <> show i) (addUTCTime (fromIntegral i / 1000) now), if chatType == IssueMessage then Left t else Right t)
        | (i, (Just chatType, t)) <- zip [0 :: Int ..] entries
      ]
    addLine acc l
      | Just t <- T.stripPrefix "Bot:" l = (Just IssueMessage, T.strip t) : acc
      | Just t <- T.stripPrefix "Customer note:" l = (Nothing, T.strip t) : acc
      | Just t <- T.stripPrefix "Customer:" l = (Just IssueOption, T.strip t) : acc
      | (c, prev) : rest <- acc = (c, prev <> "\n" <> l) : rest
      | otherwise = acc

-- | The text the sensitive-word check reads. For a bot transcript that is only
-- the "Customer note:" text (every note, with the lines that continue it);
-- "Bot:" and "Customer:" lines are left out, so a transcript with no note
-- gives no text. A description that is not a transcript comes back whole.
customerNoteText :: Text -> Text
customerNoteText description
  | isTranscript = T.unlines (reverse noteLines)
  | otherwise = description
  where
    (isTranscript, _, noteLines) = foldl' keepNoteLine (False, False, []) (T.lines description)
    keepNoteLine (seenPrefix, inNote, kept) rawLine
      | Just t <- T.stripPrefix "Customer note:" stripped = (True, True, T.strip t : kept)
      | "Bot:" `T.isPrefixOf` stripped || "Customer:" `T.isPrefixOf` stripped = (True, False, kept)
      | inNote = (seenPrefix, True, rawLine : kept)
      | otherwise = (seenPrefix, False, kept)
      where
        stripped = T.strip rawLine

createIssueReportImpl ::
  ( EsqDBReplicaFlow m r,
    EncFlow m r,
    BeamFlow m r,
    HasField "slackNotificationConfig" r SlackNotificationConfig
  ) =>
  Maybe IssueReportCreationContext ->
  (Id Person, Id Merchant) ->
  Maybe Language ->
  Common.IssueReportReq ->
  ServiceHandle m ->
  Identifier ->
  Maybe Text ->
  Maybe IssueFlowType ->
  m Common.IssueReportRes
createIssueReportImpl creationContext (personId, merchantId) mbLanguage Common.IssueReportReq {..} issueHandle identifier becknIssueId issueFlowType = do
  mbCategory <- forM categoryId \catId -> CQIC.findById catId identifier >>= fromMaybeM (IssueCategoryDoesNotExist catId.getId)
  -- What the ticket and the customer's own views call this category. A name sent by
  -- the client (the menu the rider picked in a pre-ticket bot) wins over the row's
  -- name, so the categoryId can stay a routing fallback without renaming the ticket.
  let categoryText = fromMaybe (maybe "" (.category) mbCategory) categoryName
  when (isNothing mbCategory && isNothing categoryName) $ throwError (InvalidRequest "Either categoryId or categoryName is required")
  mbOption <- forM optionId \justOptionId -> do
    issueOption <- CQIO.findById justOptionId identifier >>= fromMaybeM (IssueOptionDoesNotExist justOptionId.getId)
    whenJust ((,) <$> issueOption.issueCategoryId <*> categoryId) $ \(optionCategoryId, catId) ->
      when (optionCategoryId /= catId) $ throwError (IssueOptionInvalid justOptionId.getId catId.getId)
    return issueOption
  mbRide <- forM rideId \justRideId -> do
    B.runInReplica (issueHandle.findRideById justRideId merchantId) >>= fromMaybeM (RideNotFound justRideId.getId)
  mbBookingInfo <- case (mbRide, bookingId, issueHandle.mbFindBookingTicketInfo) of
    (Nothing, Just justBookingId, Just findBookingTicketInfo) -> B.runInReplica $ findBookingTicketInfo justBookingId personId
    _ -> pure Nothing
  mbFRFSTicketBooking <- case (ticketBookingId, issueHandle.mbFindFRFSTicketBookingById) of
    (Just justTicketBookingId, Just findFRFSTicketBookingById) ->
      findFRFSTicketBookingById justTicketBookingId
        >>= fromMaybeM (InternalError $ "FRFS Ticket Booking not found for ID: " <> justTicketBookingId.getId) <&> Just
    _ -> pure Nothing
  uploadedMediaFiles <- forM mediaFiles $ \mediaFile ->
    CQMF.findById mediaFile identifier >>= fromMaybeM (FileDoesNotExist mediaFile.getId)
  person <- maybe (issueHandle.findPersonById personId >>= fromMaybeM (PersonNotFound personId.getId)) (pure . (.person)) creationContext
  let defaultMocId = fromMaybe person.merchantOperatingCityId ((.merchantOperatingCityId) <$> mbRide <|> (.merchantOperatingCityId) <$> mbBookingInfo <|> (.merchantOperatingCityId) <$> mbFRFSTicketBooking)
      mocId = maybe defaultMocId (.merchantOperatingCityId) creationContext
  moCity <-
    issueHandle.findMOCityById mocId
      >>= fromMaybeM (MerchantOperatingCityNotFound $ "MerchantOpCityId - " <> show mocId)
  language <- getLanguage personId mbLanguage issueHandle
  issueConfig <- issueHandle.findIssueConfig mocId identifier >>= fromMaybeM (IssueConfigNotFound mocId.getId)
  config <- issueHandle.findMerchantConfig merchantId mocId (Just personId)
  now <- getCurrentTime
  let hasSensitiveWords = identifier == CUSTOMER && containsSensitiveWords config.sensitiveWords config.sensitiveWordsForExactMatch (Just $ customerNoteText description)
      isSensitiveFeedback = hasSensitiveWords && fromMaybe False isFeedback && botLabel /= Just "CLOSED"
      ticketBotLabel = if isSensitiveFeedback then Just "CREATE_TICKET" else botLabel
  -- FEEDBACK_TICKET: stored as CLOSED; the desk ticket is still raised so the
  -- feedback is visible to agents, then closed right away (see below).
  let isFeedbackFlow = not isSensitiveFeedback && (fromMaybe False isFeedback || botLabel == Just "CLOSED")
      shouldCreateTicket = not isFeedbackFlow && (isSensitiveFeedback || isNothing createTicket || fromJust createTicket)
      -- auto reply: the submitted-from message's onSubmitReplyMsgs, else IssueConfig (tickets only)
      submitLabels
        | isFeedbackFlow = ["FEEDBACK_TICKET"]
        | shouldCreateTicket = ["CREATE_TICKET", "AUTO_CREATE_TICKET"]
        | otherwise = []
  submitMessages <-
    if null submitLabels
      then pure []
      else case optionId of
        Just justOptionId -> map (\(m, _, _) -> m) <$> CQIM.findAllActiveByOptionIdAndLanguage justOptionId language identifier
        Nothing -> maybe (pure []) (\catId -> map (\(m, _, _) -> m) <$> CQIM.findAllActiveByCategoryIdAndLanguage catId language identifier) categoryId
  let shownIds = [c.chatId | c <- fromMaybe [] chats, c.chatType == IssueMessage]
      labelled = [m | m <- submitMessages, m.label `elem` map Just submitLabels, Just ids <- [m.onSubmitReplyMsgs], not (null ids)]
      -- prefer the labelled message the customer was actually shown (present in chats)
      messageOverride = (.onSubmitReplyMsgs) =<< (listToMaybe [m | m <- labelled, m.id.getId `elem` shownIds] <|> listToMaybe labelled)
      -- label of the last labelled message in the chat; stored as is so new labels need no schema change
      submitLabel
        | isSensitiveFeedback = ticketBotLabel
        | otherwise = botLabel <|> listToMaybe [l | shownId <- reverse shownIds, m <- submitMessages, m.id.getId == shownId, Just l <- [m.label]] <|> listToMaybe submitLabels
      onCreateIssueMsgs
        | maybe False isShareDocumentsCategory mbCategory = []
        | isFeedbackFlow = fromMaybe [] messageOverride
        | shouldCreateTicket = fromMaybe issueConfig.onCreateIssueMsgs messageOverride
        | otherwise = []
  issueMessageTranslationList <- mapM (\messageId -> CQIM.findByIdAndLanguage messageId language identifier) onCreateIssueMsgs
  mbRideInfoRes <- traverse (getRideInfoWithFareLabels issueHandle language merchantId mocId) rideId
  let messages = mkIssueMessageList (Just $ catMaybes issueMessageTranslationList) language issueConfig mbRideInfoRes
      chats_ = fromMaybe [] chats
      -- Clients that pass 'categoryName' (instead of an option tree id) send no
      -- 'chats'; still record the on-create reply so the customer sees it when
      -- reopening the ticket.
      hasCategoryName = isJust categoryName
      updatedChats = updateChats chats_ (shouldCreateTicket || isFeedbackFlow) (isFeedbackFlow || isSensitiveFeedback || hasCategoryName) messages uploadedMediaFiles now
  mbSubCategoryOptionId <- resolveSubCategoryOptionId chats_ optionId categoryText identifier
  mbSubCategoryOption <- maybe (pure Nothing) (`CQIO.findById` identifier) mbSubCategoryOptionId
  let mbIssueReportType = mbOption >>= (.label) >>= A.decode . A.encode
  processIssueReportTypeActions (personId, merchantId) mbIssueReportType mbRide (Just config) True identifier issueHandle
  xyneRouting <- findXyneTicketRouting issueHandle merchantId mocId
  let isAboutSpecialRide = maybe False (.isSpecialRide) mbRide || maybe False (.isSpecialRide) mbBookingInfo
      mbRoutedChannelId
        | maybe False isShareDocumentsCategory mbCategory = xyneRouting.shareDocumentsChannelId
        | isAboutSpecialRide = xyneRouting.specialRideChannelId
        | otherwise = Nothing
  issueReport <- mkIssueReport mocId updatedChats shouldCreateTicket isFeedbackFlow submitLabel mbRoutedChannelId now
  when hasSensitiveWords $
    fork "notify on slack" $ do
      slackConfig <- asks (.slackNotificationConfig)
      msg <- generateMsg moCity mbRide mbRideInfoRes person description
      let message = createJsonMessage msg
      void $ L.runIO $ Slack.publishMessage slackConfig message
  _ <- QIR.create issueReport
  when (shouldCreateTicket || isFeedbackFlow) $ do
    -- Resolve pre-ticket history BEFORE creating the ticket. createTicket's
    -- body becomes message #1 on the Xyne thread (it's what bootstraps it) —
    -- if that body were always 'description' (the text typed last, right
    -- before submit), it would land ahead of the earlier bot/option history
    -- once that history gets replayed afterward, inverting the real order.

    resolvedChats <- resolveHistoricalChats chats_ identifier language issueConfig mbRideInfoRes
    let (resolvedHistory, noteForThread) = case (resolvedChats, botTranscriptHistory now description) of
          ([], Just (transcriptLines, mbNote)) -> (transcriptLines, fromMaybe "" mbNote)
          _ -> (resolvedChats, description)
    -- xyneTicketBody/xyneSenderName are Xyne-ONLY overrides for the first
    -- message on the thread — issueDescription/name in buildTicket stay the
    -- real customer description/name unconditionally, because those are
    -- shared across providers (Kapture's ticketDetails, Zendesk's rendered
    -- "Issue Description" section + requester name, and Xyne's own
    -- "Customer Name" metadata sidebar all read issueDescription/name
    -- directly and must keep showing the real submission, not whichever
    -- history entry happens to be chronologically first).
    let (mbTicketBody, mbSenderName, ticketExternalId, remainingHistory) = case resolvedHistory of
          [] -> (Nothing, Nothing, xyneDescriptionExternalId issueReport.id, [])
          ((chat, Left botMessage) : rest) -> (Just botMessage, Just "Auto Reply", xyneChatExternalId issueReport.id chat, rest)
          ((chat, Right userText) : rest) -> (Just userText, Nothing, xyneChatExternalId issueReport.id chat, rest)
    let ticketAssignee = if isFeedbackFlow then xyneRouting.autoClosedAssigneeEmail else Nothing
    ticket <- buildTicket issueReport categoryText mbCategory mbSubCategoryOption mbRide mbBookingInfo mbRideInfoRes mbFRFSTicketBooking person moCity config now issueHandle uploadedMediaFiles mbTicketBody mbSenderName ticketExternalId submitLabel ticketAssignee
    withTryCatch "createTicket:storeFormFields" (QIR.updateTicketFormFields issueReport.id (xyneTicketFormFields ticket)) >>= \case
      Left err -> logWarning $ "Could not store ticket form fields for issue " <> issueReport.id.getId <> ": " <> show err
      Right _ -> pure ()
    ticketResponse <- withTryCatch "createTicket:issueReport" (issueHandle.createTicket merchantId mocId ticket)
    case ticketResponse of
      Right (primaryResp, mbSecondaryResp) -> do
        let additionalId = (.ticketId) <$> mbSecondaryResp
            displayId = (mbSecondaryResp >>= (.ticketDisplayId)) <|> primaryResp.ticketDisplayId
        QIR.updateTicketIds issueReport.id primaryResp.ticketId additionalId displayId
        -- issueReport (built before this API call) still has ticketId/additionalTicketIds
        -- as Nothing; use the updated value below so forwarding carries the real
        -- provider ticket id rather than falling back on the internal issueReportId.
        let issueReportWithTicket = issueReport {D.ticketId = Just primaryResp.ticketId, D.additionalTicketIds = additionalId, D.ticketDisplayId = displayId}
        -- Replay whatever pre-ticket history didn't already become the ticket
        -- body, in order.
        forwardResolvedHistory remainingHistory issueReportWithTicket identifier issueHandle
        -- If there was history, 'description' didn't go out as the ticket body
        -- (the first historical entry took that slot instead) — forward it now,
        -- as a normal customer message, so it lands after the history it
        -- chronologically follows rather than ahead of it.
        unless (null resolvedHistory || T.null noteForThread) $
          forwardChatToTicketService issueReportWithTicket identifier issueHandle noteForThread [] (Just $ xyneDescriptionExternalId issueReport.id)
        -- Forward the auto-generated onCreateIssue replies to the ticket service so
        -- the Xyne agent sees the bot's opening messages too. Runs inside the
        -- shouldCreateTicket guard, after the ticket exists, so there is a thread to
        -- append to (forwarding keys on issueReport.id as the Xyne threadId).
        mapM_ (\message -> forwardChatToTicketServiceAs "Auto Reply" issueReportWithTicket identifier issueHandle message.message [] (Just $ xyneHistoricalExternalId message.id.getId issueReport.id now)) messages
        -- Feedback needs no agent action: close the ticket on the desk as soon as
        -- it exists, mirroring the CLOSED status already stored on the report.
        when isFeedbackFlow $
          updateTicketStatus issueReportWithTicket TIT.Closed merchantId mocId issueHandle identifier "Feedback received. No action needed; closed automatically."
      Left err -> do
        -- Ticket creation itself failed — skip forwarding history/replies rather
        -- than posting comments against a thread that may not exist.
        logTagInfo "Create Ticket API failed - " $ show err
  pure $ Common.IssueReportRes {issueReportId = issueReport.id, issueReportShortId = issueReport.shortId, messages}
  where
    mkIssueReport mocId updatedChats shouldCreateTicket isFeedbackFlow submitLabel mbRoutedChannelId now = do
      id <- generateGUID
      shortId <- generateShortId
      pure $
        D.IssueReport
          { id,
            shortId = Just shortId,
            personId,
            driverId = maybe (if identifier == CUSTOMER then Nothing else Just personId) (.driverId) creationContext,
            rideId = rideId,
            ticketBookingId = ticketBookingId,
            scheduledBookingTransactionId = creationContext >>= (.scheduledBookingTransactionId),
            merchantOperatingCityId = Just mocId,
            optionId = optionId,
            categoryId = categoryId,
            categoryName = categoryName,
            mediaFiles = mediaFiles,
            assignee = Nothing,
            status = if shouldCreateTicket then OPEN else (if isFeedbackFlow then CLOSED else NOT_APPLICABLE),
            deleted = False,
            ticketId = Nothing,
            additionalTicketIds = Nothing,
            ticketDisplayId = Nothing,
            xyneChannelId = mbRoutedChannelId,
            ticketFormFields = Nothing,
            createdAt = now,
            updatedAt = now,
            description,
            chats = updatedChats,
            merchantId = Just merchantId,
            reopenedCount = 0,
            becknIssueId,
            customerResponse = Nothing,
            issueFlowType,
            submitLabel
          }
    createJsonMessage :: Text -> T.Text
    createJsonMessage descriptionText =
      let jsonValue :: A.Value
          jsonValue =
            A.object
              [ "version" A..= ("1.0" :: String),
                "source" A..= ("custom" :: String),
                "content"
                  A..= A.object
                    [ "description" A..= descriptionText
                    ]
              ]
       in TL.toStrict $ TLE.decodeUtf8 $ A.encode jsonValue

    generateMsg :: (BeamFlow m r, EncFlow m r) => MerchantOperatingCity -> Maybe Ride -> Maybe RideInfoRes -> Person -> Text -> m Text
    generateMsg moCity mbRide mbRideInfoRes person desc = do
      mbCustomerPhone <- mapM decrypt person.mobileNumber
      now <- getCurrentTime
      let customerName = (fromMaybe "" person.firstName) <> " " <> (fromMaybe "" person.lastName)
          customerPhone = fromMaybe "N/A" mbCustomerPhone
          currentTimeInIST = showTimeIst now
      case (mbRide, mbRideInfoRes) of
        (Just ride, Just rideInfo) -> do
          let driverPhoneNumber = fromMaybe "N/A" rideInfo.driverPhoneNo
              vehicleVariant = maybe "N/A" show (rideInfo.vehicleVariant)
              dropLocation = fromMaybe "N/A" (rideInfo.customerDropLocation >>= \loc -> Just ("area - " <> fromMaybe "N/A" (loc.area) <> ", street - " <> fromMaybe "N/A" (loc.street)))
              fromLocation = rideInfo.customerPickupLocation
              pickupLocation = "area - " <> fromMaybe "N/A" (fromLocation.area) <> ", street - " <> fromMaybe "N/A" (fromLocation.street)
              rideStartTime = maybe "N/A" showTimeIst rideInfo.rideStartTime
          return $
            "There is an L0 feedback/report given by Customer Name : " <> customerName <> "\n"
              <> "Customer Phone No : "
              <> customerPhone
              <> "\n"
              <> "Driver Name : "
              <> rideInfo.driverName
              <> "\n"
              <> "Driver Phone No : "
              <> driverPhoneNumber
              <> "\n"
              <> "City : "
              <> show moCity.city
              <> "\n"
              <> "Variant : "
              <> vehicleVariant
              <> "\n"
              <> "Pickup Location : "
              <> pickupLocation
              <> "\n"
              <> "Drop Location : "
              <> dropLocation
              <> "\n"
              <> "Ride Id : "
              <> ride.id.getId
              <> "\n"
              <> "Ride Start Time : "
              <> rideStartTime
              <> "\n"
              <> "Feedback Time : "
              <> currentTimeInIST
              <> "\n"
              <> "Feedback Message : "
              <> desc
        _ -> do
          return $
            "There is an L0 feedback/report given by Customer Name : " <> customerName <> "\n"
              <> "Customer Phone No : "
              <> customerPhone
              <> "\n"
              <> "Feedback Time : "
              <> currentTimeInIST
              <> "\n"
              <> "Feedback Message : "
              <> desc
              <> "\n"
              <> "City : "
              <> show moCity.city
              <> "\n"

    buildTicket :: (EncFlow m r, BeamFlow m r) => D.IssueReport -> Text -> Maybe D.IssueCategory -> Maybe D.IssueOption -> Maybe Ride -> Maybe BookingTicketInfo -> Maybe RideInfoRes -> Maybe FRFSTicketBooking -> Person -> MerchantOperatingCity -> MerchantConfig -> UTCTime -> ServiceHandle m -> [D.MediaFile] -> Maybe Text -> Maybe Text -> Text -> Maybe Text -> Maybe Text -> m TIT.CreateTicketReq
    buildTicket issue categoryText mbCategory mbSubCategoryOption mbRide mbBookingInfo mbRideInfoRes mbFRFSTicketBooking person moCity merchantCfg now iHandle riderUploadedMediaFiles mbTicketBody mbSenderName ticketExternalId mbBotLabel mbAssigneeEmail = do
      info <- buildRideInfo moCity now mbRide mbRideInfoRes mbFRFSTicketBooking person iHandle
      phoneNumber <- mapM decrypt person.mobileNumber
      let merchantShortId = moCity.merchantShortId.getShortId
          dashboardCityCode =
            case A.toJSON moCity.city of
              A.String code -> code
              _ -> show moCity.city
          dashboardMediaFileUrls = maybe [] pure (generateDashboardRideInfoUrl merchantCfg mbRide merchantShortId dashboardCityCode)
      -- The rider's actual uploaded media URIs come first so downstream
      -- providers (Xyne's multipart appDeskInbound) see real files to attach;
      -- the dashboard ride-info link is appended after as an operator
      -- convenience for Zendesk/Kapture bodies.
      riderMediaFileUrls <- traverse (mediaFileToTicketUri iHandle) riderUploadedMediaFiles
      return
        (issueTicketReq issue categoryText mbCategory person phoneNumber merchantCfg identifier ticketExternalId)
          { TIT.subCategory = ((.option) <$> mbSubCategoryOption) <|> subCategoryName,
            TIT.mediaFiles = Just (riderMediaFileUrls <> dashboardMediaFileUrls),
            TIT.rideDescription = Just info,
            TIT.xyneTicketBody = mbTicketBody,
            TIT.xyneSenderName = mbSenderName,
            TIT.xyneFormFields =
              XyneFormField.xyneFormFields $
                catMaybes
                  [ XyneFormField.BotLabel <$> mbBotLabel,
                    XyneFormField.AirportType <$> ((mbRide >>= (.airportType)) <|> (mbBookingInfo >>= (.airportType))),
                    XyneFormField.IsScheduled <$> ((mbRide >>= (.isScheduled)) <|> ((.isScheduled) <$> mbBookingInfo)),
                    XyneFormField.BookingId . (.id.getId) <$> mbBookingInfo
                  ],
            TIT.xyneAssignedToEmail = mbAssigneeEmail
          }

    buildRideInfo :: (BeamFlow m r, EncFlow m r) => MerchantOperatingCity -> UTCTime -> Maybe Ride -> Maybe RideInfoRes -> Maybe FRFSTicketBooking -> Person -> ServiceHandle m -> m TIT.RideInfo
    buildRideInfo moCity now mbRide mbRideInfoRes mbFRFSTicketBooking person iHandle = do
      customerPhoneNumber <- mapM decrypt person.mobileNumber
      let customerFullName = buildCustomerName person.firstName person.middleName person.lastName
          cityName = show moCity.city

      case mbFRFSTicketBooking of
        Just frfsTicket -> buildFRFSRideInfo frfsTicket cityName customerFullName customerPhoneNumber iHandle
        Nothing -> return $ buildRegularRideInfo cityName customerFullName customerPhoneNumber
      where
        buildCustomerName :: Maybe Text -> Maybe Text -> Maybe Text -> Maybe Text
        buildCustomerName firstName middleName lastName =
          case (firstName, middleName, lastName) of
            (Nothing, Nothing, Nothing) -> Nothing
            _ -> Just $ T.unwords $ catMaybes [firstName, middleName, lastName]

        buildFRFSRideInfo :: (BeamFlow m r, EncFlow m r) => FRFSTicketBooking -> Text -> Maybe Text -> Maybe Text -> ServiceHandle m -> m TIT.RideInfo
        buildFRFSRideInfo frfsTicket cityName customerFullName customerPhoneNumber iHandle' = do
          fromLocation <- mkStationLocationWithLookup frfsTicket frfsTicket.fromStationCode iHandle'
          toLocation <- mkStationLocationWithLookup frfsTicket frfsTicket.toStationCode iHandle'
          return
            TIT.RideInfo
              { rideShortId = frfsTicket.id.getId,
                rideCity = cityName,
                customerName = customerFullName,
                customerPhoneNo = customerPhoneNumber,
                driverName = Nothing,
                driverPhoneNo = Nothing,
                vehicleNo = "",
                vehicleCategory = Just $ show frfsTicket.vehicleType,
                vehicleServiceTier = Nothing,
                status = show frfsTicket.status,
                rideType = Just "PublicTransport",
                rideCreatedAt = frfsTicket.createdAt,
                pickupLocation = fromLocation,
                dropLocation = Just toLocation,
                fare = Just frfsTicket.price.amountInt
              }

        buildRegularRideInfo :: Text -> Maybe Text -> Maybe Text -> TIT.RideInfo
        buildRegularRideInfo cityName customerFullName customerPhoneNumber =
          TIT.RideInfo
            { rideShortId = maybe "" (.shortId.getShortId) mbRide,
              rideCity = cityName,
              customerName = ((.customerName) =<< mbRideInfoRes) <|> customerFullName,
              customerPhoneNo = ((.customerPhoneNo) <$> mbRideInfoRes) <|> customerPhoneNumber,
              driverName = (.driverName) <$> mbRideInfoRes,
              driverPhoneNo = (.driverPhoneNo) =<< mbRideInfoRes,
              vehicleNo = maybe "" (.vehicleNo) mbRideInfoRes,
              vehicleCategory = show . fromJust . vehicleVariant <$> mbRideInfoRes,
              vehicleServiceTier = (.vehicleServiceTierName) =<< mbRideInfoRes,
              status = maybe "" (show . (.rideStatus)) mbRideInfoRes,
              rideType = (.rideType) =<< mbRideInfoRes,
              rideCreatedAt = maybe now (.createdAt) mbRide,
              pickupLocation = mkLocation ((.customerPickupLocation) <$> mbRideInfoRes),
              dropLocation = mkLocation . (.customerDropLocation) <$> mbRideInfoRes,
              fare = (.actualFare) =<< mbRideInfoRes
            }

    mkStationLocationWithLookup :: (BeamFlow m r, EncFlow m r) => FRFSTicketBooking -> Text -> ServiceHandle m -> m TIT.Location
    mkStationLocationWithLookup frfsTicket stationId iHandle = do
      mbStation <- case iHandle.mbFindStationByIdWithContext of
        Just findStationByIdWithContext ->
          findStationByIdWithContext frfsTicket.merchantOperatingCityId frfsTicket.vehicleType stationId
        Nothing -> return Nothing

      case mbStation of
        Just station ->
          return
            TIT.Location
              { lat = fromMaybe 0.00 station.lat,
                lon = fromMaybe 0.00 station.lon,
                street = Nothing,
                city = Nothing,
                state = Nothing,
                country = Nothing,
                building = Nothing,
                areaCode = Just station.code,
                area = Just station.name
              }
        Nothing -> return $ mkStationLocationFallback stationId

    mkStationLocationFallback :: Text -> TIT.Location
    mkStationLocationFallback stationId =
      TIT.Location
        { lat = 0.00,
          lon = 0.00,
          street = Nothing,
          city = Nothing,
          state = Nothing,
          country = Nothing,
          building = Nothing,
          areaCode = Just stationId,
          area = Just stationId
        }

    mkLocation :: Maybe Common.LocationAPIEntity -> TIT.Location
    mkLocation mbLocAPIEnt =
      TIT.Location
        { lat = maybe 0.00 (.lat) mbLocAPIEnt,
          lon = maybe 0.00 (.lon) mbLocAPIEnt,
          street = (.street) =<< mbLocAPIEnt,
          city = (.city) =<< mbLocAPIEnt,
          state = (.state) =<< mbLocAPIEnt,
          country = (.country) =<< mbLocAPIEnt,
          building = (.building) =<< mbLocAPIEnt,
          areaCode = (.areaCode) =<< mbLocAPIEnt,
          area = (.area) =<< mbLocAPIEnt
        }

    updateChats :: [Chat] -> Bool -> Bool -> [Common.Message] -> [D.MediaFile] -> UTCTime -> [Chat]
    updateChats issueChats shouldCreateTicket alwaysAppendReplies messages mediaFiles_ now =
      let issueDescriptionChats = [mkIssueChat IssueDescription "" now]
          issueMediaFileChats = map (\mediaFile -> mkIssueChat MediaFile mediaFile.id.getId now) mediaFiles_
          chatsWithDescAndMediaFiles =
            if shouldCreateTicket || not (null issueChats)
              then issueChats ++ issueDescriptionChats ++ issueMediaFileChats
              else issueChats
       in chatsWithDescAndMediaFiles
            ++ ( if not (null issueChats) || alwaysAppendReplies
                   then map (\message -> mkIssueChat IssueMessage message.id.getId now) messages
                   else []
               )

    -- Resolves each pre-ticket Chat pointer (bot IssueMessage / user IssueOption
    -- tap) into its actual text, mirroring recreateIssueChats's resolution.
    -- Returns entries in chronological order as 'Left' (bot/"Auto Reply") or
    -- 'Right' (user-authored) text, WITHOUT forwarding anything yet — the
    -- caller needs the resolved list before deciding the createTicket body
    -- (see 'forwardResolvedHistory' below for why). Skips MediaFile/
    -- IssueDescription entries — the frontend never includes those in the
    -- pre-submit chats list (they're appended separately by updateChats).
    resolveHistoricalChats :: (BeamFlow m r) => [Chat] -> Identifier -> Language -> D.IssueConfig -> Maybe RideInfoRes -> m [(Chat, Either Text Text)]
    resolveHistoricalChats issueChats identifier' language' issueConfig' mbRideInfoRes' =
      fmap catMaybes $
        forM issueChats $ \item -> case item.chatType of
          IssueMessage -> do
            mbIssueMessageTranslation <- CQIM.findByIdAndLanguage (Id item.chatId) language' identifier'
            let mbMessage = (\messageList -> listToMaybe $ mkIssueMessageList (Just messageList) language' issueConfig' mbRideInfoRes') . (: []) =<< mbIssueMessageTranslation
            pure $ (item,) . Left . (.message) <$> mbMessage
          IssueOption -> do
            mbIssueOptionTranslation <- CQIO.findByIdAndLanguage (Id item.chatId) language' identifier'
            let mbIssueOption = mkIssueOptionList issueConfig' language' mbRideInfoRes' <$> mbIssueOptionTranslation
            pure $ (item,) . Right . (.option) <$> mbIssueOption
          _ -> pure Nothing

    -- Forwards already-resolved history entries (see 'resolveHistoricalChats')
    -- onto the now-created Xyne thread, in order.
    forwardResolvedHistory :: (EncFlow m r, BeamFlow m r) => [(Chat, Either Text Text)] -> D.IssueReport -> Identifier -> ServiceHandle m -> m ()
    forwardResolvedHistory resolvedHistory issueReport' identifier' issueHandle' =
      forM_ resolvedHistory $ \(chat, entry) -> do
        let externalId = Just $ xyneChatExternalId issueReport'.id chat
        case entry of
          Left botMessage -> forwardChatToTicketServiceAs "Auto Reply" issueReport' identifier' issueHandle' botMessage [] externalId
          Right userText -> forwardChatToTicketService issueReport' identifier' issueHandle' userText [] externalId

    generateDashboardRideInfoUrl :: MerchantConfig -> Maybe Ride -> Text -> Text -> Maybe Text
    generateDashboardRideInfoUrl merchantConfig mbRide merchantShortId cityCode =
      case (merchantConfig.dashboardMediaFileUrlPattern, mbRide) of
        (Just filePattern, Just rideInfo) ->
          Just $
            filePattern
              & T.replace "<RIDES_OR_SOS>" "rides"
              & T.replace "<ID>" rideInfo.id.getId
              & T.replace "<RIDE_ID>" rideInfo.id.getId
              & T.replace "<MERCHANT_SHORT_ID>" merchantShortId
              & T.replace "<CITY_CODE>" cityCode
        _ -> Nothing

issueInfo ::
  ( EsqDBReplicaFlow m r,
    BeamFlow m r
  ) =>
  Id D.IssueReport ->
  (Id Person, Id Merchant, Id MerchantOperatingCity) ->
  Maybe Language ->
  ServiceHandle m ->
  Identifier ->
  m Common.IssueInfoRes
issueInfo issueReportId (personId, merchantId, merchantOpCityId) mbLanguage issueHandle identifier = do
  language <- getLanguage personId mbLanguage issueHandle
  issueReport <- QIR.findById issueReportId >>= fromMaybeM (IssueReportDoesNotExist issueReportId.getId)
  unless (issueReport.personId == personId) $
    throwError (InvalidRequest "This issue does not belong to the caller.")
  mediaFiles <- CQMF.findAllInForIssueReportId issueReport.mediaFiles issueReportId identifier
  mbRideInfoRes <- mapM (getRideInfoWithFareLabels issueHandle language merchantId merchantOpCityId) issueReport.rideId
  let adjMerchantOpCityId = maybe merchantOpCityId Id ((.merchantOperatingCityId) =<< mbRideInfoRes)
  issueConfig <-
    issueHandle.findIssueConfig adjMerchantOpCityId identifier
      >>= fromMaybeM (IssueConfigNotFound adjMerchantOpCityId.getId)
  (categoryLabel, categoryId, mbCategoryName) <- case issueReport.categoryId of
    Nothing -> pure (issueReport.categoryName, Nothing, issueReport.categoryName)
    Just catId -> do
      (issueCategory, _) <- CQIC.findByIdAndLanguage catId language identifier >>= fromMaybeM (IssueCategoryNotFound catId.getId)
      -- A bot-chosen name is what the customer saw; prefer it over the category row.
      pure (Just (fromMaybe (issueCategory.category & T.toUpper & T.replace " " "_") issueReport.categoryName), Just catId, Just issueCategory.category)
  -- Same "real subcategory, not just whatever was tapped last" resolution
  -- used at ticket-creation time (see 'resolveSubCategoryOptionId') — kept
  -- consistent here so the customer's own view of their issue never shows a
  -- different subcategory than what actually went into the ticket.
  mbSubCategoryOptionId <- maybe (pure Nothing) (\catName -> resolveSubCategoryOptionId issueReport.chats issueReport.optionId catName identifier) mbCategoryName
  mbIssueOption <- (join <$>) $
    forM mbSubCategoryOptionId $ \subCategoryOptionId ->
      CQIO.findByIdAndLanguage subCategoryOptionId language identifier
  issueChats <- recreateIssueChats issueReport issueConfig mbRideInfoRes language identifier
  issueOptions <-
    if null issueReport.chats
      then pure []
      else CQIO.findAllActiveByMessageAndLanguage (Id (last issueReport.chats).chatId) language identifier
  pure $
    Common.IssueInfoRes
      { issueReportId = issueReport.id,
        issueReportShortId = issueReport.shortId,
        categoryLabel = categoryLabel,
        option = mkIssueOption <$> mbIssueOption,
        assignee = issueReport.assignee,
        description = issueReport.description,
        status = issueReport.status,
        mediaFiles = mkMediaFiles mediaFiles,
        createdAt = issueReport.createdAt,
        chats = issueChats,
        options = map (mkIssueOptionList issueConfig language mbRideInfoRes) issueOptions,
        categoryId = categoryId
      }

updateIssueOption ::
  BeamFlow m r =>
  Id D.IssueReport ->
  (Id Person, Id Merchant) ->
  Common.IssueUpdateReq ->
  Identifier ->
  m APISuccess
updateIssueOption issueReportId (_, _) Common.IssueUpdateReq {..} identifier = do
  void $ QIR.findById issueReportId >>= fromMaybeM (IssueReportDoesNotExist issueReportId.getId)
  void $ CQIO.findByIdAndCategoryId optionId categoryId identifier >>= fromMaybeM (IssueOptionInvalid optionId.getId categoryId.getId)
  _ <- QIR.updateOption issueReportId optionId
  pure Success

deleteIssue ::
  ( EsqDBReplicaFlow m r,
    BeamFlow m r
  ) =>
  Id D.IssueReport ->
  (Id Person, Id Merchant) ->
  Identifier ->
  m APISuccess
deleteIssue issueReportId (personId, _) identifier = do
  unlessM (B.runInReplica (QIR.isSafeToDelete issueReportId personId)) $
    throwError (InvalidRequest "This issue is either already deleted, or is not associated to this person.")
  issueReport <- QIR.findById issueReportId >>= fromMaybeM (IssueReportDoesNotExist issueReportId.getId)
  whenM (isShareDocumentsReport identifier issueReport) $
    throwError (InvalidRequest "The share documents chat cannot be deleted.")
  _ <- QIR.updateAsDeleted issueReportId
  CQMF.invalidateMediaFileCache issueReport.mediaFiles (Just issueReportId) identifier
  pure Success

updateIssueStatus ::
  ( EsqDBReplicaFlow m r,
    EncFlow m r,
    BeamFlow m r
  ) =>
  (Id Person, Id Merchant, Id MerchantOperatingCity) ->
  Id D.IssueReport ->
  Maybe Language ->
  Common.IssueStatusUpdateReq ->
  ServiceHandle m ->
  Identifier ->
  m Common.IssueStatusUpdateRes
updateIssueStatus (personId, merchantId, merchantOpCityId) issueReportId mbLanguage Common.IssueStatusUpdateReq {..} issueHandle identifier = do
  Redis.withWaitAndLockRedis (makeIssueReportKey issueReportId) 60 50000 $ do
    language <- getLanguage personId mbLanguage issueHandle
    issueReport <- QIR.findById issueReportId >>= fromMaybeM (IssueReportDoesNotExist issueReportId.getId)
    mbRideInfoRes <- mapM (getRideInfoWithFareLabels issueHandle language merchantId merchantOpCityId) issueReport.rideId
    if issueReport.status == NOT_APPLICABLE
      then pure Common.IssueStatusUpdateRes {messages = []}
      else case (status, customerResponse) of
        -- Customer answered "Not satisfied" to the post-resolution satisfaction prompt.
        -- Keep status as RESOLVED and append the configured reopen-prompt messages so the
        -- frontend can render "Do you want to reopen?" Yes/No. Idempotent: re-issuing the
        -- same answer just re-fetches the same messages without growing the chat.
        (RESOLVED, Just Common.ESCALATE) -> do
          QIR.updateCustomerResponse issueReportId Common.ESCALATE
          whenJust customerRating $ \rating -> updateTicketCsat issueReport rating merchantId merchantOpCityId issueHandle
          issueConfig <- issueHandle.findIssueConfig merchantOpCityId identifier >>= fromMaybeM (InternalError "IssueConfigNotFound")
          issueMessageTranslation <- mapM (\messageId -> CQIM.findByIdAndLanguage messageId language identifier) issueConfig.onCustomerNotSatisfiedMsgs
          let issueMessages = mkIssueMessageList (sequence issueMessageTranslation) language issueConfig mbRideInfoRes
          now <- getCurrentTime
          let newChatIds = map ((.getId) . (.id)) issueMessages
              alreadyAppended = not (null newChatIds) && all (\cid -> any (\c -> c.chatId == cid) issueReport.chats) newChatIds
              updatedChats =
                if alreadyAppended
                  then issueReport.chats
                  else issueReport.chats ++ map (\message -> mkIssueChat IssueMessage message.id.getId now) issueMessages
          unless alreadyAppended $ do
            QIR.updateChats issueReportId updatedChats
            mapM_ (\message -> forwardChatToTicketServiceAs "Auto Reply" issueReport identifier issueHandle message.message [] (Just $ xyneHistoricalExternalId message.id.getId issueReport.id now)) issueMessages
          pure $ Common.IssueStatusUpdateRes {messages = issueMessages}
        _ | issueReport.status == status -> pure Common.IssueStatusUpdateRes {messages = []}
        (CLOSED, _) -> do
          QIR.updateStatusAssignee issueReport.id (Just status) issueReport.assignee
          whenJust customerResponse $ QIR.updateCustomerResponse issueReportId
          updateTicketStatus issueReport TIT.Closed merchantId merchantOpCityId issueHandle identifier "Ticket closed"
          whenJust customerRating $ \rating -> updateTicketCsat issueReport rating merchantId merchantOpCityId issueHandle
          pure $
            Common.IssueStatusUpdateRes
              { messages = []
              }
        (REOPENED, _) -> do
          QIR.updateIssueReopenedCount issueReportId (issueReport.reopenedCount + 1)
          QIR.updateStatusAssignee issueReport.id (Just status) issueReport.assignee
          whenJust customerResponse $ QIR.updateCustomerResponse issueReportId
          updateTicketStatus issueReport TIT.Reopened merchantId merchantOpCityId issueHandle identifier "Ticket reopened"
          whenJust customerRating $ \rating -> updateTicketCsat issueReport rating merchantId merchantOpCityId issueHandle
          issueConfig <- issueHandle.findIssueConfig merchantOpCityId identifier >>= fromMaybeM (InternalError "IssueConfigNotFound")
          isShareDocuments <- isShareDocumentsReport identifier issueReport
          let reopenMsgs = if isShareDocuments then [] else issueConfig.onIssueReopenMsgs
          issueMessageTranslation <- mapM (\messageId -> CQIM.findByIdAndLanguage messageId language identifier) reopenMsgs
          let issueMessages = mkIssueMessageList (sequence issueMessageTranslation) language issueConfig mbRideInfoRes
          now <- getCurrentTime
          let updatedChats = issueReport.chats ++ map (\message -> mkIssueChat IssueMessage message.id.getId now) issueMessages
          QIR.updateChats issueReportId updatedChats
          mapM_ (\message -> forwardChatToTicketServiceAs "Auto Reply" issueReport identifier issueHandle message.message [] (Just $ xyneHistoricalExternalId message.id.getId issueReport.id now)) issueMessages
          pure $
            Common.IssueStatusUpdateRes
              { messages = issueMessages
              }
        _ -> throwError $ InternalError "Cannot Update Issue : Incorrect Status Provided"

updateTicketStatus ::
  ( EncFlow m r,
    BeamFlow m r
  ) =>
  D.IssueReport ->
  TIT.TicketStatus ->
  Id Merchant ->
  Id MerchantOperatingCity ->
  ServiceHandle m ->
  Identifier ->
  Text ->
  m ()
updateTicketStatus issueReport status merchantId merchantOperatingCityId issueHandle identifier comment =
  case issueReport.ticketId of
    Nothing -> return ()
    Just ticketId -> do
      mbCategory <- maybe (pure Nothing) (`CQIC.findById` identifier) issueReport.categoryId
      let mbChannelId = issueXyneChannelId issueReport mbCategory
      now <- getCurrentTime
      ticketResponse <-
        withTryCatch
          "updateTicket:updateIssue"
          -- issueDetails.issueId carries our IssueReport id as Xyne's threadId
          -- (see Kernel.External.Ticket.Interface.XyneSpaces.updateTicket);
          -- ticketId above is the provider's own opaque ticket id.
          (issueHandle.updateTicket merchantId merchantOperatingCityId (issueReport.additionalTicketIds <|> Just ticketId) TIT.UpdateTicketReq {comment = comment, ticketId = ticketId, status = status, rideDescription = Nothing, issueDetails = Just TIT.UpdateIssueDetails {issueDescription = Nothing, issueId = Just issueReport.id.getId, mediaFiles = Nothing, subCategory = Nothing, vehicleCategory = Nothing, category = Nothing}, requesterId = Nothing, ticketContext = Nothing, name = Nothing, phoneNo = Nothing, xyneChannelId = mbChannelId, xyneExternalId = Just $ xyneStatusExternalId status issueReport.id now})
      case ticketResponse of
        Left err -> logTagInfo "Update Ticket API failed - " $ show err
        Right _ -> return ()
      -- Additionally sync status via the XyneSpaces status-only endpoint when
      -- the app wires it. Best-effort — a failure here must not shadow the
      -- comment-write above. Uses whichever ticketId is stored on the primary
      -- (or the secondary, when present) as Xyne's identifier.
      whenJust issueHandle.mbUpdateTicketStatus $ \syncStatus -> do
        let xyneTicketId = fromMaybe ticketId issueReport.additionalTicketIds
        void $
          withTryCatch
            "updateTicketStatus:xyne"
            (syncStatus merchantId merchantOperatingCityId TIT.UpdateTicketStatusReq {xyneTicketId = xyneTicketId, status = status, xyneChannelId = mbChannelId})

-- | Best-effort CSAT sync to the ticket provider (XyneSpaces-only endpoint).
-- Narrower than 'updateTicketStatus' by design: a satisfaction rating is a
-- distinct event from a chat comment, so no 'updateTicket' comment-write
-- accompanies it. No-op when the issue has no provider ticket or the app does
-- not wire 'mbUpdateTicketCsat'.
updateTicketCsat ::
  ( EncFlow m r,
    BeamFlow m r
  ) =>
  D.IssueReport ->
  Common.CustomerRating ->
  Id Merchant ->
  Id MerchantOperatingCity ->
  ServiceHandle m ->
  m ()
updateTicketCsat issueReport rating merchantId merchantOperatingCityId issueHandle =
  case issueReport.ticketId of
    Nothing -> return ()
    Just ticketId ->
      whenJust issueHandle.mbUpdateTicketCsat $ \syncCsat -> do
        let xyneTicketId = fromMaybe ticketId issueReport.additionalTicketIds
            -- Only "GOOD" is confirmed from Xyne's docs (see the caveat on
            -- 'TIT.UpdateTicketCsatReq'); "BAD" and the 5/1 score pairing are
            -- unverified against Xyne's schema and may need adjusting.
            (ratingText, score) = case rating of
              Common.THUMBS_UP -> ("GOOD" :: Text, 5 :: Int)
              Common.THUMBS_DOWN -> ("BAD", 1)
        void $
          withTryCatch
            "updateTicketCsat:xyne"
            (syncCsat merchantId merchantOperatingCityId TIT.UpdateTicketCsatReq {xyneTicketId = xyneTicketId, rating = ratingText, score = score, comment = Nothing})

processIssueReportTypeActions ::
  BeamFlow m r =>
  (Id Person, Id Merchant) ->
  Maybe IssueReportType ->
  Maybe Ride ->
  Maybe MerchantConfig ->
  Bool ->
  Identifier ->
  ServiceHandle m ->
  m ()
processIssueReportTypeActions (personId, merchantId) mbIssueReportType mbRide mbMerchantConfig isIssueReportCreated identifier issueHandle = do
  case mbIssueReportType of
    Just AC_RELATED_ISSUE -> processExternalIssueReporting AC_RELATED_ISSUE issueHandle
    Just DRIVER_TOLL_RELATED_ISSUE -> processExternalIssueReporting DRIVER_TOLL_RELATED_ISSUE issueHandle
    Just SYNC_BOOKING -> processBookingSyncReq issueHandle
    Just EXTRA_FARE_MITIGATION -> processExternalIssueReporting EXTRA_FARE_MITIGATION issueHandle
    Just DRUNK_AND_DRIVE_VIOLATION -> processExternalIssueReporting DRUNK_AND_DRIVE_VIOLATION issueHandle
    Just UNHYGIENIC_VEHICLE -> processExternalIssueReporting UNHYGIENIC_VEHICLE issueHandle
    Just VEHICLE_UNSAFE -> processExternalIssueReporting VEHICLE_UNSAFE issueHandle
    Nothing -> return ()
  where
    processBookingSyncReq :: BeamFlow m r => ServiceHandle m -> m ()
    processBookingSyncReq iHandle =
      case (iHandle.mbSyncRide, iHandle.mbFindLatestBookingByPersonId, iHandle.mbFindRideByBookingId, isIssueReportCreated) of
        (Just syncRide, Just findLatestBookingByPersonId, Just findRideByBookingId, False) -> do
          mbLatestBooking <- findLatestBookingByPersonId personId
          whenJust mbLatestBooking $ \latestBooking -> do
            mbLatestRide <- findRideByBookingId latestBooking.id merchantId
            whenJust mbLatestRide $ \latestRide -> do
              syncRes <- withTryCatch "syncRide:processIssueReportTypeActions" $ syncRide latestRide.merchantId latestRide.id
              case syncRes of
                Right _ -> pure ()
                Left err -> logTagInfo "Failed to sync ride for rideId-" (latestRide.id.getId <> "-error-" <> show err)
        _ -> pure ()

    processExternalIssueReporting :: BeamFlow m r => IssueReportType -> ServiceHandle m -> m ()
    processExternalIssueReporting issueReportType iHandle =
      whenJust iHandle.mbReportIssue $ \reportIssue -> do
        let mbCounterPartyUrl = (.counterPartyUrl) <$> mbMerchantConfig
            mbCounterPartyApiKey = (.counterPartyApiKey) <$> mbMerchantConfig
        case (mbRide, mbCounterPartyUrl, mbCounterPartyApiKey, isIssueReportCreated) of
          (Just ride, Just counterPartyUrl, Just counterPartyApiKey, True) -> do
            whenJust ride.counterPartyRideId $ \counterPRideId -> do
              checkForExistingIssues issueReportType ride.id
              reportIssueAPIRes <- withTryCatch "reportIssue:processExternalIssueReporting" $ reportIssue counterPartyUrl counterPartyApiKey counterPRideId issueReportType
              case reportIssueAPIRes of
                Right _ -> pure ()
                Left err -> case issueReportType of
                  AC_RELATED_ISSUE -> handleACIssueActions counterPartyUrl counterPartyApiKey iHandle
                  _ -> logTagInfo "Report Issue API failed for " $ show err
          _ -> pure ()

    checkForExistingIssues :: BeamFlow m r => IssueReportType -> Id Ride -> m ()
    checkForExistingIssues issueReportType rideId = do
      issueList <- QIR.findAllByPersonAndRideId personId rideId
      mapM_
        ( \issueRep -> do
            mbIssueRepOption <- maybe (return Nothing) (`CQIO.findById` identifier) issueRep.optionId
            whenJust mbIssueRepOption $ \iOption -> do
              let parsedLabel = A.decode . A.encode =<< iOption.label
              when (parsedLabel == Just issueReportType) $ throwError (IssueReportAlreadyExists rideId.getId)
        )
        issueList

    handleACIssueActions :: BeamFlow m r => BaseUrl -> Text -> ServiceHandle m -> m ()
    handleACIssueActions counterPartyUrl counterPartyApiKey iHandle =
      whenJust iHandle.mbReportACIssue $ \reportACIssue ->
        whenJust (mbRide >>= (.counterPartyRideId)) $ \counterPRideId -> do
          acIssueApiRes <- withTryCatch "reportACIssue:handleACIssueActions" $ reportACIssue counterPartyUrl counterPartyApiKey counterPRideId
          case acIssueApiRes of
            Right _ -> pure ()
            Left err -> logTagInfo "Report AC Issue API failed - " $ show err

mkIssueMessageList ::
  Maybe [(D.IssueMessage, D.DetailedTranslation, [Text])] ->
  Language ->
  D.IssueConfig ->
  Maybe RideInfoRes ->
  [Common.Message]
mkIssueMessageList mbList language issueConfig mbRideInfoRes =
  mkIssueMessageListWith (getConfigValue language issueConfig mbRideInfoRes) mbList

mkIssueMessageListWith ::
  (Text -> Text) ->
  Maybe [(D.IssueMessage, D.DetailedTranslation, [Text])] ->
  [Common.Message]
mkIssueMessageListWith resolvePlaceholder mbList = case mbList of
  Nothing -> []
  Just list ->
    map
      ( \(issueMessage, detailedTranslation, mediaFileUrls) -> do
          let message = fromMaybe issueMessage.message (detailedTranslation.contentTranslation <&> (.translation))
              messageTitle = (detailedTranslation.titleTranslation <&> (.translation)) <|> issueMessage.messageTitle
              messageAction = (detailedTranslation.actionTranslation <&> (.translation)) <|> issueMessage.messageAction
          Common.Message
            { id = issueMessage.id,
              message = messageTransformer mediaFileUrls message,
              messageTitle = messageTransformer mediaFileUrls <$> messageTitle,
              messageAction = messageTransformer mediaFileUrls <$> messageAction,
              label = fromMaybe "" issueMessage.label,
              mediaFileUrls,
              referenceCategoryId = issueMessage.referenceCategoryId,
              referenceOptionId = issueMessage.referenceOptionId
            }
      )
      list
  where
    messageTransformer :: [Text] -> Text -> Text
    messageTransformer = transformText resolvePlaceholder

transformText :: (Text -> Text) -> [Text] -> Text -> Text
transformText getCfgValue mediaFileUrls text =
  T.strip $ replaceNewLineChar $ fst $ foldl' replacePatterns (text, mediaFileUrls) patterns
  where
    patterns :: [Text]
    patterns = do
      let regex :: Text = "\\{#[^#]*#\\}"
      getAllTextMatches (text =~ regex :: AllTextMatches [] Text)

    replacePatterns :: (Text, [Text]) -> Text -> (Text, [Text])
    replacePatterns (msg, urls) pattern_
      | "{#IMAGE_GROUP" `T.isPrefixOf` pattern_ =
        replaceImageGroup pattern_ urls msg
      | pattern_ == "{#IMAGE#}" =
        (replaceFirstImage pattern_ urls msg, drop 1 urls)
      | otherwise =
        let key = extractKey pattern_
            value = fromMaybe pattern_ (Just (getCfgValue key))
         in (T.replace pattern_ value msg, urls)

    extractKey :: Text -> Text
    extractKey pattern_ = T.drop 2 $ T.dropEnd 2 pattern_

    replaceNewLineChar :: Text -> Text
    replaceNewLineChar = T.replace "\n" "<br>"

    replaceFirstImage :: Text -> [Text] -> Text -> Text
    replaceFirstImage pattern_ urls txt =
      let (before, after) = T.breakOn pattern_ txt
       in case urls of
            [] -> txt
            (u0 : _)
              | T.null after -> txt
              | otherwise ->
                before <> (" {SUBPART}{IMAGE}{!!!} " <> u0 <> " ") <> T.drop (T.length pattern_) after

    replaceImageGroup :: T.Text -> [T.Text] -> T.Text -> (T.Text, [T.Text])
    replaceImageGroup pattern_ urls txt
      | null urls = (txt, urls)
      | otherwise =
        let (before, after) = T.breakOn pattern_ txt
            countText = T.takeWhile (/= '>') $ T.drop 20 pattern_
            count = maybe 0 (\n -> n) (readMaybe (T.unpack countText) :: Maybe Int)
            (groupUrls, remainingUrls) = splitAt count urls
            replacement = T.unwords $ map (\url -> "{IMAGE} " <> url <> " ") groupUrls
            newText = before <> "{SUBPART}{IMAGE_GROUP}{!!!} " <> replacement <> T.drop (T.length pattern_) after
         in (newText, remainingUrls)

getConfigValueWithoutRideInfo :: Language -> D.IssueConfig -> Text -> Text
getConfigValueWithoutRideInfo language issueConfig key
  | key `elem` ["MERCHANT", "SUPPORT_MAIL", "HEADING", "BODY"] = getConfigValue language issueConfig Nothing key
  | otherwise = "{#" <> key <> "#}"

getConfigValue :: Language -> D.IssueConfig -> Maybe RideInfoRes -> Text -> Text
getConfigValue language issueConfig mbRideInfoRes key = do
  let estimatedDistance = fromMaybe 0.0 $ (.estimatedDistance) =<< mbRideInfoRes
      chargeableDistance = fromMaybe 0.0 $ (.chargeableDistance) =<< mbRideInfoRes
      distanceDifference = estimatedDistance - chargeableDistance
      estimatedFare = maybe (HighPrecMoney 0.0) (.estimatedFare) mbRideInfoRes
      finalFare = fromMaybe 0.0 $ (.computedPrice) =<< mbRideInfoRes
      fareDifference = estimatedFare - finalFare
      fareBreakup = maybe [] (.fareBreakup) mbRideInfoRes
      driverPickupCharges = maybe 0.0 (.amount.amount) (getFareFromArray "DEAD_KILOMETER_FARE" fareBreakup)
      tollCharges = maybe 0.0 (.amount.amount) (getFareFromArray "TOLL_CHARGES" fareBreakup)
      petCharges = maybe 0.0 (.amount.amount) (getFareFromArray "PET_CHARGES" fareBreakup)
      driverAllowance = maybe 0.0 (.amount.amount) (getFareFromArray "DRIVER_ALLOWANCE" fareBreakup)
      airportConvenienceFee = maybe 0.0 (.amount.amount) (getFareFromArray "AIRPORT_CONVENIENCE_FEE" fareBreakup)
      businessDiscount = maybe 0.0 (.amount.amount) (getFareFromArray "BUSINESS_DISCOUNT" fareBreakup)
      personalDiscount = maybe 0.0 (.amount.amount) (getFareFromArray "PERSONAL_DISCOUNT" fareBreakup)
      priorityCharges = maybe 0.0 (.amount.amount) (getFareFromArray "PRIORITY_CHARGES" fareBreakup)
      tipAdded = maybe 0.0 (.amount.amount) (getFareFromArray "CUSTOMER_SELECTED_FARE" fareBreakup)
      driverAdditions = maybe 0.0 (.amount.amount) (getFareFromArray "DRIVER_SELECTED_FARE" fareBreakup)
      rideStopCharges = maybe 0.0 (.amount.amount) (getFareFromArray "RIDE_STOP_CHARGES" fareBreakup)
      luggageCharges = maybe 0.0 (.amount.amount) (getFareFromArray "LUGGAGE_CHARGE" fareBreakup)
      boothCharges = maybe 0.0 (.amount.amount) (getFareFromArray "BOOTH_CHARGE" fareBreakup)
      returnCharges = maybe 0.0 (.amount.amount) (getFareFromArray "RETURN_FEE" fareBreakup)
      schedulingCharges = maybe 0.0 (.amount.amount) (getFareFromArray "SCHEDULING_CHARGE" fareBreakup)
      waitingCharges = maybe 0.0 (.amount.amount) (getFareFromArray "WAITING_OR_PICKUP_CHARGES" fareBreakup)
      estimateFareBreakup = maybe [] (.estimateFareBreakup) mbRideInfoRes
      freeWaitingMinutes = maybe 0.0 (.amount) (getEstimateFromArray "FREE_WAITING_TIME_IN_MINUTES" estimateFareBreakup)
      waitingChargeRatePerMin = maybe 0.0 (.amount) (getEstimateFromArray "WAITING_CHARGE_RATE_PER_MIN" estimateFareBreakup)
      fareDecimals = getAccuracy $ maybe INR (.amount.currency) (listToMaybe fareBreakup)
      vehicleNo = maybe "" (formatVehicleNo . (.vehicleNo)) mbRideInfoRes
      driverName = maybe "" (.driverName) mbRideInfoRes
      driverPhoneNo = fromMaybe "" $ (.driverPhoneNo) =<< mbRideInfoRes
      vehicleServiceTierName = fromMaybe "" $ (.vehicleServiceTierName) =<< mbRideInfoRes
      mobileCountryCode = fromMaybe "+91" $ (.mobileCountryCode) =<< mbRideInfoRes
      merchantName =
        fromMaybe "" $
          issueConfig.messageTransformationConfig
            >>= ( \config ->
                    ((.translation) <$> (find (\t -> t.language == language) =<< config.merchantNameWTranslations))
                      <|> config.merchantName
                )
   in case key of
        "MERCHANT" -> merchantName
        "SUPPORT_MAIL" -> fromMaybe "" ((.supportEmail) =<< issueConfig.messageTransformationConfig)
        "ESTIMATED_DISTANCE" -> show estimatedDistance
        "FINAL_DISTANCE" -> show chargeableDistance
        "DISTANCE_DIFFERENCE" -> show distanceDifference
        "ESTIMATED_FARE" -> show estimatedFare
        "FINAL_FARE" -> show finalFare
        "FARE_DIFFERENCE" -> show (roundHighPrecMoney 2 fareDifference :: HighPrecMoney)
        "DRIVER_PICKUP_CHARGE" -> show driverPickupCharges
        "TOLL_CHARGES" -> show tollCharges
        "PET_CHARGES" -> show petCharges
        "BUSINESS_DISCOUNT" -> show businessDiscount
        "PERSONAL_DISCOUNT" -> show personalDiscount
        "PRIORITY_CHARGES" -> show priorityCharges
        "TIP_ADDED" -> show tipAdded
        "DRIVER_ADDITIONS" -> show driverAdditions
        "RIDE_STOP_CHARGES" -> show rideStopCharges
        "LUGGAGE_CHARGE" -> show luggageCharges
        "DRIVER_ALLOWANCE" -> show driverAllowance
        "AIRPORT_CONVENIENCE_FEE" -> show airportConvenienceFee
        "BOOTH_CHARGE" -> show boothCharges
        "RETURN_FEE" -> show returnCharges
        "SCHEDULING_CHARGE" -> show schedulingCharges
        "WAITING_CHARGES" -> formatMoney fareDecimals "" waitingCharges
        "FREE_WAITING_TIME_IN_MINUTES" -> show (round freeWaitingMinutes :: Int)
        "WAITING_CHARGE_RATE_PER_MIN" -> formatMoney fareDecimals "" waitingChargeRatePerMin
        "WAITING_TIME" -> waitingTimeText freeWaitingMinutes waitingChargeRatePerMin waitingCharges mbRideInfoRes
        "FARE_INVOICE" -> maybe "" fareInvoiceText mbRideInfoRes
        "HEADING" -> "{SUBPART}{HEADING}{!!!}"
        "BODY" -> "{SUBPART}{BODY}{!!!}"
        "VEHICLE_NUMBER" -> vehicleNo
        "DRIVER_NAME" -> driverName
        "DRIVER_MOBILE_NUMBER" -> mobileCountryCode <> " " <> driverPhoneNo
        "VEHICLE_SERVICE_TIER" -> vehicleServiceTierName
        others -> "{#" <> others <> "#}"
  where
    getFareFromArray :: Text -> [FareBreakup] -> Maybe FareBreakup
    getFareFromArray fareKey = find (\fareBreakup -> fareBreakup.description == fareKey)

    getEstimateFromArray :: Text -> [EstimateFareBreakup] -> Maybe EstimateFareBreakup
    getEstimateFromArray estimateKey = find (\estimate -> estimate.title == estimateKey)

    formatVehicleNo :: Text -> Text
    formatVehicleNo vehicleNo =
      let pattern_ = "^([A-Z]{2})([0-9]{2})([A-Z]*)([0-9]{4})$" :: String
          vehicleStr = T.unpack vehicleNo
          matches = vehicleStr =~ pattern_ :: (String, String, String, [String])
       in case matches of
            (_, _, _, [grp1, grp2, grp3, grp4]) ->
              let formatted = unwords [grp1, grp2] ++ (if null grp3 then "" else " " ++ grp3) ++ " " ++ grp4
               in T.pack formatted
            _ -> vehicleNo

toCents :: Int -> HighPrecMoney -> Integer
toCents decimals money = round (money * 10 ^ decimals)

formatMoney :: Int -> Text -> HighPrecMoney -> Text
formatMoney decimals symbol money =
  let cents = toCents decimals money
      centsPerUnit = 10 ^ decimals
   in (if cents < 0 then "-" else "") <> symbol <> show (abs cents `div` centsPerUnit) <> "." <> T.justifyRight decimals '0' (show (abs cents `mod` centsPerUnit))

waitingTimeText :: HighPrecMoney -> HighPrecMoney -> HighPrecMoney -> Maybe RideInfoRes -> Text
waitingTimeText freeMinutes ratePerMin charges mbRideInfoRes =
  show minutes <> " " <> maybe (fareLabelFallback "MINUTES") (`fareLabel` "MINUTES") mbRideInfoRes
  where
    minutes :: Int
    minutes = case (mbRideInfoRes >>= (.driverArrivalTime), mbRideInfoRes >>= (.rideStartTime)) of
      (Just arrivedAt, Just startedAt) -> max 0 (floor (diffUTCTime startedAt arrivedAt / 60))
      _ -> round (freeMinutes + if ratePerMin > 0 then charges / ratePerMin else 0)

fareInvoiceText :: RideInfoRes -> Text
fareInvoiceText rideInfo = maybe "" breakdownText rideInfo.fareBreakdown
  where
    label = fareLabel rideInfo
    section labelCode body = label labelCode <> ":<br>" <> body
    valueText labelCode value = label labelCode <> ": <b>" <> value <> "</b>"
    compareText estimated final = valueText "ESTIMATED" estimated <> " → " <> valueText "FINAL" final
    breakdownText breakdown =
      T.intercalate "<br><br>" $ [totalText] <> distanceText <> [breakupText]
      where
        decimals = getAccuracy breakdown.currency
        money = formatMoney decimals $ case breakdown.currency of
          EUR -> "€"
          INR -> "₹"
          USD -> "$"
          JOD -> "JD"
        moneyDiff amount = (if toCents decimals amount > 0 then "+" else "") <> money amount
        totalText = section "TOTAL_FARE" $ case breakdown.finalTotal of
          Just finalTotal -> compareText (money breakdown.estimatedTotal) (money finalTotal) <> "<br>" <> valueText "DIFFERENCE" (moneyDiff (finalTotal - breakdown.estimatedTotal))
          Nothing -> valueText "ESTIMATED" (money breakdown.estimatedTotal)
        distanceText = case (breakdown.estimatedDistance, breakdown.finalDistance) of
          (Just estimatedDistance, Just finalDistance) ->
            let estimatedMeters = round estimatedDistance :: Integer
                finalMeters = round finalDistance :: Integer
                diffMeters = finalMeters - estimatedMeters
             in [section "DISTANCE" $ compareText (show estimatedMeters <> " m") (show finalMeters <> " m") <> " (" <> (if diffMeters > 0 then "+" else "") <> show diffMeters <> " m)"]
          _ -> []
        breakupText = section "BREAKUP" $ T.intercalate "<br><br>" (map itemText (displayItems breakdown.items))
        itemText item = section item.code $ case (item.estimated, item.final) of
          (Just estimated, Just final) -> compareText (money estimated) (money final) <> " (" <> moneyDiff (final - estimated) <> ")"
          (Nothing, Just final) -> valueText "FINAL" (money final)
          (Just estimated, Nothing) -> valueText "ESTIMATED" (money estimated)
          (Nothing, Nothing) -> ""

displayItems :: [FareBreakdownItem] -> [FareBreakdownItem]
displayItems breakdownItems =
  itemsBeforeVat <> [FareBreakdownItem {code = "VAT", estimated = sumAmounts (.estimated), final = sumAmounts (.final)} | not (null vatItems)] <> filter (not . isVat) itemsFromVat
  where
    isVat item = item.code `elem` ["RIDE_VAT", "TOLL_VAT"]
    (itemsBeforeVat, itemsFromVat) = DL.break isVat breakdownItems
    vatItems = filter isVat breakdownItems
    sumAmounts amountOf = case mapMaybe amountOf vatItems of
      [] -> Nothing
      amounts -> Just (sum amounts)

fareLabelPrefix :: Text
fareLabelPrefix = "FARE_INVOICE_"

fareLabelHeadings :: [Text]
fareLabelHeadings = ["TOTAL_FARE", "ESTIMATED", "FINAL", "DIFFERENCE", "BREAKUP", "DISTANCE", "MINUTES"]

fareLabel :: RideInfoRes -> Text -> Text
fareLabel rideInfo labelCode = fromMaybe (fareLabelFallback labelCode) (Map.lookup labelCode rideInfo.fareLabels)

fareLabelFallback :: Text -> Text
fareLabelFallback = T.toTitle . T.toLower . T.replace "_" " "

withFareLabels :: BeamFlow m r => Language -> RideInfoRes -> m RideInfoRes
withFareLabels language rideInfo = do
  let labelCodes = DL.nub $ fareLabelHeadings <> maybe [] (map (.code) . displayItems . (.items)) rideInfo.fareBreakdown
  translationsRes <- withTryCatch "withFareLabels" $ QIT.findAllByLanguagesAndSentences (DL.nub [language, ENGLISH]) (map (fareLabelPrefix <>) labelCodes)
  pure $ case translationsRes of
    Left _ -> rideInfo
    Right translations ->
      let labelsFor lang = Map.fromList [(T.drop (T.length fareLabelPrefix) translation.sentence, translation.translation) | translation <- translations, translation.language == lang]
       in rideInfo {fareLabels = Map.union (labelsFor language) (labelsFor ENGLISH)}

getRideInfoWithFareLabels :: BeamFlow m r => ServiceHandle m -> Language -> Id Merchant -> Id MerchantOperatingCity -> Id Ride -> m RideInfoRes
getRideInfoWithFareLabels issueHandle language merchantId merchantOpCityId rideId =
  issueHandle.getRideInfo merchantId merchantOpCityId rideId >>= withFareLabels language

mkIssueOptionList ::
  D.IssueConfig -> Language -> Maybe RideInfoRes -> (D.IssueOption, Maybe D.IssueTranslation) -> Common.IssueOptionRes
mkIssueOptionList issueConfig language mbRideInfoRes =
  mkIssueOptionListWith (getConfigValue language issueConfig mbRideInfoRes)

mkIssueOptionListWith ::
  (Text -> Text) -> (D.IssueOption, Maybe D.IssueTranslation) -> Common.IssueOptionRes
mkIssueOptionListWith resolvePlaceholder (issueOption, issueTranslation) =
  Common.IssueOptionRes
    { issueOptionId = issueOption.id,
      label = fromMaybe (issueOption.option & T.toUpper & T.replace " " "_") issueOption.label,
      option = transformOption $ fromMaybe issueOption.option $ issueTranslation <&> (.translation),
      mandatoryUploads = issueOption.mandatoryUploads
    }
  where
    transformOption :: Text -> Text
    transformOption = transformText resolvePlaceholder []

recreateIssueChats :: BeamFlow m r => D.IssueReport -> D.IssueConfig -> Maybe RideInfoRes -> Language -> Identifier -> m [ChatDetail]
recreateIssueChats issueReport issueConfig mbRideInfoRes language =
  recreateIssueChatsWith (getConfigValue language issueConfig mbRideInfoRes) issueReport language

recreateIssueChatsWith :: BeamFlow m r => (Text -> Text) -> D.IssueReport -> Language -> Identifier -> m [ChatDetail]
recreateIssueChatsWith resolvePlaceholder issueReport language identifier =
  concat
    <$> mapM
      ( \item -> case item.chatType of
          IssueMessage -> do
            mbIssueMessageTranslation <- CQIM.findByIdAndLanguage (Id item.chatId) language identifier
            let mbMessage = (\messageList -> listToMaybe $ mkIssueMessageListWith resolvePlaceholder (Just messageList)) . (: []) =<< mbIssueMessageTranslation
            let label = (.label) . fst_ =<< mbIssueMessageTranslation
            pure [mkChatDetail item.chatId item.timestamp Text BOT (mbMessage <&> (.message)) (mbMessage >>= (.messageTitle)) (mbMessage >>= (.messageAction)) label]
          IssueOption -> do
            mbIssueOptionTranslation <- CQIO.findByIdAndLanguage (Id item.chatId) language identifier
            let mbIssueOption = mkIssueOptionListWith resolvePlaceholder <$> mbIssueOptionTranslation
                label = (.label) . fst =<< mbIssueOptionTranslation
            pure [mkChatDetail item.chatId item.timestamp Text USER (mbIssueOption <&> (.option)) Nothing Nothing label]
          IssueDescription -> pure [mkChatDetail item.chatId item.timestamp Text USER (Just issueReport.description) Nothing Nothing Nothing]
          -- A dangling media reference must not fail the whole chat history
          -- (and with it the dashboard issue info call) — skip just that entry.
          MediaFile ->
            CQMF.findById (Id item.chatId) identifier >>= \case
              Nothing -> do
                logWarning $ "Skipping missing media file " <> item.chatId <> " in chats of issue report " <> issueReport.id.getId
                pure []
              Just mediaFile -> do
                let mediaUrl = case mediaFile.status of
                      Just D.COMPLETED -> Just mediaFile.url
                      Nothing -> Just mediaFile.url
                      _ -> Nothing
                pure [mkChatDetail item.chatId item.timestamp (mediaTypeToMessageType mediaFile._type) USER mediaUrl Nothing Nothing Nothing]
      )
      issueReport.chats
  where
    mediaTypeToMessageType :: S3.FileType -> MessageType
    mediaTypeToMessageType = \case
      S3.Audio -> Audio
      S3.Image -> Image
      _ -> Text

    fst_ (x, _, _) = x

    mkChatDetail id timestamp chatType sender content title actionText label =
      Common.ChatDetail {..}

mkIssueChat :: ChatType -> Text -> UTCTime -> Chat
mkIssueChat chatType chatId timestamp =
  Chat {..}

-- | Convert a MediaFile into a payload usable by the outbound ticket
-- interface. When the app wires @mbFetchMediaBase64@ and it returns a base64
-- payload for this MediaFile, we emit a @data:@ URI (so downstream providers
-- like Xyne can fetch bytes without authenticating to rider-app's
-- @TokenAuth@-protected @/v2/issue/media@ endpoint). Otherwise — Beckn flow,
-- or an inbound Xyne CDN attachment with no @s3FilePath@ — we fall back to
-- @mediaFile.url@ and let the ticket interface do a plain HTTP fetch. The
-- MIME hint on the data URI is best-effort; the Xyne interface re-detects
-- the real MIME from the decoded bytes' magic before uploading.
mediaFileToTicketUri :: Monad m => ServiceHandle m -> D.MediaFile -> m Text
mediaFileToTicketUri iHandle mf = do
  mbB64 <- case iHandle.mbFetchMediaBase64 of
    Just fetch -> fetch mf
    Nothing -> pure Nothing
  case mbB64 of
    Just b64 -> pure $ "data:" <> fileTypeToMime mf._type <> ";base64," <> b64
    Nothing -> pure mf.url
  where
    fileTypeToMime :: S3.FileType -> Text
    fileTypeToMime = \case
      S3.Image -> "image/jpeg"
      S3.Audio -> "audio/mpeg"
      S3.Video -> "video/mp4"
      S3.PDF -> "application/pdf"
      _ -> "application/octet-stream"

-------------------------------------------------------------------------
-- Live chat (rider/driver-side) --------------------------------------

-- | The 'DCM.ChatSenderType' a rider/driver's own live chat messages are
-- stored under for the given side. Dashboard unread counts and mark-read must
-- use this too, or driver-side messages are never seen as unread.
chatSenderTypeFor :: Identifier -> DCM.ChatSenderType
chatSenderTypeFor = \case
  CUSTOMER -> DCM.SENDER_RIDER
  DRIVER -> DCM.SENDER_DRIVER
  IGM -> DCM.SENDER_DRIVER

-- | Rider (or driver) posts a chat message against an existing issue.
-- Enforces that the caller owns the issue before persisting. After the local
-- ChatMessage row is written, the message is forwarded to the merchant's
-- configured ticket service as an updateTicket call so the agent sees the
-- reply on the same thread they see the original ticket in (Xyne appends via
-- @threadId@; Zendesk/Kapture add a comment on the existing ticket).
--
-- Ticket-service forward is best-effort — a downstream failure is logged but
-- does not fail the chat write, mirroring the createTicket path.
createChatMessage ::
  (EncFlow m r, BeamFlow m r) =>
  Id Person ->
  Id D.IssueReport ->
  Identifier ->
  ServiceHandle m ->
  Common.CreateChatMessageReq ->
  m Common.ChatMessageItem
createChatMessage personId issueReportId identifier issueHandle req = do
  (issueReport, chatMsg) <- buildChatMessage personId issueReportId identifier req
  QCM.create chatMsg
  forwardChatToTicketService issueReport identifier issueHandle req.text chatMsg.mediaFileIds (Just $ xyneLiveMessageExternalId chatMsg.id issueReport.id)
  toChatMessageItem identifier chatMsg

-- | 'createChatMessage' for a chat that support reads only on the ticket service. The message is saved
-- after the service has taken it, so a message support never got fails here and is not shown as sent.
createDeliveredChatMessage ::
  (EncFlow m r, BeamFlow m r) =>
  Id Person ->
  Id D.IssueReport ->
  Identifier ->
  ServiceHandle m ->
  Common.CreateChatMessageReq ->
  m Common.ChatMessageItem
createDeliveredChatMessage personId issueReportId identifier issueHandle req = do
  (issueReport, chatMsg) <- buildChatMessage personId issueReportId identifier req
  tryForwardChatToTicketService issueReport identifier issueHandle req.text chatMsg.mediaFileIds (Just $ xyneLiveMessageExternalId chatMsg.id issueReport.id) >>= \case
    Left err -> do
      logError $ "Could not send a chat message of issue report " <> issueReportId.getId <> ": " <> show err
      throwError (InternalError "Could not send the message to support, please try again")
    Right () -> pure ()
  QCM.create chatMsg
  toChatMessageItem identifier chatMsg

buildChatMessage ::
  BeamFlow m r =>
  Id Person ->
  Id D.IssueReport ->
  Identifier ->
  Common.CreateChatMessageReq ->
  m (D.IssueReport, DCM.ChatMessage)
buildChatMessage personId issueReportId identifier req = do
  issueReport <-
    QIR.findById issueReportId
      >>= fromMaybeM (IssueReportDoesNotExist issueReportId.getId)
  unless (issueReport.personId == personId) $
    throwError (InvalidRequest "This issue does not belong to the caller.")
  now <- getCurrentTime
  msgId <- generateGUID
  let mediaIds = fromMaybe [] req.mediaFileIds
      senderType = chatSenderTypeFor identifier
      chatMsg =
        DCM.ChatMessage
          { id = msgId,
            issueReportId,
            senderId = personId,
            senderType,
            chatContentType = if null mediaIds then DCM.CHAT_TEXT else DCM.CHAT_MEDIA,
            message = req.text,
            mediaFileIds = mediaIds,
            readAt = Nothing,
            createdAt = now,
            merchantId = issueReport.merchantId
          }
  pure (issueReport, chatMsg)

-- | The Xyne channel for an issue: the special ride or share documents channel
-- it was created in, else its category's channel. 'Nothing' is the city's
-- usual channel.
-- Create, chat, status and feed all use this, so one thread stays in one
-- channel.
issueXyneChannelId :: D.IssueReport -> Maybe D.IssueCategory -> Maybe Text
issueXyneChannelId issueReport mbCategory = issueReport.xyneChannelId <|> (mbCategory >>= (.xyneChannelId))

-- | The city's Xyne routing for a new ticket. Without one, or if the lookup
-- fails, the ticket stays in its usual channel, unassigned; it is still
-- created.
findXyneTicketRouting :: MonadFlow m => ServiceHandle m -> Id Merchant -> Id MerchantOperatingCity -> m XyneTicketRouting
findXyneTicketRouting issueHandle merchantId mocId = case issueHandle.mbGetXyneTicketRouting of
  Nothing -> pure noRouting
  Just getRouting ->
    withTryCatch "xyne:ticketRouting" (getRouting merchantId mocId) >>= \case
      Right routing -> pure routing
      Left err -> do
        logError $ "Could not read the Xyne ticket routing for city " <> mocId.getId <> ", using the usual channel and no assignee: " <> show err
        pure noRouting
  where
    noRouting = XyneTicketRouting {specialRideChannelId = Nothing, shareDocumentsChannelId = Nothing, autoClosedAssigneeEmail = Nothing}

-- Xyne dedup keys. The live push and the /internal/xyne/webhook/issues fetch must
-- produce identical ids for the same message, so both go through these.
xyneLiveMessageExternalId :: Id DCM.ChatMessage -> Id D.IssueReport -> Text
xyneLiveMessageExternalId msgId threadId = msgId.getId <> "|" <> threadId.getId

-- Template ids (IssueMessage/IssueOption) are reused across issues and resends,
-- so the chat's own timestamp is what makes these unique.
xyneHistoricalExternalId :: Text -> Id D.IssueReport -> UTCTime -> Text
xyneHistoricalExternalId templateId threadId ts = templateId <> "|" <> threadId.getId <> "|" <> epochMillis ts

xyneChatExternalId :: Id D.IssueReport -> Chat -> Text
xyneChatExternalId threadId chat = xyneHistoricalExternalId chat.chatId threadId chat.timestamp

-- | The ticket of an issue report, without the ride and chat details that only its first create call has.
-- Both that call and a later retry start from it, so they stay the same.
issueTicketReq :: D.IssueReport -> Text -> Maybe D.IssueCategory -> Person -> Maybe Text -> MerchantConfig -> Identifier -> Text -> TIT.CreateTicketReq
issueTicketReq issueReport categoryText mbCategory person phoneNo merchantConfig identifier externalId =
  TIT.CreateTicketReq
    { category = categoryText,
      subCategory = Nothing,
      disposition = merchantConfig.kaptureDisposition,
      queue = merchantConfig.kaptureQueue,
      issueId = Just issueReport.id.getId,
      issueDescription = issueReport.description,
      mediaFiles = Nothing,
      name = Just $ fromMaybe "" person.firstName <> " " <> fromMaybe "" person.lastName,
      phoneNo,
      personId = person.id.getId,
      classification = castIdentifierToClassification identifier,
      rideDescription = Nothing,
      becknIssueId = issueReport.becknIssueId,
      ticketContext = Just TIT.IssueTicket,
      xyneChannelId = issueXyneChannelId issueReport mbCategory,
      xyneTicketBody = Nothing,
      xyneSenderName = Nothing,
      xyneExternalId = Just externalId,
      xyneBotLabel = Nothing,
      xyneCustomerRating = Nothing,
      xyneAirportType = Nothing,
      xyneFormFields = issueReport.ticketFormFields,
      xyneAssignedToEmail = Nothing
    }

castIdentifierToClassification :: Identifier -> TIT.Classification
castIdentifierToClassification = \case
  DRIVER -> TIT.DRIVER
  CUSTOMER -> TIT.CUSTOMER
  IGM -> TIT.IGM

xyneTicketFormFields :: TIT.CreateTicketReq -> Map.Map Text Text
xyneTicketFormFields = XyneTicket.buildCreateMetadata

xyneDescriptionExternalId :: Id D.IssueReport -> Text
xyneDescriptionExternalId threadId = "description|" <> threadId.getId

xyneStatusExternalId :: TIT.TicketStatus -> Id D.IssueReport -> UTCTime -> Text
xyneStatusExternalId status threadId ts = "status|" <> show status <> "|" <> threadId.getId <> "|" <> epochMillis ts

epochMillis :: UTCTime -> Text
epochMillis ts = show (floor (utcTimeToPOSIXSeconds ts * 1000) :: Integer)

-- | Forward a customer-side chat message to the merchant's configured ticket
-- service. Uses the original @IssueReport.id@ as the Xyne @threadId@ (via
-- @issueDetails.issueId@) so agents see the message appended to the same
-- Xyne desk thread; Zendesk/Kapture receive it as a comment on
-- @issueReport.ticketId@. Attached MediaFile URLs flow through
-- @issueDetails.mediaFiles@, which the Xyne interface uses to switch to the
-- multipart appDeskInbound path.
forwardChatToTicketService ::
  (EncFlow m r, BeamFlow m r) =>
  D.IssueReport ->
  Identifier ->
  ServiceHandle m ->
  Text ->
  [Id D.MediaFile] ->
  Maybe Text ->
  m ()
forwardChatToTicketService issueReport identifier issueHandle messageText mediaIds mbExternalId =
  tryForwardChatToTicketService issueReport identifier issueHandle messageText mediaIds mbExternalId >>= \case
    Left err -> logTagInfo "Update Ticket (chat) failed - " (show err)
    Right () -> pure ()

-- | 'forwardChatToTicketService' for a caller that has to know when the ticket service did not take the message.
tryForwardChatToTicketService ::
  (EncFlow m r, BeamFlow m r) =>
  D.IssueReport ->
  Identifier ->
  ServiceHandle m ->
  Text ->
  [Id D.MediaFile] ->
  Maybe Text ->
  m (Either SomeException ())
tryForwardChatToTicketService issueReport identifier issueHandle messageText mediaIds mbExternalId =
  case (issueReport.merchantId, issueReport.merchantOperatingCityId) of
    (Just merchantId, Just mocId) -> do
      -- Only forward when the app opts in (typically: primary ticket service
      -- is XyneSpaces). Without the gate, Zendesk/Kapture tickets would also
      -- receive duplicate comments from every chat write.
      shouldForward <- maybe (pure False) (\chk -> chk merchantId mocId) issueHandle.mbShouldForwardChatToTicketService
      if shouldForward then doForward merchantId mocId else pure (Right ())
    _ -> pure (Right ())
  where
    doForward merchantId mocId = do
      mbCategory <- case issueReport.categoryId of
        Just cid -> CQIC.findById cid identifier
        Nothing -> pure Nothing
      let mbXyneChannelId = issueXyneChannelId issueReport mbCategory
      mediaUrls <- fmap catMaybes . forM mediaIds $ \mfId -> do
        mbFile <- CQMF.findById mfId identifier
        traverse (mediaFileToTicketUri issueHandle) mbFile
      mbSender <- issueHandle.findPersonById issueReport.personId
      mbSenderName <- case mbSender of
        Just p ->
          let full = T.strip $ fromMaybe "" p.firstName <> " " <> fromMaybe "" p.lastName
           in pure $ if T.null full then Nothing else Just full
        Nothing -> pure Nothing
      mbSenderPhone <- case mbSender of
        Just p -> traverse decrypt p.mobileNumber
        Nothing -> pure Nothing
      -- When Xyne runs as a secondary its ticketId is in additionalTicketIds;
      -- when it runs as the primary its ticketId is in 'ticketId'. Falling back
      -- to 'issueReport.id.getId' preserves the historical behaviour of using
      -- the internal issueReportId as the Xyne threadId when no ticket has
      -- been created yet (e.g. Beckn IGM flows).
      let xyneTicketId =
            fromMaybe (fromMaybe issueReport.id.getId issueReport.ticketId) issueReport.additionalTicketIds
          ticketReq =
            TIT.UpdateTicketReq
              { comment = messageText,
                ticketId = xyneTicketId,
                status = TIT.Pending,
                rideDescription = Nothing,
                issueDetails =
                  Just
                    TIT.UpdateIssueDetails
                      { issueDescription = Nothing,
                        issueId = Just issueReport.id.getId,
                        mediaFiles = if null mediaUrls then Nothing else Just mediaUrls,
                        subCategory = Nothing,
                        vehicleCategory = Nothing,
                        category = (.category) <$> mbCategory
                      },
                requesterId = Nothing,
                ticketContext = Just TIT.IssueTicket,
                name = mbSenderName,
                phoneNo = mbSenderPhone,
                xyneChannelId = mbXyneChannelId,
                xyneExternalId = mbExternalId
              }
      -- Prefer the targeted-service handle so we hit Xyne regardless of
      -- whether it is the primary or a secondary. Fall back to the general
      -- 'updateTicket' (no fanout) when the handle is not wired.
      let call = case issueHandle.mbUpdateTicketOnService of
            Just onService -> onService merchantId mocId TicketTypes.XyneSpaces ticketReq
            Nothing -> issueHandle.updateTicket merchantId mocId (issueReport.additionalTicketIds <|> issueReport.ticketId) ticketReq
      void <$> withTryCatch "updateTicket:chatMessage" call

-- | Same forwarding behaviour as 'forwardChatToTicketService', but for messages
-- not authored by the ticket's own rider/driver (Control Centre dashboard replies,
-- system-generated Auto Reply prompts) — takes an explicit sender label instead of
-- resolving 'issueReport.personId' via 'findPersonById'.
forwardChatToTicketServiceAs ::
  BeamFlow m r =>
  Text ->
  D.IssueReport ->
  Identifier ->
  ServiceHandle m ->
  Text ->
  [Id D.MediaFile] ->
  Maybe Text ->
  m ()
forwardChatToTicketServiceAs senderLabel issueReport identifier issueHandle messageText mediaIds mbExternalId =
  case (issueReport.merchantId, issueReport.merchantOperatingCityId) of
    (Just merchantId, Just mocId) -> do
      shouldForward <- maybe (pure False) (\chk -> chk merchantId mocId) issueHandle.mbShouldForwardChatToTicketService
      when shouldForward $ doForward merchantId mocId
    _ -> pure ()
  where
    doForward merchantId mocId = do
      mbCategory <- case issueReport.categoryId of
        Just cid -> CQIC.findById cid identifier
        Nothing -> pure Nothing
      let mbXyneChannelId = issueXyneChannelId issueReport mbCategory
      mediaUrls <- fmap catMaybes . forM mediaIds $ \mfId -> do
        mbFile <- CQMF.findById mfId identifier
        traverse (mediaFileToTicketUri issueHandle) mbFile
      let xyneTicketId =
            fromMaybe (fromMaybe issueReport.id.getId issueReport.ticketId) issueReport.additionalTicketIds
          ticketReq =
            TIT.UpdateTicketReq
              { comment = messageText,
                ticketId = xyneTicketId,
                status = TIT.Pending,
                rideDescription = Nothing,
                issueDetails =
                  Just
                    TIT.UpdateIssueDetails
                      { issueDescription = Nothing,
                        issueId = Just issueReport.id.getId,
                        mediaFiles = if null mediaUrls then Nothing else Just mediaUrls,
                        subCategory = Nothing,
                        vehicleCategory = Nothing,
                        category = (.category) <$> mbCategory
                      },
                requesterId = Nothing,
                ticketContext = Just TIT.IssueTicket,
                name = Just senderLabel,
                phoneNo = Nothing,
                xyneChannelId = mbXyneChannelId,
                xyneExternalId = mbExternalId
              }
      let call = case issueHandle.mbUpdateTicketOnService of
            Just onService -> onService merchantId mocId TicketTypes.XyneSpaces ticketReq
            Nothing -> issueHandle.updateTicket merchantId mocId (issueReport.additionalTicketIds <|> issueReport.ticketId) ticketReq
      result <- withTryCatch "updateTicket:operatorOrAutoChatMessage" call
      case result of
        Right _ -> pure ()
        Left err -> logTagInfo "Update Ticket (operator/auto chat) failed - " (show err)

-- | Fetches chat messages on an issue ordered by createdAt ascending.
-- Optionally filters to messages strictly newer than @since@. Used by both
-- rider poll loops and dashboard scrollback views.
listChatMessages ::
  BeamFlow m r =>
  Id Person ->
  Id D.IssueReport ->
  Identifier ->
  Maybe UTCTime ->
  Maybe Int ->
  m [Common.ChatMessageItem]
listChatMessages personId issueReportId identifier mbSince mbLimit = do
  issueReport <-
    QIR.findById issueReportId
      >>= fromMaybeM (IssueReportDoesNotExist issueReportId.getId)
  unless (issueReport.personId == personId) $
    throwError (InvalidRequest "This issue does not belong to the caller.")
  messages <- QCM.findChatMessagesAfter issueReportId mbSince mbLimit
  mapM (toChatMessageItem identifier) messages

-- | Rider marks operator messages as read up to a given timestamp.
markChatRead ::
  BeamFlow m r =>
  Id Person ->
  Id D.IssueReport ->
  Identifier ->
  Common.MarkChatReadReq ->
  m APISuccess
markChatRead personId issueReportId identifier req = do
  issueReport <-
    QIR.findById issueReportId
      >>= fromMaybeM (IssueReportDoesNotExist issueReportId.getId)
  unless (issueReport.personId == personId) $
    throwError (InvalidRequest "This issue does not belong to the caller.")
  -- When the rider reads, we mark messages sent by SENDER_OPERATOR (the other party).
  -- Same applies for a driver reading; they read operator messages.
  let _ = identifier -- reserved for future per-role semantics
  QCM.markReadUpTo issueReportId DCM.SENDER_OPERATOR req.upTo
  pure Success

-- | Snapshot of the chat thread from the rider's perspective.
getChatState ::
  BeamFlow m r =>
  Id Person ->
  Id D.IssueReport ->
  m Common.ChatStateRes
getChatState personId issueReportId = do
  issueReport <-
    QIR.findById issueReportId
      >>= fromMaybeM (IssueReportDoesNotExist issueReportId.getId)
  unless (issueReport.personId == personId) $
    throwError (InvalidRequest "This issue does not belong to the caller.")
  unread <- QCM.countUnread issueReportId DCM.SENDER_OPERATOR
  -- Peek at the latest message so the client can refresh its UI timestamp.
  latest <- QCM.findChatMessagesAfter issueReportId Nothing (Just 1)
  let latestAt = case reverse latest of
        (c : _) -> Just c.createdAt
        [] -> Nothing
  pure $ Common.ChatStateRes {unread, latestMessageAt = latestAt}

toChatMessageItem :: BeamFlow m r => Identifier -> DCM.ChatMessage -> m Common.ChatMessageItem
toChatMessageItem identifier c = do
  mediaFiles <-
    mapM
      (\mfId -> CQMF.findById mfId identifier >>= fromMaybeM (FileDoesNotExist mfId.getId))
      c.mediaFileIds
  let readyMediaFiles = filter (\mf -> mf.status == Just D.COMPLETED || isNothing mf.status) mediaFiles
  pure $
    Common.ChatMessageItem
      { messageId = c.id.getId,
        senderType = c.senderType,
        chatContentType = c.chatContentType,
        text = c.message,
        mediaFiles = readyMediaFiles,
        mediaFileIds = (.id) <$> readyMediaFiles,
        deliveredAt = Nothing,
        readAt = c.readAt,
        createdAt = c.createdAt
      }

mkIssueOption :: (D.IssueOption, Maybe D.IssueTranslation) -> Text
mkIssueOption (issueOption, issueOptionTranslation) =
  fromMaybe issueOption.option $ (.translation) <$> issueOptionTranslation

mkMediaFiles :: [D.MediaFile] -> [Common.MediaFile_]
mkMediaFiles =
  foldr'
    ( \mediaFile mediaFileList -> do
        let isReady = mediaFile.status == Just D.COMPLETED || isNothing mediaFile.status
        if isReady
          then case mediaFile._type of
            S3.Audio -> Common.MediaFile_ S3.Audio mediaFile.url : mediaFileList
            S3.Image -> Common.MediaFile_ S3.Image mediaFile.url : mediaFileList
            S3.PDF -> Common.MediaFile_ S3.PDF mediaFile.url : mediaFileList
            S3.Video -> Common.MediaFile_ S3.Video mediaFile.url : mediaFileList
            _ -> mediaFileList
          else mediaFileList
    )
    []

makeIssueReportKey :: Id D.IssueReport -> Text
makeIssueReportKey id = "IssueReport:IssueReportId-" <> id.getId

---------------------------------------------------------
-- ApiCall engine (chat lookups) -------------------------

-- | Per-chat flow context: extracted response fields + builtins, keyed by
-- person + category so a fresh category flow starts clean. 24h TTL - the
-- lifetime of a support conversation, not durable state.
flowContextKey :: Id Person -> Id D.IssueCategory -> Text
flowContextKey personId categoryId = "issueFlowCtx:" <> personId.getId <> ":" <> categoryId.getId

loadFlowContext :: BeamFlow m r => Id Person -> Id D.IssueCategory -> m (Map.Map Text A.Value)
loadFlowContext personId categoryId =
  fromMaybe Map.empty <$> Redis.safeGet (flowContextKey personId categoryId)

saveFlowContext :: BeamFlow m r => Id Person -> Id D.IssueCategory -> Map.Map Text A.Value -> m ()
saveFlowContext personId categoryId ctx =
  Redis.setExp (flowContextKey personId categoryId) ctx 86400

-- | Walks ApiCall steps until an ordinary step is reached. Every failure mode
-- (bad config, missing integration, HTTP error, no matching branch) resolves
-- to the action's onError/default branch - a lookup may fail, the chat may not.
resolveApiCallSteps ::
  ( BeamFlow m r,
    HasField "selfBaseUrl" r BaseUrl
  ) =>
  Id Person ->
  Id D.IssueCategory ->
  Maybe (Id Ride) ->
  Maybe MerchantOperatingCity ->
  Language ->
  Identifier ->
  ServiceHandle m ->
  [(D.IssueMessage, D.DetailedTranslation, [Text])] ->
  Int ->
  m ([(D.IssueMessage, D.DetailedTranslation, [Text])], Map.Map Text A.Value)
resolveApiCallSteps personId categoryId mbRideId mbMerchantOpCity language identifier issueHandle initialList maxHops = do
  -- Fast path: most steps have no lookup, so skip the Redis read of stored
  -- flow context entirely; the pure builtins are still available for {{var}}
  -- interpolation on ordinary messages.
  if not (any (\(msg, _, _) -> msg.messageType == D.ApiCall) initialList)
    then pure (initialList, builtins)
    else do
      storedCtx <- loadFlowContext personId categoryId
      -- Left-biased union: builtins (personId, categoryId, …) must win over
      -- anything a previously stored flow context happens to contain.
      go initialList maxHops (Map.union builtins storedCtx)
  where
    builtins =
      Map.fromList $
        [ ("personId", A.String personId.getId),
          ("categoryId", A.String categoryId.getId)
        ]
          <> maybe [] (\rideId -> [("rideId", A.String rideId.getId)]) mbRideId
          <> maybe
            []
            ( \moCity ->
                [ ("merchantShortId", A.String moCity.merchantShortId.getShortId),
                  ("city", A.String (show moCity.city)),
                  ("merchantOperatingCityId", A.String moCity.id.getId)
                ]
            )
            mbMerchantOpCity

    go list hops ctx = case find (\(msg, _, _) -> msg.messageType == D.ApiCall) list of
      Nothing -> pure (list, ctx)
      Just (apiMsg, _, _)
        | hops <= 0 -> do
          logError $ "ApiCall engine: hop budget exhausted at message " <> apiMsg.id.getId <> "; serving non-lookup messages only"
          pure (filter (\(msg, _, _) -> msg.messageType /= D.ApiCall) list, ctx)
        | otherwise -> case A.decode . BSL.fromStrict . TE.encodeUtf8 =<< apiMsg.apiAction of
          Nothing -> do
            logError $ "ApiCall engine: message " <> apiMsg.id.getId <> " has messageType ApiCall but no decodable apiAction; skipping"
            pure (filter (\(msg, _, _) -> msg.messageType /= D.ApiCall) list, ctx)
          Just (action :: D.ApiCallAction) -> do
            (targetOptionId, ctx') <- runLookup action ctx
            saveFlowContext personId categoryId ctx'
            nextList <- CQIM.findAllActiveByOptionIdAndLanguage (Id targetOptionId) language identifier
            go nextList (hops - 1) ctx'

    runLookup action ctx = do
      mbIntegration <- QAI.findById (Id action.integrationId)
      case mbIntegration of
        Just integration | integration.isActive -> do
          let fields = maybe [] (map (\f -> (f.name, f.path))) (decodeJsonText integration.responseFieldsJson :: Maybe [DAI.ResponseFieldSpec])
          result <- case integration.kind of
            DAI.InternalRider -> case mbMerchantOpCity of
              Nothing -> pure (internalFailure "Internal lookup: merchant operating city could not be resolved")
              Just moCity -> do
                selfBaseUrl <- asks (.selfBaseUrl)
                runInternalLookup integration fields moCity.city selfBaseUrl moCity.merchantShortId.getShortId
            DAI.InternalDriver -> case mbMerchantOpCity of
              Nothing -> pure (internalFailure "Internal lookup: merchant operating city could not be resolved")
              Just moCity -> do
                counterpart <- maybe (pure Nothing) (\f -> f moCity.merchantId) issueHandle.mbCounterpartDashboardInfo
                case counterpart of
                  Nothing -> pure (internalFailure "Driver-side lookups are not configured for this merchant")
                  Just (driverBaseUrl, driverMerchantShortId) -> runInternalLookup integration fields moCity.city driverBaseUrl driverMerchantShortId
            -- External calls let a flow author reach any URL from inside the
            -- cluster; they are disabled outright.
            DAI.External -> pure (internalFailure "External lookups are disabled; use an internal lookup")
          case result.errorMessage of
            Nothing -> do
              let extracted = Map.mapMaybe identity result.extractedFields
                  ctx' = Map.union extracted ctx
                  matched = find (\branch -> JsonLogic.evalBool branch.condition ctx') action.branches
              pure (maybe (fromMaybe action.onErrorNextOptionId action.defaultNextOptionId) (.nextOptionId) matched, ctx')
            Just err -> do
              logError $ "ApiCall engine: integration " <> action.integrationId <> " failed: " <> err
              pure (action.onErrorNextOptionId, ctx)
        _ -> do
          logError $ "ApiCall engine: integration " <> action.integrationId <> " missing or inactive"
          pure (action.onErrorNextOptionId, ctx)

    -- Both internal kinds call a /direct-dashboard tree (rider-app's own, or
    -- driver-app's) with the engine's lookup token. The URL is rendered from
    -- the parsed template (built-ins only, safe path segments, encoded query)
    -- and sent as GET with only that token: no author headers or body. Which
    -- endpoint it reaches is then checked against the receiving app's
    -- issue_config.allowed_lookup_endpoints by its dashboard auth.
    runInternalLookup integration fields city baseUrl merchantShortId
      | integration.method /= DAI.GET = pure (internalFailure "Internal lookups are GET-only")
      | otherwise = do
        mbLookupToken <- issueHandle.selfLookupToken
        case mbLookupToken of
          Nothing -> pure (internalFailure "Internal lookups are not configured on this deployment")
          Just lookupToken -> case LookupGuard.renderLookupTemplate (Map.map valueToParamText builtins) integration.urlTemplate of
            Left err -> pure (internalFailure ("Lookup path rejected: " <> err))
            Right endpointTail -> do
              let base = showBaseUrl baseUrl
                  basePadded = if "/" `T.isSuffixOf` base then base else base <> "/"
                  url = basePadded <> "direct-dashboard/" <> merchantShortId <> "/" <> show city <> "/" <> endpointTail
              Executor.executeIntegration "GET" url [("token", lookupToken)] Nothing integration.timeoutMs fields Map.empty

    internalFailure msg =
      Executor.ExecutionResult
        { statusCode = Nothing,
          latencyMs = 0,
          extractedFields = Map.empty,
          rawResponse = Nothing,
          errorMessage = Just msg
        }

    decodeJsonText :: A.FromJSON a => Text -> Maybe a
    decodeJsonText = A.decode . BSL.fromStrict . TE.encodeUtf8

    valueToParamText :: A.Value -> Text
    valueToParamText (A.String s) = s
    valueToParamText (A.Number n) = T.pack (show n)
    valueToParamText (A.Bool b) = bool "false" "true" b
    valueToParamText v = TL.toStrict (TLE.decodeUtf8 (A.encode v))

-- | Fills {{var}} placeholders in served message text from the flow context,
-- so a resolved step can say "Your fare was {{fare}}". Unresolved placeholders
-- are left visible deliberately: they indicate a flow-config bug, and hiding
-- them would mask it.
interpolateMessage :: Map.Map Text A.Value -> Common.Message -> Common.Message
interpolateMessage ctx msg =
  msg{Common.message = substitute msg.message,
      Common.messageTitle = substitute <$> msg.messageTitle
     }
  where
    params = Map.map valueText ctx
    substitute = Executor.substituteTemplate params
    valueText (A.String s) = s
    valueText (A.Number n) = T.pack (show n)
    valueText (A.Bool b) = bool "false" "true" b
    valueText v = TL.toStrict (TLE.decodeUtf8 (A.encode v))

getTicketDetails ::
  ( BeamFlow m r,
    EncFlow m r
  ) =>
  Id D.IssueReport ->
  ServiceHandle m ->
  Bool ->
  m Common.IssueTicketDetailsRes
getTicketDetails issueReportId issueHandle includeDashboardFields = do
  issueReport <- QIR.findById issueReportId >>= fromMaybeM (IssueReportDoesNotExist issueReportId.getId)
  let ticketId = issueReport.ticketId
  mbKaptureResp <- case (ticketId, issueHandle.kaptureGetTicket) of
    (Just tid, Just getTicket) -> do
      merchantId <- issueReport.merchantId & fromMaybeM (InvalidRequest "MerchantId not found on issue report")
      merchantOpCityId <- issueReport.merchantOperatingCityId & fromMaybeM (InvalidRequest "MerchantOperatingCityId not found on issue report")
      listToMaybe <$> getTicket (cast merchantId) (cast merchantOpCityId) (TIT.GetTicketReq tid "all")
    _ -> pure Nothing
  pure $ mapToTicketDetailsRes issueReport mbKaptureResp includeDashboardFields

mapToTicketDetailsRes :: D.IssueReport -> Maybe TIT.GetTicketResp -> Bool -> Common.IssueTicketDetailsRes
mapToTicketDetailsRes issueReport mbResp includeDashboardFields =
  let td :: Maybe TIT.TicketTaskDetails
      td = mbResp >>= (.taskDetails)
      dashField :: (TIT.TicketTaskDetails -> Maybe Text) -> Maybe Text
      dashField f = if includeDashboardFields then td >>= f else Nothing
   in Common.IssueTicketDetailsRes
        { issueReportId = Just issueReport.id,
          issueReportShortId = issueReport.shortId,
          personId = Just issueReport.personId.getId,
          rideId = (.getId) <$> issueReport.rideId,
          categoryId = (.getId) <$> issueReport.categoryId,
          issueDescription = Just issueReport.description,
          issueStatus = Just $ show issueReport.status,
          createdAt = Just issueReport.createdAt,
          updatedAt = Just issueReport.updatedAt,
          ticketId = issueReport.ticketId,
          kaptureStatus = td >>= (.status),
          kaptureCategory = td >>= (.title),
          lastFollowUp = td >>= (.lastFollowUp),
          substatus = dashField (.substatus),
          assignedToName = dashField (.assignedToName),
          disposition = dashField (.disposition),
          slaStatus = dashField (.slaStatus),
          tat = dashField (.tat),
          sla = dashField (.sla),
          ticketUrl = dashField (.url),
          priority = dashField (.priority)
        }
