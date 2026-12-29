{-# OPTIONS_GHC -Wno-orphans #-}

module IssueManagement.Storage.Queries.Issue.IssueReport where

import qualified Data.Aeson as A
import qualified Data.Map.Strict as Map
import qualified Data.Time as T
import IssueManagement.Common
import IssueManagement.Domain.Types.Issue.IssueCategory
import IssueManagement.Domain.Types.Issue.IssueOption
import IssueManagement.Domain.Types.Issue.IssueReport as IssueReport
import qualified IssueManagement.Storage.Beam.Issue.IssueReport as BeamIR
import IssueManagement.Storage.BeamFlow
import IssueManagement.Tools.UtilsTH
import Kernel.Types.Id

create :: BeamFlow m r => IssueReport.IssueReport -> m ()
create = createWithKV

-- | Which issues the Xyne issues feed returns for one channel. An issue
-- belongs to the channel stored on it ('IssueReport.xyneChannelId', set for
-- special ride tickets), and to its city's usual channel when none is stored.
data XyneFeedChannelFilter = XyneFeedChannelFilter
  { channelId :: Text,
    -- | Cities whose usual channel this is.
    usualCityIds :: [Text]
  }

-- | 'mbCategoryName' matches reports that were filed under a category name
-- instead of a category row (pre-ticket bot submissions have no categoryId);
-- with both given, either match qualifies.
findAllWithOptions :: BeamFlow m r => Maybe Int -> Maybe Int -> Maybe IssueStatus -> Maybe (Id IssueCategory) -> Maybe Text -> Maybe Text -> Maybe (Id Person) -> Maybe (Id Ride) -> Maybe Text -> Maybe UTCTime -> Maybe UTCTime -> Id MerchantOperatingCity -> m (Int, [IssueReport])
findAllWithOptions mbLimit mbOffset mbStatus mbCategoryId mbCategoryName mbAssignee mbPersonId mbRideId mbDescriptionSearch mbFromDate mbToDate merchantOperatingCityId = do
  let categoryCond = case (mbCategoryId, mbCategoryName) of
        (Nothing, Nothing) -> []
        (Just cid, Nothing) -> [Is BeamIR.categoryId $ Eq (Just cid.getId)]
        (Nothing, Just name) -> [Is BeamIR.categoryName $ Eq (Just name)]
        (Just cid, Just name) -> [Or [Is BeamIR.categoryId $ Eq (Just cid.getId), Is BeamIR.categoryName $ Eq (Just name)]]
  let conditions =
        [ And $
            catMaybes
              [ fmap (Is BeamIR.status . Eq) mbStatus,
                fmap (Is BeamIR.assignee . Eq . Just) mbAssignee,
                fmap (Is BeamIR.personId . Eq . getId) mbPersonId,
                fmap (Is BeamIR.rideId . Eq . Just . getId) mbRideId,
                fmap (\search -> Is BeamIR.description $ Like ("%" <> search <> "%")) mbDescriptionSearch,
                fmap (Is BeamIR.createdAt . GreaterThanOrEq . T.utcToLocalTime T.utc) mbFromDate,
                fmap (Is BeamIR.createdAt . LessThanOrEq . T.utcToLocalTime T.utc) mbToDate
              ]
              <> categoryCond
              <> [ Is BeamIR.merchantOperatingCityId $ Eq (Just merchantOperatingCityId.getId),
                   -- Reports filed under a category name alone (pre-ticket bot) have no categoryId.
                   Or [Is BeamIR.categoryId $ Not $ Eq Nothing, Is BeamIR.categoryName $ Not $ Eq Nothing],
                   Is BeamIR.scheduledBookingTransactionId Null
                 ]
        ]
  issueReports <- findAllWithOptionsKV conditions (Desc BeamIR.createdAt) (Just limitVal) (Just offsetVal)
  return (length issueReports, issueReports)
  where
    limitVal = min (fromMaybe 10 mbLimit) 10
    offsetVal = fromMaybe 0 mbOffset

-- | Issues created within a date range (either end optional), oldest-first
-- — for external parties (Xyne) to page through and catch up on issues they
-- may have missed. Ordered on 'createdAt' rather than 'updatedAt':
-- 'updatedAt' shifts every time an issue is touched, which would reshuffle
-- rows across pages while offset-paging. 'mbEndDate' is inclusive, matching
-- 'findAllWithOptions''s 'mbToDate' convention above.
--
-- Uses 'findAllWithOptionsDb' (bypasses the KV/mesh read path) rather than
-- 'findAllWithOptionsKV': this condition list has no primary/secondary key
-- (only 'deleted' + 'createdAt', neither declared in this table's
-- 'enableKVPG' key set), and the dynamic mesh-config routing in
-- 'findAllWithOptionsKV' was observed to silently drop rows never written
-- to Redis under that shape — confirmed via direct inspection that Redis
-- holds zero keys for this table, so it isn't stale-cache data being
-- served, the KV routing itself misses them. A reconciliation read for an
-- external party needs Postgres-correct results more than KV-cache speed.
--
-- 'mbChannelFilter' narrows the result to the issues of one Xyne channel;
-- 'Nothing' keeps every issue.
findAllCreatedAfter :: BeamFlow m r => Maybe XyneFeedChannelFilter -> Maybe UTCTime -> Maybe UTCTime -> Maybe Int -> Maybe Int -> m [IssueReport]
findAllCreatedAfter mbChannelFilter mbSince mbEndDate mbLimit mbOffset = do
  let channelCond = case mbChannelFilter of
        Nothing -> []
        Just channelFilter ->
          let storedChannel = Is BeamIR.xyneChannelId $ Eq (Just channelFilter.channelId)
              noStoredChannelInUsualCities =
                And
                  [ Is BeamIR.merchantOperatingCityId $ In (map Just channelFilter.usualCityIds),
                    Is BeamIR.xyneChannelId $ Eq Nothing
                  ]
           in [Or $ storedChannel : [noStoredChannelInUsualCities | not (null channelFilter.usualCityIds)]]
      sinceCond = case mbSince of
        Nothing -> []
        Just ts -> [Is BeamIR.createdAt $ GreaterThan (T.utcToLocalTime T.utc ts)]
      endCond = case mbEndDate of
        Nothing -> []
        Just ts -> [Is BeamIR.createdAt $ LessThanOrEq (T.utcToLocalTime T.utc ts)]
  findAllWithOptionsDb
    [ And
        ( [ Is BeamIR.deleted $ Eq False,
            Is BeamIR.scheduledBookingTransactionId $ Eq Nothing
          ]
            <> channelCond
            <> sinceCond
            <> endCond
        )
    ]
    (Asc BeamIR.createdAt)
    mbLimit
    mbOffset

findById :: BeamFlow m r => Id IssueReport -> m (Maybe IssueReport)
findById (Id issueReportId) = findOneWithKV [And [Is BeamIR.id $ Eq issueReportId, Is BeamIR.deleted $ Eq False]]

findByShortId :: BeamFlow m r => ShortId IssueReport -> m (Maybe IssueReport)
findByShortId (ShortId issueReportShortId) = findOneWithKV [And [Is BeamIR.shortId $ Eq $ Just issueReportShortId, Is BeamIR.deleted $ Eq False]]

-- | The excluded categories are left out by the query and not after it, so a page is never short while there are more reports.
findAllByPerson :: BeamFlow m r => Id Person -> [Id IssueCategory] -> Maybe [IssueStatus] -> Maybe UTCTime -> Maybe Int -> Maybe Int -> m [IssueReport]
findAllByPerson (Id personId) excludedCategoryIds mbStatuses mbUpdatedFrom mbLimit mbOffset =
  findAllWithOptionsKV
    [ And $
        [Is BeamIR.personId $ Eq personId, Is BeamIR.deleted $ Eq False]
          <> [Or [Is BeamIR.categoryId $ Eq Nothing, Is BeamIR.categoryId $ Not $ In (map (Just . getId) excludedCategoryIds)] | not (null excludedCategoryIds)]
          <> maybe [] (\statuses -> [Is BeamIR.status $ In statuses]) mbStatuses
          <> maybe [] (\updatedFrom -> [Is BeamIR.updatedAt $ GreaterThanOrEq (T.utcToLocalTime T.utc updatedFrom)]) mbUpdatedFrom
    ]
    (Desc BeamIR.updatedAt)
    mbLimit
    mbOffset

findAllByPersonAndRideId :: BeamFlow m r => Id Person -> Id Ride -> m [IssueReport]
findAllByPersonAndRideId (Id personId) (Id rideId) = findAllWithOptionsKV [And [Is BeamIR.personId $ Eq personId, Is BeamIR.rideId $ Eq (Just rideId), Is BeamIR.deleted $ Eq False]] (Desc BeamIR.updatedAt) Nothing Nothing

-- | The first report a person opened under a category, for categories that keep one report per person.
findFirstByPersonAndCategory :: BeamFlow m r => Id Person -> Id IssueCategory -> m (Maybe IssueReport)
findFirstByPersonAndCategory (Id personId) (Id categoryId) =
  listToMaybe
    <$> findAllWithOptionsKV
      [And [Is BeamIR.personId $ Eq personId, Is BeamIR.categoryId $ Eq (Just categoryId), Is BeamIR.deleted $ Eq False]]
      (Asc BeamIR.createdAt)
      (Just 1)
      Nothing

safeToDelete :: BeamFlow m r => Id IssueReport -> Id Person -> m (Maybe IssueReport)
safeToDelete (Id issueReportId) (Id personId) = findOneWithKV [And [Is BeamIR.id $ Eq issueReportId, Is BeamIR.personId $ Eq personId, Is BeamIR.deleted $ Eq False]]

isSafeToDelete :: BeamFlow m r => Id IssueReport -> Id Person -> m Bool
isSafeToDelete issueReportId personId = do
  findSafeToDelete <- safeToDelete issueReportId personId
  return $ isJust findSafeToDelete

deleteByPersonId :: BeamFlow m r => Id Person -> m ()
deleteByPersonId (Id personId) = deleteWithKV [Is BeamIR.personId (Eq personId)]

updateAsDeleted :: BeamFlow m r => Id IssueReport -> m ()
updateAsDeleted issueReportId = do
  now <- getCurrentTime
  updateOneWithKV
    [ Set BeamIR.deleted True,
      Set BeamIR.updatedAt $ T.utcToLocalTime T.utc now
    ]
    [Is BeamIR.id (Eq $ getId issueReportId)]

updateStatusAssignee :: BeamFlow m r => Id IssueReport -> Maybe IssueStatus -> Maybe Text -> m ()
updateStatusAssignee issueReportId status assignee = do
  now <- getCurrentTime
  updateOneWithKV
    ([Set BeamIR.updatedAt $ T.utcToLocalTime T.utc now] <> [Set BeamIR.status (fromJust status) | isJust status] <> [Set BeamIR.assignee assignee | isJust assignee])
    [Is BeamIR.id (Eq $ getId issueReportId)]

updateOption :: BeamFlow m r => Id IssueReport -> Id IssueOption -> m ()
updateOption issueReportId (Id optionId) = do
  now <- getCurrentTime
  updateOneWithKV
    [Set BeamIR.optionId (Just optionId), Set BeamIR.updatedAt $ T.utcToLocalTime T.utc now]
    [Is BeamIR.id (Eq $ getId issueReportId)]

updateIssueStatus :: BeamFlow m r => Text -> IssueStatus -> m ()
updateIssueStatus ticketId status = do
  now <- getCurrentTime
  updateOneWithKV
    [Set BeamIR.status status, Set BeamIR.updatedAt $ T.utcToLocalTime T.utc now]
    [Is BeamIR.ticketId (Eq (Just ticketId))]

updateIssueReopenedCount :: BeamFlow m r => Id IssueReport -> Int -> m ()
updateIssueReopenedCount ticketId reopenedCount = do
  now <- getCurrentTime
  updateOneWithKV
    [Set BeamIR.reopenedCount (Just reopenedCount), Set BeamIR.updatedAt $ T.utcToLocalTime T.utc now]
    [Is BeamIR.id (Eq $ getId ticketId)]

updateCustomerResponse :: BeamFlow m r => Id IssueReport -> CustomerResponse -> m ()
updateCustomerResponse issueReportId response = do
  now <- getCurrentTime
  updateOneWithKV
    [Set BeamIR.customerResponse (Just response), Set BeamIR.updatedAt $ T.utcToLocalTime T.utc now]
    [Is BeamIR.id (Eq $ getId issueReportId)]

clearCustomerResponse :: BeamFlow m r => Id IssueReport -> m ()
clearCustomerResponse issueReportId = do
  now <- getCurrentTime
  updateOneWithKV
    [Set BeamIR.customerResponse Nothing, Set BeamIR.updatedAt $ T.utcToLocalTime T.utc now]
    [Is BeamIR.id (Eq $ getId issueReportId)]

updateTicketId :: BeamFlow m r => Id IssueReport -> Text -> m ()
updateTicketId issueId ticketId = do
  now <- getCurrentTime
  updateOneWithKV
    [Set BeamIR.ticketId (Just ticketId), Set BeamIR.updatedAt $ T.utcToLocalTime T.utc now]
    [Is BeamIR.id (Eq $ getId issueId)]

-- | Persists the primary ticketId, the secondary provider's ticketId (if
-- any) and the human-facing ticket number (if any) in one write.
updateTicketIds :: BeamFlow m r => Id IssueReport -> Text -> Maybe Text -> Maybe Text -> m ()
updateTicketIds issueId ticketId additionalTicketId ticketDisplayId = do
  now <- getCurrentTime
  updateOneWithKV
    [ Set BeamIR.ticketId (Just ticketId),
      Set BeamIR.additionalTicketIds additionalTicketId,
      Set BeamIR.ticketDisplayId ticketDisplayId,
      Set BeamIR.updatedAt $ T.utcToLocalTime T.utc now
    ]
    [Is BeamIR.id (Eq $ getId issueId)]

updateTicketFormFields :: BeamFlow m r => Id IssueReport -> Map.Map Text Text -> m ()
updateTicketFormFields issueId formFields = do
  now <- getCurrentTime
  updateOneWithKV
    [ Set BeamIR.ticketFormFields (Just $ A.toJSON formFields),
      Set BeamIR.updatedAt $ T.utcToLocalTime T.utc now
    ]
    [Is BeamIR.id (Eq $ getId issueId)]

findByTicketId :: BeamFlow m r => Text -> m (Maybe IssueReport)
findByTicketId ticketId = findOneWithKV [Is BeamIR.ticketId $ Eq (Just ticketId)]

findAllByTicketIds :: BeamFlow m r => [Text] -> m [IssueReport]
findAllByTicketIds ticketIds = findAllWithKV [Is BeamIR.ticketId $ In (map Just ticketIds)]

-- | Matches 'ticket_id' first; falls back to 'additional_ticket_ids'
-- (secondary provider) when that misses.
findByTicketIdOrAdditional :: BeamFlow m r => Text -> m (Maybe IssueReport)
findByTicketIdOrAdditional ticketId =
  findByTicketId ticketId
    >>= maybe (findOneWithKV [Is BeamIR.additionalTicketIds $ Eq (Just ticketId)]) (pure . Just)

updateChats :: BeamFlow m r => Id IssueReport -> [Chat] -> m ()
updateChats issueId chats = do
  now <- getCurrentTime
  updateOneWithKV
    [Set BeamIR.chats chats, Set BeamIR.updatedAt $ T.utcToLocalTime T.utc now]
    [Is BeamIR.id (Eq $ getId issueId)]

findByBecknIssueId :: BeamFlow m r => Text -> m (Maybe IssueReport)
findByBecknIssueId becknIssueId = findOneWithKV [Is BeamIR.becknIssueId $ Eq (Just becknIssueId)]

findByScheduledBookingTransactionId :: BeamFlow m r => Id MerchantOperatingCity -> Text -> m (Maybe IssueReport)
findByScheduledBookingTransactionId merchantOperatingCityId transactionId =
  findOneWithKV
    [ And
        [ Is BeamIR.merchantOperatingCityId $ Eq (Just merchantOperatingCityId.getId),
          Is BeamIR.scheduledBookingTransactionId $ Eq (Just transactionId),
          Is BeamIR.deleted $ Eq False
        ]
    ]

instance FromTType' BeamIR.IssueReport IssueReport where
  fromTType' BeamIR.IssueReportT {..} = do
    pure $
      Just
        IssueReport
          { id = Id id,
            shortId = ShortId <$> shortId,
            personId = Id personId,
            driverId = Id <$> driverId,
            rideId = Id <$> rideId,
            ticketBookingId = Id <$> ticketBookingId,
            scheduledBookingTransactionId = scheduledBookingTransactionId,
            merchantOperatingCityId = Id <$> merchantOperatingCityId,
            categoryId = Id <$> categoryId,
            optionId = Id <$> optionId,
            mediaFiles = Id <$> mediaFiles,
            createdAt = T.localTimeToUTC T.utc createdAt,
            updatedAt = T.localTimeToUTC T.utc updatedAt,
            merchantId = Id <$> merchantId,
            becknIssueId = becknIssueId,
            reopenedCount = fromMaybe 0 reopenedCount,
            customerResponse = customerResponse,
            ticketFormFields = ticketFormFields >>= parseFormFields,
            issueFlowType = issueFlowType,
            ..
          }
    where
      parseFormFields value = case A.fromJSON value of
        A.Success fields -> Just fields
        A.Error _ -> Nothing

instance ToTType' BeamIR.IssueReport IssueReport where
  toTType' IssueReport {..} = do
    BeamIR.IssueReportT
      { BeamIR.id = getId id,
        BeamIR.shortId = getShortId <$> shortId,
        BeamIR.personId = getId personId,
        BeamIR.driverId = getId <$> driverId,
        BeamIR.rideId = getId <$> rideId,
        BeamIR.ticketBookingId = getId <$> ticketBookingId,
        BeamIR.scheduledBookingTransactionId = scheduledBookingTransactionId,
        BeamIR.merchantOperatingCityId = getId <$> merchantOperatingCityId,
        BeamIR.description = description,
        BeamIR.assignee = assignee,
        BeamIR.status = status,
        BeamIR.categoryId = getId <$> categoryId,
        BeamIR.categoryName = categoryName,
        BeamIR.optionId = getId <$> optionId,
        BeamIR.deleted = deleted,
        BeamIR.mediaFiles = getId <$> mediaFiles,
        BeamIR.ticketId = ticketId,
        BeamIR.additionalTicketIds = additionalTicketIds,
        BeamIR.ticketDisplayId = ticketDisplayId,
        BeamIR.xyneChannelId = xyneChannelId,
        BeamIR.createdAt = T.utcToLocalTime T.utc createdAt,
        BeamIR.updatedAt = T.utcToLocalTime T.utc updatedAt,
        BeamIR.chats = chats,
        BeamIR.merchantId = getId <$> merchantId,
        BeamIR.becknIssueId = becknIssueId,
        BeamIR.reopenedCount = Just reopenedCount,
        BeamIR.customerResponse = customerResponse,
        BeamIR.issueFlowType = issueFlowType,
        BeamIR.submitLabel = submitLabel,
        BeamIR.ticketFormFields = A.toJSON <$> ticketFormFields
      }
