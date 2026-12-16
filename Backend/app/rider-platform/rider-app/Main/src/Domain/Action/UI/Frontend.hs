{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Domain.Action.UI.Frontend
  ( GetPersonFlowStatusRes,
    FrontendEvent (..),
    NotifyEventReq (..),
    NotifyEventResp,
    getPersonFlowStatus,
    notifyEvent,
  )
where

import Data.List (partition)
import qualified Data.Time as DT
import Domain.Action.UI.Booking
import qualified Domain.Action.UI.MultimodalConfirm as DMultimodal
import Domain.Action.UI.Quote
import qualified Domain.Types.Booking as DB
import qualified Domain.Types.Booking.API as Fields
import qualified Domain.Types.BookingCancellationReason as DBCR
import qualified Domain.Types.BookingStatus as DB
import Domain.Types.CancellationReason
import qualified Domain.Types.Extra.Ride as Fields
import qualified Domain.Types.Journey as DJ
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantPaymentMethod as DMPM
import qualified Domain.Types.Person as DP
import qualified Domain.Types.PersonFlowStatus as DPFS
import qualified Domain.Types.Ride as DRide
import qualified Domain.Types.RiderConfig as DRC
import qualified Domain.Types.Trip as DTrip
import Environment
import qualified Kernel.Beam.Functions as B
import Kernel.Prelude
import Kernel.Types.APISuccess (APISuccess)
import qualified Kernel.Types.APISuccess as APISuccess
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getConfig)
import qualified Lib.JourneyLeg.Types as JL
import qualified Lib.JourneyModule.Base as JM
import qualified Lib.JourneyModule.State.Types as JMState
import qualified SharedLogic.RideCompletionTracker as RideCompletionTracker
import qualified SharedLogic.SilentReallocation as SilentRealloc
import qualified Storage.CachedQueries.Person.PersonFlowStatus as QPFS
import qualified Storage.CachedQueries.ValueAddNP as QNP
import Storage.ConfigPilot.Config.RiderConfig (RiderConfigDimensions (..))
import qualified Storage.Queries.Booking as QB
import qualified Storage.Queries.BookingCancellationReason as QBCR
import qualified Storage.Queries.Journey as QJourney
import qualified Storage.Queries.JourneyLeg as QJourneyLeg
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.Ride as QR
import qualified Tools.Fields as Fields

data GetPersonFlowStatusRes = GetPersonFlowStatusRes
  { oldStatus :: Maybe DPFS.FlowStatus,
    currentStatus :: DPFS.FlowStatus,
    isValueAddNP :: Maybe Bool
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema)

data FrontendEvent = RATE_DRIVER_SKIPPED | SEARCH_CANCELLED | CANCELLATION_INFO_SEEN
  deriving (Generic, ToJSON, FromJSON, ToSchema)

data NotifyEventReq = NotifyEventReq
  { event :: FrontendEvent,
    journeyId :: Maybe (Id DJ.Journey),
    -- required for CANCELLATION_INFO_SEEN: the booking whose cancellation the rider has seen
    bookingId :: Maybe (Id DB.Booking)
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema)

type NotifyEventResp = APISuccess

getPersonFlowStatus :: Id DP.Person -> Id DM.Merchant -> Maybe Bool -> Maybe Bool -> Maybe Bool -> Flow GetPersonFlowStatusRes
getPersonFlowStatus personId merchantId _ pollActiveBooking supportsCancellationInfo = do
  now <- getCurrentTime
  mbRiderConfig <- findRiderConfig personId
  -- Floors guard against a misconfigured low value; they apply only when a window is set (Nothing keeps the deployed behaviour).
  -- Unpaid >= 24h: an unpaid CONFIRMED journey is marked FAILED, and a payment that succeeds later cannot move it back
  -- (markJourneyPaidForBooking only moves status forward), so closing it while payment can still land loses a paid ticket.
  -- Feedback >= 2 days: FEEDBACK_PENDING is auto-completed after this window, so a shorter one would close it before the rider sees the prompt.
  -- Live >= 0: a negative window would put the live cutoff in the future and hide in-progress trips.
  let mbLiveJourneyWindow = max 0 <$> toWindow (mbRiderConfig >>= (.flowStatusLiveJourneyWindowSec))
      mbFeedbackWindow = max 172800 <$> toWindow (mbRiderConfig >>= (.flowStatusFeedbackWindowSec))
      mbUnpaidJourneyWindow = max 86400 <$> toWindow (mbRiderConfig >>= (.flowStatusUnpaidJourneyWindowSec))
      mbStaleJourneyLookback = toWindow (mbRiderConfig >>= (.flowStatusStaleJourneyLookbackSec))
      -- CANCELLATION_INFO only for apps that say they can decode it (older apps throw on an unknown
      -- status) and only in cities that set a window (Nothing keeps the feature off).
      -- Cancellation info >= 1h: a mistakenly small window would hide the popup before the rider next opens the app.
      mbCancellationInfoWindow = guard (supportsCancellationInfo == Just True) *> (max 3600 <$> toWindow (mbRiderConfig >>= (.flowStatusCancellationInfoWindowSec)))
  activeJourneys <- QJourney.findAllActiveByRiderId personId
  processedActiveJourneys <- processJourneys now mbFeedbackWindow activeJourneys
  let (normalActiveRideJourneys, updatedActiveJourneys) = partition isNormalRideJourney processedActiveJourneys
  when (not (null normalActiveRideJourneys)) $ do
    fork "normalRideJourneys - Auto Fix" $ do
      forM_ normalActiveRideJourneys $ \normalRideJourney -> do
        mbJourneyLeg <- QJourneyLeg.findByJourneyIdAndSequenceNumber normalRideJourney.id 0
        whenJust (mbJourneyLeg >>= (.legSearchId)) $ \legSearchId -> do
          mbBooking <- QB.findByTransactionIdAndStatus legSearchId DB.terminalBookingStatus
          whenJust mbBooking $ \booking -> do
            case booking.status of
              DB.COMPLETED -> do
                void $ DMultimodal.postMultimodalOrderSublegSetTrackingStatus (Just personId, merchantId) normalRideJourney.id 0 1 JMState.Finished Nothing
                -- TODO :: For Backward compatibility, remove this post release
                void $ DMultimodal.postMultimodalOrderSublegSetStatus (Just personId, merchantId) normalRideJourney.id 0 1 JL.Completed
              DB.CANCELLED -> do
                void $ DMultimodal.postMultimodalOrderSublegSetTrackingStatus (Just personId, merchantId) normalRideJourney.id 0 1 JMState.Finished Nothing
                -- TODO :: For Backward compatibility, remove this post release
                void $ DMultimodal.postMultimodalOrderSublegSetStatus (Just personId, merchantId) normalRideJourney.id 0 1 JL.Cancelled
              DB.REALLOCATED -> do
                -- TODO :: Maybe Required to handle, please fix me !
                pure ()
              _ -> pure ()
  whenJust ((,,) <$> mbUnpaidJourneyWindow <*> mbFeedbackWindow <*> mbStaleJourneyLookback) $ \(unpaidJourneyWindow, feedbackWindow, staleJourneyLookback) ->
    fork "flowStatus - close stale journeys" $ do
      staleJourneys <- QJourney.findStaleActiveByRiderId personId now (DT.addUTCTime (negate staleJourneyLookback) now) (DT.addUTCTime (negate unpaidJourneyWindow) now) (DT.addUTCTime (negate feedbackWindow) now) 5
      forM_ staleJourneys $ \journey -> JM.updateJourneyStatus journey (staleJourneyStatus journey)
  todaysJourneys <- case (,) <$> mbLiveJourneyWindow <*> mbRiderConfig of
    Just (liveJourneyWindow, riderConfig) -> do
      let utcOffset = fromIntegral . getSeconds $ riderConfig.timeDiffFromUtc
          dayStart = DT.addUTCTime (negate utcOffset) (DT.UTCTime (DT.utctDay (DT.addUTCTime utcOffset now)) 0)
      QJourney.findTodaysPublicTransportByRiderId personId (DT.addUTCTime (negate liveJourneyWindow) now) dayStart (DT.addUTCTime DT.nominalDay dayStart)
    Nothing -> pure []
  mbFeedbackJourney <- case mbFeedbackWindow of
    Just feedbackWindow -> QJourney.findLatestFeedbackPendingByRiderId personId (DT.addUTCTime (negate feedbackWindow) now)
    Nothing -> pure Nothing
  scheduledJourneys <- processJourneys now mbFeedbackWindow (todaysJourneys <> maybeToList mbFeedbackJourney)
  let extraJourneys = filter (\journey -> journey.id `notElem` map (.id) updatedActiveJourneys) scheduledJourneys
      publicTransportJourneys = updatedActiveJourneys <> extraJourneys
      activeJourneysMode = not (null updatedActiveJourneys) && null normalActiveRideJourneys
  if activeJourneysMode
    then return $ GetPersonFlowStatusRes Nothing (DPFS.ACTIVE_JOURNEYS {journeys = publicTransportJourneys}) Nothing
    else showJourneysWhenIdle extraJourneys publicTransportJourneys <$> getRideFlowStatus now mbCancellationInfoWindow
  where
    getRideFlowStatus :: UTCTime -> Maybe DT.NominalDiffTime -> Flow GetPersonFlowStatusRes
    getRideFlowStatus now mbCancellationInfoWindow = do
      personStatus' <- QPFS.getStatus personId
      case personStatus' of
        Just personStatus -> do
          case personStatus of
            DPFS.WAITING_FOR_DRIVER_OFFERS _ _ _ providerId _ _ -> do
              -- inside a silent reallocation window the app must keep its tracking screen,
              -- so report the reallocated booking as active instead of the pooling status
              mbSilentCtx <- SilentRealloc.getSilentReallocation personId
              case mbSilentCtx of
                Just _ -> do
                  activeBookings <- bookingList (Just personId, merchantId) Nothing False Nothing Nothing (Just True) Nothing Nothing Nothing Nothing [] Nothing Nothing
                  if null activeBookings.list
                    then findValueAddNP personStatus providerId now
                    else return $ GetPersonFlowStatusRes Nothing (DPFS.ACTIVE_BOOKINGS activeBookings.list) Nothing
                Nothing -> findValueAddNP personStatus providerId now
            DPFS.WAITING_FOR_DRIVER_ASSIGNMENT bookingId _ _ _ -> do
              mbBooking <- QB.findById bookingId
              case mbBooking of
                Just booking
                  | booking.status `notElem` DB.terminalBookingStatus ->
                    expirePersonStatusIfNeeded personStatus Nothing now
                _ -> checkForActiveBooking mbCancellationInfoWindow
            DPFS.WAITING_FOR_BOOKING_FEE_PAYMENT feeBookingId _ _ _ -> do
              mbFeeBooking <- QB.findById feeBookingId
              case mbFeeBooking of
                Just feeBooking
                  | feeBooking.status `notElem` DB.terminalBookingStatus ->
                    expirePersonStatusIfNeeded personStatus Nothing now
                _ -> checkForActiveBooking mbCancellationInfoWindow
            _ -> checkForActiveBooking mbCancellationInfoWindow
        Nothing -> checkForActiveBooking mbCancellationInfoWindow

    showJourneysWhenIdle :: [DJ.Journey] -> [DJ.Journey] -> GetPersonFlowStatusRes -> GetPersonFlowStatusRes
    showJourneysWhenIdle extraJourneys ptJourneys res = case res.currentStatus of
      DPFS.IDLE | not (null extraJourneys) -> GetPersonFlowStatusRes res.oldStatus (DPFS.ACTIVE_JOURNEYS {journeys = ptJourneys}) res.isValueAddNP
      _ -> res

    staleJourneyStatus :: DJ.Journey -> DJ.JourneyStatus
    staleJourneyStatus journey = case journey.status of
      DJ.FEEDBACK_PENDING -> DJ.COMPLETED
      DJ.CONFIRMED | journey.isPaymentSuccess /= Just True && journey.isPublicTransportIncluded == Just True -> DJ.FAILED
      _ -> DJ.EXPIRED

    checkForActiveBooking :: Maybe DT.NominalDiffTime -> Flow GetPersonFlowStatusRes
    checkForActiveBooking mbCancellationInfoWindow = do
      if isJust pollActiveBooking
        then do
          -- A ride the driver ended but whose completion failed here is synced first, so the rider isn't left on the
          -- ride screen. The cached ids are tried before bookingList, which starts a sync of its own for overdue rides.
          mbCachedBookingIds <- QB.getActiveRideAvailableFromCacheKey personId
          syncedFromCache <- syncStuckBookingsAndWait RideCompletionTracker.FLOW_STATUS $ fromMaybe [] mbCachedBookingIds
          listedBookings <- getActiveBookings
          syncedFromList <-
            if isNothing mbCachedBookingIds
              then syncStuckBookingsAndWait RideCompletionTracker.FLOW_STATUS $ map (.id) listedBookings.list
              else pure False
          activeBookings <- if syncedFromList then getActiveBookings else pure listedBookings
          if not (null activeBookings.list)
            then return $ GetPersonFlowStatusRes Nothing (DPFS.ACTIVE_BOOKINGS activeBookings.list) Nothing
            else
              if syncedFromCache || syncedFromList
                then return $ GetPersonFlowStatusRes Nothing DPFS.IDLE Nothing
                else do
                  pendingFeedbackBookings <- bookingList (Just personId, merchantId) Nothing False (Just 1) Nothing (Just False) (Just DB.COMPLETED) Nothing Nothing Nothing [] Nothing Nothing
                  case pendingFeedbackBookings.list of
                    [booking] -> do
                      let isRated = isJust $ booking.rideList & listToMaybe >>= (.rideRating)
                      let isSkipped = fromMaybe True (booking.rideList & listToMaybe <&> (.feedbackSkipped))
                      if isRated || isSkipped
                        then cancellationInfoOrIdle mbCancellationInfoWindow
                        else return $ GetPersonFlowStatusRes Nothing (DPFS.FEEDBACK_PENDING booking) Nothing
                    _ -> cancellationInfoOrIdle mbCancellationInfoWindow
        else return $ GetPersonFlowStatusRes Nothing DPFS.IDLE Nothing
      where
        getActiveBookings = bookingList (Just personId, merchantId) Nothing False Nothing Nothing (Just True) Nothing Nothing Nothing Nothing [] Nothing Nothing

    -- Checked last: a rider rates or skips a finished ride before booking again, so a pending
    -- feedback never sits behind a newer cancellation.
    cancellationInfoOrIdle :: Maybe DT.NominalDiffTime -> Flow GetPersonFlowStatusRes
    cancellationInfoOrIdle mbCancellationInfoWindow = do
      mbCancellationInfo <- maybe (pure Nothing) findPendingCancellationInfo mbCancellationInfoWindow
      pure $ case mbCancellationInfo of
        Just cancelledBooking -> GetPersonFlowStatusRes Nothing (DPFS.CANCELLATION_INFO cancelledBooking) Nothing
        Nothing -> GetPersonFlowStatusRes Nothing DPFS.IDLE Nothing

    -- The rider's latest booking (any status) when it is a driver cancel with the customer at
    -- fault whose no-show fee was charged to the card (immediate capture succeeded), inside the
    -- window and not yet acknowledged. Taking the latest booking of any status means any newer
    -- booking hides an older cancellation. Checked on the bare booking row, its reason and its
    -- ride; the full API entity is built only for a booking that qualifies.
    findPendingCancellationInfo :: DT.NominalDiffTime -> Flow (Maybe Fields.BookingAPIEntity)
    findPendingCancellationInfo window = do
      mbLatest <- QB.findLatestByRiderId personId
      case mbLatest of
        -- a better-driver swap cancels the old booking but the rider keeps riding: not a cancellation to explain
        Just booking | booking.status == DB.CANCELLED && isNothing booking.supersededByBookingId && isCardBooking booking -> do
          now <- getCurrentTime
          mbReason <- QBCR.findByRideBookingId booking.id
          let reasonQualifies = case mbReason of
                Just reason ->
                  reason.source == DBCR.ByDriver
                    && reason.faultParty == Just DBCR.CustomerAtFault
                    && isNothing reason.riderAcknowledgedAt
                    && reason.createdAt >= DT.addUTCTime (negate window) now
                Nothing -> False
          if not reasonQualifies
            then pure Nothing
            else do
              mbRide <- QR.findOneByBookingId booking.id
              -- immediate capture only: a fee was due and the card charge cleared it. A deposit-covered
              -- or zero fee has no charge on cancel; a failed or deferred charge stays PENDING.
              let feeCharged = case mbRide of
                    Just ride -> ride.cancellationFeeStatus == Just DRide.CLEARED && maybe False (> 0) ride.cancellationChargesOnCancel
                    Nothing -> False
              if feeCharged
                then Just <$> Fields.buildBookingAPIEntity booking personId False
                else pure Nothing
        _ -> pure Nothing

    isCardBooking :: DB.Booking -> Bool
    isCardBooking booking = case booking.paymentInstrument of
      Just (DMPM.Card _) -> True
      _ -> False

    findValueAddNP personStatus providerId now = do
      isValueAddNP_ <- maybe (pure True) QNP.isValueAddNP providerId
      expirePersonStatusIfNeeded personStatus (Just isValueAddNP_) now

    expirePersonStatusIfNeeded personStatus isValueAddNp now = do
      if now < personStatus.validTill
        then return $ GetPersonFlowStatusRes Nothing personStatus isValueAddNp
        else do
          _ <- QPFS.updateStatus personId DPFS.IDLE
          return $ GetPersonFlowStatusRes (Just personStatus) DPFS.IDLE isValueAddNp

notifyEvent :: Id DP.Person -> Id DM.Merchant -> NotifyEventReq -> Flow NotifyEventResp
notifyEvent personId merchantId req = do
  _ <- case req.event of
    RATE_DRIVER_SKIPPED -> do
      QPFS.updateStatus personId DPFS.IDLE
      pendingFeedbackBookings <- bookingList (Just personId, merchantId) Nothing False (Just 1) Nothing (Just False) (Just DB.COMPLETED) Nothing Nothing Nothing [] Nothing Nothing
      case pendingFeedbackBookings.list of
        [booking] -> do
          let mbRideId = booking.rideList & listToMaybe <&> (.id)
          whenJust mbRideId $ \rideId -> QR.updateFeedbackSkipped True rideId
        _ -> pure ()
      mbRiderConfig <- findRiderConfig personId
      -- Same 2-day floor as getPersonFlowStatus, so skip and flowStatus agree on which FEEDBACK_PENDING journey is current.
      let mbFeedbackWindow = max 172800 <$> toWindow (mbRiderConfig >>= (.flowStatusFeedbackWindowSec))
      case req.journeyId of
        Just journeyId -> do
          QJourney.updateStatus DJ.COMPLETED journeyId
          fork "processOtherActiveJourneys" $ do
            now <- getCurrentTime
            activeJourneys <- QJourney.findAllActiveByRiderId personId
            processedActiveJourneys <- processJourneys now mbFeedbackWindow activeJourneys
            markJourneysComplete mbFeedbackWindow processedActiveJourneys
        -- TODO: For backward compatibility
        Nothing -> do
          activeJourneys <- QJourney.findAllActiveByRiderId personId
          markJourneysComplete mbFeedbackWindow activeJourneys
          whenJust mbFeedbackWindow $ \feedbackWindow -> do
            now <- getCurrentTime
            QJourney.findLatestFeedbackPendingByRiderId personId (DT.addUTCTime (negate feedbackWindow) now)
              >>= mapM_ (\journey -> JM.updateJourneyStatus journey DJ.COMPLETED)
    SEARCH_CANCELLED -> do
      activeBooking <- B.runInReplica $ QB.findLatestSelfAndPartyBookingByRiderId personId
      whenJust activeBooking $ \booking -> processActiveBooking booking Nothing OnSearch
      QPFS.updateStatus personId DPFS.IDLE
    CANCELLATION_INFO_SEEN -> do
      bookingId <- req.bookingId & fromMaybeM (InvalidRequest "bookingId is required for CANCELLATION_INFO_SEEN")
      booking <- QB.findById bookingId >>= fromMaybeM (BookingDoesNotExist bookingId.getId)
      unless (booking.riderId == personId) $ throwError (BookingDoesNotExist bookingId.getId)
      mbReason <- QBCR.findByRideBookingId bookingId
      -- idempotent: keep the first acknowledgement
      whenJust mbReason $ \reason ->
        when (isNothing reason.riderAcknowledgedAt) $ do
          now <- getCurrentTime
          QBCR.updateRiderAcknowledgedAt (Just now) bookingId
  pure APISuccess.Success
  where
    markJourneysComplete mbFeedbackWindow =
      mapM_
        ( \journey ->
            when (closesOnSkip mbFeedbackWindow journey) $
              JM.updateJourneyStatus journey DJ.COMPLETED
        )
    closesOnSkip :: Maybe DT.NominalDiffTime -> DJ.Journey -> Bool
    closesOnSkip mbFeedbackWindow journey = case mbFeedbackWindow of
      Just _ -> journey.status == DJ.FEEDBACK_PENDING || (isNormalRideJourney journey && isOpen)
      Nothing -> isOpen
      where
        isOpen = journey.status `notElem` [DJ.COMPLETED, DJ.EXPIRED, DJ.CANCELLED, DJ.FAILED]

isNormalRideJourney :: DJ.Journey -> Bool
isNormalRideJourney journey =
  case listToMaybe journey.modes of
    Just firstMode -> length journey.modes == 1 && (firstMode == DTrip.Taxi)
    Nothing -> False

findRiderConfig :: Id DP.Person -> Flow (Maybe DRC.RiderConfig)
findRiderConfig personId = do
  mbPerson <- QPerson.findById personId
  maybe (pure Nothing) (\person -> getConfig (RiderConfigDimensions {merchantOperatingCityId = person.merchantOperatingCityId.getId}) Nothing) mbPerson

toWindow :: Maybe Seconds -> Maybe DT.NominalDiffTime
toWindow = fmap (fromIntegral . getSeconds)

-- filter payment success journeys and update journey status if expired
processJourneys :: UTCTime -> Maybe DT.NominalDiffTime -> [DJ.Journey] -> Flow [DJ.Journey]
processJourneys _ _ [] = return []
processJourneys now mbFeedbackWindow journeys = do
  updatedJourneys <- mapM updateJourneyStatus journeys
  return $ filter (\j -> j.status `notElem` [DJ.EXPIRED, DJ.COMPLETED]) updatedJourneys
  where
    updateJourneyStatus j
      | j.status == DJ.FEEDBACK_PENDING,
        Just feedbackWindow <- mbFeedbackWindow =
        if maybe False (< DT.addUTCTime (negate feedbackWindow) now) j.endTime
          then moveTo j DJ.COMPLETED
          else return j
      | otherwise =
        case j.journeyExpiryTime of
          Just expiryTime ->
            if now > expiryTime
              then moveTo j DJ.EXPIRED
              else return j
          Nothing -> return j
    moveTo j newStatus = do
      _ <- JM.updateJourneyStatus j newStatus
      return j {DJ.status = newStatus}
