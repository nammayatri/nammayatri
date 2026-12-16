{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Domain.Action.UI.Booking where

import qualified API.Types.UI.MultimodalConfirm as APITypes
import qualified API.Types.UI.Pass as PassAPI
import qualified API.Types.UI.SharedCabInternal as SharedCabAPI
import qualified Beckn.ACL.Cancel as CancelACL
import qualified Beckn.ACL.Common as Common
import qualified Beckn.ACL.Update as ACL
import BecknV2.Utils
import qualified Data.Aeson as A
import qualified Data.List as List
import Data.Maybe
import Data.OpenApi (ToSchema (..))
import qualified Data.Sequence as Seq
import qualified Data.Time as DT
import qualified Domain.Action.Beckn.OnUpdate as DOnUpdate
import qualified Domain.Action.UI.Cancel as DCancel
import qualified Domain.Action.UI.Pass as DPass
import qualified Domain.Action.UI.Ride as DRide
import Domain.Action.UI.Serviceability
import qualified Domain.Types.Booking as SRB
import qualified Domain.Types.Booking.API as SRB
import qualified Domain.Types.BookingCancellationReason as SBCR
import qualified Domain.Types.BookingStatus as SRB
import qualified Domain.Types.BookingUpdateRequest as Fields
import Domain.Types.CancellationReason
import qualified Domain.Types.Client as DC
import qualified Domain.Types.Extra.Ride as Fields
import qualified Domain.Types.Journey as DJ
import Domain.Types.Location (Location (..))
import Domain.Types.LocationAddress
import qualified Domain.Types.LocationMapping as DLM
import Domain.Types.Merchant
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.Merchant as Merchant
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.PassType
import qualified Domain.Types.Person as Person
import qualified Domain.Types.PurchasedPass as DPurchasedPass
import qualified Domain.Types.Ride as DTR
import qualified Domain.Types.RideStatus as SRide
import qualified Domain.Types.ShuttleTrip as DShuttleTrip
import qualified Domain.Types.StopInformation as DSI
import Domain.Types.TranslationKey (storedText)
import Domain.Types.TranslationKeys (RiderTranslationKey (..))
import qualified Domain.Types.Trip as DTC
import Environment
import qualified EulerHS.Language as L
import EulerHS.Prelude hiding (id, pack, safeHead)
import Kernel.Beam.Functions as B
import Kernel.External.Encryption
import Kernel.External.Maps (LatLong (..))
import Kernel.Prelude (intToNominalDiffTime)
import qualified Kernel.Storage.Hedis as Hedis
import Kernel.Types.APISuccess (APISuccess (Success))
import Kernel.Types.Common
import Kernel.Types.Flow
import qualified Kernel.Types.Geofencing as Fields
import Kernel.Types.Id
import qualified Kernel.Utils.CalculateDistance as CD
import Kernel.Utils.Common
import Kernel.Utils.Error.BaseError.HTTPError.BecknAPIError (BecknAPICallError (..))
import Lib.ConfigPilot.Interface.Types (getConfig)
import Lib.JourneyModule.Base (generateJourneyInfoResponse, getAllLegsInfo)
import Lib.JourneyModule.Types (GetStateFlow)
import qualified Lib.JourneyModule.Utils as JMU
import qualified SharedLogic.Booking as SB
import qualified SharedLogic.CallBPP as CallBPP
import qualified SharedLogic.CorporateShuttle.Config as SShuttleConfig
import SharedLogic.CorporateShuttle.Planning (stopWaitSeconds)
import qualified SharedLogic.CorporateShuttle.Sessions as Sessions
import qualified SharedLogic.EditLocationThrottle as EditLocationThrottle
import qualified SharedLogic.LocationMapping as SLM
import qualified SharedLogic.Ride
import qualified SharedLogic.RideCompletionTracker as RideCompletionTracker
import qualified SharedLogic.RiderPayment.Purpose.Deposit as Deposit
import qualified SharedLogic.Serviceability as Serviceability
import qualified SharedLogic.SharedRoute.Passengers as Passengers
import qualified SharedLogic.SharedRoute.Seats as Seats
import qualified SharedLogic.SilentReallocation as SilentRealloc
import SharedLogic.Type as SLT
import Storage.Beam.IssueManagement ()
import qualified Storage.CachedQueries.Merchant as CQMerchant
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import qualified Storage.CachedQueries.Translations as CQTranslations
import qualified Storage.CachedQueries.ValueAddNP as CQVAN
import Storage.ConfigPilot.Config.BecknConfig (BecknConfigDimensions (..))
import Storage.ConfigPilot.Config.RiderConfig (RiderConfigDimensions (..))
import qualified Storage.Queries.BecknConfig as SQBC
import qualified Storage.Queries.Booking as QRB
import qualified Storage.Queries.BookingUpdateRequest as QBUR
import Storage.Queries.JourneyExtra as SQJ
import qualified Storage.Queries.Location as QL
import qualified Storage.Queries.LocationMapping as QLM
import qualified Storage.Queries.PassTypeExtra as QPassType
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.PurchasedPassExtra as QPurchasedPass
import qualified Storage.Queries.Ride as QR
import qualified Storage.Queries.StopInformation as QSI
import Tools.Error
import qualified Tools.Fields as Fields

data StopReq = StopReq
  { gps :: LatLong,
    address :: LocationAddress
  }
  deriving (Generic, FromJSON, ToJSON, Show, ToSchema)

-- | 'locationId' is the stop being edited, as the booking's stops list it. Apps that don't send it edit the
-- next stop still to reach. Rentals ignore it.
data EditStopReq = EditStopReq
  { locationId :: Maybe (Id Location),
    gps :: LatLong,
    address :: LocationAddress
  }
  deriving (Generic, FromJSON, ToJSON, Show, ToSchema)

data UpdateStopsReq = UpdateStopsReq
  { stopsVersion :: Maybe Int,
    stops :: [UpdateStopsReqStop]
  }
  deriving (Generic, FromJSON, ToJSON, Show, ToSchema)

data UpdateStopsReqStop = UpdateStopsReqStop
  { locationId :: Maybe (Id Location),
    gps :: Maybe LatLong,
    address :: Maybe LocationAddress
  }
  deriving (Generic, FromJSON, ToJSON, Show, ToSchema)

-- | Response of addStop / editStop / updateStops. Rentals get exactly {"result":"Success"} as before; a stop
-- change on a one-way ride also returns the booking update request to poll with GET /edit/{id}/result.
data StopChangeResp = StopChangeResp
  { result :: Text,
    bookingUpdateRequestId :: Maybe (Id Fields.BookingUpdateRequest)
  }
  deriving (Generic, FromJSON, Show, ToSchema)

instance ToJSON StopChangeResp where
  toJSON = A.genericToJSON A.defaultOptions {A.omitNothingFields = True}

stopChangeSuccess :: StopChangeResp
stopChangeSuccess = StopChangeResp {result = "Success", bookingUpdateRequestId = Nothing}

-- | What the rider asked for, before it becomes the list of stops still to be reached.
data OneWayStopChange
  = AddOneWayStop StopReq
  | EditOneWayStop (Maybe (Id Location)) StopReq
  | ReplaceOneWayStops [UpdateStopsReqStop]

newtype DriverNo = DriverNo
  { driverNumber :: Text
  }
  deriving (Generic, FromJSON, ToJSON, Show, ToSchema)

newtype BookingListRes = BookingListRes
  { list :: [SRB.BookingAPIEntity]
  }
  deriving (Generic, Show, FromJSON, ToJSON, ToSchema)

newtype FavouriteBookingListRes = FavouriteBookingListRes
  { list :: [SRB.FavouriteBookingAPIEntity]
  }
  deriving (Generic, Show, FromJSON, ToJSON, ToSchema)

bookingStatus :: Id SRB.Booking -> (Id Person.Person, Id Merchant.Merchant) -> Maybe Bool -> Flow SRB.BookingAPIEntity
bookingStatus bookingId (personId, _merchantId) mbDontNeedFareBreakup = runInMultiCloud $ do
  booking <- QRB.findById bookingId >>= fromMaybeM (BookingDoesNotExist bookingId.getId)
  fork "booking status update" $ checkBookingsForStatus [booking]
  fork "creating cache for emergency contact SOS" $ emergencyContactSOSCache booking personId
  logInfo $ "booking: test " <> show booking
  void $ handleConfirmTtlExpiry booking
  mbSilentCtx <- SilentRealloc.getSilentReallocation booking.riderId
  SilentRealloc.maskSilentReallocationBooking mbSilentCtx <$> (SRB.buildBookingAPIEntity booking booking.riderId (fromMaybe False mbDontNeedFareBreakup) >>= withSharedRun booking)

-- | A seat on a shared-route run (a rider's recurring trip on one date) carries the run as the rider sees it: its stop,
-- trip and times, until when it can be changed, the other times it can move to (SharedLogic.CorporateShuttle.Sessions),
-- and, once the run has a ride, the other riders on it. Any other booking, and a seat that rode, is left as it is.
withSharedRun :: SRB.Booking -> SRB.BookingAPIEntity -> Flow SRB.BookingAPIEntity
withSharedRun booking entity
  | not (Seats.isSeat booking) || booking.status == SRB.COMPLETED = pure entity
  | otherwise = do
    person <- QPerson.findById booking.riderId >>= fromMaybeM (PersonNotFound booking.riderId.getId)
    Sessions.tripOfSeat person booking >>= \case
      Nothing -> pure entity
      Just trip -> do
        tripView <- Sessions.riderTripView person trip.serviceDate trip.session
        options <- if tripView.viewCanReschedule then Sessions.rescheduleOptions person trip.serviceDate trip.session else pure []
        -- only a seat with its ride (the run has a driver) looks up its run
        passengers <-
          QR.findActiveByRBId booking.id >>= \case
            Just ride -> Just . filter (\(p :: SharedCabAPI.SharedRunPassenger) -> p.ticketBookingId /= booking.id.getId) <$> Passengers.runPassengers ride.bppRideId
            Nothing -> pure Nothing
        stopWaitSec <- fmap stopWaitSeconds <$> SShuttleConfig.findShuttleConfig booking.merchantOperatingCityId
        let shown :: DShuttleTrip.ShuttleTrip = fromMaybe trip tripView.viewTrip
        pure
          entity
            { SRB.sharedRun =
                Just
                  SRB.SharedRunAPIEntity
                    { serviceDate = trip.serviceDate,
                      session = trip.session,
                      finalised = tripView.viewFinalised,
                      stopCode = shown.stopCode,
                      stopName = ((.name) . (.legStop) <$> tripView.viewLeg) <|> shown.stopName,
                      stopLat = ((.lat) . (.legStop) <$> tripView.viewLeg) <|> shown.stopLat,
                      stopLon = ((.lon) . (.legStop) <$> tripView.viewLeg) <|> shown.stopLon,
                      routeId = shown.routeId,
                      tripId = shown.tripId,
                      boardingTime = fst <$> tripView.viewTimes,
                      arrivalTime = snd <$> tripView.viewTimes,
                      canCancel = tripView.viewCanCancel,
                      canReschedule = not (null options),
                      rescheduleOptions =
                        [ SRB.SeatRescheduleOption
                            { routeId = o.optionRouteId,
                              tripId = o.optionTripId,
                              boardingTime = o.optionBoardingAt,
                              arrivalTime = o.optionArrivalAt,
                              freeSeats = o.optionFreeSeats
                            }
                          | o <- options
                        ],
                      officeName = shown.officeName,
                      plan = shown.chosenPlan,
                      passengers,
                      stopWaitSec
                    }
            }

bookingStatusPolling :: Id SRB.Booking -> (Id Person.Person, Id Merchant.Merchant) -> Flow SRB.BookingStatusAPIEntity
bookingStatusPolling bookingId _ = runInMultiCloud $ do
  booking <- QRB.findById bookingId >>= fromMaybeM (BookingDoesNotExist bookingId.getId)
  fork "booking status update" $ checkBookingsForStatus [booking]
  logInfo $ "booking: test " <> show booking
  handleConfirmTtlExpiry booking
  mbSilentCtx <- SilentRealloc.getSilentReallocation booking.riderId
  SilentRealloc.maskSilentReallocationBookingStatus mbSilentCtx <$> SRB.buildBookingStatusAPIEntity booking

handleConfirmTtlExpiry :: SRB.Booking -> Flow ()
handleConfirmTtlExpiry booking = do
  bapConfig <- (listToMaybe <$> getConfig (BecknConfigDimensions {merchantOperatingCityId = booking.merchantOperatingCityId.getId, merchantId = booking.merchantId.getId, domain = Just "MOBILITY", vehicleCategory = Nothing, becknProtocol = Nothing}) (Just (SQBC.findByMerchantIdDomainandMerchantOperatingCityId (Just booking.merchantId) "MOBILITY" (Just booking.merchantOperatingCityId)))) >>= fromMaybeM (InvalidRequest $ "BecknConfig not found for merchantId " <> show booking.merchantId.getId <> " merchantOperatingCityId " <> show booking.merchantOperatingCityId.getId)
  confirmBufferTtl <- bapConfig.confirmBufferTTLSec & fromMaybeM (InternalError "Invalid ttl")
  now <- getCurrentTime
  confirmTtl <- bapConfig.confirmTTLSec & fromMaybeM (InternalError "Invalid ttl")
  initTtl <- bapConfig.initTTLSec & fromMaybeM (InternalError "Invalid ttl")
  let ttlInInt = initTtl + confirmTtl + confirmBufferTtl
      ttlToNominalDiffTime = intToNominalDiffTime ttlInInt
      ttlUtcTime = addDurationToUTCTime booking.createdAt ttlToNominalDiffTime
  -- a booking waiting for its before-confirm payment is ended by its own expiry job, not the TTL; a shuttle seat the
  -- driver platform has not acknowledged is its session's to send again or cancel (SharedLogic.CorporateShuttle.Trips)
  let unsentSeat = Seats.isSeat booking && isNothing booking.bppBookingId
  when (booking.status == SRB.NEW && (ttlUtcTime < now) && not booking.requiresPaymentBeforeConfirm && not unsentSeat) do
    dCancelRes <- DCancel.cancel booking Nothing cancelReq SBCR.ByApplication
    void . withShortRetry $ CallBPP.cancelV2 booking.merchantId dCancelRes.bppUrl =<< CancelACL.buildCancelReqV2 dCancelRes Nothing
    throwError $ RideInvalidStatus "Booking Invalid"
  where
    cancelReq =
      DCancel.CancelReq
        { reasonCode = CancellationReasonCode "External/Beckn API failure",
          reasonStage = OnConfirm,
          additionalInfo = Nothing,
          reallocate = Nothing,
          blockOnCancellationRate = Nothing,
          abortPaytmEdc = Nothing
        }

callOnStatus :: SRB.Booking -> Flow ()
callOnStatus currBooking = do
  merchant <- CQMerchant.findById currBooking.merchantId >>= fromMaybeM (MerchantNotFound currBooking.merchantId.getId)
  city <- CQMOC.findById currBooking.merchantOperatingCityId >>= fmap (.city) . fromMaybeM (MerchantOperatingCityNotFound currBooking.merchantOperatingCityId.getId)
  let setSyncKey messageId = Hedis.setExp (Common.makeContextMessageIdStatusSyncKey messageId) True 3600
  SharedLogic.Ride.callOnStatus (Just setSyncKey) currBooking merchant city

checkBookingsForStatus :: [SRB.Booking] -> Flow ()
checkBookingsForStatus (currBooking : bookings) = do
  case currBooking.bppBookingId of
    Nothing -> checkBookingsForStatus bookings
    Just _ -> do
      riderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = currBooking.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (RiderConfigDoesNotExist currBooking.merchantOperatingCityId.getId)
      case (riderConfig.bookingSyncStatusCallSecondsDiffThreshold, currBooking.estimatedDuration) of
        (Just timeDiffThreshold, Just estimatedEndDuration) -> do
          now <- getCurrentTime
          let estimatedEndTime = DT.addUTCTime (fromIntegral estimatedEndDuration.getSeconds) currBooking.startTime
          let diff = DT.diffUTCTime now estimatedEndTime
          let callStatusConditionNew = (currBooking.status == SRB.NEW && diff > fromIntegral timeDiffThreshold) || (currBooking.status == SRB.CONFIRMED && diff > fromIntegral timeDiffThreshold)
              callStatusConditionTripAssigned = currBooking.status == SRB.TRIP_ASSIGNED && diff > fromIntegral timeDiffThreshold
          when callStatusConditionNew $ do
            syncOverdueBooking currBooking
          when callStatusConditionTripAssigned $ do
            syncOverdueBooking currBooking
          checkBookingsForStatus bookings
        (_, _) -> logError "Nothing values for time diff threshold or booking end duration"
checkBookingsForStatus [] = pure ()

-- | A booking whose ride-completed message was taken up but not finished is synced under the shared gap, so that this
-- and the flowStatus sync don't run the ride-completed handler twice at once. Any other booking is synced every time.
syncOverdueBooking :: SRB.Booking -> Flow ()
syncOverdueBooking booking =
  RideCompletionTracker.getCompletionRecord booking.id >>= \case
    Nothing -> callOnStatus booking
    Just record -> whenM (claimStuckBooking RideCompletionTracker.BOOKING_STATUS booking.id record) $ syncStuckBooking RideCompletionTracker.BOOKING_STATUS booking record

-- | True when the booking's ride completion is stuck and no sync of it was started lately: the caller must start one.
claimStuckBooking :: RideCompletionTracker.CompletionSource -> Id SRB.Booking -> RideCompletionTracker.CompletionRecord -> Flow Bool
claimStuckBooking source bookingId record = do
  now <- getCurrentTime
  if RideCompletionTracker.isStuck now record
    then RideCompletionTracker.claimSync source bookingId
    else pure False

syncStuckBooking :: RideCompletionTracker.CompletionSource -> SRB.Booking -> RideCompletionTracker.CompletionRecord -> Flow ()
syncStuckBooking source booking record = do
  RideCompletionTracker.logSyncStarted source booking (Just record)
  withTryCatch "syncStuckBooking:callOnStatus" (callOnStatus booking) >>= \case
    Right () -> pure ()
    Left err -> RideCompletionTracker.logSyncRequestFailed source booking err

-- | Syncs those of the bookings whose ride completion is stuck, and waits up to 3 seconds for it. True when one of them
-- completed in that time.
syncStuckBookingsAndWait :: RideCompletionTracker.CompletionSource -> [Id SRB.Booking] -> Flow Bool
syncStuckBookingsAndWait source bookingIds = do
  started <- catMaybes <$> mapM startSync bookingIds
  waitForCompletion (10 :: Int) started
  where
    startSync bookingId =
      RideCompletionTracker.getCompletionRecord bookingId >>= \case
        Nothing -> pure Nothing
        Just record ->
          ifM
            (claimStuckBooking source bookingId record)
            ( QRB.findById bookingId >>= \case
                Nothing -> pure Nothing
                Just booking -> do
                  fork "sync stuck ride completion" $ syncStuckBooking source booking record
                  pure $ Just (bookingId, record)
            )
            (pure Nothing)

    waitForCompletion _ [] = pure False
    waitForCompletion 0 _ = pure False
    waitForCompletion attemptsLeft pending = do
      threadDelayMilliSec 300
      outcomes <- forM pending $ \(bookingId, record) -> (bookingId,record,) <$> RideCompletionTracker.getCompletionRecord bookingId
      if any (\(_, _, mbLatest) -> isNothing mbLatest) outcomes
        then pure True
        else waitForCompletion (attemptsLeft - 1) [(bookingId, record) | (bookingId, record, Just latest) <- outcomes, not (failedAgain record latest)]

    failedAgain record latest = latest.state == RideCompletionTracker.FAILED && latest.startedAt /= record.startedAt

getBookingList :: (Maybe (Id Person.Person), Id Merchant.Merchant) -> Maybe Text -> Bool -> Maybe Integer -> Maybe Integer -> Maybe Bool -> Maybe SRB.BookingStatus -> Maybe (Id DC.Client) -> Maybe Integer -> Maybe Integer -> [SRB.BookingStatus] -> Maybe (Id DMOC.MerchantOperatingCity) -> Flow ([SRB.Booking], [SRB.Booking])
getBookingList (mbPersonId, merchantId) mbAgentId onlyDashboard mbLimit mbOffset mbOnlyActive mbBookingStatus mbClientId mbFromDate' mbToDate' mbBookingStatusList mbMerchantOperatingCityId = do
  useCachedActiveRidesList <- asks (.useCachedActiveRidesList)
  getBookingListImpl useCachedActiveRidesList (mbPersonId, merchantId) mbAgentId onlyDashboard mbLimit mbOffset mbOnlyActive mbBookingStatus mbClientId mbFromDate' mbToDate' mbBookingStatusList mbMerchantOperatingCityId

getBookingListImpl :: Bool -> (Maybe (Id Person.Person), Id Merchant.Merchant) -> Maybe Text -> Bool -> Maybe Integer -> Maybe Integer -> Maybe Bool -> Maybe SRB.BookingStatus -> Maybe (Id DC.Client) -> Maybe Integer -> Maybe Integer -> [SRB.BookingStatus] -> Maybe (Id DMOC.MerchantOperatingCity) -> Flow ([SRB.Booking], [SRB.Booking])
getBookingListImpl True (Just personId, merchantId) mbAgentId onlyDashboard mbLimit mbOffset (Just True) mbBookingStatus mbClientId mbFromDate' mbToDate' mbBookingStatusList mbMerchantOperatingCityId = do
  let mbFromDate = millisecondsToUTC <$> mbFromDate'
      mbToDate = millisecondsToUTC <$> mbToDate'
  mbActiveRbIds <- QRB.getActiveRideAvailableFromCacheKey personId
  case mbActiveRbIds of
    Just activeRbIds -> do
      case activeRbIds of
        [singleRideWhichIsMostOfTheTime] -> do
          mbBookings <- QR.findBookingDetialsByBookingId singleRideWhichIsMostOfTheTime
          case mbBookings of
            Nothing -> do
              otherActiveParties <- QR.findOtherActivePartyBooking (Just personId) mbBookingStatus mbClientId mbFromDate mbToDate
              case otherActiveParties of
                [] -> getBookingListImpl False (Just personId, merchantId) mbAgentId onlyDashboard mbLimit mbOffset (Just True) mbBookingStatus mbClientId mbFromDate' mbToDate' mbBookingStatusList mbMerchantOperatingCityId
                bxs -> return (bxs, bxs)
            Just booking -> return ([booking], [booking])
        _ -> getBookingListImpl False (Just personId, merchantId) mbAgentId onlyDashboard mbLimit mbOffset (Just True) mbBookingStatus mbClientId mbFromDate' mbToDate' mbBookingStatusList mbMerchantOperatingCityId
    Nothing -> return ([], [])
getBookingListImpl _ (mbPersonId, merchantId) mbAgentId onlyDashboard mbLimit mbOffset mbOnlyActive mbBookingStatus mbClientId mbFromDate' mbToDate' mbBookingStatusList mbMerchantOperatingCityId = do
  logInfo $ "getBookingList: Executing query for personId=" <> show mbPersonId <> ", merchantId=" <> show merchantId <> ", onlyActive=" <> show mbOnlyActive
  let mbFromDate = millisecondsToUTC <$> mbFromDate'
      mbToDate = millisecondsToUTC <$> mbToDate'
  let mbOnlyDashboard = if onlyDashboard then Just True else Nothing
  (rbList, allbookings) <- QR.findAllByRiderIdAndRide mbPersonId mbAgentId mbOnlyDashboard mbLimit mbOffset mbOnlyActive mbBookingStatus mbClientId mbFromDate mbToDate mbBookingStatusList mbMerchantOperatingCityId
  let limit = maybe 10 fromIntegral mbLimit
  if null rbList
    then do
      now <- getCurrentTime
      let allBookingsNotScheduled = length $ filter (\booking -> booking.startTime < now) allbookings
      if allBookingsNotScheduled == limit
        then do
          getBookingList (mbPersonId, merchantId) mbAgentId onlyDashboard (Just (fromIntegral (limit + 1))) mbOffset mbOnlyActive mbBookingStatus mbClientId mbFromDate' mbToDate' mbBookingStatusList mbMerchantOperatingCityId
        else do
          return (rbList, allbookings)
    else do
      return (rbList, allbookings)

getJourneyList :: Id Person.Person -> Maybe Integer -> Maybe Integer -> Maybe Integer -> Maybe Integer -> [DJ.JourneyStatus] -> Maybe Bool -> Flow [DJ.Journey]
getJourneyList personId mbLimit mbOffset mbFromDate' mbToDate' mbJourneyStatusList mbIsPaymentSuccess = do
  logInfo $ "getJourneyList: Executing query for personId=" <> show personId <> ", limit=" <> show mbLimit <> ", offset=" <> show mbOffset
  let mbFromDate = millisecondsToUTC <$> mbFromDate'
      mbToDate = millisecondsToUTC <$> mbToDate'
  SQJ.findAllByRiderId personId mbLimit mbOffset mbFromDate mbToDate mbJourneyStatusList mbIsPaymentSuccess

bookingList :: (Maybe (Id Person.Person), Id Merchant.Merchant) -> Maybe Text -> Bool -> Maybe Integer -> Maybe Integer -> Maybe Bool -> Maybe SRB.BookingStatus -> Maybe (Id DC.Client) -> Maybe Integer -> Maybe Integer -> [SRB.BookingStatus] -> Maybe (Id DMOC.MerchantOperatingCity) -> Maybe Bool -> Flow BookingListRes
bookingList (mbPersonId, merchantId) mbAgentId onlyDashboard mbLimit mbOffset mbOnlyActive mbBookingStatus mbClientId mbFromDate' mbToDate' mbBookingStatusList mbMerchantOperatingCityId mbDontNeedFareBreakup = do
  (rbList, allbookings) <- getBookingList (mbPersonId, merchantId) mbAgentId onlyDashboard mbLimit mbOffset mbOnlyActive mbBookingStatus mbClientId mbFromDate' mbToDate' mbBookingStatusList mbMerchantOperatingCityId
  case mbPersonId of
    Just personId -> do
      -- silent reallocation window: keep the reallocated booking in the active list, flagged
      (rbListWithSilent, mbSilentCtx) <-
        if mbOnlyActive == Just True
          then SilentRealloc.includeSilentReallocationBooking personId rbList
          else pure (rbList, Nothing)
      returnResonseAndClearStuckRides allbookings rbListWithSilent personId mbSilentCtx
    Nothing -> BookingListRes <$> traverse (\booking -> SRB.buildBookingAPIEntity booking booking.riderId (fromMaybe False mbDontNeedFareBreakup) >>= withSharedRun booking) rbList
  where
    returnResonseAndClearStuckRides allbookings rbList personId mbSilentCtx = do
      fork "booking list status update" $ checkBookingsForStatus allbookings
      logInfo $ "rbList: test " <> show rbList
      BookingListRes <$> traverse (\booking -> SilentRealloc.maskSilentReallocationBooking mbSilentCtx <$> (SRB.buildBookingAPIEntity booking personId (fromMaybe False mbDontNeedFareBreakup) >>= withSharedRun booking)) rbList

getPassList :: Id Merchant.Merchant -> Id Person.Person -> Maybe Int -> Maybe Int -> Maybe Integer -> Maybe Integer -> Maybe Bool -> Maybe [Domain.Types.PassType.PassEnum] -> Flow [DPurchasedPass.PurchasedPass]
getPassList merchantId personId limitIntMaybe mbInitialPassOffsetInt mbFromDate' mbToDate' mbSendEligiblePassIfAvailable mbPassTypes = do
  let mbFromDateDay = millisecondsToDay <$> mbFromDate'
      mbToDateDay = millisecondsToDay <$> mbToDate'
  passTypeIds <-
    if mbSendEligiblePassIfAvailable == Just True
      then case mbPassTypes of
        Just passTypes | not (null passTypes) -> do
          types <- QPassType.findAllByPassEnums passTypes
          pure . Just $ map (.id) types
        _ ->
          pure Nothing
      else pure Nothing
  if mbSendEligiblePassIfAvailable == Just True
    then QPurchasedPass.findAllActiveByPersonIdWithFiltersV2 personId merchantId passTypeIds mbFromDateDay mbToDateDay limitIntMaybe mbInitialPassOffsetInt
    else pure []
  where
    millisecondsToDay =
      DT.utctDay . millisecondsToUTC

data BookingListResV2 = BookingListResV2
  { list :: [BookingAPIEntityV2],
    bookingOffset :: Maybe Int,
    journeyOffset :: Maybe Int,
    passOffset :: Maybe Int,
    hasMoreData :: Bool
  }
  deriving (Generic, FromJSON, ToJSON, ToSchema)

data BookingAPIEntityV2 = Ride SRB.BookingAPIEntity | MultiModalRide APITypes.JourneyInfoResp | MultiModalPass PassAPI.PurchasedPassAPIEntity
  deriving (Generic, FromJSON, ToJSON, ToSchema)

bookingListV2ByCustomerLookup :: Id Merchant.Merchant -> Maybe Integer -> Maybe Integer -> Maybe Integer -> Maybe Integer -> Maybe Integer -> Maybe Integer -> [SLT.BillingCategory] -> [SLT.RideType] -> Maybe [SRB.BookingStatus] -> Maybe [DJ.JourneyStatus] -> Maybe Bool -> Maybe SRB.BookingRequestType -> Maybe Text -> Maybe Text -> Maybe Text -> Maybe Text -> Flow BookingListResV2
bookingListV2ByCustomerLookup merchantId mbLimit mbOffset mbBookingOffset mbJourneyOffset mbFromDate' mbToDate' billingCategoryList rideTypeList mbBookingStatusList mbJourneyStatusList mbIsPaymentSuccess mbBookingRequestType mbMobileNo mbCountryCode mbEmail mbCustomerId = do
  personId <- case mbCustomerId of
    Just customerId -> pure (Id customerId)
    Nothing -> case mbMobileNo of
      Just mobileNo -> do
        mobileNoHash <- getDbHash mobileNo
        mbPerson <- QPerson.findByMobileNumberAndMerchantId (fromMaybe "+91" mbCountryCode) mobileNoHash merchantId
        case mbPerson of
          Just person -> pure person.id
          Nothing -> tryEmail
      Nothing -> tryEmail
  bookingListV2 (personId, merchantId) mbLimit mbOffset mbBookingOffset mbJourneyOffset Nothing mbFromDate' mbToDate' billingCategoryList rideTypeList (fromMaybe [] mbBookingStatusList) (fromMaybe [] mbJourneyStatusList) mbIsPaymentSuccess mbBookingRequestType Nothing Nothing Nothing
  where
    tryEmail =
      case mbEmail of
        Just email -> do
          person <- QPerson.findByEmailAndMerchantId merchantId email >>= fromMaybeM (InternalError "Person with given email does not exist")
          pure person.id
        Nothing -> throwError $ InternalError "No Person Found"

bookingListV2 :: (Id Person.Person, Id Merchant.Merchant) -> Maybe Integer -> Maybe Integer -> Maybe Integer -> Maybe Integer -> Maybe Integer -> Maybe Integer -> Maybe Integer -> [SLT.BillingCategory] -> [SLT.RideType] -> [SRB.BookingStatus] -> [DJ.JourneyStatus] -> Maybe Bool -> Maybe SRB.BookingRequestType -> Maybe Bool -> Maybe [Domain.Types.PassType.PassEnum] -> Maybe Bool -> Flow BookingListResV2
bookingListV2 (personId, merchantId) mbLimit mbOffset mbBookingOffset mbJourneyOffset mbPassOffset mbFromDate' mbToDate' billingCategoryList rideTypeList mbBookingStatusList mbJourneyStatusList mbIsPaymentSuccess mbBookingRequestType mbSendEligiblePassIfAvailable mbPassTypes mbDontNeedFareBreakup =
  do
    allPasses <- getPassList merchantId personId limitIntMaybe mbInitialPassOffsetInt mbFromDate' mbToDate' mbSendEligiblePassIfAvailable mbPassTypes
    (apiEntity, nextBookingOffset, nextJourneyOffset, nextPassOffset, hasMoreData) <- case mbBookingRequestType of
      Just SRB.BookingRequest -> do
        (rbList, allbookings) <- getBookingList (Just personId, merchantId) Nothing False integralLimit mbInitialBookingOffset Nothing Nothing Nothing mbFromDate' mbToDate' mbBookingStatusList Nothing

        -- Filter by ride type and billing category
        let (rbRideTypeFilteredList, allBookingsRideTypeFilteredList) = if not (null rideTypeList) then (filter (SB.matchesRideType rideTypeList) rbList, filter (SB.matchesRideType rideTypeList) allbookings) else (rbList, allbookings)

            (rbFilteredList, filteredAllBookingsList) = if not (null billingCategoryList) then (filter (SB.matchesBillingCategory billingCategoryList) rbRideTypeFilteredList, filter (SB.matchesBillingCategory billingCategoryList) allBookingsRideTypeFilteredList) else (rbRideTypeFilteredList, allBookingsRideTypeFilteredList)

        clearStuckRides (Just filteredAllBookingsList) rbFilteredList

        logDebug $ "myrides PersonId: " <> show personId <> " Limit: " <> show limit <> " offset: " <> show mbInitialBookingOffset <> " BookingRequest rbList (id, startTime): " <> show (map (\b -> (b.id, b.startTime)) rbFilteredList)

        let hasMoreData = length rbFilteredList + length allPasses >= limit

        (entitiesWithSource, finalBookingOffset, _, finalPassOffset) <- buildApiEntityForRideOrJourneyOrPassWithCounts personId limit rbFilteredList [] allPasses mbInitialBookingOffset (Just 0) (Just 0) (fromMaybe False mbDontNeedFareBreakup)

        pure (entitiesWithSource, Just finalBookingOffset, Nothing, Just finalPassOffset, hasMoreData)
      Just SRB.JourneyRequest -> do
        -- Journeys (NammaTransit) should only be included for PERSONAL billing category and NORMAL ride type
        let shouldIncludeJourneys = shouldIncludeJourneysForFilters billingCategoryList rideTypeList
        allJourneys <-
          if shouldIncludeJourneys
            then getJourneyList personId integralLimit mbInitialJourneyOffset mbFromDate' mbToDate' mbJourneyStatusList mbIsPaymentSuccess
            else pure []
        clearStuckRides Nothing []

        logDebug $ "myrides PersonId: " <> show personId <> " Limit: " <> show limit <> " offset: " <> show mbInitialJourneyOffset <> " JourneyRequest allJourneys (id, createdAt): " <> show (map (\j -> (j.id, j.createdAt)) allJourneys)

        let hasMoreData = length allJourneys + length allPasses >= limit

        (entitiesWithSource, _, finalJourneyOffset, finalPassOffset) <- buildApiEntityForRideOrJourneyOrPassWithCounts personId limit [] allJourneys allPasses (Just 0) mbInitialJourneyOffset (Just 0) (fromMaybe False mbDontNeedFareBreakup)

        pure (entitiesWithSource, Nothing, Just finalJourneyOffset, Just finalPassOffset, hasMoreData)
      _ -> do
        bookingListFork <-
          awaitableFork "bookingListV2->getBookingList" $
            getBookingList (Just personId, merchantId) Nothing False integralLimit mbInitialBookingOffset Nothing Nothing Nothing mbFromDate' mbToDate' mbBookingStatusList Nothing

        -- Journeys (NammaTransit) should only be included for PERSONAL billing category and NORMAL ride type
        let shouldIncludeJourneys = shouldIncludeJourneysForFilters billingCategoryList rideTypeList
        journeyListFork <-
          awaitableFork "bookingListV2->getJourneyList" $
            if shouldIncludeJourneys
              then getJourneyList personId integralLimit mbInitialJourneyOffset mbFromDate' mbToDate' mbJourneyStatusList mbIsPaymentSuccess
              else pure []

        (rbList, allbookings) <-
          L.await Nothing bookingListFork >>= \case
            Left err -> throwError $ InternalError $ "Failed to get booking list: " <> show err
            Right result -> pure result

        -- Filter by ride type and billing category
        let (rbRideTypeFilteredList, allBookingsRideTypeFilteredList) = if not (null rideTypeList) then (filter (SB.matchesRideType rideTypeList) rbList, filter (SB.matchesRideType rideTypeList) allbookings) else (rbList, allbookings)

            (rbFilteredList, filteredAllBookingsList) = if not (null billingCategoryList) then (filter (SB.matchesBillingCategory billingCategoryList) rbRideTypeFilteredList, filter (SB.matchesBillingCategory billingCategoryList) allBookingsRideTypeFilteredList) else (rbRideTypeFilteredList, allBookingsRideTypeFilteredList)

        logDebug $ "myrides PersonId: " <> show personId <> " Limit: " <> show limit <> " offset: " <> show mbInitialBookingOffset <> " BookingRequest rbList (id, startTime): " <> show (map (\b -> (b.id, b.startTime)) rbFilteredList)

        allJourneys <-
          L.await Nothing journeyListFork >>= \case
            Left err -> throwError $ InternalError $ "Failed to get journey list: " <> show err
            Right result -> pure result

        logDebug $ "myrides PersonId: " <> show personId <> " Limit: " <> show limit <> " offset: " <> show mbInitialJourneyOffset <> " JourneyRequest allJourneys (id, createdAt): " <> show (map (\j -> (j.id, j.createdAt)) allJourneys)
        logDebug $ "myrides PersonId: " <> show personId <> " Limit: " <> show mbInitialPassOffset <> " PassRequest allPasses (id, startDate): " <> show (map (\p -> (p.id, p.startDate)) allPasses)

        let hasMoreData = length rbFilteredList + length allJourneys + length allPasses >= limit

        clearStuckRides (Just filteredAllBookingsList) rbFilteredList

        (entitiesWithSource, finalBookingOffset, finalJourneyOffset, finalPassOffset) <- buildApiEntityForRideOrJourneyOrPassWithCounts personId limit rbFilteredList allJourneys allPasses mbInitialBookingOffset mbInitialJourneyOffset mbInitialPassOffset (fromMaybe False mbDontNeedFareBreakup)

        pure (entitiesWithSource, Just finalBookingOffset, Just finalJourneyOffset, Just finalPassOffset, hasMoreData)

    pure $
      BookingListResV2
        { list = apiEntity,
          bookingOffset = nextBookingOffset,
          journeyOffset = nextJourneyOffset,
          passOffset = nextPassOffset,
          hasMoreData = hasMoreData
        }
  where
    mbInitialBookingOffset = mbBookingOffset <|> mbOffset
    mbInitialJourneyOffset = mbJourneyOffset <|> mbOffset
    mbInitialPassOffset = mbPassOffset <|> mbOffset
    mbInitialPassOffsetInt = fromIntegral <$> mbInitialPassOffset

    limit = maybe 10 fromIntegral mbLimit
    integralLimit = Just (fromIntegral limit)
    limitIntMaybe = Just limit :: Maybe Int

    -- Journeys (NammaTransit) should only be included when:
    -- 1. billingCategoryList contains PERSONAL or is empty
    -- 2. rideTypeList contains NORMAL or is empty
    shouldIncludeJourneysForFilters :: [SLT.BillingCategory] -> [SLT.RideType] -> Bool
    shouldIncludeJourneysForFilters billingCategories rideTypes =
      let billingCategoryOk = null billingCategories || SLT.PERSONAL `elem` billingCategories
          rideTypeOk = null rideTypes || SLT.NORMAL `elem` rideTypes
       in billingCategoryOk && rideTypeOk

    clearStuckRides mbAllbookings rbList = do
      case mbAllbookings of
        Just allbookings -> do
          fork "booking list status update" $ checkBookingsForStatus allbookings
          logInfo $ "rbList: test " <> show rbList
        Nothing -> do
          fork "booking list status update" $
            do
              (rbList_, allbookings_) <- getBookingList (Just personId, merchantId) Nothing False integralLimit mbInitialBookingOffset Nothing Nothing Nothing mbFromDate' mbToDate' mbBookingStatusList Nothing
              checkBookingsForStatus allbookings_
              logInfo $ "rbList: test " <> show rbList_

data MergedItem = MBooking SRB.Booking | MJourney DJ.Journey | MPass DPurchasedPass.PurchasedPass

buildApiEntityForRideOrJourneyOrPassWithCounts :: Id Person.Person -> Int -> [SRB.Booking] -> [DJ.Journey] -> [DPurchasedPass.PurchasedPass] -> Maybe Integer -> Maybe Integer -> Maybe Integer -> Bool -> Flow ([BookingAPIEntityV2], Int, Int, Int)
buildApiEntityForRideOrJourneyOrPassWithCounts personId finalLimit bookings journeys passes initialBookingOffset initialJourneyOffset initialPassOffset dontNeedFareBreakup = do
  person <- QPerson.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  mbRiderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = person.merchantOperatingCityId.getId}) Nothing
  let timeDiffFromUtc = maybe (Seconds 19800) (.timeDiffFromUtc) mbRiderConfig
  istTime <- getLocalCurrentTime timeDiffFromUtc
  let today = DT.utctDay istTime

  let (mergedList, bookingOffset, journeyOffset, passOffset) = mergeWithCounts bookings journeys passes finalLimit 0 0 0 []
      finalBookingOffset = bookingOffset + maybe 0 fromIntegral initialBookingOffset
      finalJourneyOffset = journeyOffset + maybe 0 fromIntegral initialJourneyOffset
      finalPassOffset = passOffset + maybe 0 fromIntegral initialPassOffset

  entities <- JMU.measureLatency (buildBookingListV3 personId person today (reverse mergedList)) "buildBookingListV3 measureLatency: "
  return (entities, finalBookingOffset, finalJourneyOffset, finalPassOffset)
  where
    mergeWithCounts ::
      [SRB.Booking] ->
      [DJ.Journey] ->
      [DPurchasedPass.PurchasedPass] ->
      Int -> -- maxItems
      Int -> -- bookingCount
      Int -> -- journeyCount
      Int -> -- passCount
      [MergedItem] -> -- resultRev
      ([MergedItem], Int, Int, Int)
    mergeWithCounts
      bookings'
      journeys'
      passes'
      maxItems
      bookingCount
      journeyCount
      passCount
      resultRev
        | bookingCount + journeyCount + passCount >= maxItems =
          (resultRev, bookingCount, journeyCount, passCount)
        | otherwise =
          case pickLatestItem bookings' journeys' passes' of
            Nothing ->
              (resultRev, bookingCount, journeyCount, passCount)
            Just (MBooking booking', remainingBookings, remainingJourneys, remainingPasses) ->
              mergeWithCounts
                remainingBookings
                remainingJourneys
                remainingPasses
                maxItems
                (bookingCount + 1)
                journeyCount
                passCount
                (MBooking booking' : resultRev)
            Just (MJourney journey', remainingBookings, remainingJourneys, remainingPasses) ->
              mergeWithCounts
                remainingBookings
                remainingJourneys
                remainingPasses
                maxItems
                bookingCount
                (journeyCount + 1)
                passCount
                (MJourney journey' : resultRev)
            Just (MPass pass', remainingBookings, remainingJourneys, remainingPasses) ->
              mergeWithCounts
                remainingBookings
                remainingJourneys
                remainingPasses
                maxItems
                bookingCount
                journeyCount
                (passCount + 1)
                (MPass pass' : resultRev)

    pickLatestItem ::
      [SRB.Booking] ->
      [DJ.Journey] ->
      [DPurchasedPass.PurchasedPass] ->
      Maybe
        ( MergedItem,
          [SRB.Booking],
          [DJ.Journey],
          [DPurchasedPass.PurchasedPass]
        )
    pickLatestItem [] [] [] = Nothing
    pickLatestItem (booking' : remainingBookings) [] [] =
      Just (MBooking booking', remainingBookings, [], [])
    pickLatestItem [] (journey' : remainingJourneys) [] =
      Just (MJourney journey', [], remainingJourneys, [])
    pickLatestItem [] [] (pass' : remainingPasses) =
      Just (MPass pass', [], [], remainingPasses)
    pickLatestItem (booking' : remainingBookings) (journey' : remainingJourneys) [] =
      if booking'.startTime >= journey'.createdAt
        then Just (MBooking booking', remainingBookings, journey' : remainingJourneys, [])
        else Just (MJourney journey', booking' : remainingBookings, remainingJourneys, [])
    pickLatestItem (booking' : remainingBookings) [] (pass' : remainingPasses) =
      if booking'.startTime >= pass'.createdAt
        then Just (MBooking booking', remainingBookings, [], pass' : remainingPasses)
        else Just (MPass pass', booking' : remainingBookings, [], remainingPasses)
    pickLatestItem [] (journey' : remainingJourneys) (pass' : remainingPasses) =
      if journey'.createdAt >= pass'.createdAt
        then Just (MJourney journey', [], remainingJourneys, pass' : remainingPasses)
        else Just (MPass pass', [], journey' : remainingJourneys, remainingPasses)
    pickLatestItem
      (booking' : remainingBookings)
      (journey' : remainingJourneys)
      (pass' : remainingPasses) =
        let bookingTime = booking'.startTime
            journeyTime = journey'.createdAt
            passTime = pass'.createdAt
         in if bookingTime >= journeyTime && bookingTime >= passTime
              then Just (MBooking booking', remainingBookings, journey' : remainingJourneys, pass' : remainingPasses)
              else
                if journeyTime >= bookingTime && journeyTime >= passTime
                  then Just (MJourney journey', booking' : remainingBookings, remainingJourneys, pass' : remainingPasses)
                  else Just (MPass pass', booking' : remainingBookings, journey' : remainingJourneys, remainingPasses)

    buildBookingListV3 :: Id Person.Person -> Person.Person -> DT.Day -> [MergedItem] -> Flow [BookingAPIEntityV2]
    buildBookingListV3 riderId person today items = go riderId items Seq.empty
      where
        go _ [] acc = pure (toList acc)
        go riderId' (MBooking booking : ls) acc = do
          bookingEntity <- SRB.buildBookingAPIEntity booking riderId' dontNeedFareBreakup >>= Deposit.withBookingDeposit booking >>= withSharedRun booking
          go riderId' ls (acc Seq.|> Ride bookingEntity)
        go riderId' (MJourney journey : ls) acc = do
          mbJourneyEntity <- JMU.measureLatency (buildJourneyApiEntity journey) (show journey.id <> " buildJourneyApiEntity measureLatency: ")
          case mbJourneyEntity of
            Just journeyEntity -> go riderId' ls (acc Seq.|> MultiModalRide journeyEntity)
            Nothing -> go riderId' ls acc
        go riderId' (MPass pass' : ls) acc = do
          passEntity <- DPass.buildPurchasedPassAPIEntity Nothing person Nothing today pass'
          go riderId' ls (acc Seq.|> MultiModalPass passEntity)

    buildJourneyApiEntity :: (GetStateFlow m r c, m ~ Kernel.Types.Flow.FlowR AppEnv, r ~ AppEnv) => DJ.Journey -> m (Maybe APITypes.JourneyInfoResp)
    buildJourneyApiEntity journey = do
      legsInfo <-
        withTryCatch "getAllLegsInfo:buildJourneyApiEntity" (JMU.measureLatency (getAllLegsInfo journey.riderId journey.id) (show journey.id <> " getAllLegsInfo journey myrides measureLatency: "))
          >>= \case
            Left err -> do
              logError $ "Error getting legs info for journeyId: " <> show journey.id <> ", skipping from booking list : " <> show err
              return []
            Right legsInfo -> do
              return legsInfo
      if null legsInfo
        then do
          logError $ "No legs info for journeyId: " <> show journey.id <> ", skipping from booking list"
          return Nothing
        else Just <$> generateJourneyInfoResponse journey legsInfo

favouriteBookingList :: (Id Person.Person, Id Merchant.Merchant) -> Maybe Integer -> Maybe Integer -> Maybe Bool -> Maybe SRB.BookingStatus -> Maybe (Id DC.Client) -> DriverNo -> Flow FavouriteBookingListRes
favouriteBookingList (personId, _) mbLimit mbOffset mbOnlyActive mbBookingStatus mbClientId driver = do
  mobileNumberHash <- getDbHash driver.driverNumber
  rides <- runInReplica $ QR.findAllByRiderIdAndDriverNumber personId mbLimit mbOffset mbOnlyActive mbBookingStatus mbClientId mobileNumberHash
  pure $ FavouriteBookingListRes $ SRB.favouritebuildBookingAPIEntity <$> rides

addStop :: (Id Person.Person, Id Merchant) -> Id SRB.Booking -> StopReq -> Flow StopChangeResp
addStop (personId, merchantId) bookingId req =
  withOneWayStopChange personId merchantId bookingId (AddOneWayStop req) $ do
    processStop bookingId req merchantId False
    pure stopChangeSuccess

-- | On a one-way ride this replaces the stop with the request's locationId, or the next stop still to reach when
-- the app sends none. A stop the driver already reached can't be edited.
editStop :: (Id Person.Person, Id Merchant) -> Id SRB.Booking -> EditStopReq -> Flow StopChangeResp
editStop (personId, merchantId) bookingId EditStopReq {..} = do
  let stopReq = StopReq {gps, address}
  withOneWayStopChange personId merchantId bookingId (EditOneWayStop locationId stopReq) $ do
    processStop bookingId stopReq merchantId True
    pure stopChangeSuccess

updateStops :: (Id Person.Person, Id Merchant) -> Id SRB.Booking -> UpdateStopsReq -> Flow StopChangeResp
updateStops (personId, merchantId) bookingId req =
  withOneWayStopChange personId merchantId bookingId (ReplaceOneWayStops req.stops) $
    updateRentalStopsList (personId, merchantId) bookingId req >> pure stopChangeSuccess

-- | A dynamic one-way booking in a city with enableOneWayStopEdits goes through the stop-change flow; every
-- other booking keeps exactly today's behaviour.
withOneWayStopChange :: Id Person.Person -> Id Merchant -> Id SRB.Booking -> OneWayStopChange -> Flow StopChangeResp -> Flow StopChangeResp
withOneWayStopChange personId merchantId bookingId change currentFlow = do
  booking <- QRB.findById bookingId >>= fromMaybeM (BookingNotFound bookingId.getId)
  case booking.bookingDetails of
    SRB.DriverOfferDetails details | booking.tripCategory == Just (DTC.OneWay DTC.OneWayOnDemandDynamicOffer) -> do
      riderConfig <-
        getConfig (RiderConfigDimensions {merchantOperatingCityId = booking.merchantOperatingCityId.getId}) Nothing
          >>= fromMaybeM (RiderConfigDoesNotExist booking.merchantOperatingCityId.getId)
      if fromMaybe False riderConfig.enableOneWayStopEdits
        then requestOneWayStopChange personId merchantId booking details (fromMaybe 2 riderConfig.maxStopsOnOneWayRide) (fromMaybe 10 riderConfig.minDistanceBetweenStops) change
        else currentFlow
    _ -> currentFlow

-- | Prices a stop change on a one-way ride through the edit-destination flow: the BPP answers with the new fare
-- (SOFT_UPDATE), the rider confirms it, then the driver accepts or rejects. The request carries only the stops
-- still to be reached; stops the driver already reached stay as they are.
requestOneWayStopChange :: Id Person.Person -> Id Merchant -> SRB.Booking -> SRB.OneWayBookingDetails -> Int -> Meters -> OneWayStopChange -> Flow StopChangeResp
requestOneWayStopChange personId merchantId booking details maxStops minDistanceBetweenStops change = do
  unless (booking.riderId == personId) $ throwError (InvalidRequest "Booking does not belong to this rider")
  merchant <- CQMerchant.findById merchantId >>= fromMaybeM (MerchantNotFound merchantId.getId)
  isValueAddNP <- CQVAN.isValueAddNP booking.providerId
  unless isValueAddNP $ throwError (InvalidRequest "Changing stops is not supported for non value add NP")
  unless (booking.status `elem` SRB.activeBookingStatus) $ throwError (RideInvalidStatus $ "Stops can't be changed for booking " <> booking.id.getId)
  ride <- QR.findActiveByRBId booking.id >>= fromMaybeM (InvalidRequest "Stops can be changed after a driver is assigned")
  unless (ride.status `elem` [SRide.NEW, SRide.INPROGRESS]) $
    throwError (RideInvalidStatus "Stops can be changed only before the ride ends")
  reachedStopIds <- map (.stopId) <$> QSI.findAllByRideIdFromKVAndDB ride.id
  let (reachedStops, pendingStops) = List.partition (\stop -> stop.id `elem` reachedStopIds) details.stops
  (requestedStops, newLocations) <- case change of
    AddOneWayStop stopReq -> do
      location <- buildCheckedStop merchant stopReq
      pure (pendingStops <> [location], [location])
    EditOneWayStop mbLocationId stopReq -> do
      whenJust mbLocationId $ \locationId ->
        when (any (\reached -> reached.id == locationId) reachedStops) $
          throwStopChangeError StopAlreadyReached StopChange_Error_StopAlreadyReached "The driver has already reached this stop, so it can't be changed."
      (earlierStops, laterStops) <- case (mbLocationId, pendingStops) of
        (Nothing, []) -> throwError (InvalidRequest "There is no stop left to change")
        (Nothing, _ : laterStops) -> pure ([], laterStops)
        (Just locationId, _) -> case break (\pending -> pending.id == locationId) pendingStops of
          (earlierStops, _ : laterStops) -> pure (earlierStops, laterStops)
          (_, []) -> throwStopNotPending
      location <- buildCheckedStop merchant stopReq
      pure (earlierStops <> [location] <> laterStops, [location])
    ReplaceOneWayStops stops -> do
      resolved <- forM stops $ \stop -> case (stop.locationId, stop.gps, stop.address) of
        (Just locationId, _, _) -> do
          kept <- maybe throwStopNotPending pure $ find (\pending -> pending.id == locationId) pendingStops
          pure (kept, Nothing)
        (Nothing, Just gps, Just address) -> do
          location <- buildCheckedStop merchant StopReq {gps, address}
          pure (location, Just location)
        _ -> throwError (InvalidRequest "A stop needs a locationId, or gps and address")
      let keptIds = [location.id | (location, Nothing) <- resolved]
      when (length (ordNub keptIds) /= length keptIds) $ throwError (InvalidRequest "The same stop appears twice")
      pure (map fst resolved, mapMaybe snd resolved)
  let finalStops = reachedStops <> requestedStops
  when (length finalStops > maxStops) $
    throwError (InvalidRequest $ "A ride can have at most " <> show maxStops <> " stops")
  -- The last reached stop counts even after the driver leaves it: the BPP drops a first stop at that same spot, taking
  -- it for a stop this app hasn't heard was reached.
  let lastPoint
        | ride.status == SRide.NEW = [booking.fromLocation]
        | otherwise = take 1 (reverse reachedStops)
      tripPoints = lastPoint <> requestedStops <> [details.toLocation]
      newIds = map (.id) newLocations
  when (isNewPointTooClose minDistanceBetweenStops [(point.id `elem` newIds, LatLong point.lat point.lon) | point <- tripPoints]) $
    throwStopChangeError StopTooClose StopChange_Error_StopTooClose "This stop is too close to another point on your trip."
  now <- getCurrentTime
  bookingUpdateRequests <- QBUR.findAllByBookingId booking.id
  let isWaitingForDriver bur = bur.status == Fields.CONFIRM && isNothing bur.bppStatus && maybe False (> now) bur.validTill
  when (any isWaitingForDriver bookingUpdateRequests) $
    throwError (InvalidRequest "A change to this ride is waiting for the driver's answer")
  EditLocationThrottle.gateEditLocAttempts booking.id merchant.numOfAllowedEditLocationAttemptsThreshold
  EditLocationThrottle.decEditLocSoftAttempts booking.id
  mapM_ QL.create newLocations
  bookingUpdateReq <- DRide.buildbookingUpdateRequest booking <&> \bur -> bur {Fields.changeType = Just Fields.STOPS}
  QBUR.create bookingUpdateReq
  -- The whole list on the request, for the preview and for confirm: pickup at 0, stops at 1..n, drop at n+1.
  startLocMapping <- QLM.getLatestStartByEntityId booking.id.getId >>= fromMaybeM (InternalError $ "Latest start location mapping not found for bookingId: " <> booking.id.getId)
  startLocMap <- SLM.buildPickUpLocationMapping startLocMapping.locationId bookingUpdateReq.id.getId DLM.BOOKING_UPDATE_REQUEST (Just merchantId) (Just booking.merchantOperatingCityId)
  QLM.create startLocMap
  stopLocMaps <- SLM.buildStopsLocationMapping finalStops bookingUpdateReq.id.getId DLM.BOOKING_UPDATE_REQUEST (Just merchantId) (Just booking.merchantOperatingCityId)
  mapM_ QLM.create stopLocMaps
  dropLocMap <- SLM.buildLocationMapping' details.toLocation.id bookingUpdateReq.id.getId DLM.BOOKING_UPDATE_REQUEST (Just merchantId) (Just booking.merchantOperatingCityId) (length finalStops + 1)
  QLM.create dropLocMap
  bppBookingId <- booking.bppBookingId & fromMaybeM (BookingFieldNotPresent "bppBookingId")
  becknUpdateReq <-
    ACL.buildUpdateReq
      ACL.UpdateBuildReq
        { bppBookingId,
          merchant,
          bppId = booking.providerId,
          bppUrl = booking.providerUrl,
          transactionId = booking.transactionId,
          messageId = bookingUpdateReq.id.getId,
          city = merchant.defaultCity,
          details =
            ACL.UEditLocationBuildReqDetails $
              ACL.EditLocationBuildReqDetails
                { bppRideId = Just ride.bppRideId,
                  origin = Nothing,
                  status = ACL.SOFT_UPDATE,
                  destination = Just details.toLocation,
                  stops = Just requestedStops
                }
        }
  void . withShortRetry $ CallBPP.updateV2 booking.merchantId booking.providerUrl becknUpdateReq
  pure StopChangeResp {result = "Success", bookingUpdateRequestId = Just bookingUpdateReq.id}
  where
    throwStopNotPending :: Flow a
    throwStopNotPending = throwStopChangeError StopNotPending StopChange_Error_StopNotPending "This stop can no longer be changed. Please check your trip and try again."

    throwStopChangeError :: (Text -> StopChangeError) -> RiderTranslationKey -> Text -> Flow a
    throwStopChangeError mkError key english = do
      person <- QPerson.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
      CQTranslations.findTextByKey booking.merchantOperatingCityId person.language key >>= throwError . mkError . fromMaybe english . storedText

    buildCheckedStop merchant stopReq = do
      validateStopCity booking stopReq merchant
      buildLocation merchantId booking.merchantOperatingCityId stopReq

-- | Whether a new point (True) is closer than the minimum, in a straight line, to the point right before or
-- after it. Two points that were already on the trip are never compared, so a reorder or removal always passes.
isNewPointTooClose :: Meters -> [(Bool, LatLong)] -> Bool
isNewPointTooClose minDistance points = or $ zipWith tooClose points (drop 1 points)
  where
    tooClose (isNewA, a) (isNewB, b) = (isNewA || isNewB) && CD.distanceBetweenInMeters a b < metersToHighPrecMeters minDistance

updateRentalStopsList :: (Id Person.Person, Id Merchant) -> Id SRB.Booking -> UpdateStopsReq -> Flow APISuccess
updateRentalStopsList (personId, merchantId) bookingId req = do
  booking <- QRB.findById bookingId >>= fromMaybeM (BookingNotFound bookingId.getId)
  unless (booking.riderId == personId) $ throwError (InvalidRequest "Booking does not belong to this rider")
  merchant <- CQMerchant.findById merchantId >>= fromMaybeM (MerchantNotFound merchantId.getId)
  riderConfig <-
    getConfig (RiderConfigDimensions {merchantOperatingCityId = booking.merchantOperatingCityId.getId}) Nothing
      >>= fromMaybeM (RiderConfigDoesNotExist booking.merchantOperatingCityId.getId)
  unless (fromMaybe False riderConfig.enableRentalStopUpdates) $
    throwError (InvalidRequest "Changing stops during the ride is not enabled for this city")
  case booking.bookingDetails of
    SRB.RentalDetails _ -> pure ()
    _ -> throwError (InvalidRequest "Stops can be changed during the ride only on rentals")
  isValueAddNP <- CQVAN.isValueAddNP booking.providerId
  unless isValueAddNP $ throwError (InvalidRequest "Changing stops during the ride is not supported for non value add NP")
  ride <- QR.findActiveByRBId booking.id >>= fromMaybeM (RideDoesNotExist $ "BookingId:" <> booking.id.getId)
  unless (ride.status == SRide.INPROGRESS) $
    throwError (RideInvalidStatus "Stops can be changed only while the ride is in progress")
  mbStopsVersion <- SRB.getRentalStopsVersion booking.id
  unless (req.stopsVersion == mbStopsVersion) $
    throwError (InvalidRequest "The stops changed since they were loaded. Refresh and try again.")
  pendingStops <- filter (isNothing . (.reachedAt)) <$> SRB.getCurrentRentalStops booking ride
  when (null req.stops) $
    throwError (InvalidRequest "Keep at least one stop left to reach")
  requestedStops <- forM req.stops $ \stop -> case (stop.locationId, stop.gps, stop.address) of
    (Just locationId, _, _) -> do
      keptStop <- find (\pendingStop -> pendingStop.location.id == locationId) pendingStops & fromMaybeM (InvalidRequest $ "Stop " <> locationId.getId <> " is not a stop left to reach")
      pure ACL.UpdateStopsBuildStop {order = Just keptStop.order, location = keptStop.location}
    (Nothing, Just gps, Just address) -> do
      let stopReq = StopReq {gps, address}
      validateStopCity booking stopReq merchant
      location <- buildLocation merchantId booking.merchantOperatingCityId stopReq
      pure ACL.UpdateStopsBuildStop {order = Nothing, location}
    _ -> throwError (InvalidRequest "A stop needs a locationId, or gps and address")
  DOnUpdate.stashRequestedStops booking.id [stop.location | stop <- requestedStops, isNothing stop.order]
  bppBookingId <- booking.bppBookingId & fromMaybeM (BookingFieldNotPresent "bppBookingId")
  messageId <- generateGUID
  becknUpdateReq <-
    ACL.buildUpdateReq
      ACL.UpdateBuildReq
        { bppId = booking.providerId,
          bppUrl = booking.providerUrl,
          transactionId = booking.transactionId,
          merchant,
          messageId,
          city = merchant.defaultCity,
          bppBookingId,
          details = ACL.UUpdateStopsBuildReqDetails ACL.UpdateStopsBuildReqDetails {stopsVersion = req.stopsVersion, stops = requestedStops}
        }
  try @_ @BecknAPICallError (CallBPP.updateV2 booking.merchantId booking.providerUrl becknUpdateReq) >>= \case
    Right _ -> pure Success
    Left (BecknAPICallError _ err) | Just reason <- err.message -> throwError (InvalidRequest reason)
    Left exc -> throwM exc

editLocationForBooking ::
  (Id Person.Person, Id Merchant.Merchant) ->
  Id SRB.Booking ->
  DRide.EditLocationReq ->
  Flow DRide.EditLocationResp
editLocationForBooking (personId, merchantId) bookingId req = do
  when (isNothing req.origin && isNothing req.destination) $
    throwError PickupOrDropLocationNotFound
  person <- B.runInReplica $ QPerson.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  merchant <- CQMerchant.findById merchantId >>= fromMaybeM (MerchantNotFound merchantId.getId)
  booking <- B.runInReplica $ QRB.findById bookingId >>= fromMaybeM (BookingNotFound bookingId.getId)
  mbRide <- B.runInReplica $ QR.findActiveByRBId booking.id
  when (isNothing mbRide) $ do
    riderConfig <-
      getConfig (RiderConfigDimensions {merchantOperatingCityId = booking.merchantOperatingCityId.getId}) Nothing
        >>= fromMaybeM (RiderConfigDoesNotExist booking.merchantOperatingCityId.getId)
    unless (fromMaybe False riderConfig.enableEditLocationWithoutRide) $
      throwError $ InvalidRequest "Edit location without an assigned ride is not enabled for this city"
  isValueAddNP <- CQVAN.isValueAddNP booking.providerId
  when (not isValueAddNP) $ throwError (InvalidRequest "Edit location is not supported for non value add NP")
  when (booking.status == SRB.CANCELLED || booking.status == SRB.COMPLETED) $
    throwError (InvalidRequest $ "Customer is not allowed to change destination as the booking is in terminal state for bookingId: " <> booking.id.getId)
  case (req.origin, req.destination) of
    (Just pickup, _) -> do
      whenJust mbRide $ \ride -> do
        when (ride.status /= SRide.NEW) $
          throwError (InvalidRequest $ "Customer is not allowed to change pickup as the ride is not NEW for rideId: " <> ride.id.getId)
      EditLocationThrottle.decEditPickupAttempts booking.id merchant.numOfAllowedEditPickupLocationAttemptsThreshold
      -- Proximity check uses booking's initial pickup; applies whether or not a Ride exists.
      pickupLocationMappings <- QLM.findAllByEntityIdAndOrder booking.id.getId 0
      oldestMapping <- (listToMaybe $ sortBy (comparing (Down . (.version))) pickupLocationMappings) & fromMaybeM (InternalError $ "Latest mapping not found for bookingId: " <> booking.id.getId)
      initialLocationForBooking <- QL.findById oldestMapping.locationId >>= fromMaybeM (InternalError $ "Location not found for locationId:" <> oldestMapping.locationId.getId)
      let initialLatLong = LatLong {lat = initialLocationForBooking.lat, lon = initialLocationForBooking.lon}
          currentLatLong = pickup.gps
          distance = CD.distanceBetweenInMeters initialLatLong currentLatLong
      when (distance > distanceToHighPrecMeters merchant.editPickupDistanceThreshold) $
        throwError EditPickupLocationNotServiceable
      whenJust mbRide $ \ride -> do
        res <- withTryCatch "callGetDriverLocation:editLocation" (CallBPP.callGetDriverLocation ride.trackingUrl)
        case res of
          Right res' -> do
            let curDriverLocation = res'.currPoint
                distanceOfDriverFromChangingPickup = CD.distanceBetweenInMeters curDriverLocation currentLatLong
            when (distanceOfDriverFromChangingPickup < distanceToHighPrecMeters merchant.driverDistanceThresholdFromPickup) $
              throwError $ DriverAboutToReachAtInitialPickup (show distanceOfDriverFromChangingPickup)
          Left err -> logTagInfo "DriverLocationFetchFailed" $ show err
      startLocation <- DRide.buildLocation merchantId booking.merchantOperatingCityId pickup
      QL.create startLocation
      pickupMapForBooking <- SLM.buildPickUpLocationMapping startLocation.id bookingId.getId DLM.BOOKING (Just merchantId) (Just booking.merchantOperatingCityId)
      QLM.create pickupMapForBooking
      whenJust mbRide $ \ride -> do
        pickupMapForRide <- SLM.buildPickUpLocationMapping startLocation.id ride.id.getId DLM.RIDE (Just merchantId) ride.merchantOperatingCityId
        QLM.create pickupMapForRide
      pickupMapForSearchReq <- SLM.buildPickUpLocationMapping startLocation.id booking.transactionId DLM.SEARCH_REQUEST (Just merchantId) (Just booking.merchantOperatingCityId)
      QLM.create pickupMapForSearchReq
      let origin = Just $ startLocation{Domain.Types.Location.id = "0"}
      bppBookingId <- booking.bppBookingId & fromMaybeM (BookingFieldNotPresent "bppBookingId")
      uuid <- generateGUID
      let dUpdateReq =
            ACL.UpdateBuildReq
              { bppBookingId,
                merchant,
                bppId = booking.providerId,
                bppUrl = booking.providerUrl,
                transactionId = booking.transactionId,
                messageId = uuid,
                city = merchant.defaultCity,
                details =
                  ACL.UEditLocationBuildReqDetails $
                    ACL.EditLocationBuildReqDetails
                      { bppRideId = (.bppRideId) <$> mbRide,
                        origin,
                        status = ACL.CONFIRM_UPDATE,
                        destination = Nothing,
                        stops = Nothing
                      }
              }
      becknUpdateReq <- ACL.buildUpdateReq dUpdateReq
      void . withShortRetry $ CallBPP.updateV2 booking.merchantId booking.providerUrl becknUpdateReq
      QRB.updateIsBookingUpdated True booking.id
      pure $ DRide.EditLocationResp Nothing "Success"
    (_, Just destination) -> do
      EditLocationThrottle.gateEditLocAttempts booking.id merchant.numOfAllowedEditLocationAttemptsThreshold
      EditLocationThrottle.decEditLocSoftAttempts booking.id
      startLocMapping <- QLM.getLatestStartByEntityId booking.id.getId >>= fromMaybeM (InternalError $ "Latest start location mapping not found for bookingId: " <> booking.id.getId)
      origin <- QL.findById startLocMapping.locationId >>= fromMaybeM (InternalError $ "Location not found for locationId:" <> startLocMapping.locationId.getId)
      let sourceLatLong = LatLong {lat = origin.lat, lon = origin.lon}
      void $ Serviceability.validateServiceabilityForEditDestination sourceLatLong destination.gps person
      newDropLocation <- DRide.buildLocation merchantId booking.merchantOperatingCityId destination
      QL.create newDropLocation
      oldDropLocMapping <- QLM.getLatestEndByEntityId booking.id.getId >>= fromMaybeM (InternalError $ "Latest drop location mapping not found for bookingId: " <> booking.id.getId)
      bookingUpdateReq <- DRide.buildbookingUpdateRequest booking
      QBUR.create bookingUpdateReq
      startLocMap <- SLM.buildPickUpLocationMapping startLocMapping.locationId bookingUpdateReq.id.getId DLM.BOOKING_UPDATE_REQUEST (Just bookingUpdateReq.merchantId) (Just bookingUpdateReq.merchantOperatingCityId)
      QLM.create startLocMap
      oldDropLocMap <- SLM.buildDropLocationMapping oldDropLocMapping.locationId bookingUpdateReq.id.getId DLM.BOOKING_UPDATE_REQUEST (Just bookingUpdateReq.merchantId) (Just bookingUpdateReq.merchantOperatingCityId)
      QLM.create oldDropLocMap
      newDropLocationMap <- SLM.buildDropLocationMapping newDropLocation.id bookingUpdateReq.id.getId DLM.BOOKING_UPDATE_REQUEST (Just bookingUpdateReq.merchantId) (Just bookingUpdateReq.merchantOperatingCityId)
      QLM.create newDropLocationMap
      prevOrder <- QLM.maxOrderByEntity booking.id.getId
      let destination' = Just $ newDropLocation{Domain.Types.Location.id = show prevOrder}
      bppBookingId <- booking.bppBookingId & fromMaybeM (BookingFieldNotPresent "bppBookingId")
      let dUpdateReq =
            ACL.UpdateBuildReq
              { bppBookingId,
                merchant,
                bppId = booking.providerId,
                bppUrl = booking.providerUrl,
                transactionId = booking.transactionId,
                messageId = bookingUpdateReq.id.getId,
                city = merchant.defaultCity,
                details =
                  ACL.UEditLocationBuildReqDetails $
                    ACL.EditLocationBuildReqDetails
                      { bppRideId = (.bppRideId) <$> mbRide,
                        origin = Nothing,
                        status = ACL.SOFT_UPDATE,
                        destination = destination',
                        stops = Nothing
                      }
              }
      becknUpdateReq <- ACL.buildUpdateReq dUpdateReq
      void . withShortRetry $ CallBPP.updateV2 booking.merchantId booking.providerUrl becknUpdateReq
      pure $ DRide.EditLocationResp (Just bookingUpdateReq.id) "Success"
    (_, _) -> throwError PickupOrDropLocationNotFound

processStop :: Id SRB.Booking -> StopReq -> Id Merchant -> Bool -> Flow ()
processStop bookingId loc merchantId isEdit = do
  booking <- runInReplica $ QRB.findById bookingId >>= fromMaybeM (BookingNotFound bookingId.getId)
  uuid <- generateGUID
  merchant <- CQMerchant.findById merchantId >>= fromMaybeM (MerchantNotFound merchantId.getId)
  validateStopReq booking isEdit loc merchant
  location <- buildLocation merchantId booking.merchantOperatingCityId loc
  prevOrder <- QLM.maxOrderByEntity booking.id.getId
  locationMapping <- buildLocationMapping location.id booking.id.getId isEdit (Just booking.merchantId) (Just booking.merchantOperatingCityId) prevOrder
  QL.create location
  QLM.create locationMapping
  when (locationMapping.order > 0) $
    QR.findActiveByRBId booking.id >>= \mbRide -> whenJust mbRide $ \ride -> do
      rideLocationMapping <- SLM.buildLocationMapping' location.id ride.id.getId DLM.RIDE ride.merchantId ride.merchantOperatingCityId locationMapping.order
      QLM.create rideLocationMapping
  QRB.updateStop booking (Just location) (Just True)
  bppBookingId <- booking.bppBookingId & fromMaybeM (BookingFieldNotPresent "bppBookingId")
  let details =
        if isEdit
          then do
            let stopLocation = location{Domain.Types.Location.id = Id $ show prevOrder}
            ACL.UEditStopBuildReqDetails $
              ACL.EditStopBuildReqDetails
                { stops = [stopLocation]
                }
          else do
            let stopLocation = location{Domain.Types.Location.id = Id $ show (prevOrder + 1)}
            ACL.UAddStopBuildReqDetails $
              ACL.AddStopBuildReqDetails
                { stops = [stopLocation]
                }
  let dUpdateReq =
        ACL.UpdateBuildReq
          { bppId = booking.providerId,
            bppUrl = booking.providerUrl,
            transactionId = booking.transactionId,
            messageId = uuid,
            city = merchant.defaultCity,
            ..
          }
  becknUpdateReq <- ACL.buildUpdateReq dUpdateReq
  void . withShortRetry $ CallBPP.updateV2 booking.merchantId booking.providerUrl becknUpdateReq

validateStopReq :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => SRB.Booking -> Bool -> StopReq -> Merchant.Merchant -> m ()
validateStopReq booking isEdit loc merchant = do
  mbStopsVersion <- SRB.getRentalStopsVersion booking.id
  when (isJust mbStopsVersion) $
    throwError (InvalidRequest "Update the app to change the stops of this ride")
  unless (booking.status `elem` SRB.activeBookingStatus) $ throwError (RideInvalidStatus $ "Cannot edit/add stop in this booking " <> booking.id.getId)
  case booking.bookingDetails of
    SRB.OneWayDetails _ -> throwError $ RideInvalidStatus "Cannot add/edit stop in static offer on demand rides"
    SRB.RentalDetails SRB.RentalBookingDetails {..} ->
      if isEdit
        then unless (isJust stopLocation) $ throwError (InvalidRequest $ "Can't find stop to be edited " <> booking.id.getId)
        else unless (isNothing stopLocation) $ throwError (InvalidRequest $ "Can't add next stop before reaching previous stop " <> booking.id.getId)
    SRB.DriverOfferDetails _ -> throwError $ RideInvalidStatus "Cannot add/edit stop in dynamic offer on demand rides"
    SRB.OneWaySpecialZoneDetails _ -> throwError $ RideInvalidStatus "Cannot add/edit stop in special zone rides"
    SRB.InterCityDetails _ -> throwError $ RideInvalidStatus "Cannot add/edit stop in intercity rides"
    SRB.AmbulanceDetails _ -> throwError $ RideInvalidStatus "Cannot add/edit stop in ambulance rides"
    SRB.DeliveryDetails _ -> throwError $ RideInvalidStatus "Cannot add/edit stop in delivery rides"
    SRB.MeterRideDetails _ -> throwError $ RideInvalidStatus "Cannot add/edit stop in meter rides"
    -- Unlike Rental, EasyBooking has no mid-ride "planned stop" concept — reject like the others.
    SRB.EasyBookingDetails _ -> throwError $ RideInvalidStatus "Cannot add/edit stop in easy booking rides"
  validateStopCity booking loc merchant

validateStopCity :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => SRB.Booking -> StopReq -> Merchant.Merchant -> m ()
validateStopCity booking loc merchant = do
  nearestCity <- getNearestOperatingCityHelper merchant (merchant.geofencingConfig.origin) loc.gps (CityState {city = merchant.defaultCity, state = merchant.defaultState})
  fromLocCity <- getNearestOperatingCityHelper merchant (merchant.geofencingConfig.origin) (LatLong booking.fromLocation.lat booking.fromLocation.lon) (CityState {city = merchant.defaultCity, state = merchant.defaultState})
  let isIntercityRental = maybe False DTC.isIntercityRentalTrip booking.tripCategory
  case (nearestCity, fromLocCity) of
    (Just nearest, Just source) ->
      unless (isIntercityRental || nearest.currentCity.city == source.currentCity.city) $
        throwError (InvalidRequest "Outside city stops are allowed in Intercity rides only.")
    _ -> throwError (InvalidRequest "Ride Unserviceable")

buildLocation ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r) =>
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  StopReq ->
  m Location
buildLocation merchantId merchantOperatingCityId req = do
  id <- generateGUID
  now <- getCurrentTime
  return $
    Location
      { lat = req.gps.lat,
        lon = req.gps.lon,
        address = req.address,
        createdAt = now,
        updatedAt = now,
        merchantId = Just merchantId,
        merchantOperatingCityId = Just merchantOperatingCityId,
        ..
      }

buildLocationMapping :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Location -> Text -> Bool -> Maybe (Id DM.Merchant) -> Maybe (Id DMOC.MerchantOperatingCity) -> Int -> m DLM.LocationMapping
buildLocationMapping locationId entityId isEdit merchantId merchantOperatingCityId prevOrder = do
  id <- generateGUID
  now <- getCurrentTime
  when isEdit $ QLM.updatePastMappingVersions entityId prevOrder
  let version = QLM.latestTag
      tag = DLM.BOOKING
  return $
    DLM.LocationMapping
      { order = if isEdit then prevOrder else prevOrder + 1,
        createdAt = now,
        updatedAt = now,
        ..
      }

emergencyContactSOSCache :: SRB.Booking -> Id Person.Person -> Flow ()
emergencyContactSOSCache booking personId = do
  now <- getCurrentTime
  when (booking.riderId /= personId) $ do
    mbRide <- runInReplica $ QR.findActiveByRBId booking.id
    case mbRide of
      Just ride -> do
        logDebug "Creating cache for emergency contact SOS"
        let hashKey = makeEmergencyContactSOSCacheKey (ride.id)
        Hedis.hSetExp hashKey (personId.getId) now 86400 -- expiration is set to 24 hours
      Nothing -> logDebug "No active ride found, skipping SOS cache creation."

makeEmergencyContactSOSCacheKey :: Id DTR.Ride -> Text
makeEmergencyContactSOSCacheKey rideId = "emergencyContactSOS:" <> rideId.getId
