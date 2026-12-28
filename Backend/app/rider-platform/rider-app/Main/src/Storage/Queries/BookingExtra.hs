module Storage.Queries.BookingExtra where

import Control.Applicative
import Data.List.Extra (notNull)
import qualified Data.Time as T
import qualified Database.Beam as B
import Domain.Types
import Domain.Types.Booking as Domain
import qualified Domain.Types.Booking as DRB
import qualified Domain.Types.BookingLocation as DBBL
import qualified Domain.Types.BookingPartiesLink as Fields
import Domain.Types.BookingStatus as Domain
import qualified Domain.Types.BookingStatus as DRB
import qualified Domain.Types.FarePolicy.FareProductType as DQuote
import qualified Domain.Types.Location as DL
import qualified Domain.Types.LocationMapping as DLM
import Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import Domain.Types.Person (Person)
import qualified EulerHS.Language as L
import EulerHS.Prelude (forM_, whenNothingM_)
import Kernel.Beam.Functions
import Kernel.Prelude hiding (forM_)
import qualified Kernel.Storage.Hedis as Hedis
import Kernel.Types.Common
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified Sequelize as Se
import qualified SharedLogic.LocationMapping as SLM
import SharedLogic.OneShotAssignTimer (StepTimer, noStepTimer)
import SharedLogic.Ownership ()
import qualified Storage.Beam.Booking as BeamB
import qualified Storage.Beam.Common as BeamCommon
import qualified Storage.Queries.BookingLocation as QBBL
import qualified Storage.Queries.BookingPartiesLink as QBPL
import qualified Storage.Queries.DriverOffer ()
import qualified Storage.Queries.Location as QL
import qualified Storage.Queries.LocationMapping as QLM
import Storage.Queries.OrphanInstances.Booking ()
import qualified Storage.Queries.Quote ()

createBooking' :: (MonadFlow m, EsqDBFlow m r) => Booking -> m ()
createBooking' = createWithKV

createBooking :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Booking -> m ()
createBooking = createBookingTimed noStepTimer

createBookingTimed :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => StepTimer m -> Booking -> m ()
createBookingTimed timer booking = do
  processSingleLocation "pickup" booking.fromLocation SLM.buildPickUpLocationMapping
  (mbToLocation, stops) <-
    case booking.bookingDetails of
      DRB.OneWayDetails detail -> return (Just detail.toLocation, DRB.ownStops booking.tripCategory detail.stops)
      DRB.RentalDetails detail -> return (detail.stopLocation, detail.stops)
      DRB.DriverOfferDetails detail -> return (Just detail.toLocation, detail.stops)
      DRB.OneWaySpecialZoneDetails detail -> return (Just detail.toLocation, detail.stops)
      DRB.InterCityDetails detail -> return (Just detail.toLocation, [])
      DRB.AmbulanceDetails detail -> return (Just detail.toLocation, [])
      DRB.DeliveryDetails detail -> return (Just detail.toLocation, [])
      DRB.MeterRideDetails detail -> return (detail.toLocation, [])
      -- Same shape as RentalDetails (reused RentalBookingDetails type) — a stop
      -- location if the rider added one, no other stops, no fixed destination.
      DRB.EasyBookingDetails detail -> return (detail.stopLocation, [])
  when (notNull stops) $ timer "stops" $ processMultipleLocations stops
  whenJust mbToLocation $ \toLocation -> processSingleLocation "drop" toLocation (SLM.buildDropLocationMappingTimed $ \step -> timer ("drop.buildMapping." <> step))
  timer "row" $ createBooking' booking
  where
    processSingleLocation name location locationMappingCreator = do
      locationMap <- timer (name <> ".buildMapping") $ locationMappingCreator location.id booking.id.getId DLM.BOOKING (Just booking.merchantId) (Just booking.merchantOperatingCityId)
      timer (name <> ".saveMapping") $ QLM.create locationMap
      whenNothingM_ (timer (name <> ".findLocation") $ QL.findById location.id) $ do timer (name <> ".saveLocation") $ QL.create location

    processMultipleLocations locations = do
      locationMappings <- SLM.buildStopsLocationMapping locations booking.id.getId DLM.BOOKING (Just booking.merchantId) (Just booking.merchantOperatingCityId)
      QLM.createMany locationMappings
      locations `forM_` \location ->
        whenNothingM_ (QL.findById location.id) $ do QL.create location

mkActiveRidePersonIdCacheKey :: Text -> Text
mkActiveRidePersonIdCacheKey personId = "ACBL:" <> personId

defaultActiveBookingCacheTtl :: Int
defaultActiveBookingCacheTtl = 86400

scheduledActiveBookingCacheGrace :: T.NominalDiffTime
scheduledActiveBookingCacheGrace = 86400

activeBookingCacheTtl :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => [Id Booking] -> m Int
activeBookingCacheTtl bookingIds = do
  now <- getCurrentTime
  bookings <- catMaybes <$> mapM findById bookingIds
  let scheduledExpiries = map (T.addUTCTime scheduledActiveBookingCacheGrace . (.startTime)) $ filter (.isScheduled) bookings
  pure $
    if null scheduledExpiries
      then defaultActiveBookingCacheTtl
      else max defaultActiveBookingCacheTtl (ceiling (T.diffUTCTime (maximum scheduledExpiries) now))

addActiveBookingAvailableInCache :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id Person -> Id Booking -> m ()
addActiveBookingAvailableInCache = addActiveBookingAvailableInCacheTimed noStepTimer

addActiveBookingAvailableInCacheTimed :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => StepTimer m -> Id Person -> Id Booking -> m ()
addActiveBookingAvailableInCacheTimed timer personId rbId = do
  let cacheKey = mkActiveRidePersonIdCacheKey (getId personId)
  timer "read" (getActiveRideAvailableFromCacheKey personId) >>= \case
    Just existingBookingIds ->
      when (not (rbId `elem` existingBookingIds)) $ do
        let updatedIds = rbId : existingBookingIds
        ttl <- timer "readBookingsForTtl" $ activeBookingCacheTtl updatedIds
        timer "write" $ Hedis.setExp cacheKey (getId <$> updatedIds) ttl
    Nothing -> do
      ttl <- timer "readBookingsForTtl" $ activeBookingCacheTtl [rbId]
      timer "write" $ Hedis.setExp cacheKey [getId rbId] ttl

removeActiveBookingAvailableInCache :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id Person -> Id Booking -> m ()
removeActiveBookingAvailableInCache personId rbId = do
  let cacheKey = mkActiveRidePersonIdCacheKey (getId personId)
  getActiveRideAvailableFromCacheKey personId >>= \case
    Just existingBookingIds -> do
      let remainingIds = filter (/= rbId) existingBookingIds
      if null remainingIds
        then Hedis.del cacheKey
        else do
          ttl <- activeBookingCacheTtl remainingIds
          Hedis.setExp cacheKey (getId <$> remainingIds) ttl
    Nothing -> return ()

getActiveRideAvailableFromCacheKey :: (MonadFlow m, CacheFlow m r) => Id Person -> m (Maybe [Id Booking])
getActiveRideAvailableFromCacheKey personId = do
  let cacheKey = mkActiveRidePersonIdCacheKey (getId personId)
  mbBookingIds :: Maybe [Text] <- Hedis.get cacheKey
  return $ map Id <$> mbBookingIds

bookingTerminalStatuses :: [BookingStatus]
bookingTerminalStatuses = [DRB.COMPLETED, DRB.CANCELLED] <> DRB.replacedBookingStatuses

-- | The booking is a scheduled ride: the BPP holds its ride UPCOMING until it activates it.
updateIsScheduled :: (MonadFlow m, EsqDBFlow m r) => Id Booking -> Bool -> m ()
updateIsScheduled (Id bookingId) isScheduled = do
  now <- getCurrentTime
  updateOneWithKV [Se.Set BeamB.isScheduled (Just isScheduled), Se.Set BeamB.updatedAt now] [Se.Is BeamB.id (Se.Eq bookingId)]

updateStatus :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id Person -> Id Booking -> BookingStatus -> m ()
updateStatus personId rbId rbStatus = do
  now <- getCurrentTime
  if rbStatus `elem` bookingTerminalStatuses
    then removeActiveBookingAvailableInCache personId rbId
    else addActiveBookingAvailableInCache personId rbId
  updateOneWithKV
    [ Se.Set BeamB.status rbStatus,
      Se.Set BeamB.updatedAt now
    ]
    ( [Se.Is BeamB.id (Se.Eq $ getId rbId)]
        <> maybe [] (\s -> [Se.Is BeamB.status $ Se.In s]) possibleStateTransitions
    )
  where
    possibleStateTransitions =
      case rbStatus of
        CONFIRMED -> Just [NEW]
        -- TODO :: Handle other status race conditions if observed
        _ -> Nothing

-- | The deposit the city's policy planned for the booking (SharedLogic.RiderPayment.BeforeConfirm).
updateBookingDepositAmount :: (MonadFlow m, EsqDBFlow m r) => Id Booking -> Maybe HighPrecMoney -> m ()
updateBookingDepositAmount rbId amount = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamB.bookingDepositAmount amount,
      Se.Set BeamB.updatedAt now
    ]
    [Se.Is BeamB.id (Se.Eq $ getId rbId)]

updateRequiresPaymentBeforeConfirm :: (MonadFlow m, EsqDBFlow m r) => Id Booking -> Bool -> m ()
updateRequiresPaymentBeforeConfirm rbId flag = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamB.requiresPaymentBeforeConfirm (Just flag),
      Se.Set BeamB.updatedAt now
    ]
    [Se.Is BeamB.id (Se.Eq $ getId rbId)]

-- | A seat on a shared-route run re-planned before the BPP knew it: its run (fulfillmentId, the run's key), its trip
-- (bppEstimateId, the item), when it boards and for how long, at what fare.
updateRunSeat :: (MonadFlow m, EsqDBFlow m r) => Id Booking -> Text -> Text -> UTCTime -> Maybe Seconds -> Price -> ServiceTierType -> Maybe Text -> Maybe UTCTime -> m ()
updateRunSeat (Id bookingId) runKey tripId startTime estimatedDuration fare vehicleServiceTier routeCode slotTime = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamB.fulfillmentId (Just runKey),
      Se.Set BeamB.itemId tripId,
      Se.Set BeamB.routeCode routeCode,
      Se.Set BeamB.slotTime slotTime,
      Se.Set BeamB.vehicleVariant vehicleServiceTier,
      Se.Set BeamB.startTime startTime,
      Se.Set BeamB.estimatedDuration estimatedDuration,
      Se.Set BeamB.estimatedFare fare.amount,
      Se.Set BeamB.estimatedTotalFare fare.amount,
      Se.Set BeamB.currency (Just fare.currency),
      Se.Set BeamB.updatedAt now
    ]
    [Se.Is BeamB.id (Se.Eq bookingId)]

updateBPPBookingId :: (MonadFlow m, EsqDBFlow m r) => Id Booking -> Id BPPBooking -> m ()
updateBPPBookingId rbId bppRbId = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamB.bppBookingId (Just $ getId bppRbId),
      Se.Set BeamB.updatedAt now
    ]
    [Se.Is BeamB.id (Se.Eq $ getId rbId)]

data BPPInvoiceProviderFields = BPPInvoiceProviderFields
  { issuedById :: Maybe Text,
    issuedByName :: Maybe Text,
    issuedByAddress :: Maybe Text,
    supplierName :: Maybe Text,
    supplierAddress :: Maybe Text,
    supplierGSTIN :: Maybe Text,
    supplierTaxNo :: Maybe Text,
    supplierId :: Maybe Text,
    issuedByGstin :: Maybe Text,
    issuedByTaxNo :: Maybe Text,
    issuedByLogoUrl :: Maybe Text
  }

updateBPPBookingIdAndProviderUrl ::
  (MonadFlow m, EsqDBFlow m r) =>
  Id Booking ->
  Id BPPBooking ->
  Maybe BaseUrl ->
  BPPInvoiceProviderFields ->
  m ()
updateBPPBookingIdAndProviderUrl rbId bppRbId mbProviderUrl BPPInvoiceProviderFields {..} = do
  now <- getCurrentTime
  updateOneWithKV
    ( [ Se.Set BeamB.bppBookingId (Just $ getId bppRbId),
        Se.Set BeamB.updatedAt now
      ]
        <> maybe [] (\url -> [Se.Set BeamB.providerUrl (showBaseUrl url)]) mbProviderUrl
        <> maybe [] (\v -> [Se.Set BeamB.issuedById (Just v)]) issuedById
        <> maybe [] (\v -> [Se.Set BeamB.issuedByName (Just v)]) issuedByName
        <> maybe [] (\v -> [Se.Set BeamB.issuedByAddress (Just v)]) issuedByAddress
        <> maybe [] (\v -> [Se.Set BeamB.supplierName (Just v)]) supplierName
        <> maybe [] (\v -> [Se.Set BeamB.supplierAddress (Just v)]) supplierAddress
        <> maybe [] (\v -> [Se.Set BeamB.supplierGSTIN (Just v)]) supplierGSTIN
        <> maybe [] (\v -> [Se.Set BeamB.supplierTaxNo (Just v)]) supplierTaxNo
        <> maybe [] (\v -> [Se.Set BeamB.issuedByGstin (Just v)]) issuedByGstin
        <> maybe [] (\v -> [Se.Set BeamB.issuedByTaxNo (Just v)]) issuedByTaxNo
        <> maybe [] (\v -> [Se.Set BeamB.issuedByLogoUrl (Just v)]) issuedByLogoUrl
        <> maybe [] (\v -> [Se.Set BeamB.supplierId (Just v)]) supplierId
    )
    [Se.Is BeamB.id (Se.Eq $ getId rbId)]

updateOtpCodeBookingId :: (MonadFlow m, EsqDBFlow m r) => Id Booking -> Text -> m ()
updateOtpCodeBookingId rbId otp = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamB.otpCode (Just otp),
      Se.Set BeamB.updatedAt now
    ]
    [Se.Is BeamB.id (Se.Eq $ getId rbId)]

findByOtpAndMerchantAndCity ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r) =>
  Text ->
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  m (Maybe Booking)
findByOtpAndMerchantAndCity otpVal (Id merchantId) (Id merchantOpCityId) = do
  now <- getCurrentTime
  let oneHourAgo = addUTCTime (- (60 * 60) :: NominalDiffTime) now
  findOneWithKV
    [ Se.And
        [ Se.Is BeamB.otpCode $ Se.Eq (Just otpVal),
          Se.Is BeamB.merchantId $ Se.Eq merchantId,
          Se.Is BeamB.merchantOperatingCityId $ Se.Eq (Just merchantOpCityId),
          Se.Is BeamB.status $ Se.In [NEW, CONFIRMED],
          Se.Is BeamB.createdAt $ Se.GreaterThanOrEq oneHourAgo
        ]
    ]

updateOffersFraudCheckFailureReason :: (MonadFlow m, EsqDBFlow m r) => Id Booking -> Text -> m ()
updateOffersFraudCheckFailureReason rbId failureReason = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamB.offersFraudCheckFailureReason (Just failureReason),
      Se.Set BeamB.updatedAt now
    ]
    [ Se.Is BeamB.id (Se.Eq $ getId rbId),
      Se.Is BeamB.offersFraudCheckFailureReason (Se.Eq Nothing)
    ]

-- | The rider's most recently created booking, any status. One row, no ride or fare lookups.
findLatestByRiderId :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id Person -> m (Maybe Booking)
findLatestByRiderId (Id riderId) =
  findAllWithOptionsKV [Se.Is BeamB.riderId $ Se.Eq riderId] (Se.Desc BeamB.createdAt) (Just 1) Nothing
    <&> listToMaybe

findLatestSelfAndPartyBookingByRiderId :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id Person -> m (Maybe Booking)
findLatestSelfAndPartyBookingByRiderId = findLatestSelfAndPartyBookingByRiderIdTimed noStepTimer

findLatestSelfAndPartyBookingByRiderIdTimed :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => StepTimer m -> Id Person -> m (Maybe Booking)
findLatestSelfAndPartyBookingByRiderIdTimed timer (Id riderId) =
  do
    let options =
          [ Se.And
              [ Se.Is BeamB.riderId $ Se.Eq riderId,
                -- a seat on a shared-route run (a standing shuttle commute) never blocks a ride, nor a ride a seat
                Se.Or [Se.Is BeamB.tripCategory $ Se.Eq Nothing, Se.Is BeamB.tripCategory $ Se.Not $ Se.In (map (Just . SharedRoute) tripModes)],
                Se.Or
                  [ Se.And [Se.Is BeamB.status $ Se.In activeScheduledBookingStatus, Se.Is BeamB.isScheduled $ Se.Eq (Just True)],
                    Se.And [Se.Is BeamB.status $ Se.In activeBookingStatus, Se.Is BeamB.isScheduled $ Se.Not $ Se.Eq (Just True)]
                  ]
              ]
          ]
        sortBy' = Se.Desc BeamB.createdAt
        limit' = Just 1
    res <-
      timer "ownBooking" (findAllWithOptionsKV options sortBy' limit' Nothing)
        <&> listToMaybe
    if isNothing res
      then do
        bookingParty <- timer "bookingParty" $ QBPL.findOneActivePartyByRiderId (Id riderId)
        case bookingParty of
          Just bp -> timer "partyBooking" $ findById bp.bookingId
          Nothing -> return Nothing
      else return res

findById :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id Booking -> m (Maybe Booking)
findById (Id bookingId) = findOneWithKV [Se.Is BeamB.id $ Se.Eq bookingId]

-- | The booking a BPP booking id names. A shared-route run is one BPP booking with a booking per seat here: the
-- representative is a seat still live (confirmed, assigned, waiting for a driver), else any; whatever must reach
-- every seat reads 'findAllByBPPBookingId'.
findByBPPBookingId :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id BPPBooking -> m (Maybe Booking)
findByBPPBookingId bppBookingId = do
  bookings <- findAllByBPPBookingId bppBookingId
  let live = [b | b <- bookings, b.status `elem` [NEW, CONFIRMED, TRIP_ASSIGNED, AWAITING_REASSIGNMENT]]
  pure (listToMaybe live <|> listToMaybe bookings)

-- | Every booking on one BPP booking: the seats of a shared-route run (one per rider); one row for any other booking.
findAllByBPPBookingId :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id BPPBooking -> m [Booking]
findAllByBPPBookingId (Id bppRbId) = findAllWithKV [Se.Is BeamB.bppBookingId $ Se.Eq $ Just bppRbId]

findByTransactionId :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Text -> m (Maybe Booking)
findByTransactionId transactionId =
  findAllWithKVAndConditionalDB
    [ Se.Is BeamB.riderTransactionId $ Se.Eq transactionId
    ]
    (Just (Se.Desc BeamB.createdAt))
    <&> listToMaybe

findByIdAndMerchantId :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id Booking -> Id Merchant -> m (Maybe Booking)
findByIdAndMerchantId (Id bookingId) (Id merchantId) = findOneWithKV [Se.And [Se.Is BeamB.id $ Se.Eq bookingId, Se.Is BeamB.merchantId $ Se.Eq merchantId]]

findCountByRideIdStatusAndVehicleServiceTierType :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id Person -> BookingStatus -> [ServiceTierType] -> m Int
findCountByRideIdStatusAndVehicleServiceTierType (Id personId) status vehicleServiceTierType =
  findAllWithKV
    [ Se.And
        [Se.Is BeamB.riderId $ Se.Eq personId, Se.Is BeamB.status $ Se.Eq status, Se.Is BeamB.vehicleVariant $ Se.In vehicleServiceTierType]
    ]
    <&> length

-- | A rider's seats on corporate shuttle runs (SharedLogic.CorporateShuttle.Trips) that board in the window, whatever
-- their status: by rider (the KV secondary key and the database index), the category and the window all in the query.
findAllSharedRouteByRiderIdInWindow :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id Person -> UTCTime -> UTCTime -> m [Booking]
findAllSharedRouteByRiderIdInWindow (Id riderId) from to =
  findAllWithKV
    [ Se.And
        [ Se.Is BeamB.riderId $ Se.Eq riderId,
          Se.Is BeamB.tripCategory $ Se.Eq (Just (SharedRoute OnDemandStaticOffer)),
          Se.Is BeamB.startTime $ Se.GreaterThanOrEq from,
          Se.Is BeamB.startTime $ Se.LessThan to
        ]
    ]

findByRiderIdAndStatus :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id Person -> [BookingStatus] -> m [Booking]
findByRiderIdAndStatus (Id personId) statusList = findAllWithKV [Se.And [Se.Is BeamB.riderId $ Se.Eq personId, Se.Is BeamB.status $ Se.In statusList]]

findByRiderId :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Person -> m (Maybe (Id Booking))
findByRiderId (Id personId) = do
  bookings <-
    findAllWithKV
      [ Se.And
          [ Se.Is BeamB.riderId $ Se.Eq personId,
            Se.Or
              [ Se.And [Se.Is BeamB.status $ Se.In activeScheduledBookingStatus, Se.Is BeamB.isScheduled $ Se.Eq (Just True)],
                Se.And [Se.Is BeamB.status $ Se.In activeBookingStatus, Se.Is BeamB.isScheduled $ Se.Not $ Se.Eq (Just True)]
              ]
          ]
      ]
  return $ listToMaybe $ Domain.id <$> bookings

findAssignedByRiderId :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id Person -> m (Maybe Booking)
findAssignedByRiderId (Id personId) = findOneWithKV [Se.And [Se.Is BeamB.riderId $ Se.Eq personId, Se.Is BeamB.status $ Se.Eq TRIP_ASSIGNED]]

findByTransactionIdAndStatus :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Text -> [BookingStatus] -> m (Maybe Booking)
findByTransactionIdAndStatus transactionId statusList =
  findAllWithOptionsKV
    [ Se.Is BeamB.riderTransactionId $ Se.Eq transactionId,
      Se.Is BeamB.status $ Se.In statusList
    ]
    (Se.Desc BeamB.createdAt)
    Nothing
    Nothing
    <&> listToMaybe

findByTransactionIdAndStatusWithKVAndDB :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Text -> [BookingStatus] -> m (Maybe Booking)
findByTransactionIdAndStatusWithKVAndDB transactionId statusList =
  findAllWithKVAndConditionalDB
    [ Se.Is BeamB.riderTransactionId $ Se.Eq transactionId,
      Se.Is BeamB.status $ Se.In statusList
    ]
    (Just (Se.Desc BeamB.createdAt))
    <&> listToMaybe

updateCommission :: (MonadFlow m, EsqDBFlow m r) => Id Booking -> Maybe HighPrecMoney -> m ()
updateCommission rbId mbCommission = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamB.commission mbCommission,
      Se.Set BeamB.updatedAt now
    ]
    [Se.Is BeamB.id (Se.Eq $ getId rbId)]

updatePaymentCharge :: (MonadFlow m, EsqDBFlow m r) => Id Booking -> Maybe HighPrecMoney -> Maybe Text -> m ()
updatePaymentCharge rbId mbPaymentCharge mbPaymentChargeBearer = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamB.paymentCharge mbPaymentCharge,
      Se.Set BeamB.paymentChargeBearer mbPaymentChargeBearer,
      Se.Set BeamB.updatedAt now
    ]
    [Se.Is BeamB.id (Se.Eq $ getId rbId)]

updatePaymentInfo :: (MonadFlow m, EsqDBFlow m r) => Id Booking -> Price -> Maybe Price -> Price -> Maybe Text -> m ()
updatePaymentInfo rbId estimatedFare discount estimatedTotalFare mbPaymentUrl = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamB.estimatedFare estimatedFare.amount,
      Se.Set BeamB.discount (discount <&> (.amount)),
      Se.Set BeamB.estimatedTotalFare estimatedTotalFare.amount,
      Se.Set BeamB.currency (Just estimatedFare.currency),
      Se.Set BeamB.paymentUrl mbPaymentUrl,
      Se.Set BeamB.updatedAt now
    ]
    [Se.Is BeamB.id (Se.Eq $ getId rbId)]

updatePaymentUrl :: (MonadFlow m, EsqDBFlow m r) => Id Booking -> Text -> m ()
updatePaymentUrl bookingId paymentUrl = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamB.paymentUrl (Just paymentUrl),
      Se.Set BeamB.updatedAt now
    ]
    [Se.Is BeamB.id (Se.Eq $ getId bookingId)]

updatePaymentStatus :: (MonadFlow m, EsqDBFlow m r) => Id Booking -> PaymentStatus -> m ()
updatePaymentStatus rbId paymentStatus = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamB.paymentStatus (Just paymentStatus),
      Se.Set BeamB.updatedAt now
    ]
    [Se.Is BeamB.id (Se.Eq $ getId rbId)]

-- THIS IS TEMPORARY UNTIL WE HAVE PROPER ADD STOP FEATURE
updateStop :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Booking -> Maybe DL.Location -> Maybe Bool -> m ()
updateStop booking mbStopLoc isBookingUpdated = do
  now <- getCurrentTime
  -- whenJust mbStopLoc $ \stopLoc -> do
  --   void $ whenNothingM_ (QL.findById stopLoc.id) $ QL.create stopLoc
  -- locationMapping <- SLM.buildDropLocationMapping stopLoc.id booking.id.getId DLM.BOOKING (Just booking.merchantId) (Just booking.merchantOperatingCityId)
  -- QLM.create locationMapping

  updateOneWithKV
    ( [ Se.Set BeamB.stopLocationId (getId . (.id) <$> mbStopLoc),
        Se.Set BeamB.updatedAt now
      ]
        <> [Se.Set BeamB.isBookingUpdated isBookingUpdated | isJust isBookingUpdated]
    )
    [Se.Is BeamB.id (Se.Eq $ getId booking.id)]

-- | Stops are read only when hasStops is set, so a stop change on a booking made without stops sets it.
updateHasStops :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id Booking -> Maybe Bool -> m ()
updateHasStops bookingId hasStops = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamB.hasStops hasStops,
      Se.Set BeamB.updatedAt now
    ]
    [Se.Is BeamB.id (Se.Eq $ getId bookingId)]

updateRentalStops :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id Booking -> Maybe (Id DL.Location) -> m ()
updateRentalStops bookingId mbNextStopLocationId = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamB.stopLocationId (getId <$> mbNextStopLocationId),
      Se.Set BeamB.hasStops (Just True),
      Se.Set BeamB.updatedAt now
    ]
    [Se.Is BeamB.id (Se.Eq $ getId bookingId)]

findStuckBookings :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Merchant -> DMOC.MerchantOperatingCity -> [Id Booking] -> UTCTime -> m [Booking]
findStuckBookings merchant moCity bookingIds now =
  do
    let updatedTimestamp = addUTCTime (- (6 * 60 * 60) :: NominalDiffTime) now
    findAllWithDb
      [ Se.And
          [ Se.Is BeamB.merchantId $ Se.Eq merchant.id.getId,
            Se.Is BeamB.id (Se.In $ getId <$> bookingIds),
            Se.Is BeamB.status $ Se.In [NEW, CONFIRMED, TRIP_ASSIGNED],
            Se.Is BeamB.fareProductType $ Se.Not $ Se.In [DQuote.RENTAL, DQuote.INTER_CITY],
            Se.Is BeamB.createdAt $ Se.LessThanOrEq updatedTimestamp,
            Se.Or
              ( [Se.Is BeamB.merchantOperatingCityId $ Se.Eq $ Just (getId moCity.id)]
                  <> [Se.Is BeamB.merchantOperatingCityId $ Se.Eq Nothing | moCity.city == merchant.defaultCity]
              )
          ]
      ]

findAllCancelledBookingIdsByRider :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id Person -> m [Id Booking]
findAllCancelledBookingIdsByRider (Id riderId) =
  findAllWithDb
    [ Se.And
        [ Se.Is BeamB.riderId $ Se.Eq riderId,
          Se.Is BeamB.status $ Se.Eq CANCELLED
        ]
    ]
    <&> (Domain.id <$>)

cancelBookings :: (MonadFlow m, EsqDBFlow m r) => [Id Booking] -> UTCTime -> m ()
cancelBookings bookingIds now =
  updateWithKV
    [ Se.Set BeamB.status CANCELLED,
      Se.Set BeamB.updatedAt now
    ]
    [Se.Is BeamB.id (Se.In $ getId <$> bookingIds)]

-- | Rolled once, at ride-assignment time, against
-- RiderConfig.betterDriverSearchEligibilityProbability - never re-rolled since.
updateEligibleForBetterDriverSearch :: (MonadFlow m, EsqDBFlow m r) => Id Booking -> Bool -> UTCTime -> m ()
updateEligibleForBetterDriverSearch bookingId eligible now =
  updateWithKV
    [ Se.Set BeamB.eligibleForBetterDriverSearch (Just eligible),
      Se.Set BeamB.updatedAt now
    ]
    [Se.Is BeamB.id (Se.Eq (getId bookingId))]

updateBetterDriverAbortRadiusMeters :: (MonadFlow m, EsqDBFlow m r) => Id Booking -> Int -> m ()
updateBetterDriverAbortRadiusMeters bookingId radiusMeters =
  updateWithKV
    [Se.Set BeamB.betterDriverAbortRadiusMeters (Just radiusMeters)]
    [Se.Is BeamB.id (Se.Eq (getId bookingId))]

-- | Set on the OLD booking after a swap: the new Booking the rider switches to.
updateSupersededByBookingId :: (MonadFlow m, EsqDBFlow m r) => Id Booking -> Maybe (Id Booking) -> m ()
updateSupersededByBookingId bookingId supersededByBookingId =
  updateWithKV
    [Se.Set BeamB.supersededByBookingId (getId <$> supersededByBookingId)]
    [Se.Is BeamB.id (Se.Eq (getId bookingId))]

buildLocation ::
  (MonadFlow m, EsqDBFlow m r) =>
  Id DM.Merchant ->
  Maybe (Id DMOC.MerchantOperatingCity) ->
  DBBL.BookingLocation ->
  m DL.Location
buildLocation merchantId merchantOperatingCityId DBBL.BookingLocation {..} =
  return $
    DL.Location
      { id = cast id,
        merchantId = Just merchantId,
        ..
      }

upsertFromLocationAndMappingForOldData :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Maybe (Id DBBL.BookingLocation) -> Text -> Text -> Maybe Text -> m DL.Location
upsertFromLocationAndMappingForOldData locationId bookingId merchantId merchantOperatingCityId = do
  loc <- QBBL.findById `mapM` locationId >>= fromMaybeM (InternalError "From Location Id Not Found in Booking Table")
  pickupLoc <- maybe (throwError $ InternalError ("From Location Not Found in Booking Location Table for BookingId : " <> bookingId)) (buildLocation (Id merchantId) (Id <$> merchantOperatingCityId)) loc
  fromLocationMapping <- SLM.buildPickUpLocationMapping pickupLoc.id bookingId DLM.BOOKING (Just $ Id merchantId) (Id <$> merchantOperatingCityId)
  void $ QL.create pickupLoc >> QLM.create fromLocationMapping
  return pickupLoc

upsertToLocationAndMappingForOldData :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Maybe Text -> Text -> Text -> Maybe Text -> m ()
upsertToLocationAndMappingForOldData toLocationId bookingId merchantId merchantOperatingCityId = do
  toLocation <- maybe (pure Nothing) (QBBL.findById . Id) toLocationId >>= fromMaybeM (InternalError "toLocation is null for one way booking")
  dropLoc <- buildLocation (Id merchantId) (Id <$> merchantOperatingCityId) toLocation
  toLocationMapping <- SLM.buildDropLocationMapping dropLoc.id bookingId DLM.BOOKING (Just $ Id merchantId) (Id <$> merchantOperatingCityId)
  void $ QL.create dropLoc >> QLM.create toLocationMapping

updateMultipleById :: (MonadFlow m, EsqDBFlow m r) => Bool -> HighPrecMoney -> HighPrecMoney -> Maybe Distance -> Id Booking -> m ()
updateMultipleById isBookingUpdated estimatedFare estimatedTotalFare mbEstimatedDistance bookingId = do
  let estimatedDistanceValue = (\estimatedDistance -> distanceToHighPrecDistance estimatedDistance.unit estimatedDistance) <$> mbEstimatedDistance
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamB.estimatedFare estimatedFare,
      Se.Set BeamB.estimatedTotalFare estimatedTotalFare,
      Se.Set BeamB.estimatedDistance $ distanceToHighPrecMeters <$> mbEstimatedDistance,
      Se.Set BeamB.distance $ distanceToHighPrecMeters <$> mbEstimatedDistance,
      Se.Set BeamB.estimatedDistanceValue estimatedDistanceValue,
      Se.Set BeamB.distanceValue estimatedDistanceValue,
      Se.Set BeamB.isBookingUpdated (Just isBookingUpdated),
      Se.Set BeamB.updatedAt now
    ]
    [Se.Is BeamB.id (Se.Eq $ getId bookingId)]

findAllByTransactionId :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Text -> m [Booking]
findAllByTransactionId transactionId = findAllWithKVAndConditionalDB [Se.Is BeamB.riderTransactionId $ Se.Eq transactionId] (Just (Se.Desc BeamB.createdAt))

findAllByRiderIdAndStatusAndMOCId :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id Person -> BookingStatus -> Id DMOC.MerchantOperatingCity -> m [Booking]
findAllByRiderIdAndStatusAndMOCId (Id personId) status (Id mocId) = do
  findAllWithOptionsKV
    [ Se.And
        [ Se.Is BeamB.riderId $ Se.Eq personId,
          Se.Is BeamB.status $ Se.Eq status,
          Se.Is BeamB.merchantOperatingCityId $ Se.Eq (Just mocId)
        ]
    ]
    (Se.Desc BeamB.createdAt)
    (Just 10)
    Nothing

fetchRidesCount :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id Person -> m (Maybe Int)
fetchRidesCount personId = do
  dbConf <- getReplicaBeamConfig
  res <- L.runDB dbConf $
    L.findRows $
      B.select $
        B.aggregate_ (\_ -> B.as_ @Int B.countAll_) $
          B.filter_'
            ( \booking ->
                B.sqlBool_ (booking.status `B.in_` (B.val_ <$> [Domain.COMPLETED, Domain.TRIP_ASSIGNED]))
                  B.&&?. booking.riderId B.==?. B.val_ (getId personId)
            )
            do
              B.all_ (BeamCommon.booking BeamCommon.atlasDB)
  pure $ either (const Nothing) listToMaybe res

-- | Find bookings for invoice generation with optional filters
-- Note: Filtering by ride types and billing categories is done in Haskell after fetching
-- Only completed bookings are included in invoices
findBookingsForInvoice ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r) =>
  Id Person ->
  UTCTime ->
  UTCTime ->
  Maybe Int ->
  Maybe Int ->
  m [Booking]
findBookingsForInvoice personId startDate endDate mlimit moffset = do
  findAllWithOptionsKV
    [ Se.And
        [ Se.Is BeamB.riderId $ Se.Eq (getId personId),
          Se.Is BeamB.status $ Se.Eq COMPLETED,
          Se.Is BeamB.createdAt $ Se.GreaterThanOrEq startDate,
          Se.Is BeamB.createdAt $ Se.LessThanOrEq endDate
        ]
    ]
    (Se.Desc BeamB.createdAt)
    mlimit
    moffset

findCompletedBookingByIdAndRiderId :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Booking -> Id Person -> m (Maybe Booking)
findCompletedBookingByIdAndRiderId (Id bookingId) (Id riderId) = do
  findOneWithKV [Se.And [Se.Is BeamB.id $ Se.Eq bookingId, Se.Is BeamB.riderId $ Se.Eq riderId, Se.Is BeamB.status $ Se.Eq COMPLETED]]

-- | Find completed bookings for partner booking statement with pagination
-- Returns bookings sorted by createdAt descending (most recent first)
findBookingsForPartnerStatement ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r) =>
  Id Person ->
  UTCTime ->
  UTCTime ->
  Int ->
  Int ->
  m [Booking]
findBookingsForPartnerStatement personId startDate endDate pageSize page = do
  let limit' = pageSize
      offset' = (page - 1) * pageSize
  findAllWithOptionsKV
    [ Se.And
        [ Se.Is BeamB.riderId $ Se.Eq (getId personId),
          Se.Is BeamB.status $ Se.Eq COMPLETED,
          Se.Is BeamB.createdAt $ Se.GreaterThanOrEq startDate,
          Se.Is BeamB.createdAt $ Se.LessThanOrEq endDate
        ]
    ]
    (Se.Desc BeamB.createdAt)
    (Just limit')
    (Just offset')

-- | Single consolidated update for service tier change — called from on_update handler.
-- Updates all tier-related fields in one DB write.
updateServiceTierOnChange ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r) =>
  Id DRB.Booking ->
  ServiceTierType ->
  Maybe HighPrecMoney ->
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  Maybe Bool ->
  Maybe Double ->
  Maybe Int ->
  Maybe Int ->
  m ()
updateServiceTierOnChange bookingId newServiceTier mbNewFare mbNewQuoteId mbServiceTierName mbServiceTierShortDesc mbIsAC mbAirConditioned mbSeatingCapacity mbLuggageCapacity = do
  now <- getCurrentTime
  let baseSets =
        [ Se.Set BeamB.vehicleVariant newServiceTier,
          Se.Set BeamB.updatedAt now
        ]
      fareSets = maybe [] (\fare -> [Se.Set BeamB.estimatedFare fare, Se.Set BeamB.estimatedTotalFare fare]) mbNewFare
      quoteSets = maybe [] (\qId -> [Se.Set BeamB.quoteId (Just qId)]) mbNewQuoteId
      nameSets = maybe [] (\n -> [Se.Set BeamB.serviceTierName (Just n)]) mbServiceTierName
      descSets = maybe [] (\d -> [Se.Set BeamB.serviceTierShortDesc (Just d)]) mbServiceTierShortDesc
      acSets = maybe [] (\ac -> [Se.Set BeamB.isAirConditioned (Just ac)]) mbIsAC
      acThresholdSets = maybe [] (\ac -> [Se.Set BeamB.vehicleServiceTierAirConditioned (Just ac)]) mbAirConditioned
      seatSets = maybe [] (\s -> [Se.Set BeamB.vehicleServiceTierSeatingCapacity (Just s)]) mbSeatingCapacity
      luggageSets = maybe [] (\l -> [Se.Set BeamB.vehicleServiceTierLuggageCapacity (Just l)]) mbLuggageCapacity
  updateOneWithKV (baseSets <> fareSets <> quoteSets <> nameSets <> descSets <> acSets <> acThresholdSets <> seatSets <> luggageSets) [Se.Is BeamB.id (Se.Eq $ getId bookingId)]

-- | An AC upgrade the driver accepted: the new fare, and the booking is AC from now on.
updateAcUpgradeFare ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r) =>
  Id DRB.Booking ->
  HighPrecMoney ->
  Bool ->
  m ()
updateAcUpgradeFare bookingId newFare isAc = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamB.estimatedFare newFare,
      Se.Set BeamB.estimatedTotalFare newFare,
      Se.Set BeamB.isAirConditioned (Just isAc),
      Se.Set BeamB.updatedAt now
    ]
    [Se.Is BeamB.id (Se.Eq $ getId bookingId)]

updateSelectedOfferId :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Maybe Text -> Id DRB.Booking -> m ()
updateSelectedOfferId selectedOfferId bookingId = do
  now <- getCurrentTime
  updateOneWithKV [Se.Set BeamB.selectedOfferId selectedOfferId, Se.Set BeamB.updatedAt now] [Se.Is BeamB.id (Se.Eq $ getId bookingId)]

updateEstimatedFare ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r) =>
  Id DRB.Booking ->
  HighPrecMoney ->
  m ()
updateEstimatedFare bookingId newFare = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamB.estimatedFare newFare,
      Se.Set BeamB.estimatedTotalFare newFare,
      Se.Set BeamB.updatedAt now
    ]
    [Se.Is BeamB.id (Se.Eq $ getId bookingId)]
