module Domain.Action.UI.TicketService where

import qualified API.Types.Dashboard.AppManagement.Tickets
import qualified API.Types.Dashboard.AppManagement.Tickets as Tickets
import qualified API.Types.UI.ParkingBooking as PB
import API.Types.UI.TicketService
import qualified Crypto.Hash as Hash
import qualified Dashboard.Common as Common
import Data.Aeson (encode)
import qualified Data.Aeson as A
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.Char
import Data.List (nub, partition)
import qualified Data.Map as Map
import Data.Ord as DO
import qualified Data.Set as Set
import qualified Data.Text as T
import Data.Time hiding (getCurrentTime, secondsToNominalDiffTime)
import qualified Data.Time.Calendar as Data.Time.Calendar
import qualified Domain.Action.UI.Registration as Registration
import qualified Domain.Types.BusinessHour as Domain.Types.BusinessHour
import qualified Domain.Types.Merchant as Domain.Types.Merchant
import qualified Domain.Types.Merchant as Merchant
import qualified Domain.Types.MerchantMessage as DMM
import qualified Domain.Types.MerchantOperatingCity as MerchantOperatingCity
import qualified Domain.Types.Person as DP
import qualified Domain.Types.Person as Domain.Types.Person
import qualified Domain.Types.SeatManagement as Domain.Types.SeatManagement
import qualified Domain.Types.ServiceCategory as Domain.Types.ServiceCategory
import qualified Domain.Types.ServicePeopleCategory as Domain.Types.ServicePeopleCategory
import qualified Domain.Types.SpecialOccasion as Domain.Types.SpecialOccasion
import qualified Domain.Types.TicketBooking as DTTB
import qualified Domain.Types.TicketBooking as Domain.Types.TicketBooking
import qualified Domain.Types.TicketBookingPeopleCategory as DTB
import qualified Domain.Types.TicketBookingService as DTB
import qualified Domain.Types.TicketBookingService as Domain.Types.TicketBookingService
import qualified Domain.Types.TicketBookingServiceCategory as DTB
import qualified Domain.Types.TicketBookingServiceCategory as DTBSC
import qualified Domain.Types.TicketPlace as Domain.Types.TicketPlace
import qualified Domain.Types.TicketService as Domain.Types.TicketService
import qualified Domain.Types.TicketSubPlace as Domain.Types.TicketSubPlace
import Domain.Types.TranslationKeys (RiderPushKey (..))
import qualified Environment as Environment
import EulerHS.Prelude hiding (id)
import Kernel.Beam.Functions as B
import Kernel.External.Encryption (decrypt, getDbHash)
import Kernel.External.Maps.Types (LatLong (..))
import qualified Kernel.External.Payment.Interface.Types as Kernel.External.Payment.Interface.Types
import qualified Kernel.External.Payment.Interface.Types as Payment
import qualified Kernel.Prelude as Kernel.Prelude
import Kernel.Sms.Config
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.APISuccess (APISuccess (..))
import qualified Kernel.Types.Beckn.Context
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Types.Time
import Kernel.Types.Version
import Kernel.Utils.CalculateDistance (distanceBetweenInMeters)
import Kernel.Utils.Common
import Kernel.Utils.SlidingWindowLimiter
import Lib.ConfigPilot.Interface.Types (getConfig)
import qualified Lib.Payment.Domain.Action as DPayment
import qualified Lib.Payment.Domain.Types.Common as DPayment
import qualified Lib.Payment.Domain.Types.PaymentOrder as Fields
import Lib.Payment.Domain.Types.Refunds (Refunds (..))
import qualified Lib.Payment.Storage.HistoryQueries.Refunds as HQRefunds
import qualified Lib.Payment.Storage.Queries.PaymentOrder as QOrder
import Lib.Scheduler.JobStorageType.SchedulerType (createJobIn)
import SMS.OtpCountryRestriction (validateSmsOtpCountryCode)
import qualified SharedLogic.CallBPPInternal as CallBPPInternal
import SharedLogic.JobScheduler (ParkingStayEndReminderJobData (..), RiderJobType (..))
import qualified SharedLogic.MessageBuilder as MessageBuilder
import qualified SharedLogic.ParkingNotification as PN
import qualified SharedLogic.TicketRule.Apply as TicketRule
import qualified SharedLogic.TicketRule.Core
import SharedLogic.TicketUtils
import qualified SharedLogic.TimeWindowBooking as TWB
import qualified SharedLogic.Utils as SLUtils
import Storage.Beam.Payment ()
import qualified Storage.CachedQueries.Merchant as CQM
import qualified Storage.CachedQueries.Merchant.MerchantMessage as QMM
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import Storage.ConfigPilot.Config.RiderConfig (RiderConfigDimensions (..))
import qualified Storage.Queries.BusinessHour as QBH
import qualified Storage.Queries.MerchantOperatingCity as QMO
import qualified Storage.Queries.Person as QP
import qualified Storage.Queries.PersonExtra as PersonExtra
import qualified Storage.Queries.SeatManagement as QTSM
import qualified Storage.Queries.ServiceCategory as QSC
import qualified Storage.Queries.ServicePeopleCategory as QPC
import qualified Storage.Queries.SpecialOccasion as QSO
import qualified Storage.Queries.TicketBooking as QTB
import qualified Storage.Queries.TicketBookingExtra as QTBExtra
import qualified Storage.Queries.TicketBookingPeopleCategory as QTBPC
import qualified Storage.Queries.TicketBookingService as QTicketBookingService
import qualified Storage.Queries.TicketBookingServiceCategory as QTBSC
import qualified Storage.Queries.TicketPlace as QTicketPlace
import qualified Storage.Queries.TicketService as QTicketService
import qualified Storage.Queries.TicketSubPlace as QTicketSubPlace
import Tools.Error
import qualified Tools.Fields as Fields
import qualified Tools.Notifications as Notifications
import qualified Tools.Payment as Payment
import qualified Tools.SMS as Sms

--import Control.Monad.Extra (mapMaybeM)

type TicketBookingServiceMap = Map.Map (Kernel.Types.Id.Id DTB.TicketBookingService) DTB.TicketBookingService

type TicketBookingServiceShortIdMap = Map.Map (Kernel.Types.Id.ShortId DTB.TicketBookingService) DTB.TicketBookingService

type TicketBookingMap = Map.Map (Kernel.Types.Id.Id DTTB.TicketBooking) DTTB.TicketBooking

type TicketBookingPeopleCategoryMap = Map.Map (Kernel.Types.Id.Id DTB.TicketBookingPeopleCategory) DTB.TicketBookingPeopleCategory

type TicketBookingServiceCategoryMap = Map.Map (Kernel.Types.Id.Id DTB.TicketBookingServiceCategory) DTB.TicketBookingServiceCategory

type TicketServiceMap = Map.Map (Kernel.Types.Id.Id Domain.Types.TicketService.TicketService) Domain.Types.TicketService.TicketService

type PersonMap = Map.Map (Kernel.Types.Id.Id DP.Person) DP.Person

data ConvertedTime = ConvertedTime
  { slot :: Maybe Kernel.Prelude.TimeOfDay,
    startTime :: Maybe Kernel.Prelude.TimeOfDay,
    endTime :: Maybe Kernel.Prelude.TimeOfDay
  }

data CancellationInfo = CancellationInfo
  { cancelledServices :: [ServiceCancellationInfo],
    ticketbooking :: DTTB.TicketBooking
  }

data ServiceCancellationInfo = ServiceCancellationInfo
  { cancelledService :: DTB.TicketBookingService,
    cancelledServiceCategories :: [CategoryCancellationInfo]
  }

data CategoryCancellationInfo = CategoryCancellationInfo
  { cancelledCategory :: DTB.TicketBookingServiceCategory,
    cancelledPeopleCategories :: [PeopleCategoryCancellationInfo],
    businessHourId :: Kernel.Types.Id.Id Domain.Types.BusinessHour.BusinessHour,
    serviceCategoryId :: Kernel.Types.Id.Id Domain.Types.ServiceCategory.ServiceCategory
  }

data PeopleCategoryCancellationInfo = PeopleCategoryCancellationInfo
  { cancelledPeopleCategory :: DTB.TicketBookingPeopleCategory,
    cancelledQuantity :: Int
  }

convertBusinessHT :: Domain.Types.BusinessHour.BusinessHourType -> ConvertedTime
convertBusinessHT (Domain.Types.BusinessHour.Slot time) = ConvertedTime {slot = Just time, startTime = Nothing, endTime = Nothing}
convertBusinessHT (Domain.Types.BusinessHour.Duration startTime endTime) = ConvertedTime {slot = Nothing, startTime = Just startTime, endTime = Just endTime}

getTicketPlaces :: (Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person), Kernel.Types.Id.Id Domain.Types.Merchant.Merchant) -> Environment.Flow [Domain.Types.TicketPlace.TicketPlace]
getTicketPlaces (_, merchantId) = do
  merchantOpCity <- CQM.getDefaultMerchantOperatingCity merchantId
  filter (not . isParkingPlace) <$> getTicketPlacesByOpCity merchantOpCity.id

-- Parking zones are listed by parking search, not with attractions.
isParkingPlace :: Domain.Types.TicketPlace.TicketPlace -> Bool
isParkingPlace place = place.placeType == Domain.Types.TicketPlace.Parking

-- | The operating city a booking of this place is made in, and its payment account is looked up in. Only a parking place is booked in
-- another city than today's: its own (the cluster's) city, else the booker's own when that one cannot be loaded. A place that is not
-- parking (or not found, which the booking then reports as it always did), or a parking place with neither city found, books in the
-- merchant's default city, as every booking did before.
bookingCityOfPlace ::
  Kernel.Types.Id.Id Domain.Types.Merchant.Merchant ->
  Kernel.Types.Id.Id Domain.Types.Person.Person ->
  Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace ->
  Environment.Flow MerchantOperatingCity.MerchantOperatingCity
bookingCityOfPlace merchantId personId placeId = do
  mbPlace <- QTicketPlace.findById placeId
  mbParkingCity <- case mbPlace of
    Just place | isParkingPlace place -> do
      mbPlaceCity <- CQMOC.findById place.merchantOperatingCityId
      case mbPlaceCity of
        Just placeCity -> pure (Just placeCity)
        Nothing -> do
          mbPerson <- B.runInReplica $ QP.findById personId
          maybe (pure Nothing) (CQMOC.findById . (.merchantOperatingCityId)) mbPerson
    _ -> pure Nothing
  maybe (CQM.getDefaultMerchantOperatingCity merchantId) pure mbParkingCity

parkingOnlyViaCluster :: GenericError
parkingOnlyViaCluster = InvalidRequest "Parking tickets are booked and checked through the dashboard"

-- | The unscoped ticket routes refuse parking zones, so staff reach them only through their clusters.
rejectParkingPlace :: Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace -> Environment.Flow ()
rejectParkingPlace placeId = do
  place <- QTicketPlace.findById placeId >>= fromMaybeM (TicketPlaceNotFound placeId.getId)
  when (isParkingPlace place) $ throwError parkingOnlyViaCluster

getTicketPlacesByOpCity :: Kernel.Types.Id.Id MerchantOperatingCity.MerchantOperatingCity -> Environment.Flow [Domain.Types.TicketPlace.TicketPlace]
getTicketPlacesByOpCity merchantOpCityId = do
  context <- TicketRule.getCurrentContext 330 Nothing Nothing
  ticketPlaces' <- QTicketPlace.getTicketPlaces merchantOpCityId
  let ticketPlaces = TicketRule.processEntity context <$> ticketPlaces'
  pure $ sortBy (comparing (Down . (.priority))) $ filterEnforcedAsSubPlace $ filterEndedOrUnPublishedPlaces ticketPlaces
  where
    filterEndedOrUnPublishedPlaces = filter (\place -> place.status `notElem` [Domain.Types.TicketPlace.Ended, Domain.Types.TicketPlace.Unpublished])
    filterEnforcedAsSubPlace = filter (\place -> not place.enforcedAsSubPlace)

getTicketPlacesServices :: (Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person), Kernel.Types.Id.Id Domain.Types.Merchant.Merchant) -> Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace -> Kernel.Prelude.Maybe (Data.Time.Calendar.Day) -> Kernel.Prelude.Maybe Int -> Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.TicketSubPlace.TicketSubPlace) -> Environment.Flow [API.Types.UI.TicketService.TicketServiceResp]
getTicketPlacesServices _ placeId mbDate mbDuration mbStart mbSubPlaceId = do
  place <- QTicketPlace.findById placeId >>= fromMaybeM (TicketPlaceNotFound placeId.getId)
  whenJust mbDuration $ \d -> unless (d > 0) $ throwError $ InvalidRequest "durationMinutes must be positive"
  now <- getCurrentTime
  -- parking: spaces are counted for the stay window (start, end), not per day
  mbParking <-
    if isParkingPlace place
      then do
        tz <- cityTimeZone place.merchantOperatingCityId
        let start = TWB.snapBookingStart now mbStart
        pure $ Just (place, tz, start, maybe (addUTCTime 1 start) (\d -> addUTCTime (fromIntegral d * 60) start) mbDuration)
      else pure Nothing
  ticketServices <-
    if isJust mbSubPlaceId
      then QTicketService.getTicketServicesByPlaceIdAndSubPlaceId placeId.getId mbSubPlaceId
      else QTicketService.getTicketServicesByPlaceId placeId.getId

  -- parking rules (closures, tariffs) apply on the stay's local start date, as the capacity window does
  let bookingDate = fromMaybe (maybe (utctDay now) (\(_, tz, start, _) -> TWB.localDay tz start) mbParking) mbDate
  context <- TicketRule.getCurrentContext 330 (bookingDate <$ mbParking <|> mbDate) Nothing
  let ruledTicketServices = filter (\s -> not s.isClosed && (isNothing mbParking || s.bookingMode == Domain.Types.TicketService.TimeWindow)) $ (TicketRule.processEntity context) <$> ticketServices
  mkTicketServiceListRes now mbParking ruledTicketServices bookingDate placeId
  where
    mkTicketServiceListRes now mbParking ticketServices bookingDate_ pId =
      mapM
        ( \service -> do
            specialOccasions <- findSpecialOccasion service
            let getBusinessHourForSpecialLocation sl businessHours = if null businessHours then map (\bh -> (sl, bh)) service.businessHours else map (\bh -> (sl, bh)) businessHours
            let specialOccBHourIds = concat (map (\sl -> getBusinessHourForSpecialLocation sl sl.businessHours) specialOccasions)
            let mkBusinessHoursRes = mkBusinessHoursRes' now mbParking
            specialOccBHoursWithOverrides <- mapM (\(specialOcc, bhId) -> mkBusinessHoursRes service bookingDate_ (Just specialOcc) bhId) specialOccBHourIds
            let specialOccBHours = fst <$> specialOccBHoursWithOverrides
            normalBusinessHoursWithOverrides <- mapM (\bhId -> mkBusinessHoursRes service bookingDate_ Nothing bhId) service.businessHours
            let normalBusinessHours = fst <$> normalBusinessHoursWithOverrides
                overrideBusinessHours = snd <$> normalBusinessHoursWithOverrides
            mbNewServiceBusinessHourIds <- checkForBusinessHourOverrides service overrideBusinessHours
            newServiceBusinessHours <- case mbNewServiceBusinessHourIds of
              Just newServiceBusinessHourIds -> do
                bhs <- mapM (\bhId -> mkBusinessHoursRes service bookingDate_ Nothing bhId) newServiceBusinessHourIds
                return $ if null bhs then normalBusinessHours else fst <$> bhs
              Nothing -> return normalBusinessHours
            let businessHours = filter (\bh -> not $ null bh.categories) $ newServiceBusinessHours ++ specialOccBHours
            pure $
              TicketServiceResp
                { id = service.id,
                  placesId = pId,
                  subPlaceId = service.subPlaceId,
                  name = service.service,
                  maxVerification = service.maxVerification,
                  allowFutureBooking = service.allowFutureBooking,
                  expiry = service.expiry,
                  businessHours,
                  shortDesc = service.shortDesc,
                  allowCancellation = service.allowCancellation,
                  serviceDetails = service.serviceDetails,
                  noteInfo = service.note,
                  priority = service.priority,
                  lat = (\(p, _, _, _) -> service.lat <|> p.lat) =<< mbParking,
                  lon = (\(p, _, _, _) -> service.lon <|> p.lon) =<< mbParking,
                  geomGeoJson = service.geomGeoJson <* mbParking,
                  maxDurationMinutes = service.maxDurationMinutes <* mbParking
                }
        )
        ticketServices

    mkBusinessHoursRes' ::
      Kernel.Prelude.UTCTime ->
      Maybe (Domain.Types.TicketPlace.TicketPlace, Seconds, Kernel.Prelude.UTCTime, Kernel.Prelude.UTCTime) ->
      Domain.Types.TicketService.TicketService ->
      Data.Time.Calendar.Day ->
      Maybe Domain.Types.SpecialOccasion.SpecialOccasion ->
      Kernel.Types.Id.Id Domain.Types.BusinessHour.BusinessHour ->
      Environment.Flow
        ( BusinessHourResp,
          ( [ ( Kernel.Types.Id.Id Domain.Types.ServiceCategory.ServiceCategory,
                Maybe [SharedLogic.TicketRule.Core.ActionType]
              )
            ],
            [ ( Kernel.Types.Id.Id Domain.Types.ServiceCategory.ServiceCategory,
                SharedLogic.TicketRule.Core.BusinessHourDef
              )
            ]
          )
        )
    mkBusinessHoursRes' now mbParking service bDate mbSpecialOcc bhId = do
      businessHour <- QBH.findById bhId >>= fromMaybeM (BusinessHourNotFound bhId.getId)
      let convertedBusinessHT = convertBusinessHT businessHour.btype
          mbOperationalDay = (.dayOfWeek) =<< mbSpecialOcc
      categoriesWithBHOverrides' <- mapM (mkServiceCategories now mbParking service bDate) businessHour.categoryId
      let categoriesWithBHOverrides = filter (\(c, _) -> not c.isClosed) categoriesWithBHOverrides'
      let categories = fst <$> categoriesWithBHOverrides
      let remainingBHOverrides = map (\(c, ov) -> (c.id, ov)) categoriesWithBHOverrides
      let svcWrtBhs =
            map
              ( \c ->
                  let coreBHDef = SharedLogic.TicketRule.Core.BusinessHourDef (convertDomainBHTtoCoreBHT businessHour.btype) businessHour.bookingClosingTime
                   in (c.id, coreBHDef)
              )
              categories
      pure $
        ( BusinessHourResp
            { id = bhId,
              slot = convertedBusinessHT.slot,
              startTime = convertedBusinessHT.startTime,
              endTime = convertedBusinessHT.endTime,
              specialDayDescription = (.description) =<< mbSpecialOcc,
              specialDayType = (.specialDayType) <$> mbSpecialOcc,
              operationalDays = maybe service.operationalDays (: []) mbOperationalDay,
              operationalDate = service.operationalDate,
              categories
            },
          (remainingBHOverrides, svcWrtBhs)
        )

    mkServiceCategories now mbParking service bDate_ serviceCatId = do
      context <- TicketRule.getCurrentContext 330 (Just bDate_) Nothing
      serviceCategory' <- QSC.findById serviceCatId >>= fromMaybeM (ServiceCategoryNotFound serviceCatId.getId)
      let serviceCategory = TicketRule.processEntity context serviceCategory'
      isClosed <-
        QSO.findBySplDayAndEntityIdAndDate Domain.Types.SpecialOccasion.Closed (serviceCatId.getId) (Just bDate_) >>= \case
          Just _ -> pure True
          Nothing -> pure False
      mBeatManagement <- QTSM.findByTicketServiceCategoryIdAndDate serviceCatId bDate_
      peopleCategories <- mapM (mkPeopleCategoriesRes bDate_) serviceCategory.peopleCategory
      held <- forM mbParking $ \(place, _, start, end) -> do
        hold <- cityParkingHold place.merchantOperatingCityId
        TWB.peakOverlap start end <$> heldParkingWindows service serviceCatId hold start end now
      pure $
        ( CategoriesResp
            { name = serviceCategory.name,
              id = serviceCategory.id,
              availableSeats = serviceCategory.availableSeats,
              bookedSeats = fromMaybe (maybe 0 (.booked) mBeatManagement) held,
              allowedSeats = maybe (calcAllowedSeats serviceCategory mBeatManagement) (\h -> max 0 . subtract h <$> serviceCategory.availableSeats) held,
              maxSelection = serviceCategory.maxSelection,
              peopleCategories,
              inclusionPoints = serviceCategory.inclusionPoints,
              isClosed = isClosed || serviceCategory.isClosed || null peopleCategories,
              vehicleType = categoryVehicleType serviceCategory <$ mbParking
            },
          serviceCategory.remainingActions
        )

    mkPeopleCategoriesRes bDate_ pCatId = do
      context <- TicketRule.getCurrentContext 330 (Just bDate_) Nothing
      peopleCategory' <- QPC.findServicePeopleCategoryById pCatId bDate_ >>= fromMaybeM (PeopleCategoryNotFound pCatId.getId)
      let peopleCategory = TicketRule.processEntity context peopleCategory'
      pure $
        PeopleCategoriesResp
          { name = peopleCategory.name,
            id = peopleCategory.id,
            pricePerUnit = peopleCategory.pricePerUnit.amount,
            pricePerUnitWithCurrency = mkPriceAPIEntity peopleCategory.pricePerUnit,
            description = peopleCategory.description,
            cancellationCharges = peopleCategory.cancellationCharges,
            iconUrl = peopleCategory.iconUrl,
            durationTariff = A.toJSON <$> peopleCategory.durationTariff
          }

    findSpecialOccasion service = QSO.findAllSpecialOccasionByEntityId service.id.getId Nothing

    calcAllowedSeats serC mSeatM =
      case serC.availableSeats of
        Nothing -> Nothing
        Just availableSeats -> Just $ availableSeats - (maybe 0 (.booked) mSeatM) - (maybe 0 (.blocked) mSeatM)

postTicketPlacesBook :: (Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person), Kernel.Types.Id.Id Domain.Types.Merchant.Merchant) -> Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace -> API.Types.UI.TicketService.TicketBookingReq -> Environment.Flow Kernel.External.Payment.Interface.Types.CreateOrderResp
postTicketPlacesBook auth placeId req = do
  place <- QTicketPlace.findById placeId >>= fromMaybeM (TicketPlaceNotFound placeId.getId)
  zones <- mapM (\s -> QTicketService.findById s.serviceId >>= fromMaybeM (TicketServiceNotFound s.serviceId.getId)) req.services
  when (isParkingPlace place && any ((/= placeId.getId) . (.placesId)) zones) $ throwError $ InvalidRequest "This parking zone is not in the selected cluster"
  unless (all (parkingZoneOpen place) zones) $ throwError $ InvalidRequest "This parking zone is not open for booking"
  bookTicketPlace auth placeId req

-- | Riders see and book only open zones of live clusters; staff test draft clusters through cashBook, which skips this.
parkingZoneOpen :: Domain.Types.TicketPlace.TicketPlace -> Domain.Types.TicketService.TicketService -> Bool
parkingZoneOpen place zone = not (isParkingPlace place) || (place.status == Domain.Types.TicketPlace.Active && not zone.isClosed)

bookTicketPlace :: (Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person), Kernel.Types.Id.Id Domain.Types.Merchant.Merchant) -> Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace -> API.Types.UI.TicketService.TicketBookingReq -> Environment.Flow Kernel.External.Payment.Interface.Types.CreateOrderResp
bookTicketPlace auth placeId req = fst <$> bookTicketPlaceWithBooking auth placeId req

-- | Books and creates the payment order; also returns the booking it created.
bookTicketPlaceWithBooking :: (Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person), Kernel.Types.Id.Id Domain.Types.Merchant.Merchant) -> Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace -> API.Types.UI.TicketService.TicketBookingReq -> Environment.Flow (Kernel.External.Payment.Interface.Types.CreateOrderResp, DTTB.TicketBooking)
bookTicketPlaceWithBooking (mbPersonId, merchantId) placeId req = do
  personId_ <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  person <- B.runInReplica $ QP.findById personId_ >>= fromMaybeM (PersonNotFound personId_.getId)
  merchantOpCity <- bookingCityOfPlace merchantId personId_ placeId

  checkExtensionsOwnedBy personId_ req
  (timeWindowServiceIds, requestedUnitsCount) <- splitTimeWindowServices req

  -- Redis blocking starts here --
  -- setup if not done
  forM_ (fst <$> requestedUnitsCount) (\svcCategoryId -> setupBlockMechanismNx svcCategoryId req.visitDate)

  -- try blocking seats for all and release if failed
  res <- blockSeats personId_ req.visitDate requestedUnitsCount
  mbBlockExpiryTime <- case res of BlockFailed msg -> throwError (InvalidRequest msg); BlockSuccess expTime -> return expTime

  (ticketBooking, amount, vendorSplits) <- withTimeWindowLocks timeWindowServiceIds $ do
    ticketBookingId <- generateGUID
    ticketBookingServicesWithPeopleTicketQuantity <- mapM (\service -> createTicketBookingService merchantOpCity.id ticketBookingId req.visitDate service merchantId) req.services
    let (ticketBookingServices, peopleTicketQuantityActions) = unzip ticketBookingServicesWithPeopleTicketQuantity
    peopleTicketQuantityLists <- sequence peopleTicketQuantityActions
    let peopleTicketQuantity = concat peopleTicketQuantityLists
    amount <- withCurrencyCheckingList (ticketBookingServices <&> (.amount)) $ \mbCurrency as ->
      mkPrice mbCurrency $ sum as

    let bookedSeats = sum $ ticketBookingServices <&> (.bookedSeats)
        vendorSplits = accumulateVendorSplits (ticketBookingServices <&> (.vendorSplitDetails))

    ticketBooking <- createTicketBooking personId_ merchantOpCity.id ticketBookingId placeId req.ticketSubPlaceId amount bookedSeats vendorSplits mbBlockExpiryTime (Just peopleTicketQuantity) req.visitDate (Just DTTB.ONLINE) merchantId Nothing

    QTicketBookingService.createMany ticketBookingServices
    QTB.create ticketBooking
    pure (ticketBooking, amount, vendorSplits)

  personEmail <- mapM decrypt person.email
  personPhone <- person.mobileNumber & fromMaybeM (PersonFieldNotPresent "mobileNumber") >>= decrypt
  isSplitEnabled <- Payment.getIsSplitEnabled merchantId merchantOpCity.id (Just placeId) Payment.Normal
  splitSettlementDetails <- Payment.mkSplitSettlementDetails isSplitEnabled amount.amount (fromMaybe [] vendorSplits) False False
  staticCustomerId <- SLUtils.getStaticCustomerId person personPhone
  nwAddress <- asks (.nwAddress)
  udf1 <- SLUtils.getPersonUdf1 person
  offerBasket <- Payment.mkOfferBasket merchantId merchantOpCity.id (Just placeId) Payment.Normal amount.amount 1
  let createOrderReq =
        Payment.CreateOrderReq
          { orderId = ticketBooking.id.getId,
            orderShortId = ticketBooking.shortId.getShortId,
            amount = amount.amount,
            customerId = staticCustomerId,
            customerEmail = fromMaybe "growth@nammayatri.in" personEmail,
            customerPhone = personPhone,
            customerFirstName = person.firstName,
            customerLastName = person.lastName,
            createMandate = Nothing,
            mandateMaxAmount = Nothing,
            mandateFrequency = Nothing,
            mandateEndDate = Nothing,
            mandateStartDate = Nothing,
            optionsGetUpiDeepLinks = Nothing,
            metadataExpiryInMins = Nothing,
            metadataGatewayReferenceId = Nothing,
            webhookUrl = Just nwAddress,
            splitSettlementDetails = splitSettlementDetails,
            basket = offerBasket,
            paymentRules = Nothing,
            autoRefundPostSuccess = Nothing,
            paymentFilter = Nothing,
            udf1 = udf1,
            udf2 = Nothing,
            udf3 = Nothing
          }
  let commonMerchantId = Kernel.Types.Id.cast @Merchant.Merchant @DPayment.Merchant merchantId
      commonPersonId = Kernel.Types.Id.cast @DP.Person @DPayment.Person personId_
      createOrderCall = Payment.createOrder merchantId merchantOpCity.id (Just placeId) Payment.Normal (Just person.id.getId) person.clientSdkVersion Nothing
  isMetroTestTransaction <- asks (.isMetroTestTransaction)
  mCreateOrderRes <- DPayment.createOrderService commonMerchantId (Just $ Kernel.Types.Id.cast merchantOpCity.id) commonPersonId Nothing Nothing Payment.Normal isMetroTestTransaction createOrderReq createOrderCall False Nothing False
  case mCreateOrderRes of
    Just createOrderRes -> return (createOrderRes, ticketBooking)
    Nothing -> do
      throwError $ InternalError "Failed to create order"

-- Helper functions for ticket booking operations

-- | A rider can extend only their own parking stays.
checkExtensionsOwnedBy :: Kernel.Types.Id.Id Domain.Types.Person.Person -> API.Types.UI.TicketService.TicketBookingReq -> Environment.Flow ()
checkExtensionsOwnedBy personId req =
  forM_ (mapMaybe (.extendsBookingServiceId) req.services) $ \parentId -> do
    parent <- QTicketBookingService.findById parentId >>= fromMaybeM (InvalidRequest "Booking to extend not found")
    parentBooking <- QTB.findById parent.ticketBookingId >>= fromMaybeM (InvalidRequest "Booking to extend not found")
    unless (parentBooking.personId == personId) $ throwError $ InvalidRequest "Booking to extend not found"

-- TimeWindow services skip the per-day seat pool; their capacity is checked against overlapping bookings in resolveTimeWindow.
-- Returns the TimeWindow service ids (sorted, for lock order) and the day-pool units for the other services.
splitTimeWindowServices :: API.Types.UI.TicketService.TicketBookingReq -> Environment.Flow ([Kernel.Types.Id.Id Domain.Types.TicketService.TicketService], [(Kernel.Types.Id.Id Domain.Types.ServiceCategory.ServiceCategory, Int)])
splitTimeWindowServices req = do
  services <- forM req.services $ \s -> QTicketService.findById s.serviceId >>= fromMaybeM (TicketServiceNotFound s.serviceId.getId)
  let timeWindowServiceIds = sort [s.id | s <- services, s.bookingMode == Domain.Types.TicketService.TimeWindow]
      timeWindowCategoryIds = [c.categoryId | s <- req.services, s.serviceId `elem` timeWindowServiceIds, c <- s.categories]
  pure (timeWindowServiceIds, filter ((`notElem` timeWindowCategoryIds) . fst) (calculateTotalRequestedUnits req))

-- Serialises check-then-insert per TimeWindow service so two payers can't both take the last space.
-- Ids are sorted by the caller so concurrent multi-service requests lock in the same order.
withTimeWindowLocks :: [Kernel.Types.Id.Id Domain.Types.TicketService.TicketService] -> Environment.Flow a -> Environment.Flow a
withTimeWindowLocks serviceIds action = foldr (\serviceId -> Redis.withWaitAndLockRedis ("TimeWindowBooking:Lock:" <> serviceId.getId) 10 50000) action serviceIds

data TimeWindowBooking = TimeWindowBooking
  { windowStart :: Kernel.Prelude.UTCTime,
    windowEnd :: Kernel.Prelude.UTCTime,
    windowPlate :: Text,
    windowFee :: HighPrecMoney,
    windowParent :: Maybe (Kernel.Types.Id.Id DTB.TicketBookingService),
    windowCategory :: Kernel.Types.Id.Id Domain.Types.ServiceCategory.ServiceCategory
  }

-- | A vehicle type's duration tariff lives on its people category, so several categories can share one.
parkingTariff :: Kernel.Types.Id.Id Domain.Types.ServicePeopleCategory.ServicePeopleCategory -> Data.Time.Calendar.Day -> Environment.Flow TWB.DurationTariff
parkingTariff peopleCategoryId visitDate = do
  peopleCategory <- QPC.findServicePeopleCategoryById peopleCategoryId visitDate >>= fromMaybeM (PeopleCategoryNotFound peopleCategoryId.getId)
  peopleCategory.durationTariff & fromMaybeM (InvalidRequest "No tariff set for this vehicle type")

-- | Windows holding a space of one vehicle type in a zone that overlap [start, end), whatever day they began.
-- An unpaid booking holds its space for `hold` seconds; a later payment is re-checked by parkingStillFits.
heldParkingWindows ::
  Domain.Types.TicketService.TicketService ->
  Kernel.Types.Id.Id Domain.Types.ServiceCategory.ServiceCategory ->
  NominalDiffTime ->
  Kernel.Prelude.UTCTime ->
  Kernel.Prelude.UTCTime ->
  Kernel.Prelude.UTCTime ->
  Environment.Flow [(Kernel.Prelude.UTCTime, Kernel.Prelude.UTCTime)]
heldParkingWindows ticketService categoryId hold start end now =
  holdingWindows categoryId hold now <$> QTicketBookingService.findTimeWindowOverlapping ticketService.id start end

-- | Of these booking rows, the windows holding a space of this category.
holdingWindows :: Kernel.Types.Id.Id Domain.Types.ServiceCategory.ServiceCategory -> NominalDiffTime -> Kernel.Prelude.UTCTime -> [DTB.TicketBookingService] -> [(Kernel.Prelude.UTCTime, Kernel.Prelude.UTCTime)]
holdingWindows categoryId hold now rows = mapMaybe rowWindow (holdingRows categoryId hold now rows)

holdingRows :: Kernel.Types.Id.Id Domain.Types.ServiceCategory.ServiceCategory -> NominalDiffTime -> Kernel.Prelude.UTCTime -> [DTB.TicketBookingService] -> [DTB.TicketBookingService]
holdingRows categoryId hold now = filter (\r -> r.serviceCategoryId == Just categoryId && (r.status /= DTB.Pending || r.createdAt > addUTCTime (negate hold) now))

rowWindow :: DTB.TicketBookingService -> Maybe (Kernel.Prelude.UTCTime, Kernel.Prelude.UTCTime)
rowWindow r = (,) <$> r.startTime <*> r.expiryDate

-- | Moves that free `bay` in [start, end) for the stay `ownRoot`: each other stay holding it then goes, with its extensions, to the
-- first of `others` free for its whole stay. Nothing when one has nowhere to go.
-- shortcut: moves every stay in the way, not just enough of them; differs only for a category with several spaces.
bayMoves ::
  Domain.Types.TicketService.TicketService ->
  NominalDiffTime ->
  Kernel.Prelude.UTCTime ->
  Kernel.Types.Id.Id DTB.TicketBookingService ->
  [Domain.Types.ServiceCategory.ServiceCategory] ->
  Domain.Types.ServiceCategory.ServiceCategory ->
  Kernel.Prelude.UTCTime ->
  Kernel.Prelude.UTCTime ->
  [DTB.TicketBookingService] ->
  Environment.Flow (Maybe [([DTB.TicketBookingService], Domain.Types.ServiceCategory.ServiceCategory)])
bayMoves ticketService hold now ownRoot others bay start end rows = do
  let roots = nub [root | r <- holdingRows bay.id hold now rows, maybe False (TWB.overlaps start end) (rowWindow r), let root = fromMaybe r.id r.parentBookingServiceId, root /= ownRoot]
  stays <- fmap catMaybes . forM roots $ \rootId -> do
    root <- QTicketBookingService.findById rootId >>= fromMaybeM (InternalError $ "Parking booking missing: " <> rootId.getId)
    stayRows <- (root :) <$> QTicketBookingService.findAllByParentBookingServiceId (Just rootId)
    let held = holdingWindows bay.id hold now stayRows
    pure $ (\ws -> (stayRows, (minimum (fst <$> ws), maximum (snd <$> ws)))) <$> nonEmpty held
  let from = minimum (start :| map (fst . snd) stays)
      to = maximum (end :| map (snd . snd) stays)
  targetRows <- QTicketBookingService.findTimeWindowOverlapping ticketService.id from to
  let plan = TWB.relocateStays [(c.id, c.availableSeats, holdingWindows c.id hold now targetRows) | c <- others] (sortOn (fst . snd) stays)
  pure $ fmap (\p -> [(stayRows, c) | (stayRows, cid) <- p, c <- others, c.id == cid]) plan

-- | Puts a parking stay, its booking and extension rows, on another bay of the same tariff, so its price stays the same,
-- and tells its rider once something of it is paid. The push runs in the background, so the extension never waits on it.
moveStay :: [DTB.TicketBookingService] -> Domain.Types.ServiceCategory.ServiceCategory -> Environment.Flow ()
moveStay stayRows bay = do
  forM_ stayRows $ \r -> do
    logInfo $ "Parking booking " <> r.id.getId <> " moved to bay " <> bay.name <> " for an extension on its bay"
    QTicketBookingService.updateByPrimaryKey r {Domain.Types.TicketBookingService.serviceCategoryId = Just bay.id}
    QTBSC.findAllByTicketBookingServiceId r.id >>= mapM_ (\c -> QTBSC.updateByPrimaryKey c {DTBSC.serviceCategoryId = Just bay.id.getId, DTBSC.name = bay.name})
  case stayRows of
    root : _ | not (null (paidRows stayRows)) -> fork "parking bay changed push" $ do
      booking <- QTB.findById root.ticketBookingId >>= fromMaybeM (InvalidRequest "Parking booking not found")
      person <- QP.findById booking.personId >>= fromMaybeM (PersonNotFound booking.personId.getId)
      place <- QTicketPlace.findById booking.ticketPlaceId
      tz <- cityTimeZone booking.merchantOperatingCityId
      PN.notifyRider
        person
        RiderPush_Parking_BayChanged
        PN.ParkingPushEntity {notificationKey = "PARKING", violationId = Nothing, bookingServiceId = Just root.id.getId}
        [ ("vehicleNumber", fromMaybe "" root.vehicleNumber),
          ("bayName", bay.name),
          ("startTime", maybe "" (Notifications.showLocalTime tz) root.startTime),
          ("placeName", maybe "" (.name) place)
        ]
    _ -> pure ()

-- | A parking category's vehicle type: a bay of a slot-level zone carries it, otherwise the category's name is the vehicle type.
categoryVehicleType :: Domain.Types.ServiceCategory.ServiceCategory -> Text
categoryVehicleType category = fromMaybe category.name category.vehicleType

-- | The bay's name, when the category is a bay of a slot-level zone.
categorySlotName :: Domain.Types.ServiceCategory.ServiceCategory -> Maybe Text
categorySlotName category = category.name <$ category.vehicleType

-- | A zone's vehicle types: each category under its business hour, with the people category that carries its tariff.
parkingVehicleTypes ::
  Domain.Types.TicketService.TicketService ->
  Environment.Flow [(Kernel.Types.Id.Id Domain.Types.BusinessHour.BusinessHour, Domain.Types.ServiceCategory.ServiceCategory, Kernel.Types.Id.Id Domain.Types.ServicePeopleCategory.ServicePeopleCategory)]
parkingVehicleTypes ticketService = fmap concat . forM ticketService.businessHours $ \bhId -> do
  categoryIds <- maybe [] (.categoryId) <$> QBH.findById bhId
  categories <- catMaybes <$> mapM QSC.findById categoryIds
  pure [(bhId, category, pcat) | category <- categories, Just pcat <- [Kernel.Prelude.listToMaybe category.peopleCategory]]

cityParkingHold :: Kernel.Types.Id.Id MerchantOperatingCity.MerchantOperatingCity -> Environment.Flow NominalDiffTime
cityParkingHold cityId =
  TWB.parkingHoldSeconds . (>>= (.holdSeconds)) . (.parkingConfig)
    <$> (getConfig (RiderConfigDimensions {merchantOperatingCityId = cityId.getId}) Nothing >>= fromMaybeM (RiderConfigDoesNotExist cityId.getId))

-- | A parking booking's original row and its paid rows (the original plus paid extensions).
parkingChain :: DTB.TicketBookingService -> Environment.Flow (DTB.TicketBookingService, [DTB.TicketBookingService])
parkingChain row = do
  root <- maybe (pure row) (\pid -> QTicketBookingService.findById pid >>= fromMaybeM (InternalError $ "Parent of parking booking missing: " <> pid.getId)) row.parentBookingServiceId
  extensions <- QTicketBookingService.findAllByParentBookingServiceId (Just root.id)
  pure (root, paidRows (root : extensions))

paidRows :: [DTB.TicketBookingService] -> [DTB.TicketBookingService]
paidRows = filter ((`elem` [DTB.Confirmed, DTB.Verified]) . (.status))

-- | Start and current end of a parking booking, extensions included; Nothing if nothing is paid.
-- Empty windows (an extension cut off by stop before it began) do not extend the stay.
parkingChainWindow :: (DTB.TicketBookingService, [DTB.TicketBookingService]) -> Maybe (Kernel.Prelude.UTCTime, Kernel.Prelude.UTCTime)
parkingChainWindow (root, paid) = (,) <$> root.startTime <*> (maximum <$> nonEmpty [e | r <- paid, Just s <- [r.startTime], Just e <- [r.expiryDate], e > s])

-- | Queues the push that reminds the rider to extend each paid parking stay of a booking, rider_config.parkingConfig.stayEndReminderMinutes
-- (5 when unset, 0 for none) before the stay, with its extensions, ends. In the background, so a booking never fails on it.
scheduleStayEndReminders :: DTTB.TicketBooking -> Environment.Flow ()
scheduleStayEndReminders booking = fork "parking stay end reminder" $ do
  rows <- QTicketBookingService.findAllByBookingId booking.id
  config <- getConfig (RiderConfigDimensions {merchantOperatingCityId = booking.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (RiderConfigDoesNotExist booking.merchantOperatingCityId.getId)
  let minutes = fromMaybe 5 (config.parkingConfig >>= (.stayEndReminderMinutes))
  city <- CQMOC.findById booking.merchantOperatingCityId >>= fromMaybeM (MerchantOperatingCityNotFound booking.merchantOperatingCityId.getId)
  now <- getCurrentTime
  when (minutes > 0) $
    forM_ (filter (\r -> isJust r.startTime && isJust r.expiryDate) rows) $ \row -> do
      chain@(root, _) <- parkingChain row
      whenJust (parkingChainWindow chain) $ \(_, stayEnd) -> do
        let remindAt = addUTCTime (negate . fromIntegral $ minutes * 60) stayEnd
        when (remindAt > now) $
          createJobIn @_ @'ParkingStayEndReminder (Just city.merchantId) (Just city.id) (diffUTCTime remindAt now) $
            ParkingStayEndReminderJobData {bookingServiceId = root.id, stayEnd}

-- | Rows that keep seat counts; parking rows (with a time window) do not.
seatRows :: [DTB.TicketBookingService] -> [DTB.TicketBookingService]
seatRows = filter (isNothing . (.startTime))

-- | Whether a Pending parking row can still be confirmed: its vehicle has no other paid stay then (another zone's
-- order for the plate may have been paid meanwhile), an extension still continues its stay (a stop leaves a gap),
-- and a row paid after its hold lapsed still has a space.
parkingStillFits :: DTB.TicketBookingService -> Environment.Flow Bool
parkingStillFits row = do
  now <- getCurrentTime
  case (row.startTime, row.expiryDate, row.vehicleNumber) of
    (Just start, Just end, Just plate) | row.status == DTB.Pending -> do
      plateBookings <- QTicketBookingService.findPaidTimeWindowByVehicleNumber plate
      let plateFree = not $ any (TWB.overlaps start end) [w | r <- plateBookings, r.id /= row.id, Just w <- [(,) <$> r.startTime <*> r.expiryDate]]
      continuesStay <- case row.parentBookingServiceId of
        Nothing -> pure True
        Just _ -> (== Just start) . fmap snd . parkingChainWindow <$> parkingChain row
      hold <- cityParkingHold row.merchantOperatingCityId
      spaceFree <-
        if row.createdAt > addUTCTime (negate hold) now
          then pure True
          else do
            ticketService <- QTicketService.findById row.ticketServiceId >>= fromMaybeM (TicketServiceNotFound row.ticketServiceId.getId)
            mbCategory <- maybe (pure Nothing) QSC.findById row.serviceCategoryId
            case (mbCategory, mbCategory >>= (.availableSeats)) of
              -- this row is Pending and past its hold, so heldParkingWindows leaves it out
              (Just category, Just capacity) -> (< capacity) . TWB.peakOverlap start end <$> heldParkingWindows ticketService category.id hold start end now
              _ -> pure True
      pure (plateFree && continuesStay && spaceFree)
    _ -> pure True

-- | A paid parking stay: the original booking, its current window (paid extensions included) and the total paid.
data ParkingStay = ParkingStay
  { stayRoot :: DTB.TicketBookingService,
    stayStart :: Kernel.Prelude.UTCTime,
    stayEnd :: Kernel.Prelude.UTCTime,
    stayPaid :: HighPrecMoney
  }

-- | The stay a parking row (original or extension) belongs to; Nothing if nothing is paid yet.
parkingStay :: DTB.TicketBookingService -> Environment.Flow (Maybe ParkingStay)
parkingStay row = uncurry stayOfChain <$> parkingChain row

-- | parkingStay of many roots with one query for all their extensions.
parkingStaysOfRoots :: [DTB.TicketBookingService] -> Environment.Flow [(DTB.TicketBookingService, Maybe ParkingStay)]
parkingStaysOfRoots [] = pure []
parkingStaysOfRoots roots = do
  extensions <- QTicketBookingService.findAllByParentBookingServiceIds ((.id) <$> roots)
  pure [(root, stayOfChain root (paidRows (root : [e | e <- extensions, e.parentBookingServiceId == Just root.id]))) | root <- roots]

stayOfChain :: DTB.TicketBookingService -> [DTB.TicketBookingService] -> Maybe ParkingStay
stayOfChain root paid = (\(start, end) -> ParkingStay root start end (sum ((.amount.amount) <$> paid))) <$> parkingChainWindow (root, paid)

-- A plate as it is compared: capitals, letters and digits only, so spaces, dashes and case do not count ("od 02-ab 1234" = "OD02AB1234").
-- A plate of only punctuation ("-") is therefore empty: it is neither a plate nor a match.
normalizePlate :: Text -> Text
normalizePlate = T.filter Data.Char.isAlphaNum . T.toUpper

-- True when the plate typed in is not the booked one. The parking check passes Nothing when no usable plate was typed (none sent, or empty
-- once normalized), which skips the comparison. A booking with no plate stored has nothing to compare.
plateTypedDiffers :: Maybe Text -> Maybe Text -> Bool
plateTypedDiffers (Just typed) (Just booked) = normalizePlate typed /= normalizePlate booked
plateTypedDiffers _ _ = False

-- | Marshal check of a parking QR (original or extension): valid for the whole paid stay, and can be checked any number of times.
-- Returns the original booking with expiryDate set to the stay's end, so validTill shows the real end.
verifyParkingBooking :: DTB.TicketBookingService -> Environment.Flow (TicketVerificationStatus, DTB.TicketBookingService)
verifyParkingBooking row = case row.status of
  DTB.Pending -> pure (PaymentPending, row)
  DTB.Failed -> pure (InvalidBooking, row)
  DTB.Cancelled -> pure (CancelledBooking, row)
  _ -> do
    chain@(root, _) <- parkingChain row
    now <- getCurrentTime
    case parkingChainWindow chain of
      Nothing -> pure (PaymentPending, row)
      Just (start, end) -> do
        let shown = root {DTB.expiryDate = Just end}
        if
            | now < start -> pure (BookingFuture, shown)
            | end <= now -> pure (BookingExpired, shown)
            | otherwise -> do
              QTicketBookingService.updateVerificationById DTB.Verified (root.verificationCount + 1) root.id
              pure (BookingSuccess, shown {DTB.verificationCount = root.verificationCount + 1, DTB.status = DTB.Verified})

-- Booking rules for a TimeWindow (parking) service: start and duration, plate overlap, capacity, price.
-- An extension starts at the booking's current end; duration limit and tariff apply to the whole stay.
resolveTimeWindow ::
  Kernel.Types.Id.Id MerchantOperatingCity.MerchantOperatingCity ->
  Data.Time.Calendar.Day ->
  Domain.Types.TicketService.TicketService ->
  API.Types.UI.TicketService.TicketBookingServicesReq ->
  Kernel.Prelude.UTCTime ->
  Environment.Flow TimeWindowBooking
resolveTimeWindow merchantOperatingCityId visitDate ticketService req now = do
  riderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (RiderConfigDoesNotExist merchantOperatingCityId.getId)
  durationMinutes <- fromMaybeM (InvalidRequest "durationMinutes is required") req.durationMinutes
  (categoryId, peopleCategoryId) <- case req.categories of
    [category] | [peopleCategory] <- category.peopleCategories, peopleCategory.numberOfUnits == 1 -> pure (category.categoryId, peopleCategory.peopleCategoryId)
    _ -> throwError $ InvalidRequest "A time-window booking is for one vehicle: one category with one unit"
  vehicleTypes <- parkingVehicleTypes ticketService
  -- only the people category parkingVehicleTypes picks, so extend and stop later price with the same tariff
  (_, requestedCategory, _) <-
    find (\(_, c, p) -> c.id == categoryId && p == peopleCategoryId) vehicleTypes
      & fromMaybeM (InvalidRequest "This vehicle type is not offered in this zone")
  tariff <- parkingTariff peopleCategoryId visitDate
  let tz = riderConfig.timeDiffFromUtc
      maxMinutes = TWB.effectiveMaxMinutes ticketService.maxDurationMinutes

  extension <- forM req.extendsBookingServiceId $ \parentId -> do
    parent <- QTicketBookingService.findById parentId >>= fromMaybeM (InvalidRequest "Booking to extend not found")
    chain@(root, _) <- parkingChain parent
    unless (root.ticketServiceId == ticketService.id && root.serviceCategoryId == Just categoryId) $ throwError $ InvalidRequest "An extension must be for the same zone and vehicle type"
    (stayStart, stayEnd) <- fromMaybeM (InvalidRequest "Only a paid parking booking can be extended") (parkingChainWindow chain)
    unless (stayEnd > now) $ throwError $ InvalidRequest "This booking has already ended"
    rootPlate <- fromMaybeM (InternalError "Parking booking has no vehicle number") root.vehicleNumber
    pure (root.id, rootPlate, stayStart, stayEnd)

  plate <- case extension of
    Just (_, rootPlate, _, _) -> pure rootPlate
    Nothing -> do
      p <- normalizePlate <$> fromMaybeM (InvalidRequest "vehicleNumber is required") req.vehicleNumber
      when (T.null p) $ throwError $ InvalidRequest "vehicleNumber is required"
      pure p
  start <- case extension of
    Just (_, _, _, stayEnd) -> pure stayEnd
    Nothing -> either (throwError . InvalidRequest) pure $ TWB.resolveBookingStart tz (TWB.advanceBookingMaxDays (riderConfig.parkingConfig >>= (.advanceBookingMaxDays))) now req.startTime
  let end = addUTCTime (fromIntegral durationMinutes * 60) start
      stayStart = maybe start (\(_, _, s, _) -> s) extension
  either (throwError . InvalidRequest) pure $ TWB.checkBookingWindow maxMinutes stayStart end
  when (end <= start) $ throwError $ InvalidRequest "durationMinutes must be positive"
  unless (TWB.localDay tz start == visitDate) $ throwError $ InvalidRequest "visitDate must be the booking's start date"

  let window r = (,) <$> r.startTime <*> r.expiryDate
  plateBookings <- QTicketBookingService.findPaidTimeWindowByVehicleNumber plate
  when (any (TWB.overlaps start end) (mapMaybe window plateBookings)) $
    throwError $ InvalidRequest "This vehicle already has a booking for the selected time"

  -- anySlot: the first free bay by name with the same vehicle type and tariff under the same business hour; an extension keeps its bay
  let sameKind = sortOn (.name) [c | (h, c, p) <- vehicleTypes, h == req.businessHourId, p == peopleCategoryId, categoryVehicleType c == categoryVehicleType requestedCategory]
      candidates
        | req.anySlot == Just True && isNothing extension = sameKind
        | otherwise = [requestedCategory]
      hold = TWB.parkingHoldSeconds (riderConfig.parkingConfig >>= (.holdSeconds))
  rows <- QTicketBookingService.findTimeWindowOverlapping ticketService.id start end
  (bookedCategory, moves) <- case TWB.firstWithRoom start end [(c, c.availableSeats, holdingWindows c.id hold now rows) | c <- candidates] of
    Just c -> pure (c, [])
    Nothing -> do
      -- the parked vehicle keeps its bay, so the stays booked on it later move to another free bay of the same type and tariff
      mbMoves <- case extension of
        Just (rootId, _, _, _) -> bayMoves ticketService hold now rootId (filter ((/= requestedCategory.id) . (.id)) sameKind) requestedCategory start end rows
        Nothing -> pure Nothing
      (requestedCategory,) <$> fromMaybeM (InvalidRequest "Zone is full for the selected time") mbMoves

  -- An extension pays the whole-stay fee minus the fee for the stay so far, as in ParkWise.
  let fee = TWB.calculateFee tz tariff stayStart end - TWB.calculateFee tz tariff stayStart start
  -- a ₹0 payment order is refused by Juspay, so refuse here before any row is written
  when (fee <= 0) $
    throwError . InvalidRequest $
      if isJust extension
        then "This stay's tariff charges nothing for extra time, so it can't be extended; book the full duration instead"
        else "This booking has nothing to pay for the selected time"
  mapM_ (uncurry moveStay) moves
  pure TimeWindowBooking {windowStart = start, windowEnd = end, windowPlate = plate, windowFee = fee, windowParent = (\(rid, _, _, _) -> rid) <$> extension, windowCategory = bookedCategory.id}

-- Accumulate vendor splits from multiple sources
accumulateVendorSplits :: [Maybe [Payment.VendorSplitDetails]] -> Maybe [Payment.VendorSplitDetails]
accumulateVendorSplits mbSplits = mbSplits & catMaybes & concat & Payment.groupSumVendorSplits & \l -> bool (pure l) (Nothing) (null l)

-- Multiply vendor split amounts by a count factor
multiplyVendorSplits :: Int -> Payment.VendorSplitDetails -> Payment.VendorSplitDetails
multiplyVendorSplits count vendorSplitDetail = vendorSplitDetail {Payment.splitAmount = Payment.roundToTwoDecimalPlaces (vendorSplitDetail.splitAmount * (Payment.roundToTwoDecimalPlaces $ fromIntegral count))}

-- Calculate total amount and seats from people categories
calculateAmountAndSeats :: (MonadThrow m, Log m) => [DTB.TicketBookingPeopleCategory] -> m (Price, Int)
calculateAmountAndSeats categories = do
  let categoriesNumberOfUnits = categories <&> (.numberOfUnits)
  withCurrencyCheckingList (categories <&> (.pricePerUnit)) $ \mbCurrency categoriesPricePerUnit -> do
    first (mkPrice mbCurrency) $
      foldl'
        ( \(totalAmount, totalSeats) (pricePerUnit, numberOfUnits) -> do
            let categoryAmount = pricePerUnit * fromIntegral numberOfUnits
            (totalAmount + categoryAmount, totalSeats + numberOfUnits)
        )
        (HighPrecMoney 0, 0)
        (zip categoriesPricePerUnit categoriesNumberOfUnits)

-- Calculate expiry time based on expiry type
calcExpiry :: Domain.Types.TicketService.ExpiryType -> Data.Time.Calendar.Day -> Kernel.Prelude.UTCTime -> Kernel.Prelude.UTCTime
calcExpiry expiry visitDate currentTime = case expiry of
  Domain.Types.TicketService.InstantExpiry minutes -> addUTCTime (fromIntegral (minutes * 60)) currentTime
  Domain.Types.TicketService.VisitDate timeOfDay -> UTCTime visitDate (timeOfDayToTime timeOfDay)
  Domain.Types.TicketService.ValidityDays days -> addUTCTime (fromIntegral (days * 24 * 60 * 60)) (UTCTime visitDate (timeOfDayToTime (TimeOfDay 0 0 0)))

-- Create a ticket booking people category with calculated amounts
createTicketBookingPeopleCategory ::
  Kernel.Prelude.UTCTime ->
  Kernel.Types.Id.Id MerchantOperatingCity.MerchantOperatingCity ->
  Kernel.Types.Id.Id DTB.TicketBookingServiceCategory ->
  Data.Time.Calendar.Day ->
  API.Types.UI.TicketService.TicketBookingPeopleCategoryReq ->
  Kernel.Types.Id.Id Domain.Types.Merchant.Merchant ->
  Maybe HighPrecMoney -> -- TimeWindow services: per-booking price from the duration tariff
  Environment.Flow (DTB.TicketBookingPeopleCategory, DTTB.PeopleTicketQuantity)
createTicketBookingPeopleCategory now merchantOperatingCityId ticketBookingServiceCategoryId visitDate ticketServicePCReq merchantId mbUnitPrice = do
  id <- generateGUID
  let tPCatId = ticketServicePCReq.peopleCategoryId
  context <- TicketRule.getCurrentContext 330 (Just visitDate) Nothing
  tServicePCat' <- QPC.findServicePeopleCategoryById tPCatId visitDate >>= fromMaybeM (PeopleCategoryNotFound tPCatId.getId)
  let tServicePCat = TicketRule.processEntity context tServicePCat'
  let numberOfUnits = ticketServicePCReq.numberOfUnits
      pricePerUnit = maybe tServicePCat.pricePerUnit (mkPrice (Just tServicePCat.pricePerUnit.currency)) mbUnitPrice
  return $
    ( DTB.TicketBookingPeopleCategory
        { id,
          name = tServicePCat.name,
          ticketBookingServiceCategoryId,
          numberOfUnits,
          pricePerUnit,
          merchantId = Just merchantId,
          merchantOperatingCityId = Just merchantOperatingCityId,
          numberOfUnitsCancelled = Nothing,
          amountToRefund = Nothing,
          createdAt = now,
          updatedAt = now,
          peopleCategoryId = Just tPCatId,
          vendorSplitDetails = (map (multiplyVendorSplits numberOfUnits)) <$> tServicePCat.vendorSplitDetails
        },
      DTTB.PeopleTicketQuantity {name = tServicePCat.name, bookedSeats = numberOfUnits}
    )

-- Create a ticket booking with all required fields
createTicketBooking ::
  Kernel.Types.Id.Id Domain.Types.Person.Person ->
  Kernel.Types.Id.Id MerchantOperatingCity.MerchantOperatingCity ->
  Kernel.Types.Id.Id Domain.Types.TicketBooking.TicketBooking ->
  Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace ->
  Maybe (Kernel.Types.Id.Id Domain.Types.TicketSubPlace.TicketSubPlace) ->
  Price ->
  Int ->
  Maybe [Payment.VendorSplitDetails] ->
  Maybe Double ->
  Maybe [DTTB.PeopleTicketQuantity] ->
  Data.Time.Calendar.Day ->
  Maybe DTTB.PaymentMethod ->
  Kernel.Types.Id.Id Domain.Types.Merchant.Merchant ->
  Maybe Text ->
  Environment.Flow Domain.Types.TicketBooking.TicketBooking
createTicketBooking personId merchantOperatingCityId ticketBookingId placeId subPlaceId amount bookedSeats vendorSplits mbBlockExpiryTime peopleTicketQuantity visitDate paymentMethod merchantId mbTicketBookedBy = do
  shortId <- generateShortId
  now <- getCurrentTime
  isMetroTestTransaction <- asks (.isMetroTestTransaction)
  return $
    Domain.Types.TicketBooking.TicketBooking
      { id = ticketBookingId,
        shortId = ShortId $ DPayment.updateShortId Nothing isMetroTestTransaction shortId.getShortId,
        ticketPlaceId = placeId,
        ticketSubPlaceId = subPlaceId,
        personId = Kernel.Types.Id.cast personId,
        amount,
        visitDate = visitDate,
        status = DTTB.Pending,
        merchantId = Just merchantId,
        merchantOperatingCityId = merchantOperatingCityId,
        createdAt = now,
        updatedAt = now,
        bookedSeats,
        cancelledSeats = Nothing,
        vendorSplitDetails = vendorSplits,
        blockExpirationTime = mbBlockExpiryTime,
        peopleTicketQuantity = peopleTicketQuantity,
        paymentMethod = paymentMethod,
        ticketBookedBy = mbTicketBookedBy,
        vendorBookingId = Nothing
      }

-- Create a ticket booking service with categories
createTicketBookingService ::
  Kernel.Types.Id.Id MerchantOperatingCity.MerchantOperatingCity ->
  Kernel.Types.Id.Id Domain.Types.TicketBooking.TicketBooking ->
  Data.Time.Calendar.Day ->
  API.Types.UI.TicketService.TicketBookingServicesReq ->
  Kernel.Types.Id.Id Domain.Types.Merchant.Merchant ->
  Environment.Flow (DTB.TicketBookingService, Environment.Flow [DTTB.PeopleTicketQuantity])
createTicketBookingService merchantOperatingCityId ticketBookingId visitDate ticketServicesReq merchantId = do
  let ticketServiceId = ticketServicesReq.serviceId
  let bHourId = ticketServicesReq.businessHourId
  let categories = ticketServicesReq.categories
  context <- TicketRule.getCurrentContext 330 (Just visitDate) Nothing
  id <- generateGUID
  shortId <- generateShortId
  now <- getCurrentTime
  ticketService' <- QTicketService.findById ticketServicesReq.serviceId >>= fromMaybeM (TicketServiceNotFound ticketServicesReq.serviceId.getId)
  let ticketService = TicketRule.processEntity context ticketService'
  businessHour <- QBH.findById bHourId >>= fromMaybeM (BusinessHourNotFound bHourId.getId)

  let businessHourTime = case businessHour.btype of
        Domain.Types.BusinessHour.Slot time -> time
        Domain.Types.BusinessHour.Duration _ endTime' -> endTime'
  let visitDateTime = UTCTime visitDate (timeOfDayToTime businessHourTime)
  case businessHour.bookingClosingTime of
    Just closingTime ->
      when (UTCTime visitDate (timeOfDayToTime closingTime) < now) $ throwError $ InvalidRequest "Booking is Closed Now"
    Nothing -> return ()
  when (visitDateTime < now) $ throwError $ InvalidRequest "Cannot book for past date"
  timeWindow <- case ticketService.bookingMode of
    Domain.Types.TicketService.DayVisit -> pure Nothing
    Domain.Types.TicketService.TimeWindow -> Just <$> resolveTimeWindow merchantOperatingCityId visitDate ticketService ticketServicesReq now

  -- anySlot may have booked another bay than the category asked for
  let bookedCategories = maybe categories (\tw -> [API.Types.UI.TicketService.TicketBookingCategoryReq {categoryId = tw.windowCategory, peopleCategories = c.peopleCategories} | c <- categories]) timeWindow
  tBookingSCatsWithPeopleTicketQuantity <- mapM (createTicketBookingServiceCategory merchantOperatingCityId id visitDate businessHour merchantId ((.windowFee) <$> timeWindow)) bookedCategories
  let (tBookingSCats, peopleTicketQuantityActions) = unzip tBookingSCatsWithPeopleTicketQuantity
  peopleTicketQuantityLists <- sequence peopleTicketQuantityActions
  let peopleTicketQuantity = concat peopleTicketQuantityLists
  QTBSC.createMany tBookingSCats
  amount <- withCurrencyCheckingList (tBookingSCats <&> (.amount)) $ \mbCurrency as ->
    mkPrice mbCurrency $ sum as
  let bookedSeats = sum $ tBookingSCats <&> (.bookedSeats)
  let expiry = calcExpiry ticketService.expiry visitDate now
  return $
    ( DTB.TicketBookingService
        { id,
          shortId,
          ticketBookingId,
          ticketServiceId,
          amount,
          btype = businessHour.btype,
          bHourId = Just businessHour.id,
          status = DTB.Pending,
          verificationCount = 0,
          expiryDate = Just $ maybe expiry (.windowEnd) timeWindow,
          merchantId = Just merchantId,
          merchantOperatingCityId = merchantOperatingCityId,
          createdAt = now,
          updatedAt = now,
          visitDate = Just visitDate,
          bookedSeats,
          cancelledSeats = Nothing,
          vendorSplitDetails = accumulateVendorSplits ((.vendorSplitDetails) <$> tBookingSCats),
          assignmentId = Nothing,
          startTime = (.windowStart) <$> timeWindow,
          vehicleNumber = (.windowPlate) <$> timeWindow,
          parentBookingServiceId = (.windowParent) =<< timeWindow,
          serviceCategoryId = (.windowCategory) <$> timeWindow
        },
      pure peopleTicketQuantity
    )

-- Create a ticket booking service category with seat management
createTicketBookingServiceCategory ::
  Kernel.Types.Id.Id MerchantOperatingCity.MerchantOperatingCity ->
  Kernel.Types.Id.Id DTB.TicketBookingService ->
  Data.Time.Calendar.Day ->
  Domain.Types.BusinessHour.BusinessHour ->
  Kernel.Types.Id.Id Domain.Types.Merchant.Merchant ->
  Maybe HighPrecMoney ->
  API.Types.UI.TicketService.TicketBookingCategoryReq ->
  Environment.Flow (DTB.TicketBookingServiceCategory, Environment.Flow [DTTB.PeopleTicketQuantity])
createTicketBookingServiceCategory merchantOperatingCityId ticketBookingServiceId visitDate businessHour merchantId mbUnitPrice ticketServiceCReq = do
  id <- generateGUID
  now <- getCurrentTime
  context <- TicketRule.getCurrentContext 330 (Just visitDate) Nothing
  mbAnySplOccassion <- QSO.findBySplDayAndEntityIdAndDate Domain.Types.SpecialOccasion.Closed (ticketServiceCReq.categoryId.getId) (Just visitDate)
  when (maybe False (\anySplOccassion -> elem businessHour.id anySplOccassion.businessHours) mbAnySplOccassion) $ throwError $ InvalidRequest "Business hour is closed"
  let serviceCatId = ticketServiceCReq.categoryId
  tBookingSC' <- QSC.findById serviceCatId >>= fromMaybeM (ServiceCategoryNotFound serviceCatId.getId)
  let tBookingSC = TicketRule.processEntity context tBookingSC'
  tBookingPCatsWithPeopleTicketQuantity <- mapM (\pcReq -> createTicketBookingPeopleCategory now merchantOperatingCityId id visitDate pcReq merchantId mbUnitPrice) ticketServiceCReq.peopleCategories
  let (tBookingPCats, peopleTicketQuantityList) = unzip tBookingPCatsWithPeopleTicketQuantity
  (amount, bookedSeats) <- calculateAmountAndSeats tBookingPCats
  let groupedPeopleTicketQuantity = peopleTicketQuantityList
  QTBPC.createMany tBookingPCats

  -- parking (priced per window) keeps no seat counts; its capacity comes from booked windows
  when (isNothing mbUnitPrice) $ do
    mbSeatM <- QTSM.findByTicketServiceCategoryIdAndDate serviceCatId visitDate
    if isJust mbSeatM
      then QTSM.updateBlockedSeats bookedSeats serviceCatId visitDate
      else do
        seatId <- generateGUID
        let seatM =
              Domain.Types.SeatManagement.SeatManagement
                { id = seatId,
                  ticketServiceCategoryId = serviceCatId,
                  date = visitDate,
                  blocked = bookedSeats,
                  booked = 0,
                  maxCapacity = tBookingSC.availableSeats,
                  merchantId = Just merchantId,
                  merchantOperatingCityId = Just merchantOperatingCityId,
                  createdAt = now,
                  updatedAt = now
                }
        QTSM.create seatM

  return $
    ( DTB.TicketBookingServiceCategory
        { id,
          name = tBookingSC.name,
          ticketBookingServiceId,
          bookedSeats,
          amount,
          serviceCategoryId = Just $ Kernel.Types.Id.getId tBookingSC.id,
          merchantId = Just merchantId,
          merchantOperatingCityId = Just merchantOperatingCityId,
          createdAt = now,
          updatedAt = now,
          cancelledSeats = Nothing,
          eventCancelledBy = Nothing,
          amountToRefund = Nothing,
          visitDate = Just visitDate,
          btype = Just businessHour.btype,
          vendorSplitDetails = accumulateVendorSplits ((.vendorSplitDetails) <$> tBookingPCats)
        },
      pure groupedPeopleTicketQuantity
    )

getTicketBookings :: (Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person), Kernel.Types.Id.Id Domain.Types.Merchant.Merchant) -> Kernel.Prelude.Maybe (Kernel.Prelude.Int) -> Kernel.Prelude.Maybe (Kernel.Prelude.Int) -> Domain.Types.TicketBooking.BookingStatus -> Environment.Flow [API.Types.UI.TicketService.TicketBookingAPIEntity]
getTicketBookings (mbPersonId, merchantId_) mbLimit mbOffset status_ = do
  personId_ <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  merchantOpCity <- CQM.getDefaultMerchantOperatingCity merchantId_
  ticketBookings <- QTB.getAllBookingsByPersonIdAndStatus mbLimit mbOffset personId_ merchantOpCity.id status_
  convertToApiEntity `mapM` ticketBookings
  where
    convertToApiEntity :: DTTB.TicketBooking -> Environment.Flow TicketBookingAPIEntity
    convertToApiEntity DTTB.TicketBooking {..} = do
      ticketPlace <- QTicketPlace.findById ticketPlaceId >>= fromMaybeM (TicketPlaceNotFound ticketPlaceId.getId)
      return $
        TicketBookingAPIEntity
          { ticketShortId = Kernel.Types.Id.getShortId shortId,
            ticketPlaceId = Kernel.Types.Id.getId ticketPlaceId,
            ticketSubPlaceId = Kernel.Types.Id.getId <$> ticketSubPlaceId,
            personId = personId.getId,
            ticketPlaceName = ticketPlace.name,
            placeType = ticketPlace.placeType,
            iconUrl = ticketPlace.iconUrl,
            amount = amount.amount,
            amountWithCurrency = mkPriceAPIEntity amount,
            ..
          }

-- | A parking booking's own stays: paid ones with their end and amount including paid extensions, or an unpaid one awaiting payment.
parkingStaysOf :: DTTB.TicketBooking -> Domain.Types.TicketPlace.TicketPlace -> Environment.Flow [PB.ParkingStayResp]
parkingStaysOf booking place = do
  now <- getCurrentTime
  roots <- filter (\r -> isJust r.vehicleNumber && isNothing r.parentBookingServiceId) <$> QTicketBookingService.findAllByBookingId booking.id
  fmap catMaybes . forM roots $ \root -> do
    paidStay <- parkingStay root
    let mbStay = case paidStay of
          Just ParkingStay {stayStart = start, stayEnd = end, stayPaid} -> Just (start, end, if now < start then PB.Reserved else if end > now then PB.Active else PB.Ended, stayPaid)
          Nothing | booking.status == DTTB.Pending -> (\start end -> (start, end, PB.PendingPayment, root.amount.amount)) <$> root.startTime <*> root.expiryDate
          Nothing -> Nothing
    mbZone <- QTicketService.findById root.ticketServiceId
    case (mbStay, root.vehicleNumber, mbZone) of
      (Just (startTime, endTime, stayStatus, paid), Just vehicleNumber, Just zone) -> do
        category <- maybe (pure Nothing) QSC.findById root.serviceCategoryId
        pure $
          Just
            PB.ParkingStayResp
              { bookingServiceId = root.id,
                ticketBookingShortId = booking.shortId,
                placeId = place.id,
                placeName = place.name,
                serviceId = root.ticketServiceId,
                zoneName = zone.service,
                categoryId = root.serviceCategoryId,
                vehicleType = categoryVehicleType <$> category,
                slotName = categorySlotName =<< category,
                vehicleNumber,
                startTime,
                endTime,
                amount = paid,
                status = stayStatus,
                vendorId = booking.ticketBookedBy >>= T.stripPrefix "vendor:",
                vendorBookingId = booking.vendorBookingId
              }
      _ -> pure Nothing

-- | The rider's parking bookings from every city of the merchant: parking bookings are made in the zone's own city, which need not be the
-- rider's or the default one. The parking places are looked up first so the limit and offset count parking bookings only.
parkingBookingsOf ::
  Kernel.Types.Id.Id Domain.Types.Person.Person ->
  Kernel.Prelude.Maybe Kernel.Prelude.Int ->
  Kernel.Prelude.Maybe Kernel.Prelude.Int ->
  Kernel.Prelude.Maybe Domain.Types.TicketBooking.BookingStatus ->
  Environment.Flow [DTTB.TicketBooking]
parkingBookingsOf personId_ mbLimit mbOffset mbStatus = do
  parkingPlaceIds <- map (.id) <$> QTicketPlace.findAllByPlaceType Domain.Types.TicketPlace.Parking
  case mbStatus of
    Just status -> QTB.getParkingBookingsByPersonIdAndStatus mbLimit mbOffset personId_ parkingPlaceIds status
    Nothing -> QTB.getParkingBookingsByPersonId mbLimit mbOffset personId_ parkingPlaceIds

getTicketBookingsV2 :: (Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person), Kernel.Types.Id.Id Domain.Types.Merchant.Merchant) -> Kernel.Prelude.Maybe (Kernel.Prelude.Int) -> Kernel.Prelude.Maybe (Kernel.Prelude.Int) -> Kernel.Prelude.Maybe Domain.Types.TicketPlace.PlaceType -> Kernel.Prelude.Maybe Domain.Types.TicketBooking.BookingStatus -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Environment.Flow [API.Types.UI.TicketService.TicketBookingAPIEntityV2]
getTicketBookingsV2 (mbPersonId, merchantId_) mbLimit mbOffset mbPlaceType mbStatus mbVendorBookingId = do
  personId_ <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  merchantOpCity <- CQM.getDefaultMerchantOperatingCity merchantId_

  -- Use different query based on whether status is provided. Only placeType=Parking takes the parking branch; without it the list is as it always was.
  ticketBookings <- case (mbVendorBookingId, mbPlaceType, mbStatus) of
    (Just _, _, _) -> filter (\b -> b.personId == personId_ && maybe True (== b.status) mbStatus) <$> QTB.findAllByVendorBookingId mbVendorBookingId
    (_, Just Domain.Types.TicketPlace.Parking, _) -> parkingBookingsOf personId_ mbLimit mbOffset mbStatus
    (_, _, Just status) -> QTB.getAllBookingsByPersonIdAndStatus mbLimit mbOffset personId_ merchantOpCity.id status
    (_, _, Nothing) -> QTB.getAllBookingsByPersonId mbLimit mbOffset personId_ merchantOpCity.id

  mapM convertToApiEntityV2 ticketBookings
  where
    convertToApiEntityV2 :: DTTB.TicketBooking -> Environment.Flow TicketBookingAPIEntityV2
    convertToApiEntityV2 booking@DTTB.TicketBooking {..} = do
      ticketPlace <- QTicketPlace.findById ticketPlaceId >>= fromMaybeM (TicketPlaceNotFound ticketPlaceId.getId)
      -- an extension or a failed payment is listed with no stays: an extension's time shows inside the stay it extends
      stays <- if isParkingPlace ticketPlace then Just <$> parkingStaysOf booking ticketPlace else pure Nothing
      return
        TicketBookingAPIEntityV2
          { ticketShortId = Kernel.Types.Id.getShortId shortId,
            parkingStays = stays,
            ticketPlaceId = Kernel.Types.Id.getId ticketPlaceId,
            ticketSubPlaceId = Kernel.Types.Id.getId <$> ticketSubPlaceId,
            personId = personId.getId,
            ticketPlaceName = ticketPlace.name,
            placeType = ticketPlace.placeType,
            iconUrl = ticketPlace.iconUrl,
            amount = amount.amount,
            amountWithCurrency = mkPriceAPIEntity amount,
            peopleTicketQuantity = peopleTicketQuantity,
            status = status,
            visitDate = visitDate
          }

getTicketBookingsDetails :: (Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person), Kernel.Types.Id.Id Domain.Types.Merchant.Merchant) -> Kernel.Types.Id.ShortId Domain.Types.TicketBooking.TicketBooking -> Environment.Flow API.Types.UI.TicketService.TicketBookingDetails
getTicketBookingsDetails (mbPersonId, merchantId') shortId_ = do
  ticketBooking <- QTB.findByShortId shortId_ >>= fromMaybeM (TicketBookingNotFound shortId_.getShortId)
  -- A rider (Just) sees only their own booking; the dashboard passes Nothing.
  whenJust mbPersonId $ \callerId ->
    unless (ticketBooking.personId == callerId) $ throwError (TicketBookingNotFound shortId_.getShortId)
  ticketBookingServices <- QTicketBookingService.findAllByBookingId ticketBooking.id
  services <- mapM mkTicketBookingServiceDetails ticketBookingServices
  mkTicketBookingDetails ticketBooking services
  where
    mkTicketBookingDetails DTTB.TicketBooking {..} services = do
      refunds <- HQRefunds.findAllByOrderId (Kernel.Types.Id.ShortId shortId.getShortId)
      person <- QP.findById personId >>= fromMaybeM (InvalidRequest "Person not found")
      let isAnyRefundPending = any (\refund -> refund.status == Kernel.External.Payment.Interface.Types.REFUND_PENDING) refunds
      refundDetails <-
        if isAnyRefundPending
          then do
            paymentOrder <- QOrder.findById (Kernel.Types.Id.Id id.getId) >>= fromMaybeM (PaymentOrderNotFound id.getId)
            let commonPersonId = Kernel.Types.Id.cast @DP.Person @DPayment.Person personId
                orderStatusCall = Payment.orderStatus merchantId' merchantOperatingCityId (Just ticketPlaceId) Payment.Normal (Just person.id.getId) person.clientSdkVersion paymentOrder.isMockPayment
                commonMerchantOperatingCityId = Kernel.Types.Id.cast @MerchantOperatingCity.MerchantOperatingCity @DPayment.MerchantOperatingCity merchantOperatingCityId
            paymentStatus <- DPayment.orderStatusService commonMerchantOperatingCityId commonPersonId (Kernel.Types.Id.Id id.getId) orderStatusCall
            mapM (mkRefundDetails shortId merchantId') paymentStatus.refunds
          else pure refunds

      ticketPlace <- QTicketPlace.findById ticketPlaceId >>= fromMaybeM (TicketPlaceNotFound ticketPlaceId.getId)

      -- Get customer name and phone number from person
      decryptedMobileNumber <- mapM decrypt person.mobileNumber
      let customerPhoneNumber = decryptedMobileNumber
          customerName = person.firstName

      return $
        TicketBookingDetails
          { ticketShortId = shortId.getShortId,
            ticketPlaceId = ticketPlaceId.getId,
            ticketSubPlaceId = (.getId) <$> ticketSubPlaceId,
            personId = personId.getId,
            customerName,
            customerPhoneNumber,
            ticketPlaceName = ticketPlace.name,
            lat = fromMaybe 0.0 ticketPlace.lat,
            lon = fromMaybe 0.0 ticketPlace.lon,
            amount = amount.amount,
            amountWithCurrency = mkPriceAPIEntity amount,
            refundDetails,
            ..
          }

    mkTicketBookingServiceDetails :: DTB.TicketBookingService -> Environment.Flow API.Types.UI.TicketService.TicketBookingServiceDetails
    mkTicketBookingServiceDetails DTB.TicketBookingService {..} = do
      ticketService <- QTicketService.findById ticketServiceId >>= fromMaybeM (TicketServiceNotFound ticketServiceId.getId)
      serviceCategories <- QTBSC.findAllByTicketBookingServiceId id
      categoryDetails <- mapM mkTicketBookingCategoryDetails serviceCategories
      let convertedBH = convertBusinessHT btype
      return $
        TicketBookingServiceDetails
          { categories = categoryDetails,
            ticketServiceShortId = shortId.getShortId,
            slot = convertedBH.slot,
            ticketServiceName = ticketService.service,
            businessHourId = bHourId,
            amount = amount.amount,
            amountWithCurrency = mkPriceAPIEntity amount,
            allowCancellation = ticketService.allowCancellation,
            noteInfo = ticketService.note,
            vehicleNumber = Nothing,
            vehicleType = Nothing,
            slotName = Nothing,
            startTime = Nothing,
            paymentMethod = Nothing,
            ..
          }
    mkTicketBookingCategoryDetails :: DTB.TicketBookingServiceCategory -> Environment.Flow API.Types.UI.TicketService.TicketBookingCategoryDetails
    mkTicketBookingCategoryDetails DTB.TicketBookingServiceCategory {..} = do
      mbRiderConfig <- maybe (pure Nothing) (\mocId -> getConfig (RiderConfigDimensions {merchantOperatingCityId = mocId.getId}) Nothing) merchantOperatingCityId
      let timeDiffFromUtc = maybe (Seconds 19800) (.timeDiffFromUtc) mbRiderConfig
      localTime <- getLocalCurrentTime timeDiffFromUtc
      let visitDate_ = fromMaybe (utctDay localTime) visitDate
      peopleCategories <- QTBPC.findAllByServiceCategoryId id
      peopleCategoryDetails <- mapM (mkTicketBookingPeopleCategoryDetails visitDate_) peopleCategories
      return $
        TicketBookingCategoryDetails
          { peopleCategories = peopleCategoryDetails,
            amount = amount.amount,
            amountWithCurrency = mkPriceAPIEntity amount,
            amountToRefund = amountToRefund,
            bookedSeats = bookedSeats,
            ..
          }
    mkTicketBookingPeopleCategoryDetails :: Day -> DTB.TicketBookingPeopleCategory -> Environment.Flow API.Types.UI.TicketService.TicketBookingPeopleCategoryDetails
    mkTicketBookingPeopleCategoryDetails visitDate DTB.TicketBookingPeopleCategory {..} = do
      cancellationCharges <- case peopleCategoryId of
        Nothing -> pure Nothing
        Just peopleCategoryId' -> do
          peopleCategory' <- QPC.findServicePeopleCategoryById peopleCategoryId' visitDate
          pure $ (.cancellationCharges) =<< peopleCategory'
      return $
        TicketBookingPeopleCategoryDetails
          { pricePerUnit = pricePerUnit.amount,
            pricePerUnitWithCurrency = mkPriceAPIEntity pricePerUnit,
            cancelCharges = cancellationCharges,
            ..
          }
    mkRefundDetails :: Kernel.Types.Id.ShortId Domain.Types.TicketBooking.TicketBooking -> Kernel.Types.Id.Id Domain.Types.Merchant.Merchant -> Payment.RefundsData -> Environment.Flow Refunds
    mkRefundDetails orderId merchantId Payment.RefundsData {..} = do
      now <- getCurrentTime
      return $
        Refunds
          { id = Kernel.Types.Id.Id requestId,
            merchantId = merchantId.getId,
            shortId = Kernel.Types.Id.ShortId requestId,
            status = status,
            orderId = Kernel.Types.Id.ShortId orderId.getShortId,
            refundAmount = amount,
            isApiCallSuccess = Nothing,
            idAssignedByServiceProvider = Nothing,
            initiatedBy = Nothing,
            referenceType = Nothing, -- Juspay does not report a reference type
            completedAt = Nothing,
            arnGeneratedAt = Nothing,
            actualRefundedAmount = Just amount,
            createdAt = now,
            updatedAt = now,
            ..
          }

-- | Ticket back-office operations are shared with the ticket dashboard, which calls them with no
-- person; the rider routes pass the caller's id, and a rider may not run them.
ticketDashboardOnly :: Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person) -> Environment.Flow ()
ticketDashboardOnly mbPersonId = when (isJust mbPersonId) $ throwError AccessDenied

getTicketPlaceBookings ::
  (Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person), Kernel.Types.Id.Id Domain.Types.Merchant.Merchant) ->
  Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace ->
  Maybe Int ->
  Maybe Int ->
  Domain.Types.TicketBooking.BookingStatus ->
  Environment.Flow API.Types.UI.TicketService.TicketPlaceBookingList
getTicketPlaceBookings (mbPersonId, _merchantId') placeId mbLimit mbOffset bookingStatus = do
  -- Every customer's name and phone at the place.
  ticketDashboardOnly mbPersonId
  ticketBookings <- QTBExtra.findAllByTicketPlaceIdAndStatus mbLimit mbOffset placeId bookingStatus
  ticketBookingDetailList <- mapM getBookingDetailsById ticketBookings
  let summary = Common.Summary {totalCount = 10000, count = length ticketBookingDetailList}
  pure API.Types.UI.TicketService.TicketPlaceBookingList {summary, bookings = ticketBookingDetailList, parkingCounts = Nothing}
  where
    getBookingDetailsById :: DTTB.TicketBooking -> Environment.Flow API.Types.UI.TicketService.TicketBookingDetails
    getBookingDetailsById booking = do
      ticketBookingServices <- QTicketBookingService.findAllByBookingId booking.id
      services <- mapM mkTicketBookingServiceDetails ticketBookingServices
      mkTicketBookingDetails booking services
      where
        mkTicketBookingDetails :: DTTB.TicketBooking -> [API.Types.UI.TicketService.TicketBookingServiceDetails] -> Environment.Flow API.Types.UI.TicketService.TicketBookingDetails
        mkTicketBookingDetails DTTB.TicketBooking {..} servicesData = do
          person <- QP.findById personId >>= fromMaybeM (InvalidRequest "Person not found")

          -- Get customer name and phone number from person
          decryptedMobileNumber <- mapM decrypt person.mobileNumber
          let customerPhoneNumber = decryptedMobileNumber
              customerName = person.firstName

          return $
            TicketBookingDetails
              { ticketShortId = shortId.getShortId,
                ticketPlaceId = ticketPlaceId.getId,
                ticketSubPlaceId = (.getId) <$> ticketSubPlaceId,
                personId = personId.getId,
                customerName,
                customerPhoneNumber,
                ticketPlaceName = "",
                lat = 0.0,
                lon = 0.0,
                amount = amount.amount,
                amountWithCurrency = mkPriceAPIEntity amount,
                services = servicesData,
                refundDetails = [],
                status,
                visitDate
              }

        mkTicketBookingServiceDetails :: DTB.TicketBookingService -> Environment.Flow API.Types.UI.TicketService.TicketBookingServiceDetails
        mkTicketBookingServiceDetails DTB.TicketBookingService {..} = do
          ticketService <- QTicketService.findById ticketServiceId >>= fromMaybeM (TicketServiceNotFound ticketServiceId.getId)
          serviceCategories <- QTBSC.findAllByTicketBookingServiceId id
          categoryDetails <- mapM mkTicketBookingCategoryDetails serviceCategories
          let convertedBH = convertBusinessHT btype
          return $
            TicketBookingServiceDetails
              { categories = categoryDetails,
                ticketServiceShortId = shortId.getShortId,
                slot = convertedBH.slot,
                ticketServiceName = ticketService.service,
                businessHourId = bHourId,
                expiryDate = expiryDate,
                verificationCount = verificationCount,
                status = status,
                amount = amount.amount,
                amountWithCurrency = mkPriceAPIEntity amount,
                allowCancellation = ticketService.allowCancellation,
                noteInfo = ticketService.note,
                vehicleNumber = Nothing,
                vehicleType = Nothing,
                slotName = Nothing,
                startTime = Nothing,
                paymentMethod = Nothing
              }

        mkTicketBookingCategoryDetails :: DTB.TicketBookingServiceCategory -> Environment.Flow API.Types.UI.TicketService.TicketBookingCategoryDetails
        mkTicketBookingCategoryDetails DTB.TicketBookingServiceCategory {..} = do
          mbRiderConfig <- maybe (pure Nothing) (\mocId -> getConfig (RiderConfigDimensions {merchantOperatingCityId = mocId.getId}) Nothing) merchantOperatingCityId
          let timeDiffFromUtc = maybe (Seconds 19800) (.timeDiffFromUtc) mbRiderConfig
          localTime <- getLocalCurrentTime timeDiffFromUtc
          let visitDate_ = fromMaybe (utctDay localTime) visitDate
          peopleCategories <- QTBPC.findAllByServiceCategoryId id
          peopleCategoryDetails <- mapM (mkTicketBookingPeopleCategoryDetails visitDate_) peopleCategories
          return $
            TicketBookingCategoryDetails
              { peopleCategories = peopleCategoryDetails,
                amount = amount.amount,
                amountWithCurrency = mkPriceAPIEntity amount,
                ..
              }

        mkTicketBookingPeopleCategoryDetails :: Data.Time.Calendar.Day -> DTB.TicketBookingPeopleCategory -> Environment.Flow API.Types.UI.TicketService.TicketBookingPeopleCategoryDetails
        mkTicketBookingPeopleCategoryDetails visitDate DTB.TicketBookingPeopleCategory {..} = do
          cancellationCharges <- case peopleCategoryId of
            Nothing -> pure Nothing
            Just peopleCategoryId' -> do
              peopleCategory' <- QPC.findServicePeopleCategoryById peopleCategoryId' visitDate
              pure $ (.cancellationCharges) =<< peopleCategory'
          return $
            TicketBookingPeopleCategoryDetails
              { pricePerUnit = pricePerUnit.amount,
                pricePerUnitWithCurrency = mkPriceAPIEntity pricePerUnit,
                cancelCharges = cancellationCharges,
                ..
              }

-- | The dashboard's list of a place's bookings. A PARKING place gets its own listing (a date range, a zone, entered or not,
-- the plate), and only for a cluster of the merchant and city of the request; every other place goes through
-- `getTicketPlaceBookings` exactly as before, and the parking-only filters are ignored.
getTicketPlaceBookingsDashboard ::
  Kernel.Types.Id.Id Domain.Types.Merchant.Merchant ->
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace ->
  Maybe Int ->
  Maybe Int ->
  Maybe UTCTime ->
  Maybe UTCTime ->
  Maybe (Kernel.Types.Id.Id Domain.Types.TicketService.TicketService) ->
  Maybe ParkingEntryStatus ->
  Maybe Text ->
  Maybe (Kernel.Types.Id.Id Domain.Types.ServiceCategory.ServiceCategory) ->
  Maybe Bool ->
  Domain.Types.TicketBooking.BookingStatus ->
  Environment.Flow API.Types.UI.TicketService.TicketPlaceBookingList
getTicketPlaceBookingsDashboard merchantId merchantShortId opCity placeId mbLimit mbOffset mbFrom mbTo mbZoneId mbEntry mbVehicleNumber mbCategoryId mbLive status = do
  mbPlace <- QTicketPlace.findById placeId
  case mbPlace of
    Just place
      | isParkingPlace place -> do
        -- The cluster must belong to the merchant and city of the request, as on every other parking route: the dashboard's
        -- access check only says the user may use that merchant and city, not that this place is theirs.
        city <-
          CQMOC.findByMerchantShortIdAndCity merchantShortId opCity
            >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> merchantShortId.getShortId <> " ,city: " <> show opCity)
        unless (place.merchantOperatingCityId == city.id) $ throwError $ InvalidRequest "Parking cluster not found"
        -- Only `Booked` has anything to list (unpaid and failed rows are not stays), so any other status is answered at once.
        if status == DTTB.Booked
          then getParkingPlaceBookings place mbLimit mbOffset mbFrom mbTo mbZoneId mbEntry mbVehicleNumber mbCategoryId mbLive
          else pure emptyParkingBookings
    _ -> getTicketPlaceBookings (Nothing, merchantId) placeId mbLimit mbOffset status

-- | The longest date range one bookings request may ask for. Every request loads and works out each stay in the range, so an
-- unbounded range would make every page request expensive.
maxParkingBookingsRangeDays :: Int
maxParkingBookingsRangeDays = 31

-- | What a parking place lists for a status that has no stays: nothing, with zero counts.
emptyParkingBookings :: API.Types.UI.TicketService.TicketPlaceBookingList
emptyParkingBookings =
  TicketPlaceBookingList {bookings = [], parkingCounts = Just ParkingBookingCounts {booked = 0, entered = 0, notEntered = 0}, summary = Common.Summary {totalCount = 0, count = 0}}

-- | Paid parking stays of a cluster whose window overlaps [from, to) (default: today in the city), newest first.
-- Narrowed by the zone, the plate, the vehicle type and `live` (only the stays covering now), each on its own and all that are sent
-- together. The counts follow all of those, whatever `entryStatus` narrows the rows to. An extension is part of its stay,
-- not a row of its own. Called for `Booked` only (see `getTicketPlaceBookingsDashboard`).
getParkingPlaceBookings ::
  Domain.Types.TicketPlace.TicketPlace ->
  Maybe Int ->
  Maybe Int ->
  Maybe UTCTime ->
  Maybe UTCTime ->
  Maybe (Kernel.Types.Id.Id Domain.Types.TicketService.TicketService) ->
  Maybe ParkingEntryStatus ->
  Maybe Text ->
  Maybe (Kernel.Types.Id.Id Domain.Types.ServiceCategory.ServiceCategory) ->
  Maybe Bool ->
  Environment.Flow API.Types.UI.TicketService.TicketPlaceBookingList
getParkingPlaceBookings place mbLimit mbOffset mbFrom mbTo mbZoneId mbEntry mbVehicleNumber mbCategoryId mbLive = do
  tz <- cityTimeZone place.merchantOperatingCityId
  now <- getCurrentTime
  let dayStart d = addUTCTime (negate (secondsToNominalDiffTime tz)) (UTCTime d 0)
      today = TWB.localDay tz now
      from = fromMaybe (dayStart today) mbFrom
      to = fromMaybe (dayStart (Data.Time.Calendar.addDays 1 today)) mbTo
  when (to <= from) $ throwError $ InvalidRequest "to must be after from"
  when (diffUTCTime to from > fromIntegral maxParkingBookingsRangeDays * 86400) $
    throwError $ InvalidRequest ("The date range can be at most " <> show maxParkingBookingsRangeDays <> " days.")
  allZones <- filter ((== Domain.Types.TicketService.TimeWindow) . (.bookingMode)) <$> QTicketService.getTicketServicesByPlaceId place.id.getId
  zones <- case mbZoneId of
    Nothing -> pure allZones
    Just zoneId -> do
      when (zoneId `notElem` ((.id) <$> allZones)) $ throwError $ InvalidRequest "Parking zone not found in this cluster"
      pure (filter ((== zoneId) . (.id)) allZones)
  let days = [TWB.localDay tz from .. TWB.localDay tz to]
  stays <- fmap concat . forM zones $ \zone -> do
    candidates <- QTicketBookingService.findTimeWindowCandidatesByServiceId zone.id days
    let roots = filter (\r -> isNothing r.parentBookingServiceId && r.status `elem` [DTB.Confirmed, DTB.Verified]) candidates
    found <- parkingStaysOfRoots roots
    pure [(zone, root, stay) | (root, Just stay) <- found, stay.stayStart < to, stay.stayEnd > from]
  let stayFilter = TWB.StayFilter {plate = normalizePlate <$> mbVehicleNumber, category = mbCategoryId, liveAt = if mbLive == Just True then Just now else Nothing}
      matching = [s | s@(_, root, stay) <- stays, TWB.stayMatches stayFilter (normalizePlate <$> root.vehicleNumber) root.serviceCategoryId stay.stayStart stay.stayEnd]
      isEntered (_, root, _) = root.status == DTB.Verified
      counts = ParkingBookingCounts {booked = length matching, entered = length (filter isEntered matching), notEntered = length (filter (not . isEntered) matching)}
      shown = case mbEntry of
        Just Entered -> filter isEntered matching
        Just NotEntered -> filter (not . isEntered) matching
        Nothing -> matching
      newestFirst = sortOn (\(_, _, stay) -> Down stay.stayStart) shown
      afterOffset = drop (fromMaybe 0 mbOffset) newestFirst
      page = maybe afterOffset (`take` afterOffset) mbLimit
  bookings <- forM page $ \(zone, root, stay) -> do
    booking <- QTB.findById root.ticketBookingId >>= fromMaybeM (InternalError $ "Ticket booking missing: " <> root.ticketBookingId.getId)
    person <- QP.findById booking.personId >>= fromMaybeM (InvalidRequest "Person not found")
    customerPhoneNumber <- mapM decrypt person.mobileNumber
    category <- maybe (pure Nothing) QSC.findById root.serviceCategoryId
    let paid = mkPrice (Just root.amount.currency) stay.stayPaid
    pure
      TicketBookingDetails
        { amount = stay.stayPaid,
          amountWithCurrency = mkPriceAPIEntity paid,
          customerName = person.firstName,
          customerPhoneNumber,
          lat = 0.0,
          lon = 0.0,
          personId = booking.personId.getId,
          refundDetails = [],
          services =
            [ TicketBookingServiceDetails
                { allowCancellation = False,
                  amount = stay.stayPaid,
                  amountWithCurrency = mkPriceAPIEntity paid,
                  businessHourId = root.bHourId,
                  categories = [],
                  expiryDate = Just stay.stayEnd,
                  noteInfo = Nothing,
                  paymentMethod = booking.paymentMethod,
                  slot = Nothing,
                  startTime = Just stay.stayStart,
                  status = root.status,
                  ticketServiceName = zone.service,
                  ticketServiceShortId = root.shortId.getShortId,
                  vehicleNumber = root.vehicleNumber,
                  vehicleType = categoryVehicleType <$> category,
                  slotName = categorySlotName =<< category,
                  verificationCount = root.verificationCount
                }
            ],
          status = booking.status,
          ticketPlaceId = place.id.getId,
          ticketPlaceName = place.name,
          ticketShortId = booking.shortId.getShortId,
          ticketSubPlaceId = Nothing,
          visitDate = booking.visitDate
        }
  pure TicketPlaceBookingList {bookings, parkingCounts = Just counts, summary = Common.Summary {totalCount = length shown, count = length bookings}}

postTicketBookingsVerify :: (Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person), Kernel.Types.Id.Id Domain.Types.Merchant.Merchant) -> Kernel.Types.Id.Id Domain.Types.TicketService.TicketService -> Kernel.Types.Id.ShortId Domain.Types.TicketBookingService.TicketBookingService -> Maybe Text -> Maybe Text -> Environment.Flow API.Types.UI.TicketService.TicketServiceVerificationResp
postTicketBookingsVerify (mbPersonId, _) ticketServiceId_ bookingServiceShortId_ mbFleetOwnerId_ mbVehicleId_ = do
  ticketDashboardOnly mbPersonId
  processBookingService ticketServiceId_ bookingServiceShortId_ mbFleetOwnerId_ mbVehicleId_
  where
    processBookingService :: Kernel.Types.Id.Id Domain.Types.TicketService.TicketService -> Kernel.Types.Id.ShortId Domain.Types.TicketBookingService.TicketBookingService -> Maybe Text -> Maybe Text -> Environment.Flow API.Types.UI.TicketService.TicketServiceVerificationResp
    processBookingService ticketServiceId bookingServiceShortId mbFleetOwnerId mbVehicleId = do
      mBookingService <- QTicketBookingService.findByShortId bookingServiceShortId
      case mBookingService of
        Just bookingService -> do
          (mbTicketService, mbBooking) <- liftM2 (,) (QTicketService.findById bookingService.ticketServiceId) (QTB.findById bookingService.ticketBookingId)
          case (mbTicketService, mbBooking) of
            (Just ticketService, Just booking) -> processValidBooking bookingService ticketService booking ticketServiceId mbFleetOwnerId mbVehicleId
            _ -> createVerificationResp InvalidBooking Nothing Nothing Nothing
        Nothing -> createVerificationResp InvalidBooking Nothing Nothing Nothing

    processValidBooking :: DTB.TicketBookingService -> Domain.Types.TicketService.TicketService -> DTTB.TicketBooking -> Kernel.Types.Id.Id Domain.Types.TicketService.TicketService -> Maybe Text -> Maybe Text -> Environment.Flow TicketServiceVerificationResp
    processValidBooking bookingService ticketService booking ticketServiceId mbFleetOwnerId mbVehicleId
      | bookingService.ticketServiceId /= ticketServiceId = createVerificationResp DifferentService Nothing (Just ticketService) Nothing
      | ticketService.bookingMode == Domain.Types.TicketService.TimeWindow = throwError parkingOnlyViaCluster
      | otherwise = case bookingService.status of
        DTB.Pending -> createVerificationResp PaymentPending (Just bookingService) (Just ticketService) (Just booking)
        DTB.Failed -> createVerificationResp InvalidBooking (Just bookingService) (Just ticketService) (Just booking)
        DTB.Verified -> handleConfirmedBooking bookingService ticketService booking mbFleetOwnerId mbVehicleId
        DTB.Confirmed -> handleConfirmedBooking bookingService ticketService booking mbFleetOwnerId mbVehicleId
        DTB.Cancelled -> createVerificationResp CancelledBooking (Just bookingService) (Just ticketService) (Just booking)

    handleConfirmedBooking :: DTB.TicketBookingService -> Domain.Types.TicketService.TicketService -> DTTB.TicketBooking -> Maybe Text -> Maybe Text -> Environment.Flow TicketServiceVerificationResp
    handleConfirmedBooking bookingService ticketServiceConfig booking mbFleetOwnerId mbVehicleId = do
      now <- getCurrentTime
      case bookingService.expiryDate of
        Just expiry ->
          if expiry < now
            then createVerificationResp BookingExpired (Just bookingService) (Just ticketServiceConfig) (Just booking)
            else handleConfirmedNonExpiredBooking bookingService ticketServiceConfig booking mbFleetOwnerId mbVehicleId
        Nothing -> handleConfirmedNonExpiredBooking bookingService ticketServiceConfig booking mbFleetOwnerId mbVehicleId

    handleConfirmedNonExpiredBooking :: DTB.TicketBookingService -> Domain.Types.TicketService.TicketService -> DTTB.TicketBooking -> Maybe Text -> Maybe Text -> Environment.Flow TicketServiceVerificationResp
    handleConfirmedNonExpiredBooking bookingService ticketServiceConfig booking mbFleetOwnerId mbVehicleId = do
      now <- getCurrentTime
      if booking.visitDate > utctDay now
        then do createVerificationResp BookingFuture (Just bookingService) (Just ticketServiceConfig) (Just booking)
        else do handleVerifiedBooking bookingService ticketServiceConfig booking mbFleetOwnerId mbVehicleId

    handleVerifiedBooking :: DTB.TicketBookingService -> Domain.Types.TicketService.TicketService -> DTTB.TicketBooking -> Maybe Text -> Maybe Text -> Environment.Flow TicketServiceVerificationResp
    handleVerifiedBooking bookingService ticketServiceConfig booking mbFleetOwnerId mbVehicleNo
      | bookingService.verificationCount >= ticketServiceConfig.maxVerification =
        createVerificationResp BookingAlreadyVerified (Just bookingService) (Just ticketServiceConfig) (Just booking)
      | otherwise = do
        mbTicketPlace <- QTicketPlace.findById (Kernel.Types.Id.Id ticketServiceConfig.placesId)
        case mbTicketPlace of
          Just ticketPlace ->
            when ticketPlace.assignTicketToBpp $ do
              merchanOperatingCity <- QMO.findById ticketPlace.merchantOperatingCityId >>= fromMaybeM (InvalidRequest "Merchant Operating City not found")
              case (mbFleetOwnerId, mbVehicleNo) of
                (Just fleetOwnerId, Just vehicleNo) -> do
                  merchant <- CQM.findById (merchanOperatingCity.merchantId) >>= fromMaybeM (MerchantNotFound merchanOperatingCity.merchantId.getId)
                  person <- QP.findById booking.personId >>= fromMaybeM (PersonNotFound booking.personId.getId)
                  mobileNumber <- mapM decrypt person.mobileNumber
                  let customerName = person.firstName <> ((" " <>) <$> person.lastName)
                      serviceName = Just ticketServiceConfig.service
                      updateReq =
                        CallBPPInternal.UpdateFleetBookingInformationReq
                          { id = Nothing,
                            bookingId = booking.id.getId,
                            serviceId = bookingService.id.getId,
                            ticketBookingShortId = booking.shortId.getShortId,
                            ticketBookingServiceShortId = bookingService.shortId.getShortId,
                            fleetOwnerId = fleetOwnerId,
                            vehicleNo = vehicleNo,
                            personId = Just booking.personId.getId,
                            visitDate = Just booking.visitDate,
                            bookedSeats = Just bookingService.bookedSeats,
                            status = Just "ASSIGNED",
                            amount = Just bookingService.amount.amount,
                            assignments = Nothing,
                            ticketPlaceId = Just ticketPlace.id.getId,
                            paymentMethod = show <$> booking.paymentMethod,
                            customerMobileNumber = mobileNumber,
                            customerName = customerName,
                            serviceName = serviceName
                          }
                  void $ CallBPPInternal.updateFleetBookingInformation merchant updateReq
                -- QTicketBookingService.updateAssignmentById (Just response.assignmentId) bookingService.id
                _ -> throwError (InvalidRequest "Need FleetOwner and Vehicle Number")
          _ -> pure ()
        QTicketBookingService.updateVerificationById DTB.Verified (bookingService.verificationCount + 1) bookingService.id
        createVerificationResp BookingSuccess (Just bookingService) (Just ticketServiceConfig) (Just booking)

    createVerificationResp :: TicketVerificationStatus -> Maybe DTB.TicketBookingService -> Maybe Domain.Types.TicketService.TicketService -> Maybe DTTB.TicketBooking -> Environment.Flow TicketServiceVerificationResp
    createVerificationResp status mbBookingService mbTicketService mbBooking = do
      let bType = maybe Nothing (\booking -> Just booking.btype) mbBookingService
          mbConvertedT = convertBusinessHT <$> bType
          mbTicketServiceId = (.id) <$> mbBookingService
      serviceCategories <- traverse QTBSC.findAllByTicketBookingServiceId mbTicketServiceId
      serviceCatDetails <- mkTicketBookingCategoryDetails serviceCategories
      pure $
        TicketServiceVerificationResp
          { ticketServiceName = mbTicketService <&> (.service),
            visitDate = mbBooking <&> (.visitDate),
            validTill = mbBookingService >>= (.expiryDate) >>= (Just . addUTCTime (secondsToNominalDiffTime 19800)), -- 19800 for +5:30 timezone
            ticketServiceShortId = mbBookingService <&> (.shortId) <&> (.getShortId),
            message = verificationMsg status,
            status,
            amount = mbBookingService <&> (.amount.amount),
            amountWithCurrency = mkPriceAPIEntity . (.amount) <$> mbBookingService,
            verificationCount = mbBookingService <&> (.verificationCount),
            startTime = findStartTime mbConvertedT,
            endTime = (.endTime) =<< mbConvertedT,
            categories = serviceCatDetails,
            bookingShortId = mbBooking <&> (.shortId) <&> (.getShortId),
            vehicleNumber = (.vehicleNumber) =<< mbBookingService
          }

    mkTicketBookingCategoryDetails :: Maybe [DTB.TicketBookingServiceCategory] -> Environment.Flow [TicketBookingCategoryDetails]
    mkTicketBookingCategoryDetails serviceCategories = do
      case serviceCategories of
        Nothing -> pure []
        Just list ->
          mapM
            ( \category -> do
                peopleCategories <- QTBPC.findAllByServiceCategoryId category.id
                let peopleCategoryDetails = map mkTicketBookingPeopleCategoryDetails peopleCategories
                return
                  TicketBookingCategoryDetails
                    { id = category.id,
                      peopleCategories = peopleCategoryDetails,
                      amount = category.amount.amount,
                      amountWithCurrency = mkPriceAPIEntity category.amount,
                      bookedSeats = category.bookedSeats - fromMaybe 0 category.cancelledSeats, -- for verify we should send booked seats - cancelled seats
                      name = category.name,
                      cancelledSeats = category.cancelledSeats,
                      amountToRefund = category.amountToRefund,
                      serviceCategoryId = category.serviceCategoryId
                    }
            )
            list

    mkTicketBookingPeopleCategoryDetails :: DTB.TicketBookingPeopleCategory -> TicketBookingPeopleCategoryDetails
    mkTicketBookingPeopleCategoryDetails DTB.TicketBookingPeopleCategory {..} =
      TicketBookingPeopleCategoryDetails
        { pricePerUnit = pricePerUnit.amount,
          pricePerUnitWithCurrency = mkPriceAPIEntity pricePerUnit,
          cancelCharges = Nothing,
          ..
        }

    findStartTime :: Kernel.Prelude.Maybe ConvertedTime -> Kernel.Prelude.Maybe Kernel.Prelude.TimeOfDay
    findStartTime maybeConvertedTime =
      case maybeConvertedTime of
        Just convertedTime ->
          case (convertedTime.slot, convertedTime.startTime) of
            (Nothing, Just st) -> Just st
            (st, Nothing) -> st
            _ -> Nothing
        Nothing -> Nothing

    verificationMsg :: TicketVerificationStatus -> T.Text
    verificationMsg BookingSuccess = "Validated successfully!"
    verificationMsg BookingExpired = "Booking Expired!"
    verificationMsg BookingFuture = "Booking for Later Date!"
    verificationMsg BookingAlreadyVerified = "Already Validated!"
    verificationMsg DifferentService = "Different Service!"
    verificationMsg PaymentPending = "Payment Pending!"
    verificationMsg InvalidBooking = "Not a valid QR"
    verificationMsg CancelledBooking = "Booking Cancelled!"
    verificationMsg VehicleMismatch = "Vehicle number does not match this ticket!"

postTicketBookingsVerifyV2 ::
  (Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person), Kernel.Types.Id.Id Domain.Types.Merchant.Merchant) ->
  Kernel.Types.Id.Id Domain.Types.TicketService.TicketService ->
  Kernel.Types.Id.ShortId Domain.Types.TicketBookingService.TicketBookingService ->
  API.Types.UI.TicketService.TicketServiceVerificationReq ->
  Environment.Flow API.Types.UI.TicketService.TicketServiceVerificationResp
postTicketBookingsVerifyV2 (mbPersonId, _) ticketServiceId_ bookingServiceShortId_ req_ = do
  ticketDashboardOnly mbPersonId
  verifyTicketBookingV2 False ticketServiceId_ bookingServiceShortId_ req_

-- | The dashboard's verify passes True, so staff check parking tickets of any cluster; this rider-app route keeps refusing them.
verifyTicketBookingV2 ::
  Bool ->
  Kernel.Types.Id.Id Domain.Types.TicketService.TicketService ->
  Kernel.Types.Id.ShortId Domain.Types.TicketBookingService.TicketBookingService ->
  API.Types.UI.TicketService.TicketServiceVerificationReq ->
  Environment.Flow API.Types.UI.TicketService.TicketServiceVerificationResp
verifyTicketBookingV2 viaParkingCluster = processBookingService
  where
    processBookingService :: Kernel.Types.Id.Id Domain.Types.TicketService.TicketService -> Kernel.Types.Id.ShortId Domain.Types.TicketBookingService.TicketBookingService -> API.Types.UI.TicketService.TicketServiceVerificationReq -> Environment.Flow API.Types.UI.TicketService.TicketServiceVerificationResp
    processBookingService ticketServiceId bookingServiceShortId req = do
      mBookingService <- QTicketBookingService.findByShortId bookingServiceShortId
      case mBookingService of
        Just bookingService -> do
          (mbTicketService, mbBooking) <- liftM2 (,) (QTicketService.findById bookingService.ticketServiceId) (QTB.findById bookingService.ticketBookingId)
          case (mbTicketService, mbBooking) of
            (Just ticketService, Just booking) -> processValidBooking bookingService ticketService booking ticketServiceId req
            _ -> createVerificationResp InvalidBooking Nothing Nothing Nothing
        Nothing -> createVerificationResp InvalidBooking Nothing Nothing Nothing

    processValidBooking :: DTB.TicketBookingService -> Domain.Types.TicketService.TicketService -> DTTB.TicketBooking -> Kernel.Types.Id.Id Domain.Types.TicketService.TicketService -> API.Types.UI.TicketService.TicketServiceVerificationReq -> Environment.Flow TicketServiceVerificationResp
    processValidBooking bookingService ticketService booking ticketServiceId req
      | bookingService.ticketServiceId /= ticketServiceId = createVerificationResp DifferentService Nothing (Just ticketService) Nothing
      | ticketService.bookingMode == Domain.Types.TicketService.TimeWindow = do
        unless viaParkingCluster $ throwError parkingOnlyViaCluster
        -- The plate is optional. When the marshal types one it must match the booked plate; when none is sent, or it is only spaces or
        -- punctuation (empty once normalized), the ticket is verified on its id alone.
        let typedPlate = case req.vehicleNumber of
              Just p | not (T.null (normalizePlate p)) -> Just p
              _ -> Nothing
        -- A different plate is refused BEFORE the entry is marked, and the booked plate is not sent back
        -- (it would let the marshal copy it instead of checking the vehicle).
        if plateTypedDiffers typedPlate bookingService.vehicleNumber
          then createVerificationResp VehicleMismatch Nothing (Just ticketService) Nothing
          else do
            (status, shown) <- verifyParkingBooking bookingService
            createVerificationResp status (Just shown) (Just ticketService) (Just booking)
      | otherwise = case bookingService.status of
        DTB.Pending -> createVerificationResp PaymentPending (Just bookingService) (Just ticketService) (Just booking)
        DTB.Failed -> createVerificationResp InvalidBooking (Just bookingService) (Just ticketService) (Just booking)
        DTB.Verified -> handleConfirmedBooking bookingService ticketService booking req
        DTB.Confirmed -> handleConfirmedBooking bookingService ticketService booking req
        DTB.Cancelled -> createVerificationResp CancelledBooking (Just bookingService) (Just ticketService) (Just booking)

    handleConfirmedBooking :: DTB.TicketBookingService -> Domain.Types.TicketService.TicketService -> DTTB.TicketBooking -> API.Types.UI.TicketService.TicketServiceVerificationReq -> Environment.Flow TicketServiceVerificationResp
    handleConfirmedBooking bookingService ticketServiceConfig booking req = do
      now <- getCurrentTime
      case bookingService.expiryDate of
        Just expiry ->
          if expiry < now
            then createVerificationResp BookingExpired (Just bookingService) (Just ticketServiceConfig) (Just booking)
            else handleConfirmedNonExpiredBooking bookingService ticketServiceConfig booking req
        Nothing -> handleConfirmedNonExpiredBooking bookingService ticketServiceConfig booking req

    handleConfirmedNonExpiredBooking :: DTB.TicketBookingService -> Domain.Types.TicketService.TicketService -> DTTB.TicketBooking -> API.Types.UI.TicketService.TicketServiceVerificationReq -> Environment.Flow TicketServiceVerificationResp
    handleConfirmedNonExpiredBooking bookingService ticketServiceConfig booking req = do
      now <- getCurrentTime
      if booking.visitDate > utctDay now
        then do createVerificationResp BookingFuture (Just bookingService) (Just ticketServiceConfig) (Just booking)
        else do handleVerifiedBooking bookingService ticketServiceConfig booking req

    handleVerifiedBooking :: DTB.TicketBookingService -> Domain.Types.TicketService.TicketService -> DTTB.TicketBooking -> API.Types.UI.TicketService.TicketServiceVerificationReq -> Environment.Flow TicketServiceVerificationResp
    handleVerifiedBooking bookingService ticketServiceConfig booking req
      | bookingService.verificationCount >= ticketServiceConfig.maxVerification =
        createVerificationResp BookingAlreadyVerified (Just bookingService) (Just ticketServiceConfig) (Just booking)
      | otherwise = do
        mbTicketPlace <- QTicketPlace.findById (Kernel.Types.Id.Id ticketServiceConfig.placesId)
        case mbTicketPlace of
          Just ticketPlace ->
            when ticketPlace.assignTicketToBpp $ do
              merchanOperatingCity <- QMO.findById ticketPlace.merchantOperatingCityId >>= fromMaybeM (InvalidRequest "Merchant Operating City not found")
              when (bookingService.bookedSeats /= maybe 0 length req.assignments) $ throwError (InvalidRequest $ "Assignment mismatch, Required assignment = " <> show bookingService.bookedSeats <> " but got = " <> show (maybe 0 length req.assignments))
              merchant <- CQM.findById (merchanOperatingCity.merchantId) >>= fromMaybeM (MerchantNotFound merchanOperatingCity.merchantId.getId)
              person <- QP.findById booking.personId >>= fromMaybeM (PersonNotFound booking.personId.getId)
              mobileNumber <- mapM decrypt person.mobileNumber
              let customerName = person.firstName <> ((" " <>) <$> person.lastName)
                  serviceName = Just ticketServiceConfig.service
                  allFleetOwnerIds = nub $ map (\assignment -> assignment.fleetOwnerId) (fromMaybe [] req.assignments)
                  allVehicleNos = nub $ map (\assignment -> assignment.vehicleNo) (fromMaybe [] req.assignments)
                  fleetOwnerId' = case allFleetOwnerIds of
                    [fleetOwnerId] -> fleetOwnerId
                    _ -> "MULTIPLE_FLEET_OWNERS_ASSIGNED"
                  vehicleNo' = case allVehicleNos of
                    [vehicleNo] -> vehicleNo
                    _ -> "MULTIPLE_VEHICLES_ASSIGNED"
                  updateReq =
                    CallBPPInternal.UpdateFleetBookingInformationReq
                      { id = Nothing,
                        bookingId = booking.id.getId,
                        serviceId = bookingService.id.getId,
                        ticketBookingShortId = booking.shortId.getShortId,
                        ticketBookingServiceShortId = bookingService.shortId.getShortId,
                        fleetOwnerId = fleetOwnerId',
                        vehicleNo = vehicleNo',
                        personId = Just booking.personId.getId,
                        visitDate = Just booking.visitDate,
                        bookedSeats = Just bookingService.bookedSeats,
                        status = Just "ASSIGNED",
                        amount = Just bookingService.amount.amount,
                        assignments = req.assignments,
                        ticketPlaceId = Just ticketPlace.id.getId,
                        paymentMethod = show <$> booking.paymentMethod,
                        customerMobileNumber = mobileNumber,
                        customerName = customerName,
                        serviceName = serviceName
                      }
              void $ CallBPPInternal.updateFleetBookingInformation merchant updateReq
          -- QTicketBookingService.updateAssignmentById (Just response.assignmentId) bookingService.id
          _ -> pure ()
        QTicketBookingService.updateVerificationById DTB.Verified (bookingService.verificationCount + 1) bookingService.id
        createVerificationResp BookingSuccess (Just bookingService) (Just ticketServiceConfig) (Just booking)

    createVerificationResp :: TicketVerificationStatus -> Maybe DTB.TicketBookingService -> Maybe Domain.Types.TicketService.TicketService -> Maybe DTTB.TicketBooking -> Environment.Flow TicketServiceVerificationResp
    createVerificationResp status mbBookingService mbTicketService mbBooking = do
      let bType = maybe Nothing (\booking -> Just booking.btype) mbBookingService
          mbConvertedT = convertBusinessHT <$> bType
          mbTicketServiceId = (.id) <$> mbBookingService
      serviceCategories <- traverse QTBSC.findAllByTicketBookingServiceId mbTicketServiceId
      serviceCatDetails <- mkTicketBookingCategoryDetails serviceCategories
      pure $
        TicketServiceVerificationResp
          { ticketServiceName = mbTicketService <&> (.service),
            visitDate = mbBooking <&> (.visitDate),
            validTill = mbBookingService >>= (.expiryDate) >>= (Just . addUTCTime (secondsToNominalDiffTime 19800)), -- 19800 for +5:30 timezone
            ticketServiceShortId = mbBookingService <&> (.shortId) <&> (.getShortId),
            message = verificationMsg status,
            status,
            amount = mbBookingService <&> (.amount.amount),
            amountWithCurrency = mkPriceAPIEntity . (.amount) <$> mbBookingService,
            verificationCount = mbBookingService <&> (.verificationCount),
            startTime = findStartTime mbConvertedT,
            endTime = (.endTime) =<< mbConvertedT,
            categories = serviceCatDetails,
            bookingShortId = mbBooking <&> (.shortId) <&> (.getShortId),
            vehicleNumber = (.vehicleNumber) =<< mbBookingService
          }

    mkTicketBookingCategoryDetails :: Maybe [DTB.TicketBookingServiceCategory] -> Environment.Flow [TicketBookingCategoryDetails]
    mkTicketBookingCategoryDetails serviceCategories = do
      case serviceCategories of
        Nothing -> pure []
        Just list ->
          mapM
            ( \category -> do
                peopleCategories <- QTBPC.findAllByServiceCategoryId category.id
                let peopleCategoryDetails = map mkTicketBookingPeopleCategoryDetails peopleCategories
                return
                  TicketBookingCategoryDetails
                    { id = category.id,
                      peopleCategories = peopleCategoryDetails,
                      amount = category.amount.amount,
                      amountWithCurrency = mkPriceAPIEntity category.amount,
                      bookedSeats = category.bookedSeats - fromMaybe 0 category.cancelledSeats, -- for verify we should send booked seats - cancelled seats
                      name = category.name,
                      cancelledSeats = category.cancelledSeats,
                      amountToRefund = category.amountToRefund,
                      serviceCategoryId = category.serviceCategoryId
                    }
            )
            list

    mkTicketBookingPeopleCategoryDetails :: DTB.TicketBookingPeopleCategory -> TicketBookingPeopleCategoryDetails
    mkTicketBookingPeopleCategoryDetails DTB.TicketBookingPeopleCategory {..} =
      TicketBookingPeopleCategoryDetails
        { pricePerUnit = pricePerUnit.amount,
          pricePerUnitWithCurrency = mkPriceAPIEntity pricePerUnit,
          cancelCharges = Nothing,
          ..
        }

    findStartTime :: Kernel.Prelude.Maybe ConvertedTime -> Kernel.Prelude.Maybe Kernel.Prelude.TimeOfDay
    findStartTime maybeConvertedTime =
      case maybeConvertedTime of
        Just convertedTime ->
          case (convertedTime.slot, convertedTime.startTime) of
            (Nothing, Just st) -> Just st
            (st, Nothing) -> st
            _ -> Nothing
        Nothing -> Nothing

    verificationMsg :: TicketVerificationStatus -> T.Text
    verificationMsg BookingSuccess = "Validated successfully!"
    verificationMsg BookingExpired = "Booking Expired!"
    verificationMsg BookingFuture = "Booking for Later Date!"
    verificationMsg BookingAlreadyVerified = "Already Validated!"
    verificationMsg DifferentService = "Different Service!"
    verificationMsg PaymentPending = "Payment Pending!"
    verificationMsg InvalidBooking = "Not a valid QR"
    verificationMsg CancelledBooking = "Booking Cancelled!"
    verificationMsg VehicleMismatch = "Vehicle number does not match this ticket!"

getTicketsDashboardBookingStatus :: (Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person), Kernel.Types.Id.Id Domain.Types.Merchant.Merchant) -> Text -> Kernel.Types.Id.ShortId Domain.Types.TicketBooking.TicketBooking -> Environment.Flow Domain.Types.TicketBooking.BookingStatus
getTicketsDashboardBookingStatus (_mbPersonId, merchantId) userPhoneNumber bookingShortId = do
  mobileNumberHash <- getDbHash userPhoneNumber
  person <- PersonExtra.findByMobileNumberAndMerchantId "+91" mobileNumberHash merchantId >>= fromMaybeM (InvalidRequest "Mobile number not registered")
  getTicketBookingsStatus (Just person.id, merchantId) bookingShortId

getTicketBookingsStatus :: (Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person), Kernel.Types.Id.Id Domain.Types.Merchant.Merchant) -> Kernel.Types.Id.ShortId Domain.Types.TicketBooking.TicketBooking -> Environment.Flow Domain.Types.TicketBooking.BookingStatus
getTicketBookingsStatus (mbPersonId, merchantId) _shortId@(Kernel.Types.Id.ShortId shortId) = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  person <- QP.findById personId >>= fromMaybeM (InvalidRequest "Person not found")
  ticketBooking' <- QTB.findByShortId (Kernel.Types.Id.ShortId shortId) >>= fromMaybeM (TicketBookingNotFound shortId)
  order <- QOrder.findByShortId (Kernel.Types.Id.ShortId shortId) >>= fromMaybeM (PaymentOrderNotFound shortId)
  let commonPersonId = Kernel.Types.Id.cast @Domain.Types.Person.Person @DPayment.Person personId
      orderStatusCall = Payment.orderStatus merchantId ticketBooking'.merchantOperatingCityId (Just ticketBooking'.ticketPlaceId) Payment.Normal (Just person.id.getId) person.clientSdkVersion order.isMockPayment -- api call
  if ticketBooking'.status == DTTB.Cancelled || ticketBooking'.status == DTTB.Booked || ticketBooking'.status == DTTB.RefundInitiated
    then do
      return ticketBooking'.status
    else do
      let merchantOperatingCityId = fromMaybe person.merchantOperatingCityId (Kernel.Types.Id.cast <$> order.merchantOperatingCityId)
          commonMerchantOperatingCityId = Kernel.Types.Id.cast @MerchantOperatingCity.MerchantOperatingCity @DPayment.MerchantOperatingCity merchantOperatingCityId
      paymentStatus <- DPayment.orderStatusService commonMerchantOperatingCityId commonPersonId order.id orderStatusCall
      applyTicketPaymentStatus merchantId person _shortId paymentStatus
      ticketBooking <- QTB.findByShortId (Kernel.Types.Id.ShortId shortId) >>= fromMaybeM (TicketBookingNotFound shortId) -- fetch again for updated status
      return ticketBooking.status

-- | Moves a ticket booking on from a payment result. Shared by the status API and the payment webhook, so a paid booking is confirmed even if the app never asks.
applyTicketPaymentStatus :: Kernel.Types.Id.Id Domain.Types.Merchant.Merchant -> Domain.Types.Person.Person -> Kernel.Types.Id.ShortId Domain.Types.TicketBooking.TicketBooking -> DPayment.PaymentStatusResp -> Environment.Flow ()
applyTicketPaymentStatus merchantId person _shortId paymentStatus =
  Redis.withWaitAndLockRedis ("TicketBooking:ApplyPaymentStatus:" <> _shortId.getShortId) 60 50000 $ do
    ticketBooking' <- QTB.findByShortId _shortId >>= fromMaybeM (TicketBookingNotFound _shortId.getShortId)
    unless (ticketBooking'.status `elem` [DTTB.Cancelled, DTTB.Booked, DTTB.RefundInitiated]) $ do
      let personId = person.id
      ticketBookingServices <- QTicketBookingService.findAllByBookingId ticketBooking'.id
      tBookingServiceCats <- mapM (\tBookingS -> QTBSC.findAllByTicketBookingServiceId tBookingS.id) (seatRows ticketBookingServices)
      let ticketBookingServiceCategories = concat tBookingServiceCats
      let totalRefundAmount = Payment.roundToTwoDecimalPlaces ticketBooking'.amount.amount
      case paymentStatus of
        DPayment.PaymentStatus {..} -> do
          when (status == Payment.CHARGED) $ do
            fork "insert assignment for ticket booking " $ do
              ticketPlace <- QTicketPlace.findById ticketBooking'.ticketPlaceId >>= fromMaybeM (TicketPlaceNotFound ticketBooking'.ticketPlaceId.getId)
              -- Update vehicle assignment with assigned status and fleet owner
              when (ticketPlace.assignTicketToBpp) $ do
                merchant <- CQM.findById merchantId >>= fromMaybeM (MerchantNotFound merchantId.getId)
                mobileNumber <- mapM decrypt person.mobileNumber
                let customerName = person.firstName <> ((" " <>) <$> person.lastName)
                mapM_
                  ( \ticketBookingService -> do
                      let createReq =
                            CallBPPInternal.CreateFleetBookingInformationReq
                              { bookingId = ticketBooking'.id.getId,
                                serviceId = ticketBookingService.id.getId,
                                placeName = Just ticketPlace.name,
                                serviceName = Nothing,
                                personId = Just ticketBooking'.personId.getId,
                                amount = Just ticketBookingService.amount.amount,
                                visitDate = Just ticketBooking'.visitDate,
                                bookedSeats = Just ticketBookingService.bookedSeats,
                                ticketBookingShortId = ticketBooking'.shortId.getShortId,
                                ticketBookingServiceShortId = ticketBookingService.shortId.getShortId,
                                status = Just "NEW",
                                ticketPlaceId = Just ticketPlace.id.getId,
                                paymentMethod = Just "ONLINE",
                                customerMobileNumber = mobileNumber,
                                customerName = customerName
                              }
                      void $ CallBPPInternal.createFleetBookingInformation merchant createReq
                      -- QTicketBookingService.updateAssignmentById (Just response.assignmentId) ticketBookingService.id
                  )
                  ticketBookingServices

            -- checking here if blockExpiryTime is passed
            currentTimeWithBuffer <- (10000 +) <$> getCurrentTimestamp
            let windowTimePassed = maybe False (\expTime -> currentTimeWithBuffer > expTime) ticketBooking'.blockExpirationTime
            res <- withTimeWindowLocks [s.ticketServiceId | s <- ticketBookingServices, isJust s.startTime] $ do
              fits <- and <$> mapM parkingStillFits ticketBookingServices
              res' <-
                if not fits
                  then pure LockBookingFailed
                  else
                    if windowTimePassed
                      then tryInstantBooking personId ticketBookingServiceCategories
                      else do
                        case ticketBooking'.blockExpirationTime of
                          Just _ -> tryLockBooking personId ticketBookingServiceCategories
                          Nothing -> return (LockBookingSuccess Nothing)
              case res' of
                LockBookingSuccess _ -> do
                  QTicketBookingService.updateAllStatusByBookingId DTB.Confirmed ticketBooking'.id
                  QTB.updateStatusByShortId DTTB.Booked _shortId
                  scheduleStayEndReminders ticketBooking'
                LockBookingFailed -> pure ()
              pure res'
            case res of
              LockBookingSuccess _ -> do
                mapM_
                  ( \tbsc ->
                      whenJust tbsc.serviceCategoryId $ \serviceId ->
                        updateBookedAndBlockedSeats (Kernel.Types.Id.Id serviceId) tbsc ticketBooking'.visitDate
                  )
                  ticketBookingServiceCategories
              LockBookingFailed -> do
                intializeRefundProcess ticketBooking'.shortId (Just ticketBooking'.ticketPlaceId) totalRefundAmount merchantId ticketBooking'.merchantOperatingCityId (Just person.id.getId) person.clientSdkVersion
                QTB.updateStatusByShortId DTTB.RefundInitiated _shortId
                QTicketBookingService.updateAllStatusByBookingId DTB.Failed ticketBooking'.id
          when (status `elem` [Payment.AUTHENTICATION_FAILED, Payment.AUTHORIZATION_FAILED, Payment.JUSPAY_DECLINED]) $ do
            QTB.updateStatusByShortId DTTB.Failed _shortId
            QTicketBookingService.updateAllStatusByBookingId DTB.Failed ticketBooking'.id
            mapM_
              ( \tbsc ->
                  whenJust tbsc.serviceCategoryId $ \serviceId ->
                    updateBlockedSeats (Kernel.Types.Id.Id serviceId) tbsc ticketBooking'.visitDate
              )
              ticketBookingServiceCategories
        _ -> pure ()
  where
    updateBookedAndBlockedSeats :: Kernel.Types.Id.Id Domain.Types.ServiceCategory.ServiceCategory -> DTB.TicketBookingServiceCategory -> Data.Time.Calendar.Day -> Environment.Flow ()
    updateBookedAndBlockedSeats serviceCatId tbsc visitDate = do
      seatManagement <- QTSM.findByTicketServiceCategoryIdAndDate serviceCatId visitDate >>= fromMaybeM (TicketSeatManagementNotFound serviceCatId.getId (show visitDate))
      QTSM.updateBlockedSeats (seatManagement.blocked - tbsc.bookedSeats) serviceCatId visitDate
      QTSM.safeUpdateBookedSeats (seatManagement.booked + tbsc.bookedSeats) serviceCatId visitDate

    updateBlockedSeats :: Kernel.Types.Id.Id Domain.Types.ServiceCategory.ServiceCategory -> DTB.TicketBookingServiceCategory -> Data.Time.Calendar.Day -> Environment.Flow ()
    updateBlockedSeats serviceCatId tbsc visitDate = do
      seatManagement <- QTSM.findByTicketServiceCategoryIdAndDate serviceCatId visitDate >>= fromMaybeM (TicketSeatManagementNotFound serviceCatId.getId (show visitDate))
      QTSM.updateBlockedSeats (seatManagement.blocked - tbsc.bookedSeats) serviceCatId visitDate

-- Direct booking handler that supports both cash and online payments
postTicketPlacesDirectBook :: (Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person), Kernel.Types.Id.Id Domain.Types.Merchant.Merchant) -> Maybe Text -> Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace -> API.Types.UI.TicketService.DirectTicketBookingReq -> Environment.Flow API.Types.UI.TicketService.DirectTicketBookingResp
postTicketPlacesDirectBook (_mbPersonId, merchantId) mbRequestorId placeId req = do
  -- Find or create person using the same pattern as Registration.hs
  personId <- findOrCreatePersonForDirectBooking merchantId req

  -- Convert DirectTicketBookingReq to TicketBookingReq for reusing existing logic
  let ticketBookingReq =
        API.Types.UI.TicketService.TicketBookingReq
          { services = req.services,
            ticketSubPlaceId = req.ticketSubPlaceId,
            visitDate = req.visitDate
          }

  case req.paymentMethod of
    DTTB.CASH -> do
      -- For cash payment, create booking and immediately mark as booked
      ticketBooking <- createDirectBookingForCash (personId, merchantId) mbRequestorId placeId ticketBookingReq
      return $
        API.Types.UI.TicketService.DirectTicketBookingResp
          { bookingShortId = ticketBooking.shortId,
            bookingStatus = ticketBooking.status,
            orderResponse = Nothing,
            message = if ticketBooking.status == DTTB.Booked then "Booking confirmed successfully with cash payment" else "Booking failed: no space left for this booking"
          }
    DTTB.ONLINE -> do
      -- For online payment, use existing booking flow
      (createOrderResp, ticketBooking) <- bookTicketPlaceWithBooking (Just personId, merchantId) placeId ticketBookingReq
      return $
        API.Types.UI.TicketService.DirectTicketBookingResp
          { bookingShortId = ticketBooking.shortId,
            bookingStatus = DTTB.Pending,
            orderResponse = Just createOrderResp,
            message = "Booking created successfully. Please complete payment to confirm."
          }

-- Find or create person for direct booking, following Registration.hs patterns
findOrCreatePersonForDirectBooking ::
  Kernel.Types.Id.Id Domain.Types.Merchant.Merchant ->
  API.Types.UI.TicketService.DirectTicketBookingReq ->
  Environment.Flow (Kernel.Types.Id.Id Domain.Types.Person.Person)
findOrCreatePersonForDirectBooking merchantId req = do
  let countryCode = fromMaybe "+91" req.customerPhoneCountryCode
  mobileNumberHash <- getDbHash req.customerPhoneNumber

  -- Try to find existing person
  existingPerson <- PersonExtra.findByMobileNumberAndMerchantId countryCode mobileNumberHash merchantId
  case existingPerson of
    Just person -> return person.id
    Nothing -> do
      cloudType <- asks (.cloudType)
      -- Create new person using Registration.createPersonWithPhoneNumber pattern
      merchant <- CQM.findById merchantId >>= fromMaybeM (MerchantNotFound merchantId.getId)
      let authReq = buildAuthReqForDirectBooking req countryCode merchant
      person <- Registration.createPerson authReq Domain.Types.Person.MOBILENUMBER Nothing Nothing Nothing Nothing Nothing Nothing cloudType merchant Nothing Nothing
      return person.id

-- Build AuthReq for direct booking person creation
buildAuthReqForDirectBooking ::
  API.Types.UI.TicketService.DirectTicketBookingReq ->
  Text ->
  Domain.Types.Merchant.Merchant ->
  Registration.AuthReq
buildAuthReqForDirectBooking req countryCode merchant =
  Registration.AuthReq
    { mobileNumber = Just req.customerPhoneNumber,
      mobileCountryCode = Just countryCode,
      identifierType = Just Domain.Types.Person.MOBILENUMBER,
      merchantId = merchant.shortId,
      deviceToken = Nothing,
      notificationToken = Nothing,
      whatsappNotificationEnroll = Nothing,
      firstName = req.customerName <|> Just "User",
      middleName = Nothing,
      lastName = Nothing,
      email = Nothing,
      businessEmail = Nothing,
      language = Nothing,
      gender = Nothing,
      otpChannel = Nothing,
      registrationLat = Nothing,
      registrationLon = Nothing,
      enableOtpLessRide = Nothing,
      allowBlockedUserLogin = Nothing,
      isOperatorReq = Nothing,
      reuseToken = Nothing,
      operatorBadgeToken = Nothing,
      deviceSerialNumber = Nothing,
      vehicleType = Nothing
    }

-- Create a direct booking for cash payment, bypassing the normal payment flow
createDirectBookingForCash ::
  ((Kernel.Types.Id.Id Domain.Types.Person.Person), Kernel.Types.Id.Id Domain.Types.Merchant.Merchant) ->
  Maybe Text ->
  Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace ->
  API.Types.UI.TicketService.TicketBookingReq ->
  Environment.Flow DTTB.TicketBooking
createDirectBookingForCash (personId, merchantId) mbRequestorId placeId req = do
  void $ B.runInReplica $ QP.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  merchantOpCity <- bookingCityOfPlace merchantId personId placeId
  checkExtensionsOwnedBy personId req

  -- Setup seat management and block seats
  (timeWindowServiceIds, requestedUnitsCount) <- splitTimeWindowServices req
  forM_ (fst <$> requestedUnitsCount) (\svcCategoryId -> setupBlockMechanismNx svcCategoryId req.visitDate)

  blockResult <- blockSeats personId req.visitDate requestedUnitsCount
  mbBlockExpiryTime <- case blockResult of
    BlockFailed msg -> throwError (InvalidRequest msg)
    BlockSuccess expTime -> return expTime

  (ticketBooking, ticketBookingServices) <- withTimeWindowLocks timeWindowServiceIds $ do
    -- Create booking components
    ticketBookingId <- generateGUID
    (ticketBookingServices, peopleTicketQuantity) <- createBookingServices merchantOpCity.id ticketBookingId req merchantId

    -- Calculate totals
    (amount, bookedSeats, vendorSplits) <- calculateBookingTotals ticketBookingServices

    -- Create the booking with CASH payment method and PENDING status (will be updated after seat locking)
    ticketBooking <- createTicketBooking personId merchantOpCity.id ticketBookingId placeId req.ticketSubPlaceId amount bookedSeats vendorSplits mbBlockExpiryTime (Just peopleTicketQuantity) req.visitDate (Just DTTB.CASH) merchantId mbRequestorId

    -- Persist booking and services with PENDING status initially
    QTicketBookingService.createMany ticketBookingServices
    QTB.create ticketBooking
    pure (ticketBooking, ticketBookingServices)

  -- Handle BPP fleet assignment if required
  handleFleetAssignmentForCash placeId ticketBookingServices ticketBooking personId merchantId req

  -- Complete seat booking process and update statuses based on result
  completeSeatBookingProcessWithStatusUpdate personId ticketBooking ticketBookingServices mbBlockExpiryTime req.visitDate

  -- Return the booking with updated status (Booked on success, Failed on failure)
  updatedTicketBooking <- QTB.findById ticketBooking.id >>= fromMaybeM (InternalError "Failed to retrieve updated booking")
  return updatedTicketBooking
  where
    createBookingServices merchantOpCityId bookingId bookingReq merchantId' = do
      servicesWithQuantity <- mapM (\service -> createTicketBookingService merchantOpCityId bookingId bookingReq.visitDate service merchantId') bookingReq.services
      let (services, quantityActions) = unzip servicesWithQuantity
      quantities <- sequence quantityActions
      return (services, concat quantities)

    calculateBookingTotals services = do
      amount <- withCurrencyCheckingList (services <&> (.amount)) $ \mbCurrency amounts ->
        mkPrice mbCurrency $ sum amounts
      let bookedSeats = sum $ services <&> (.bookedSeats)
          vendorSplits = accumulateVendorSplits (services <&> (.vendorSplitDetails))
      return (amount, bookedSeats, vendorSplits)

    handleFleetAssignmentForCash placeId' services booking personId' merchantId' bookingReq = do
      ticketPlace <- QTicketPlace.findById placeId' >>= fromMaybeM (TicketPlaceNotFound placeId'.getId)
      when (ticketPlace.assignTicketToBpp) $ do
        merchant <- CQM.findById merchantId' >>= fromMaybeM (MerchantNotFound merchantId'.getId)
        person <- QP.findById personId' >>= fromMaybeM (PersonNotFound personId'.getId)
        mobileNumber <- mapM decrypt person.mobileNumber
        let customerName = person.firstName <> ((" " <>) <$> person.lastName)
        mapM_ (createFleetAssignment merchant ticketPlace booking personId' bookingReq mobileNumber customerName) services
      where
        createFleetAssignment merchant ticketPlace booking' personId'' bookingReq' mobileNumber customerName service = do
          let createReq =
                CallBPPInternal.CreateFleetBookingInformationReq
                  { bookingId = booking'.id.getId,
                    serviceId = service.id.getId,
                    placeName = Just ticketPlace.name,
                    serviceName = Nothing,
                    personId = Just personId''.getId,
                    amount = Just service.amount.amount,
                    visitDate = Just bookingReq'.visitDate,
                    bookedSeats = Just service.bookedSeats,
                    ticketBookingShortId = booking'.shortId.getShortId,
                    ticketBookingServiceShortId = service.shortId.getShortId,
                    status = Just "NEW",
                    ticketPlaceId = Just ticketPlace.id.getId,
                    paymentMethod = Just "CASH",
                    customerMobileNumber = mobileNumber,
                    customerName = customerName
                  }
          void $ CallBPPInternal.createFleetBookingInformation merchant createReq
    -- QTicketBookingService.updateAssignmentById (Just response.assignmentId) service.id

    completeSeatBookingProcessWithStatusUpdate personId' ticketBooking ticketBookingServices mbBlockExpiry visitDate = do
      -- Get booking service categories for seat management
      serviceCategories <- mapM (\s -> QTBSC.findAllByTicketBookingServiceId s.id) (seatRows ticketBookingServices)
      let allServiceCategories = concat serviceCategories

      -- Try to lock the booking
      currentTimeWithBuffer <- (10000 +) <$> getCurrentTimestamp
      let windowTimePassed = maybe False (\expTime -> currentTimeWithBuffer > expTime) mbBlockExpiry

      lockResult <-
        if windowTimePassed
          then tryInstantBooking personId' allServiceCategories
          else case mbBlockExpiry of
            Just _ -> tryLockBooking personId' allServiceCategories
            Nothing -> return (LockBookingSuccess Nothing)

      case lockResult of
        LockBookingSuccess _ -> do
          -- Update seat management
          mapM_
            ( \tbsc -> whenJust tbsc.serviceCategoryId $ \serviceId ->
                updateBookedAndBlockedSeats (Kernel.Types.Id.Id serviceId) tbsc visitDate
            )
            allServiceCategories
          -- Update service statuses, then the booking, to success
          QTicketBookingService.updateAllStatusByBookingId DTB.Confirmed ticketBooking.id
          QTB.updateStatusByShortId DTTB.Booked ticketBooking.shortId
          scheduleStayEndReminders ticketBooking
        LockBookingFailed -> do
          -- Update booking and service statuses to failed using correct shortId
          QTB.updateStatusByShortId DTTB.Failed ticketBooking.shortId
          QTicketBookingService.updateAllStatusByBookingId DTB.Failed ticketBooking.id
          throwError $ InvalidRequest "Failed to complete booking due to seat unavailability"

    updateBookedAndBlockedSeats serviceCatId tbsc visitDate = do
      seatManagement <- QTSM.findByTicketServiceCategoryIdAndDate serviceCatId visitDate >>= fromMaybeM (TicketSeatManagementNotFound serviceCatId.getId (show visitDate))
      QTSM.updateBlockedSeats (seatManagement.blocked - tbsc.bookedSeats) serviceCatId visitDate
      QTSM.safeUpdateBookedSeats (seatManagement.booked + tbsc.bookedSeats) serviceCatId visitDate

-- Cash collection handler that mimics the success flow of getTicketBookingsStatus
postTicketBookingsCashCollect :: (Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person), Kernel.Types.Id.Id Domain.Types.Merchant.Merchant) -> Kernel.Types.Id.ShortId Domain.Types.TicketBooking.TicketBooking -> Environment.Flow Kernel.Types.APISuccess.APISuccess
postTicketBookingsCashCollect (mbPersonId, merchantId) _shortId@(Kernel.Types.Id.ShortId shortId) = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  person <- QP.findById personId >>= fromMaybeM (InvalidRequest "Person not found")
  ticketBooking' <- QTB.findByShortId (Kernel.Types.Id.ShortId shortId) >>= fromMaybeM (TicketBookingNotFound shortId)

  -- Check if booking is in pending state
  unless (ticketBooking'.status == DTTB.Pending) $
    throwError (InvalidRequest "Booking is not in pending state for cash collection")

  ticketBookingServices <- QTicketBookingService.findAllByBookingId ticketBooking'.id
  tBookingServiceCats <- mapM (\tBookingS -> QTBSC.findAllByTicketBookingServiceId tBookingS.id) (seatRows ticketBookingServices)
  let ticketBookingServiceCategories = concat tBookingServiceCats

  -- Get ticket place for assignment logic
  ticketPlace <-
    QTicketPlace.findById ticketBooking'.ticketPlaceId
      >>= fromMaybeM
        (TicketPlaceNotFound ticketBooking'.ticketPlaceId.getId)
  when (isParkingPlace ticketPlace) $ throwError parkingOnlyViaCluster
  -- Update vehicle assignment with assigned status and fleet owner (same as payment success flow)
  when (ticketPlace.assignTicketToBpp) $ do
    merchant <- CQM.findById merchantId >>= fromMaybeM (MerchantNotFound merchantId.getId)
    mobileNumber <- mapM decrypt person.mobileNumber
    let customerName = person.firstName <> ((" " <>) <$> person.lastName)
    mapM_
      ( \ticketBookingService -> do
          let createReq =
                CallBPPInternal.CreateFleetBookingInformationReq
                  { bookingId = ticketBooking'.id.getId,
                    serviceId = ticketBookingService.id.getId,
                    placeName = Just ticketPlace.name,
                    serviceName = Nothing,
                    personId = Just ticketBooking'.personId.getId,
                    amount = Just ticketBookingService.amount.amount,
                    visitDate = Just ticketBooking'.visitDate,
                    bookedSeats = Just ticketBookingService.bookedSeats,
                    ticketBookingShortId = ticketBooking'.shortId.getShortId,
                    ticketBookingServiceShortId = ticketBookingService.shortId.getShortId,
                    status = Just "NEW",
                    ticketPlaceId = Just ticketPlace.id.getId,
                    paymentMethod = Just "CASH",
                    customerMobileNumber = mobileNumber,
                    customerName = customerName
                  }
          void $ CallBPPInternal.createFleetBookingInformation merchant createReq
          -- QTicketBookingService.updateAssignmentById (Just response.assignmentId) ticketBookingService.id
      )
      ticketBookingServices

  -- Try to complete the booking (same logic as payment success)
  currentTimeWithBuffer <- (10000 +) <$> getCurrentTimestamp
  let windowTimePassed = maybe False (\expTime -> currentTimeWithBuffer > expTime) ticketBooking'.blockExpirationTime
  res <-
    if windowTimePassed
      then tryInstantBooking personId ticketBookingServiceCategories
      else do
        case ticketBooking'.blockExpirationTime of
          Just _ -> tryLockBooking personId ticketBookingServiceCategories
          Nothing -> return (LockBookingSuccess Nothing)

  case res of
    LockBookingSuccess _ -> do
      QTB.updateStatusByShortId DTTB.Booked _shortId
      QTicketBookingService.updateAllStatusByBookingId DTB.Confirmed ticketBooking'.id
      QTB.updatePaymentMethodByShortId (Just DTTB.CASH) _shortId
      scheduleStayEndReminders ticketBooking'
      mapM_
        ( \tbsc ->
            whenJust tbsc.serviceCategoryId $ \serviceId ->
              updateBookedAndBlockedSeats (Kernel.Types.Id.Id serviceId) tbsc ticketBooking'.visitDate
        )
        ticketBookingServiceCategories
    LockBookingFailed -> do
      -- If booking fails, mark as failed
      QTB.updateStatusByShortId DTTB.Failed _shortId
      QTicketBookingService.updateAllStatusByBookingId DTB.Failed ticketBooking'.id
      mapM_
        ( \tbsc ->
            whenJust tbsc.serviceCategoryId $ \serviceId ->
              updateBlockedSeats (Kernel.Types.Id.Id serviceId) tbsc ticketBooking'.visitDate
        )
        ticketBookingServiceCategories

  return Kernel.Types.APISuccess.Success
  where
    updateBookedAndBlockedSeats :: Kernel.Types.Id.Id Domain.Types.ServiceCategory.ServiceCategory -> DTB.TicketBookingServiceCategory -> Data.Time.Calendar.Day -> Environment.Flow ()
    updateBookedAndBlockedSeats serviceCatId tbsc visitDate = do
      seatManagement <- QTSM.findByTicketServiceCategoryIdAndDate serviceCatId visitDate >>= fromMaybeM (TicketSeatManagementNotFound serviceCatId.getId (show visitDate))
      QTSM.updateBlockedSeats (seatManagement.blocked - tbsc.bookedSeats) serviceCatId visitDate
      QTSM.safeUpdateBookedSeats (seatManagement.booked + tbsc.bookedSeats) serviceCatId visitDate

    updateBlockedSeats :: Kernel.Types.Id.Id Domain.Types.ServiceCategory.ServiceCategory -> DTB.TicketBookingServiceCategory -> Data.Time.Calendar.Day -> Environment.Flow ()
    updateBlockedSeats serviceCatId tbsc visitDate = do
      seatManagement <- QTSM.findByTicketServiceCategoryIdAndDate serviceCatId visitDate >>= fromMaybeM (TicketSeatManagementNotFound serviceCatId.getId (show visitDate))
      QTSM.updateBlockedSeats (seatManagement.blocked - tbsc.bookedSeats) serviceCatId visitDate

postTicketBookingsUpdateSeats :: (Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person), Kernel.Types.Id.Id Domain.Types.Merchant.Merchant) -> API.Types.UI.TicketService.TicketBookingUpdateSeatsReq -> Environment.Flow Kernel.Types.APISuccess.APISuccess
postTicketBookingsUpdateSeats (mbPersonId, _) TicketBookingUpdateSeatsReq {..} = do
  ticketDashboardOnly mbPersonId
  -- TODO: Here we need to make redis compatible update
  mbSeatM <- QTSM.findByTicketServiceCategoryIdAndDate categoryId date
  tBookingSC <- QSC.findById categoryId >>= fromMaybeM (InvalidRequest "TicketBookingServiceCategory not found")
  when (isNothing mbSeatM) $ do
    seatId <- generateGUID
    now <- getCurrentTime
    let seatM =
          Domain.Types.SeatManagement.SeatManagement
            { id = seatId,
              ticketServiceCategoryId = categoryId,
              date = date,
              blocked = 0,
              booked = 0,
              maxCapacity = tBookingSC.availableSeats,
              merchantId = Nothing,
              merchantOperatingCityId = Nothing,
              createdAt = now,
              updatedAt = now
            }
    QTSM.create seatM
  setupBlockMechanismNx categoryId date
  tryChangeBookedSeats categoryId updatedBookedSeats date
  pure Kernel.Types.APISuccess.Success

postTicketServiceCancel :: (Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person), Kernel.Types.Id.Id Domain.Types.Merchant.Merchant) -> API.Types.UI.TicketService.TicketServiceCancelReq -> Environment.Flow Kernel.Types.APISuccess.APISuccess
postTicketServiceCancel (mbPersonId, merchantId) req = do
  ticketDashboardOnly mbPersonId
  now <- getCurrentTime
  bHoursRes <- QBH.findById req.businessHourId >>= fromMaybeM (BusinessHourNotFound req.businessHourId.getId)
  fork "cancel and refund:" $ do
    isLockAcquired <- tryMerchantTicketCancellationLock req.businessHourId req.date req.ticketServiceCategoryId
    unless isLockAcquired $ throwError $ InvalidRequest "This Service Category Ticket cancellation is already in progress"
    preventFutureTicketBookingServiceStatus req.date req.description Domain.Types.SpecialOccasion.Closed req.ticketServiceCategoryId merchantId

    ticketBookingServices <- QTicketBookingService.findByVisitDateAndStatusAndServiceIdAndBtype (Just req.date) DTB.Confirmed req.ticketServiceId bHoursRes.btype (Just now)
    let tickekBookingServiceMap = Map.fromList $ (\tbs -> (tbs.id, tbs)) <$> ticketBookingServices

    ticketBookings <- QTB.findByIds $ (.ticketBookingId) <$> ticketBookingServices
    let ticketBookingMap = Map.fromList $ (\tb -> (tb.id, tb)) <$> ticketBookings

    ticketBookingServiceCategory <- QTBSC.findAllByServiceCategoryIdDateAndBtype (Just req.ticketServiceCategoryId.getId) (Just req.date) (Just bHoursRes.btype)

    let personIds = foldr (\tbs personIds' -> maybe personIds' (\tb -> tb.personId : personIds') (Map.lookup tbs.ticketBookingId ticketBookingMap)) [] ticketBookingServices
    person <- PersonExtra.findAllByIds personIds
    let personMap = Map.fromList $ (\per -> (per.id, per)) <$> person

    refundAndNotificationCalls <- mapM (cancelAndRefundConfirmedBookingService personMap tickekBookingServiceMap ticketBookingMap) ticketBookingServiceCategory
    fork "refund api calls" $ mapM_ fst refundAndNotificationCalls
    fork "notification api calls" $ mapM_ snd refundAndNotificationCalls

  pure Kernel.Types.APISuccess.Success
  where
    preventFutureTicketBookingServiceStatus :: Data.Time.Calendar.Day -> Maybe Text -> Domain.Types.SpecialOccasion.SpecialDayType -> Kernel.Types.Id.Id Domain.Types.ServiceCategory.ServiceCategory -> Kernel.Types.Id.Id Domain.Types.Merchant.Merchant -> Environment.Flow ()
    preventFutureTicketBookingServiceStatus visitDate cancelDescription specialDayType serviceCategoryId mId = do
      QTSM.updateBookedAndBlockedSeats 0 0 serviceCategoryId visitDate
      mbSplOccasion <- QSO.findBySplDayAndEntityIdAndDate Domain.Types.SpecialOccasion.Closed serviceCategoryId.getId (Just visitDate)
      case mbSplOccasion of
        Nothing -> mkSpecialOccasionEntry req.businessHourId (Just visitDate) cancelDescription serviceCategoryId specialDayType (Just mId)
        Just splOccasion -> unless (elem req.businessHourId splOccasion.businessHours) $ QSO.updateBusinessHoursById (splOccasion.businessHours ++ [req.businessHourId]) splOccasion.id

    mkSpecialOccasionEntry :: Kernel.Types.Id.Id Domain.Types.BusinessHour.BusinessHour -> Maybe Data.Time.Calendar.Day -> Maybe Text -> Kernel.Types.Id.Id Domain.Types.ServiceCategory.ServiceCategory -> Domain.Types.SpecialOccasion.SpecialDayType -> Maybe (Kernel.Types.Id.Id Domain.Types.Merchant.Merchant) -> Environment.Flow ()
    mkSpecialOccasionEntry bHourId date description serviceCategoryId specialDayType mbMerchantId = do
      splOccasionId <- generateGUID
      now <- getCurrentTime
      let splOccasionEntry =
            Domain.Types.SpecialOccasion.SpecialOccasion
              { businessHours = [bHourId],
                date = date,
                dayOfWeek = Nothing,
                description = description,
                entityId = serviceCategoryId.getId,
                id = splOccasionId,
                specialDayType = specialDayType,
                merchantId = mbMerchantId,
                merchantOperatingCityId = Nothing,
                name = Nothing,
                placeId = Nothing,
                createdAt = now,
                updatedAt = now
              }
      QSO.create splOccasionEntry

    cancelAndRefundConfirmedBookingService :: PersonMap -> TicketBookingServiceMap -> TicketBookingMap -> DTB.TicketBookingServiceCategory -> Environment.Flow (Environment.Flow (), Environment.Flow ())
    cancelAndRefundConfirmedBookingService personMap ticketBookingServiceMap ticketBookingMap tbServiceCategory = do
      let ticketBookingService' = Map.lookup tbServiceCategory.ticketBookingServiceId ticketBookingServiceMap
          ticketBooking' = ticketBookingService' >>= (\tbs -> Map.lookup tbs.ticketBookingId ticketBookingMap)

      case (ticketBooking', ticketBookingService') of
        (Just ticketBooking, Just ticketBookingService) -> do
          let refundAmount = tbServiceCategory.amount.amount - fromMaybe (HighPrecMoney 0) tbServiceCategory.amountToRefund -- should we refund all amount if user had cancelled some ticket then merchant had cancelled whole category
          void $ QTBSC.updateCancellationDetailsById (Just tbServiceCategory.bookedSeats) (Just tbServiceCategory.amount.amount) (Just DTB.Merchant) tbServiceCategory.id
          updateStatusForBooking ticketBooking ticketBookingService tbServiceCategory.bookedSeats
          case Map.lookup ticketBooking.personId personMap of
            Just person -> do
              let refundCall = when (refundAmount > 0) $ intializeRefundProcess ticketBooking.shortId (Just ticketBooking.ticketPlaceId) refundAmount person.merchantId person.merchantOperatingCityId (Just person.id.getId) person.clientSdkVersion
              let notificationCall = Notifications.notifyTicketCancelled ticketBooking.id.getId tbServiceCategory.name person
              pure (refundCall, notificationCall)
            Nothing -> pure (unit, unit)
        (_, _) -> pure (unit, unit)
      where
        unit = pure ()
        updateStatusForBooking :: DTTB.TicketBooking -> DTB.TicketBookingService -> Int -> Environment.Flow ()
        updateStatusForBooking ticketBooking ticketBookingService cancelledSeats = do
          let tbsCancelledSeats = fromMaybe 0 ticketBookingService.cancelledSeats + cancelledSeats
          let updateTicketBookingServiceStatus = if tbsCancelledSeats == ticketBookingService.bookedSeats then DTB.Cancelled else ticketBookingService.status
          QTicketBookingService.updateStatusAndCancelledSeatsById updateTicketBookingServiceStatus (Just tbsCancelledSeats) ticketBookingService.id
          let tbCancelledSeats = fromMaybe 0 ticketBooking.cancelledSeats + cancelledSeats
          let updateTicketBookingStatus = if tbCancelledSeats == ticketBooking.bookedSeats then DTTB.Cancelled else ticketBooking.status
          QTB.updateStatusAndCancelledSeatsById updateTicketBookingStatus (Just tbCancelledSeats) ticketBooking.id

    _sendSms :: Domain.Types.Person.Person -> Text -> Environment.Flow ()
    _sendSms person categoryName = do
      mobileNumber <- mapM decrypt person.mobileNumber
      let countryCode = fromMaybe "+91" person.mobileCountryCode
          merchantOperatingCityId = person.merchantOperatingCityId
      case mobileNumber of
        Just mNumber -> do
          let phoneNumber = countryCode <> mNumber
          buildSmsReq <- MessageBuilder.buildTicketBookingCancelled merchantOperatingCityId person.language $ MessageBuilder.BuildTicketBookingCancelledMessageReq {personName = fromMaybe "" person.firstName, categoryName = categoryName}
          Sms.sendSMS person.merchantId merchantOperatingCityId (buildSmsReq phoneNumber)
            >>= Sms.checkSmsResult
        _ -> logDebug $ "Could n't send Ticket Booking Cancellation SMS : " <> person.id.getId

postTicketBookingCancel :: (Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person), Kernel.Types.Id.Id Domain.Types.Merchant.Merchant) -> API.Types.UI.TicketService.TicketBookingCancelReq -> Environment.Flow Kernel.Types.APISuccess.APISuccess
postTicketBookingCancel (mbPersonId, merchantId) req = do
  let lockKeys = makeUserLockKeyTuple req
  personId <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  person <- QP.findById personId >>= fromMaybeM (InvalidRequest "Person not found")
  executeNLockOperations lockKeys $ do
    ticketBooking <- QTB.findByShortId req.ticketBookingShortId >>= fromMaybeM (TicketBookingNotFound req.ticketBookingShortId.getShortId)
    -- Only the rider who booked may cancel; anyone else sees the booking as missing.
    unless (ticketBooking.personId == personId) $ throwError (TicketBookingNotFound req.ticketBookingShortId.getShortId)
    ticketBookingServices <- QTicketBookingService.findByShortIds $ (.shortId) <$> req.ticketBookingServices
    ticketService <- QTicketService.findByIds $ (.ticketServiceId) <$> ticketBookingServices
    ticketBookingServiceCategory <- QTBSC.findByIds $ concatMap (\serviceReq -> (.id) <$> serviceReq.serviceCategory) req.ticketBookingServices
    ticketBookingPeopleCategory <- QTBPC.findByIds $ concatMap (\serviceReq -> concatMap (\serviceCategory -> (.id) <$> serviceCategory.peopleCategory) serviceReq.serviceCategory) req.ticketBookingServices
    let ticketBookingServiceMap = Map.fromList $ (\tbs -> (tbs.shortId, tbs)) <$> ticketBookingServices
    let ticketServiceMap = Map.fromList $ (\ts -> (ts.id, ts)) <$> ticketService
    let ticketBookingServiceCategoryMap = Map.fromList $ (\tbsc -> (tbsc.id, tbsc)) <$> ticketBookingServiceCategory
    let ticketBookingPeopleCategoryMap = Map.fromList $ (\tbpc -> (tbpc.id, tbpc)) <$> ticketBookingPeopleCategory
    validationResp <- validateCancellationRequest ticketBooking req ticketBookingServiceMap ticketServiceMap ticketBookingServiceCategoryMap ticketBookingPeopleCategoryMap

    resp <- mapM (cancelTicketBookingService ticketBooking) validationResp.cancelledServices
    let totalRefundAmount = sum $ fst <$> resp
    let totalNoOfCancelledSeats = sum (snd <$> resp) + fromMaybe 0 ticketBooking.cancelledSeats
    let status = if totalNoOfCancelledSeats == ticketBooking.bookedSeats then DTTB.Cancelled else ticketBooking.status

    QTB.updateStatusAndCancelledSeatsById status (Just totalNoOfCancelledSeats) ticketBooking.id

    when (totalRefundAmount > 0) $ intializeRefundProcess ticketBooking.shortId (Just ticketBooking.ticketPlaceId) totalRefundAmount merchantId ticketBooking.merchantOperatingCityId (Just person.id.getId) person.clientSdkVersion

  pure Kernel.Types.APISuccess.Success
  where
    makeUserLockKeyTuple :: API.Types.UI.TicketService.TicketBookingCancelReq -> [(Kernel.Types.Id.Id Domain.Types.BusinessHour.BusinessHour, Data.Time.Calendar.Day, Kernel.Types.Id.Id Domain.Types.ServiceCategory.ServiceCategory)]
    makeUserLockKeyTuple req' = concatMap (\serviceReq -> (\category -> (serviceReq.businessHourId, category.visitDate, category.serviceCategoryId)) <$> serviceReq.serviceCategory) req'.ticketBookingServices

    executeNLockOperations :: [(Kernel.Types.Id.Id Domain.Types.BusinessHour.BusinessHour, Data.Time.Calendar.Day, Kernel.Types.Id.Id Domain.Types.ServiceCategory.ServiceCategory)] -> Environment.Flow () -> Environment.Flow ()
    executeNLockOperations [] cancelAndRefundOperation = cancelAndRefundOperation
    executeNLockOperations ((businessHourId, visitDate, serviceCategoryId) : lockKeys) cancelAndRefundOperation = do
      tryUserTicketCancellationLock businessHourId visitDate serviceCategoryId $
        executeNLockOperations lockKeys cancelAndRefundOperation

    validateCancellationRequest :: DTTB.TicketBooking -> API.Types.UI.TicketService.TicketBookingCancelReq -> TicketBookingServiceShortIdMap -> TicketServiceMap -> TicketBookingServiceCategoryMap -> TicketBookingPeopleCategoryMap -> Environment.Flow CancellationInfo
    validateCancellationRequest tb req' ticketBookingServiceMap ticketServiceMap ticketBookingCategoryMap ticketBookingPeopleCategoryMap = do
      unless (tb.status == DTTB.Booked) $
        throwError $ TicketBookingNotConfirmed (tb.shortId.getShortId)
      cancelledServices <- forM (req'.ticketBookingServices) $ \tbServiceReq -> do
        validateTicketBookingService tb tbServiceReq ticketBookingServiceMap ticketServiceMap ticketBookingCategoryMap ticketBookingPeopleCategoryMap
      return $ CancellationInfo {ticketbooking = tb, cancelledServices = cancelledServices}

    validateTicketBookingService :: DTTB.TicketBooking -> API.Types.UI.TicketService.TicketBookingServiceCancelReq -> TicketBookingServiceShortIdMap -> TicketServiceMap -> TicketBookingServiceCategoryMap -> TicketBookingPeopleCategoryMap -> Environment.Flow ServiceCancellationInfo
    validateTicketBookingService tb tbServiceReq ticketBookingServiceMap ticketServiceMap ticketBookingCategoryMap ticketBookingPeopleCategoryMap = do
      currentTime <- getCurrentTime
      tbService <- fromMaybeM (TicketBookingServiceNotFound (tbServiceReq.shortId.getShortId)) (Map.lookup (tbServiceReq.shortId) ticketBookingServiceMap)
      ticketService <- fromMaybeM (TicketBookingServiceNotFound (tbServiceReq.shortId.getShortId)) (Map.lookup tbService.ticketServiceId ticketServiceMap)

      unless (tbService.ticketBookingId == tb.id) $
        throwError $ InvalidRequest "The ticket booking service does not belong to this booking."
      when (ticketService.bookingMode == Domain.Types.TicketService.TimeWindow) $
        throwError $ InvalidRequest "Parking bookings cannot be cancelled; stop the stay instead"
      unless (tbService.status == DTB.Confirmed && ticketService.allowCancellation) $
        throwError $ InvalidRequest "Ticket Cancellation Not allowed"
      unless (maybe True (currentTime <) tbService.expiryDate) $
        throwError $ InvalidRequest "Ticket Cancellation Expired"
      cancelledServiceCategories <- forM (tbServiceReq.serviceCategory) $ \serviceCategoryReq -> do
        validateTicketBookingServiceCategory tbService serviceCategoryReq ticketBookingCategoryMap ticketBookingPeopleCategoryMap
      return $ ServiceCancellationInfo {cancelledService = tbService, cancelledServiceCategories}

    validateTicketBookingServiceCategory :: DTB.TicketBookingService -> API.Types.UI.TicketService.TicketBookingServiceCategoryCancelReq -> TicketBookingServiceCategoryMap -> TicketBookingPeopleCategoryMap -> Environment.Flow CategoryCancellationInfo
    validateTicketBookingServiceCategory tbService serviceCategoryReq ticketBookingCategoryMap ticketBookingPeopleCategoryMap = do
      tbCategory <- fromMaybeM (ServiceCategoryNotFound serviceCategoryReq.id.getId) (Map.lookup (serviceCategoryReq.id) ticketBookingCategoryMap)
      businessHourId <- fromMaybeM (BusinessHourNotFound "Business Hour Not Found") tbService.bHourId
      serviceCategoryId <- pure tbCategory.serviceCategoryId >>= fromMaybeM (ServiceCategoryNotFound $ "Service Category not present in " <> tbCategory.id.getId)
      unless (tbCategory.ticketBookingServiceId == tbService.id) $
        throwError $ InvalidRequest "The ticket booking service category does not belong to this service."
      when (isJust tbCategory.eventCancelledBy) $
        throwError $ InvalidRequest "Event is already cancelled"
      cancelledPeopleCategories <- forM (serviceCategoryReq.peopleCategory) $ \peopleCategory -> do
        validateTicketBookingPeopleCategory tbCategory peopleCategory ticketBookingPeopleCategoryMap
      return $ CategoryCancellationInfo {cancelledCategory = tbCategory, cancelledPeopleCategories, businessHourId = businessHourId, serviceCategoryId = Kernel.Types.Id.Id serviceCategoryId}

    validateTicketBookingPeopleCategory :: DTB.TicketBookingServiceCategory -> API.Types.UI.TicketService.TicketBookingServicePeopleCategoryCancelReq -> TicketBookingPeopleCategoryMap -> Environment.Flow PeopleCategoryCancellationInfo
    validateTicketBookingPeopleCategory tbCategory peopleCategory ticketBookingPeopleCategoryMap = do
      tbPeopleCategory <- fromMaybeM (PeopleCategoryNotFound peopleCategory.id.getId) (Map.lookup peopleCategory.id ticketBookingPeopleCategoryMap)
      unless (tbPeopleCategory.ticketBookingServiceCategoryId == tbCategory.id) $
        throwError $ InvalidRequest "The ticket booking service people category does not belong to this service category."
      when (tbPeopleCategory.numberOfUnits - fromMaybe 0 tbPeopleCategory.numberOfUnitsCancelled < peopleCategory.quantity) $
        throwError $ InvalidRequest "Invalid Quantity"
      when (peopleCategory.quantity <= 0) $
        throwError $ InvalidRequest "Invalid Quantity"
      return $ PeopleCategoryCancellationInfo {cancelledPeopleCategory = tbPeopleCategory, cancelledQuantity = peopleCategory.quantity}

cancelTicketBookingService :: DTTB.TicketBooking -> ServiceCancellationInfo -> Environment.Flow (HighPrecMoney, Int)
cancelTicketBookingService ticketBooking ServiceCancellationInfo {..} = do
  let startTime = case cancelledService.btype of
        Domain.Types.BusinessHour.Slot time -> time
        Domain.Types.BusinessHour.Duration startTime' _ -> startTime'
  refundAmountAndCancelledSeatRes <- mapM (cancelTBServiceCategory ticketBooking.visitDate startTime) cancelledServiceCategories
  let totalRefundAmount = sum $ fst <$> refundAmountAndCancelledSeatRes
  let noOfCancelledSeats = sum $ snd <$> refundAmountAndCancelledSeatRes
  let tbsStatus = if (fromMaybe 0 cancelledService.cancelledSeats) + noOfCancelledSeats == cancelledService.bookedSeats then DTB.Cancelled else cancelledService.status
  QTicketBookingService.updateStatusAndCancelledSeatsById tbsStatus (Just $ (fromMaybe 0 cancelledService.cancelledSeats) + noOfCancelledSeats) cancelledService.id
  pure (totalRefundAmount, noOfCancelledSeats)

cancelTBServiceCategory :: Data.Time.Calendar.Day -> Kernel.Prelude.TimeOfDay -> CategoryCancellationInfo -> Environment.Flow (HighPrecMoney, Int)
cancelTBServiceCategory visitDate startTime CategoryCancellationInfo {..} = do
  resp <- mapM (cancelTBSPeopleCategory visitDate startTime) cancelledPeopleCategories
  let totalRefundAmount = sum $ fst <$> resp
      noOfCancelledSeats = sum $ snd <$> resp
      isEventCancelled = if cancelledCategory.bookedSeats - noOfCancelledSeats - (fromMaybe 0 cancelledCategory.cancelledSeats) == 0 then Just DTB.User else Nothing
  whenJust cancelledCategory.serviceCategoryId $ \id -> updateCancelledSeatsInSeatManagement (Kernel.Types.Id.Id id) noOfCancelledSeats visitDate

  QTBSC.updateCancellationDetailsById (Just $ noOfCancelledSeats + fromMaybe 0 cancelledCategory.cancelledSeats) (Just $ totalRefundAmount + fromMaybe 0 cancelledCategory.amountToRefund) isEventCancelled cancelledCategory.id

  pure (totalRefundAmount, noOfCancelledSeats)

cancelTBSPeopleCategory :: Data.Time.Calendar.Day -> Kernel.Prelude.TimeOfDay -> PeopleCategoryCancellationInfo -> Environment.Flow (HighPrecMoney, Int)
cancelTBSPeopleCategory visitDate startTime PeopleCategoryCancellationInfo {..} = do
  mbCancellationCharges <- case cancelledPeopleCategory.peopleCategoryId of
    Just peopleCategoryId -> do
      peopleCategory <- QPC.findServicePeopleCategoryById peopleCategoryId visitDate
      pure $ (.cancellationCharges) =<< peopleCategory
    Nothing -> pure Nothing
  cancellationCharge <- case mbCancellationCharges of
    Just cancellationCharges -> calculateCancellationChargesForPeopleCategory cancelledPeopleCategory cancelledQuantity cancellationCharges
    Nothing -> pure $ HighPrecMoney 0
  let amountToRefund = cancelledPeopleCategory.pricePerUnit.amount * fromIntegral cancelledQuantity - cancellationCharge

  QTBPC.updateTicketPeopleUnitsAndAmountById (Just $ cancelledQuantity + fromMaybe 0 cancelledPeopleCategory.numberOfUnitsCancelled) (Just $ amountToRefund + fromMaybe 0 cancelledPeopleCategory.amountToRefund) cancelledPeopleCategory.id
  pure (amountToRefund, cancelledQuantity)
  where
    calculateCancellationChargesForPeopleCategory :: DTB.TicketBookingPeopleCategory -> Int -> [Domain.Types.ServicePeopleCategory.CancellationCharge] -> Environment.Flow HighPrecMoney
    calculateCancellationChargesForPeopleCategory tBSPeopleCategory noOfTicketToCancel cancellationCharges' = do
      mbRiderConfig <- maybe (pure Nothing) (\mocId -> getConfig (RiderConfigDimensions {merchantOperatingCityId = mocId.getId}) Nothing) tBSPeopleCategory.merchantOperatingCityId
      let timeDiffFromUtc = maybe (Seconds 19800) (.timeDiffFromUtc) mbRiderConfig
      istCurrentTime <- getLocalCurrentTime timeDiffFromUtc
      let visitDateTime = UTCTime visitDate (timeOfDayToTime startTime)
          remainingSeconds = max 0 (Kernel.Prelude.roundToIntegral $ diffUTCTime visitDateTime istCurrentTime)

      case filter (\cancellationCharge -> cancellationCharge.time <= remainingSeconds) $ sortBy (comparing (.time)) cancellationCharges' of
        [] -> pure $ HighPrecMoney 0
        cChange -> case (Kernel.Prelude.last cChange).cancelCharge of
          Domain.Types.ServicePeopleCategory.FlatFee fee ->
            let chargeAmount = min fee (tBSPeopleCategory.pricePerUnit.amount)
             in pure $ chargeAmount * fromIntegral noOfTicketToCancel
          Domain.Types.ServicePeopleCategory.Percentage per ->
            let chargeAmount = (HighPrecMoney (toRational per) * tBSPeopleCategory.pricePerUnit.amount * fromIntegral noOfTicketToCancel) / 100
             in pure chargeAmount

updateCancelledSeatsInSeatManagement :: Kernel.Types.Id.Id Domain.Types.ServiceCategory.ServiceCategory -> Int -> Data.Time.Calendar.Day -> Environment.Flow ()
updateCancelledSeatsInSeatManagement categoryId noOfSeatsToCancel date = do
  mbSeatM <- QTSM.findByTicketServiceCategoryIdAndDate categoryId date
  whenJust mbSeatM $ \seatM -> QTSM.updateBookedSeats (max 0 $ seatM.booked - noOfSeatsToCancel) categoryId date

intializeRefundProcess :: Kernel.Types.Id.ShortId DTTB.TicketBooking -> Maybe $ Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace -> HighPrecMoney -> Kernel.Types.Id.Id Merchant.Merchant -> Kernel.Types.Id.Id MerchantOperatingCity.MerchantOperatingCity -> Maybe Text -> Maybe Version -> Environment.Flow ()
intializeRefundProcess ticketBookingShortId ticketPlaceId _amountToRefund personMerchantId personMerchantOperatingCityId mRoutingId mSdkVersion = do
  let createRefundCall = Payment.refundOrder personMerchantId personMerchantOperatingCityId ticketPlaceId Payment.Normal mRoutingId mSdkVersion
  let commonMerchantOperatingCityId = Kernel.Types.Id.cast @MerchantOperatingCity.MerchantOperatingCity @DPayment.MerchantOperatingCity personMerchantOperatingCityId
  void $ DPayment.createRefundService commonMerchantOperatingCityId (Kernel.Types.Id.ShortId ticketBookingShortId.getShortId) createRefundCall

tryUserTicketCancellationLock :: Kernel.Types.Id.Id Domain.Types.BusinessHour.BusinessHour -> Data.Time.Calendar.Day -> Kernel.Types.Id.Id Domain.Types.ServiceCategory.ServiceCategory -> Environment.Flow () -> Environment.Flow ()
tryUserTicketCancellationLock businessHourId date serviceCategoryId executeFunction = do
  isMerchantLockAcquired <- isMerchantTicketCancellationLock businessHourId date serviceCategoryId
  when isMerchantLockAcquired $ throwError $ InvalidRequest "Merchant is cancelling the service"
  Redis.whenWithLockRedis lockKey 10 executeFunction
  where
    lockKey = mkUserTicketBookingCancellationKey businessHourId date serviceCategoryId

tryMerchantTicketCancellationLock :: (Redis.HedisFlow m r) => Kernel.Types.Id.Id Domain.Types.BusinessHour.BusinessHour -> Data.Time.Calendar.Day -> Kernel.Types.Id.Id Domain.Types.ServiceCategory.ServiceCategory -> m Bool
tryMerchantTicketCancellationLock businessHourId date serviceCategoryId = do
  isUserLockAcquired <- isUserTicketCancellationLock businessHourId date serviceCategoryId
  when isUserLockAcquired $ throwError $ InvalidRequest "Some User Ticket cancellation is in progress, try again"
  Redis.tryLockRedis lockKey 10
  where
    lockKey = mkMerchantTicketBookingCancellationKey businessHourId date serviceCategoryId

isUserTicketCancellationLock :: (Redis.HedisFlow m r) => Kernel.Types.Id.Id Domain.Types.BusinessHour.BusinessHour -> Data.Time.Calendar.Day -> Kernel.Types.Id.Id Domain.Types.ServiceCategory.ServiceCategory -> m Bool
isUserTicketCancellationLock businessHourId date serviceCategoryId = do
  (\(val :: Maybe Bool) -> isJust val) <$> Redis.safeGet (mkUserTicketBookingCancellationKey businessHourId date serviceCategoryId)

isMerchantTicketCancellationLock :: (Redis.HedisFlow m r) => Kernel.Types.Id.Id Domain.Types.BusinessHour.BusinessHour -> Data.Time.Calendar.Day -> Kernel.Types.Id.Id Domain.Types.ServiceCategory.ServiceCategory -> m Bool
isMerchantTicketCancellationLock businessHourId date serviceCategoryId = do
  (\(val :: Maybe Bool) -> isJust val) <$> Redis.safeGet (mkMerchantTicketBookingCancellationKey businessHourId date serviceCategoryId)

mkMerchantTicketBookingCancellationKey :: Kernel.Types.Id.Id Domain.Types.BusinessHour.BusinessHour -> Data.Time.Calendar.Day -> Kernel.Types.Id.Id Domain.Types.ServiceCategory.ServiceCategory -> Text
mkMerchantTicketBookingCancellationKey businessHourId date serviceCategoryId =
  "Merchant:ticket:booking:cancel:-" <> businessHourId.getId <> "-" <> show date <> "-" <> serviceCategoryId.getId

mkUserTicketBookingCancellationKey :: Kernel.Types.Id.Id Domain.Types.BusinessHour.BusinessHour -> Data.Time.Calendar.Day -> Kernel.Types.Id.Id Domain.Types.ServiceCategory.ServiceCategory -> Text
mkUserTicketBookingCancellationKey businessHourId date serviceCategoryId =
  "User:ticket:booking:cancel:-" <> businessHourId.getId <> "-" <> show date <> "-" <> serviceCategoryId.getId

data BlockResult = BlockSuccess (Maybe Double) | BlockFailed Text deriving (Generic, Eq, Show, Read)

data LockBookingResult = LockBookingSuccess (Maybe RevertInfo) | LockBookingFailed deriving (Generic, Eq, Show, Read)

data RevertInfo = RevertInfo {revertKey :: Text, decrementBy :: Int} deriving (Generic, Eq, Show, Read)

tryChangeMaxCapacity :: Kernel.Types.Id.Id Domain.Types.ServiceCategory.ServiceCategory -> Int -> Data.Time.Calendar.Day -> Environment.Flow ()
tryChangeMaxCapacity categoryId newMaxCapacity visitDate = do
  mbAllowedMaxCapacity <- Redis.get (mkTicketServiceAllowedMaxCapacityKey categoryId visitDate)
  let oldMaxCapacity = fromMaybe 0 mbAllowedMaxCapacity
  let change = fromIntegral $ newMaxCapacity - oldMaxCapacity
  if change > 0
    then do
      _ <- Redis.incrby (mkTicketServiceAllowedMaxCapacityKey categoryId visitDate) change
      QTSM.updateMaxCapacity (Just newMaxCapacity) categoryId visitDate
    else do
      seatM <- QTSM.findByTicketServiceCategoryIdAndDate categoryId visitDate >>= fromMaybeM (InternalError "Seat Management not found during negative change")
      mbBookedCount <- Redis.get (mkTicketServiceCategoryBookedCountKey categoryId visitDate)
      let bookedCount = fromMaybe seatM.booked mbBookedCount
      blockedCount <- getBlockCountInWindow categoryId visitDate
      if blockedCount + bookedCount >= newMaxCapacity
        then do
          throwError $ InvalidRequest "Cannot decrease max capacity as there might be more blocked + booked seats than the new max capacity"
        else do
          res <- Redis.decrby (mkTicketServiceAllowedMaxCapacityKey categoryId visitDate) (abs change)
          -- fallback if booked + block > newMaxCapacity
          mbNewBookedSeats <- Redis.get (mkTicketServiceCategoryBookedCountKey categoryId visitDate)
          let newBookedSeats = fromMaybe seatM.booked mbNewBookedSeats
          newBlockedCount <- getBlockCountInWindow categoryId visitDate
          if newBookedSeats + newBlockedCount > fromIntegral res
            then do
              _ <- Redis.incrby (mkTicketServiceAllowedMaxCapacityKey categoryId visitDate) (abs change)
              throwError $ InvalidRequest "Cannot decrease max capacity as there might be more blocked + booked seats than the new max capacity"
            else do
              QTSM.updateMaxCapacity (Just newMaxCapacity) categoryId visitDate

getBlockCountInWindow :: Kernel.Types.Id.Id Domain.Types.ServiceCategory.ServiceCategory -> Data.Time.Calendar.Day -> Environment.Flow Int
getBlockCountInWindow categoryId visitDate = do
  now <- getCurrentTimestamp
  blockedSet <- Redis.zRangeByScore (mkTicketServiceCategoryBlockedSeatKey categoryId visitDate) (now - 300000) now
  return $ accumulateCount blockedSet
  where
    accumulateCount arr = sum $ map extractCount arr

tryChangeBookedSeats :: Kernel.Types.Id.Id Domain.Types.ServiceCategory.ServiceCategory -> Int -> Data.Time.Calendar.Day -> Environment.Flow ()
tryChangeBookedSeats categoryId newBookedSeats visitDate = do
  mbAllowedMaxCapacity <- Redis.get (mkTicketServiceAllowedMaxCapacityKey categoryId visitDate)
  seatM <- QTSM.findByTicketServiceCategoryIdAndDate categoryId visitDate >>= fromMaybeM (InternalError "Seat Management not found")
  let maxCapacity = fromMaybe (fromMaybe 0 seatM.maxCapacity) mbAllowedMaxCapacity
  if maxCapacity == 0
    then do
      QTSM.updateBookedSeats newBookedSeats categoryId visitDate
    else do
      bookedCount <- Redis.get (mkTicketServiceCategoryBookedCountKey categoryId visitDate)
      let change = fromIntegral $ newBookedSeats - fromMaybe seatM.booked bookedCount
      when (change < 0) $ throwError $ InvalidRequest "Invalid Operation, not allowed to decrease booked seats"
      blockedCount <- getBlockCountInWindow categoryId visitDate
      if newBookedSeats + blockedCount > maxCapacity
        then do
          throwError $ InvalidRequest "Cannot change max capacity as there might be more blocked + booked seats than the new max capacity"
        else do
          -- update and fallback
          res <- Redis.incrby (mkTicketServiceCategoryBookedCountKey categoryId visitDate) change
          if res > (fromIntegral maxCapacity)
            then do
              _ <- Redis.decrby (mkTicketServiceCategoryBookedCountKey categoryId visitDate) change
              throwError $ InvalidRequest "Cannot change max capacity as there might be more blocked + booked seats than the new max capacity"
            else do
              QTSM.safeUpdateBookedSeats newBookedSeats categoryId visitDate

tryBlockSeat :: Kernel.Types.Id.Id Domain.Types.Person.Person -> Data.Time.Calendar.Day -> (Kernel.Types.Id.Id Domain.Types.ServiceCategory.ServiceCategory, Int) -> Environment.Flow BlockResult
tryBlockSeat personId visitDate (categoryId, numberOfUnits) = withActiveRequestCounter tryBlockServiceCategory
  where
    blockSeat :: Environment.Flow BlockResult
    blockSeat = do
      now <- getCurrentTimestamp
      Redis.zAdd (mkTicketServiceCategoryBlockedSeatKey categoryId visitDate) [(now, mkBlockMember personId numberOfUnits)]
      return $ BlockSuccess (Just $ now + 300000)
    tryBlockServiceCategory :: Int -> Environment.Flow BlockResult
    tryBlockServiceCategory requestCount = do
      mbAllowedMaxCapacity :: Maybe Int <- Redis.get (mkTicketServiceAllowedMaxCapacityKey categoryId visitDate)
      case mbAllowedMaxCapacity of
        Just allowedMaxCapacity -> do
          bookedCount :: Int <- Redis.get (mkTicketServiceCategoryBookedCountKey categoryId visitDate) >>= fromMaybeM (InternalError $ "Booked Count not found for categoryId " <> show categoryId <> "on date " <> show visitDate)
          if (bookedCount + numberOfUnits > allowedMaxCapacity)
            then return (BlockFailed $ (if (allowedMaxCapacity - bookedCount) > 0 then "Only " <> show (allowedMaxCapacity - bookedCount) else "No") <> " tickets left")
            else do
              blockedCountInWindow <- getBlockCountInWindow categoryId visitDate
              bookedCount' :: Int <- Redis.get (mkTicketServiceCategoryBookedCountKey categoryId visitDate) >>= fromMaybeM (InternalError $ "Booked Count not found for categoryId " <> show categoryId <> "on date " <> show visitDate)
              if (bookedCount' + blockedCountInWindow + requestCount) > allowedMaxCapacity
                then withConflictResolverCounter $ \resolverCounter -> do
                  blockedCountInWindow' <- getBlockCountInWindow categoryId visitDate
                  if resolverCounter > (allowedMaxCapacity - bookedCount - blockedCountInWindow')
                    then return $ BlockFailed "All Tickets Blocked for now, try again after some time"
                    else blockSeat
                else blockSeat
        Nothing -> pure $ BlockSuccess Nothing

    withActiveRequestCounter :: (Int -> Environment.Flow a) -> Environment.Flow a
    withActiveRequestCounter action = do
      requestCount <- Redis.incrby (mkTicketServiceCategoryActiveBlockRequestKey categoryId visitDate) (fromIntegral numberOfUnits)
      res <- action (fromIntegral requestCount)
      _ <- Redis.decrby (mkTicketServiceCategoryActiveBlockRequestKey categoryId visitDate) (fromIntegral numberOfUnits)
      return res

    withConflictResolverCounter :: (Int -> Environment.Flow a) -> Environment.Flow a
    withConflictResolverCounter action = do
      conflictResolverCount <- Redis.incrby (mkTicketServiceCategoryConflictResolverKey categoryId visitDate) (fromIntegral numberOfUnits)
      res <- action (fromIntegral conflictResolverCount)
      _ <- Redis.decrby (mkTicketServiceCategoryConflictResolverKey categoryId visitDate) (fromIntegral numberOfUnits)
      return res

extractCount :: BS.ByteString -> Int
extractCount bs = case BS8.split ':' bs of
  [_personId, countBS] -> case BS8.readInt countBS of
    Just (count, _) -> count
    Nothing -> 0
  _ -> 0

calculateTotalRequestedUnits :: TicketBookingReq -> [(Kernel.Types.Id.Id Domain.Types.ServiceCategory.ServiceCategory, Int)]
calculateTotalRequestedUnits req = Map.toList $ Map.fromListWith (+) [(c.categoryId, sum (map (.numberOfUnits) c.peopleCategories)) | s <- req.services, c <- s.categories]

blockSeats :: Kernel.Types.Id.Id Domain.Types.Person.Person -> Data.Time.Calendar.Day -> [(Kernel.Types.Id.Id Domain.Types.ServiceCategory.ServiceCategory, Int)] -> Environment.Flow BlockResult
blockSeats personId visitDate requestedUnits = do
  res <- mapM (tryBlockSeat personId visitDate) requestedUnits
  let (failedBlocks, successfulBlocks) = partition (isBlockFailed . snd) (zip requestedUnits res)
  if null failedBlocks
    then do
      let blockExpiration = (fmap minimum . nonEmpty . catMaybes) [expiration | (_, BlockSuccess expiration) <- successfulBlocks]
      return $ BlockSuccess blockExpiration
    else do
      releaseBlock personId visitDate (map fst successfulBlocks)
      return $ BlockFailed (getErrorMessage $ snd <$> failedBlocks)
  where
    getErrorMessage failedBlocks = T.intercalate "\n" [msg | BlockFailed msg <- failedBlocks]

bookAndReleaseBlock :: Kernel.Types.Id.Id Domain.Types.Person.Person -> DTB.TicketBookingServiceCategory -> Environment.Flow LockBookingResult
bookAndReleaseBlock personId tbsc = withLogTag "Redis" $ do
  case (Kernel.Types.Id.Id <$> tbsc.serviceCategoryId, tbsc.visitDate) of
    (Just scId, Just date) -> do
      mbAllowedMaxCapacity :: Maybe Integer <- Redis.get (mkTicketServiceAllowedMaxCapacityKey scId date)
      case mbAllowedMaxCapacity of
        Just allowedMaxCapacity -> do
          res <- Redis.incrby (mkTicketServiceCategoryBookedCountKey scId date) (fromIntegral tbsc.bookedSeats)
          releaseBlock personId date [(scId, tbsc.bookedSeats)]
          if res > allowedMaxCapacity
            then do
              void $ Redis.decrby (mkTicketServiceCategoryBookedCountKey scId date) (fromIntegral tbsc.bookedSeats)
              return LockBookingFailed
            else do
              fork "Ticket Booking Garbage collection" $ garbageCollect scId date
              return $ LockBookingSuccess (Just $ RevertInfo (mkTicketServiceCategoryBookedCountKey scId date) tbsc.bookedSeats)
        Nothing -> return $ LockBookingSuccess Nothing
    _ -> return LockBookingFailed

tryLockBooking :: Kernel.Types.Id.Id Domain.Types.Person.Person -> [DTB.TicketBookingServiceCategory] -> Environment.Flow LockBookingResult
tryLockBooking personId tscs = do
  bookingResults <- mapM (bookAndReleaseBlock personId) tscs
  if any (== LockBookingFailed) bookingResults
    then do
      revertBookings (extractRevertInfo bookingResults)
      return LockBookingFailed
    else return (LockBookingSuccess Nothing)

isBlockFailed :: BlockResult -> Bool
isBlockFailed (BlockFailed _) = True
isBlockFailed _ = False

revertBookings :: [RevertInfo] -> Environment.Flow ()
revertBookings = mapM_ (\rInfo -> void $ Redis.decrby rInfo.revertKey (fromIntegral rInfo.decrementBy))

extractRevertInfo :: [LockBookingResult] -> [RevertInfo]
extractRevertInfo =
  catMaybes
    . map
      ( \case
          LockBookingFailed -> Nothing
          LockBookingSuccess rinfo -> rinfo
      )

garbageCollect :: Kernel.Types.Id.Id Domain.Types.ServiceCategory.ServiceCategory -> Data.Time.Calendar.Day -> Environment.Flow ()
garbageCollect scId date = do
  now <- getCurrentTimestamp
  void $ Redis.zRemRangeByScore (mkTicketServiceCategoryBlockedSeatKey scId date) 0 (now - 600000)

tryInstantBooking :: Kernel.Types.Id.Id Domain.Types.Person.Person -> [DTB.TicketBookingServiceCategory] -> Environment.Flow LockBookingResult
tryInstantBooking personId tscs = do
  case Kernel.Prelude.headMay tscs >>= (.visitDate) of
    Nothing -> return LockBookingFailed
    Just date -> do
      let requestedCount = map (\tsc -> tsc.serviceCategoryId >>= (\scId -> pure (Kernel.Types.Id.Id scId, tsc.bookedSeats))) tscs
      if any isNothing requestedCount
        then do
          return LockBookingFailed
        else do
          blockRes <- blockSeats personId date (catMaybes requestedCount)
          case blockRes of
            BlockFailed _ -> return LockBookingFailed
            BlockSuccess _ -> tryLockBooking personId tscs

postTicketDashboardRegister :: Domain.Types.Merchant.Merchant -> API.Types.Dashboard.AppManagement.Tickets.TicketDashboardRegisterReq -> Environment.Flow API.Types.Dashboard.AppManagement.Tickets.TicketDashboardRegisterResp
postTicketDashboardRegister merchant req = do
  mobileNumberHash <- getDbHash req.mobileNumber
  personOpt <- QP.findByMobileNumberAndMerchantAndRole mobileNumberHash merchant.id [Domain.Types.Person.TICKET_DASHBOARD_USER]
  case personOpt of
    Just person ->
      return $
        API.Types.Dashboard.AppManagement.Tickets.TicketDashboardRegisterResp
          { success = True,
            message = Just "User was already registered on app side!",
            id = Just person.id.getId
          }
    Nothing -> do
      let key = makeMobileNumberOtpKey (req.mobileCountryCode <> req.mobileNumber)
      verificationOtp <- Redis.safeGet key >>= fromMaybeM (InvalidRequest "OTP expired")
      unless (verificationOtp == req.otp) $ throwError $ InvalidRequest "Invalid OTP"
      let authReq =
            Registration.AuthReq
              { mobileNumber = Just req.mobileNumber,
                mobileCountryCode = Just req.mobileCountryCode,
                identifierType = Just Domain.Types.Person.MOBILENUMBER,
                merchantId = merchant.shortId,
                deviceToken = Nothing,
                notificationToken = Nothing,
                whatsappNotificationEnroll = Nothing,
                firstName = Just req.firstName,
                middleName = Nothing,
                lastName = Just req.lastName,
                email = req.email,
                businessEmail = Nothing,
                language = Nothing,
                gender = Nothing,
                otpChannel = Nothing,
                registrationLat = Nothing,
                registrationLon = Nothing,
                enableOtpLessRide = Nothing,
                allowBlockedUserLogin = Nothing,
                isOperatorReq = Nothing,
                reuseToken = Nothing,
                operatorBadgeToken = Nothing,
                deviceSerialNumber = Nothing,
                vehicleType = Nothing
              }
      merchantOperatingCityId <-
        CQMOC.findByMerchantIdAndCity merchant.id merchant.defaultCity
          >>= fmap (.id)
            . fromMaybeM
              ( MerchantOperatingCityNotFound $
                  "merchantId: " <> merchant.id.getId <> " ,city: " <> show merchant.defaultCity
              )
      cloudType <- asks (.cloudType)
      person <- Registration.buildPerson authReq Domain.Types.Person.MOBILENUMBER Nothing Nothing Nothing Nothing Nothing Nothing cloudType merchant merchant.defaultCity merchantOperatingCityId Nothing Nothing
      QP.create (person {Domain.Types.Person.role = Domain.Types.Person.TICKET_DASHBOARD_USER})
      return $
        API.Types.Dashboard.AppManagement.Tickets.TicketDashboardRegisterResp
          { success = True,
            message = Just "User registered successfully!",
            id = Just person.id.getId
          }

postTicketDashboardLoginAuth :: Domain.Types.Merchant.Merchant -> Tickets.TicketDashboardLoginReq -> Environment.Flow Kernel.Types.APISuccess.APISuccess
postTicketDashboardLoginAuth merchant req = do
  mobileNumberHash <- getDbHash req.mobileNumber
  person <- QP.findByMobileNumberAndMerchantAndRole mobileNumberHash merchant.id [Domain.Types.Person.TICKET_DASHBOARD_USER] >>= fromMaybeM (InvalidRequest "Mobile number not registered")
  checkSlidingWindowLimit (authHitsCountKey person)
  smsCfg <- asks (.smsCfg)
  merchantOperatingCityId <-
    CQMOC.findByMerchantIdAndCity merchant.id merchant.defaultCity
      >>= fmap (.id)
        . fromMaybeM
          ( MerchantOperatingCityNotFound $
              "merchantId: " <> merchant.id.getId <> " ,city: " <> show merchant.defaultCity
          )
  let useFakeOtpM = (show <$> useFakeSms smsCfg) <|> person.useFakeOtp
      countryCode = req.mobileCountryCode
      phoneNumber = countryCode <> req.mobileNumber
  when (isNothing person.useFakeOtp) $ do
    mbRiderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = merchantOperatingCityId.getId}) Nothing
    validateSmsOtpCountryCode (mbRiderConfig >>= (.smsOtpAllowedCountryCodes)) countryCode
  if not person.blocked
    then do
      otp <- maybe generateOTPCode return useFakeOtpM
      whenNothing_ useFakeOtpM $ do
        let otpHash = smsCfg.credConfig.otpHash
        let otpCode = otp
        withLogTag ("personId_" <> person.id.getId) $ do
          buildSmsRes <-
            MessageBuilder.buildSendOTPMessage
              merchantOperatingCityId
              person.language
              MessageBuilder.BuildSendOTPMessageReq
                { otp = otpCode,
                  hash = otpHash
                }
          Sms.sendSMS person.merchantId merchantOperatingCityId (buildSmsRes phoneNumber)
            >>= Sms.checkSmsResult
      let key = makeMobileNumberOtpKey phoneNumber
      Redis.setExp key otp 300
      return Success
    else throwError $ InvalidRequest "User is blocked"

makeMobileNumberOtpKey :: Text -> Text
makeMobileNumberOtpKey mobileNumber = "MobileNumberOtp:mobileNumber-" <> mobileNumber

authHitsCountKey :: Domain.Types.Person.Person -> Text
authHitsCountKey person = "BAP:Registration:auth" <> person.id.getId <> ":hitsCount"

verifyHitsCountKey :: Domain.Types.Person.Person -> Text
verifyHitsCountKey person = "BAP:Registration:verify:" <> person.id.getId <> ":hitsCount"

postTicketDashboardLoginVerify :: Domain.Types.Merchant.Merchant -> Tickets.TicketDashboardLoginReq -> Environment.Flow Tickets.TicketDashboardLoginResp
postTicketDashboardLoginVerify merchant req = do
  mobileNumberHash <- getDbHash req.mobileNumber
  person <- QP.findByMobileNumberAndMerchantAndRole mobileNumberHash merchant.id [Domain.Types.Person.TICKET_DASHBOARD_USER] >>= fromMaybeM (InvalidRequest "Invalid mobile number")
  checkSlidingWindowLimit (verifyHitsCountKey person)
  let key = makeMobileNumberOtpKey (req.mobileCountryCode <> req.mobileNumber)
  reqOtp <- req.otp & fromMaybeM (InvalidRequest "OTP required")
  otp <- Redis.safeGet key >>= fromMaybeM (InvalidRequest "OTP expired")
  unless (otp == reqOtp) $ throwError $ InvalidRequest "Invalid OTP"
  return $ Tickets.TicketDashboardLoginResp {authToken = Nothing}

getTicketDashboardAgreement :: Domain.Types.Merchant.Merchant -> Text -> Environment.Flow API.Types.Dashboard.AppManagement.Tickets.TicketDashboardAgreementTemplateResp
getTicketDashboardAgreement merchant templateName = do
  messageKey <- getMessageKey templateName
  merchantOperatingCityId <-
    CQMOC.findByMerchantIdAndCity merchant.id merchant.defaultCity
      >>= fmap (.id)
        . fromMaybeM
          ( MerchantOperatingCityNotFound $
              "merchantId: " <> merchant.id.getId <> " ,city: " <> show merchant.defaultCity
          )
  merchantMessage <- QMM.findByMerchantOperatingCityIdAndMessageKeyLanguage merchantOperatingCityId messageKey Nothing Nothing >>= fromMaybeM (InvalidRequest "Template not found")
  return $ Tickets.TicketDashboardAgreementTemplateResp {template = merchantMessage.message}
  where
    getMessageKey = \case
      "TICKET_MERCHANT_AGREEMENT_TEMPLATE" -> pure $ DMM.TICKET_MERCHANT_AGREEMENT_TEMPLATE
      "TICKET_MERCHANT_SNLTR_TEMPLATE" -> pure $ DMM.TICKET_MERCHANT_SNLTR_TEMPLATE
      _ -> throwError $ InvalidRequest "Invalid template name"

sendverifyotpHitsCountKey :: Text -> Text
sendverifyotpHitsCountKey mobileNumber = "BAP:Registration:sendverifyotp:" <> mobileNumber

postTicketDashboardSendVerifyOtp :: Domain.Types.Merchant.Merchant -> Tickets.SendVerifyOtpReq -> Environment.Flow Kernel.Types.APISuccess.APISuccess
postTicketDashboardSendVerifyOtp merchant req = do
  let phoneNumber = req.mobileCountryCode <> req.mobileNumber
  let key = makeMobileNumberOtpKey phoneNumber
  checkSlidingWindowLimit $ sendverifyotpHitsCountKey phoneNumber
  mbOtp :: Maybe Text <- Redis.get key
  case mbOtp of
    Just _ -> throwError $ InvalidRequest "OTP already sent, please try again after 5 minutes"
    Nothing -> do
      smsCfg <- asks (.smsCfg)
      merchantOperatingCityId <-
        CQMOC.findByMerchantIdAndCity merchant.id merchant.defaultCity
          >>= fmap (.id)
            . fromMaybeM
              ( MerchantOperatingCityNotFound $
                  "merchantId: " <> merchant.id.getId <> " ,city: " <> show merchant.defaultCity
              )
      mbRiderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = merchantOperatingCityId.getId}) Nothing
      validateSmsOtpCountryCode (mbRiderConfig >>= (.smsOtpAllowedCountryCodes)) req.mobileCountryCode
      let useFakeOtpM = (show <$> useFakeSms smsCfg)
      otp <- maybe generateOTPCode return useFakeOtpM
      whenNothing_ useFakeOtpM $ do
        let otpHash = smsCfg.credConfig.otpHash
            otpCode = otp
        withLogTag ("mobileNumber_" <> phoneNumber) $ do
          buildSmsRes <-
            MessageBuilder.buildSendOTPMessage
              merchantOperatingCityId
              Nothing
              MessageBuilder.BuildSendOTPMessageReq
                { otp = otpCode,
                  hash = otpHash
                }
          Sms.sendSMS merchant.id merchantOperatingCityId (buildSmsRes phoneNumber) >>= Sms.checkSmsResult
      Redis.setExp key otp 300
  return Success

checkForBusinessHourOverrides ::
  Domain.Types.TicketService.TicketService ->
  [ ( [ ( Kernel.Types.Id.Id
            Domain.Types.ServiceCategory.ServiceCategory,
          Maybe [SharedLogic.TicketRule.Core.ActionType]
        )
      ],
      [ ( Kernel.Types.Id.Id
            Domain.Types.ServiceCategory.ServiceCategory,
          SharedLogic.TicketRule.Core.BusinessHourDef
        )
      ]
    )
  ] ->
  Environment.Flow (Maybe [Kernel.Types.Id.Id Domain.Types.BusinessHour.BusinessHour])
checkForBusinessHourOverrides _service overrideDataList = do
  let (allScActionPairsNested, allScToOriginalBhtPairsNested) = (second concat . first (filter (isJust . snd) . concat) . unzip) overrideDataList
  let allScWithOverrideBHDefs ::
        [ ( Kernel.Types.Id.Id
              Domain.Types.ServiceCategory.ServiceCategory,
            [SharedLogic.TicketRule.Core.BusinessHourDef]
          )
        ] = map (\(scId, actions) -> (scId, maybe [] extractBusinessHrs actions)) allScActionPairsNested

  -- make a 2 maps one for orginial , and another for override Map ScId (Set BhDEf)
  let originalBHDefs = Map.fromListWith Set.union $ map (\(scId, bhs) -> (scId.getId, Set.singleton bhs)) allScToOriginalBhtPairsNested
  let overrideBHDefs = Map.fromListWith Set.union $ map (\(scId, bhs) -> (scId.getId, Set.fromList bhs)) allScWithOverrideBHDefs

  if not $ Map.null overrideBHDefs
    then do
      let finalBHDefs = Map.unionWith (\_ override -> override) originalBHDefs overrideBHDefs
      let hashDigest = sha1 finalBHDefs
      allHashedBHs <- QBH.findAllByHash (Just hashDigest)
      if null allHashedBHs then do createHashedBHs hashDigest finalBHDefs else pure Nothing
    else return Nothing
  where
    createHashedBHs :: Text -> Map.Map Text (Set.Set SharedLogic.TicketRule.Core.BusinessHourDef) -> Environment.Flow (Maybe [Kernel.Types.Id.Id Domain.Types.BusinessHour.BusinessHour])
    createHashedBHs hashDigest localFinalBHDefs = do
      let allBhDefScIdPairs =
            concatMap
              ( \(scIdText, bhDefSet) ->
                  map (\bhDef -> (bhDef, scIdText)) (Set.toList bhDefSet)
              )
              (Map.toList localFinalBHDefs)
      let bhDefToScIdsMap = Map.fromListWith (++) $ map (\(bhDef, scIdText) -> (bhDef, [scIdText])) allBhDefScIdPairs
      newBhIds <- forM (Map.toList bhDefToScIdsMap) $ \(coreBhDef, serviceCatIdTexts) -> do
        newBhId <- generateGUID
        now <- getCurrentTime
        let newBusinessHour =
              Domain.Types.BusinessHour.BusinessHour
                { id = newBhId,
                  btype = convertCoreBHTtoDomainBHT coreBhDef.btype,
                  categoryId = map Kernel.Types.Id.Id serviceCatIdTexts,
                  hash = Just hashDigest,
                  expiryDate = Just $ addDays 5 (utctDay now),
                  name = Nothing,
                  placeId = Nothing,
                  bookingClosingTime = coreBhDef.bookingClosingTime,
                  merchantId = Nothing,
                  merchantOperatingCityId = Nothing,
                  createdAt = now,
                  updatedAt = now
                }
        QBH.create newBusinessHour
        pure newBhId
      pure $ Just newBhIds

    extractBusinessHrs :: [SharedLogic.TicketRule.Core.ActionType] -> [SharedLogic.TicketRule.Core.BusinessHourDef]
    extractBusinessHrs x =
      concat $
        mapMaybe
          ( \case
              SharedLogic.TicketRule.Core.OverrideBusinessHours bhs -> if bhs.serviceId == Kernel.Types.Id.getId _service.id then pure bhs.businessHours else Nothing
              _ -> Nothing
          )
          x

convertCoreBHTtoDomainBHT :: SharedLogic.TicketRule.Core.BusinessHourType -> Domain.Types.BusinessHour.BusinessHourType
convertCoreBHTtoDomainBHT (SharedLogic.TicketRule.Core.Slot t) = Domain.Types.BusinessHour.Slot t
convertCoreBHTtoDomainBHT (SharedLogic.TicketRule.Core.Duration st ed) = Domain.Types.BusinessHour.Duration st ed

convertDomainBHTtoCoreBHT :: Domain.Types.BusinessHour.BusinessHourType -> SharedLogic.TicketRule.Core.BusinessHourType
convertDomainBHTtoCoreBHT (Domain.Types.BusinessHour.Slot t) = SharedLogic.TicketRule.Core.Slot t
convertDomainBHTtoCoreBHT (Domain.Types.BusinessHour.Duration st ed) = SharedLogic.TicketRule.Core.Duration st ed

sha1 :: ToJSON a => a -> Text
sha1 = T.pack . show . Hash.hashWith Hash.SHA1 . BS.toStrict . encode

mkTicketPlaceAvailabilityCacheKey :: Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace -> Int -> Text
mkTicketPlaceAvailabilityCacheKey placeId month =
  "TicketPlace" <> ":" <> placeId.getId <> ":" <> show month

getDaysInMonth :: Int -> Int -> [Day]
getDaysInMonth year month =
  let startDay = fromGregorian (fromIntegral year) month 1
      nextMonth = if month == 12 then fromGregorian (fromIntegral year + 1) 1 1 else fromGregorian (fromIntegral year) (month + 1) 1
      lastDay = addDays (-1) nextMonth
   in [startDay .. lastDay]

isTicketPlaceClosed :: Domain.Types.TicketPlace.TicketPlace -> Day -> Environment.Flow Bool
isTicketPlaceClosed ticketPlace day = do
  -- For rule evaluation, we need to pass the specific day we're checking
  context <- TicketRule.getCurrentContext 330 (Just day) Nothing
  let processedPlace = TicketRule.processEntity context ticketPlace
  pure $ processedPlace.status == Domain.Types.TicketPlace.Inactive

calculateClosedDaysSimple :: Domain.Types.TicketPlace.TicketPlace -> Int -> Int -> Environment.Flow [Int]
calculateClosedDaysSimple ticketPlace year month = do
  let allDays = getDaysInMonth year month
  closedDays <- filterM (isTicketPlaceClosed ticketPlace) allDays
  pure $ map (\day -> fromIntegral $ toModifiedJulianDay day - toModifiedJulianDay (fromGregorian (fromIntegral year) month 1) + 1) closedDays

getCachedOrCalculateClosedDays :: Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace -> Int -> Int -> Environment.Flow [Int]
getCachedOrCalculateClosedDays placeId year month = do
  let cacheKey = mkTicketPlaceAvailabilityCacheKey placeId month

  mbCachedResult <- Redis.safeGet cacheKey
  case mbCachedResult of
    Just cachedClosedDays -> do
      logDebug $ "Cached closed days: " <> show cachedClosedDays
      pure cachedClosedDays
    Nothing -> do
      ticketPlace <- QTicketPlace.findById placeId >>= fromMaybeM (TicketPlaceNotFound placeId.getId)
      logDebug $ "Found ticket place: " <> show ticketPlace.id
      logDebug $ "Ticket place rules: " <> show ticketPlace.rules
      closedDays <- calculateClosedDaysSimple ticketPlace year month
      logDebug $ "Calculated closed days: " <> show closedDays

      -- Cache the result for 7 days (604800 seconds)
      Redis.setExp cacheKey closedDays 604800
      logDebug $ "Cached result for key: " <> cacheKey

      pure closedDays

getTicketPlaceAvailability :: (Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person), Kernel.Types.Id.Id Domain.Types.Merchant.Merchant) -> Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace -> Maybe Bool -> Maybe Bool -> Environment.Flow [TicketPlaceAvailability]
getTicketPlaceAvailability (_, _merchantId) placeId mbForceFresh _mbIsClosed = do
  now <- getCurrentTime
  let (currentYear, currentMonth, _) = toGregorian $ utctDay now
      year = fromIntegral currentYear
      month = currentMonth
      nextMonth = if month == 12 then 1 else month + 1
      nextYear = if month == 12 then year + 1 else year

  logDebug $ "Getting availability for place: " <> placeId.getId
  logDebug $ "Current year: " <> show year <> ", month: " <> show month
  logDebug $ "Next year: " <> show nextYear <> ", month: " <> show nextMonth

  whenJust mbForceFresh $ \forceFresh -> do
    if forceFresh
      then do
        invalidateTicketPlaceAvailabilityCache placeId
        logInfo $ "Invalidated cache for place: " <> placeId.getId
      else do
        logInfo $ "Not invalidating cache for place: " <> placeId.getId

  currentMonthClosedDays <- getCachedOrCalculateClosedDays placeId year month
  nextMonthClosedDays <- getCachedOrCalculateClosedDays placeId nextYear nextMonth

  pure $ TicketPlaceAvailability {closedDays = currentMonthClosedDays, month = month} : TicketPlaceAvailability {closedDays = nextMonthClosedDays, month = nextMonth} : []

invalidateTicketPlaceAvailabilityCache :: Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace -> Environment.Flow ()
invalidateTicketPlaceAvailabilityCache placeId = do
  forM_ [1 .. 12] $ \month -> do
    let cacheKey = mkTicketPlaceAvailabilityCacheKey placeId month
    Redis.del cacheKey

  logInfo $ "Invalidated availability cache for place: " <> placeId.getId

-- Call this function when ticket place rules are updated
invalidateCacheForTicketPlace :: Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace -> Environment.Flow ()
invalidateCacheForTicketPlace placeId = do
  logInfo $ "Invalidating cache for ticket place: " <> placeId.getId
  invalidateTicketPlaceAvailabilityCache placeId

getTicketPlace ::
  (Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person), Kernel.Types.Id.Id Domain.Types.Merchant.Merchant) ->
  Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace ->
  Environment.Flow API.Types.UI.TicketService.TicketPlaceResp
getTicketPlace _ placeId = do
  context <- TicketRule.getCurrentContext 330 Nothing Nothing
  ticketPlace' <- QTicketPlace.findById placeId >>= fromMaybeM (InvalidRequest $ "Ticket place not found: " <> placeId.getId)
  let ticketPlace = TicketRule.processEntity context ticketPlace'
  buildTicketPlaceResp ticketPlace
  where
    buildTicketPlaceResp place = do
      subPlaces <- QTicketSubPlace.findAllByTicketPlaceId place.id
      let activeSubPlaces = filter (.isActive) subPlaces
      pure $
        API.Types.UI.TicketService.TicketPlaceResp
          { ticketPlace = place,
            subPlaces = activeSubPlaces,
            parkingZones = Nothing
          }

getTicketPlacesV2 ::
  (Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person), Kernel.Types.Id.Id Domain.Types.Merchant.Merchant) ->
  Maybe Double ->
  Maybe Double ->
  Maybe Domain.Types.TicketPlace.PlaceType ->
  Maybe Int ->
  Maybe Kernel.Prelude.Text ->
  Environment.Flow [API.Types.UI.TicketService.TicketPlaceResp]
getTicketPlacesV2 auth@(_, merchantId) mbLat mbLon mbPlaceType mbRadius mbZoneCode = case mbPlaceType of
  Just Domain.Types.TicketPlace.Parking -> parkingPlacesNear auth mbLat mbLon mbRadius mbZoneCode
  _ -> do
    merchantOpCity <- CQM.getDefaultMerchantOperatingCity merchantId
    context <- TicketRule.getCurrentContext 330 Nothing Nothing
    ticketPlaces' <- QTicketPlace.getTicketPlaces merchantOpCity.id
    let ticketPlaces = TicketRule.processEntity context <$> ticketPlaces'
    let filteredPlaces = sortBy (comparing (Down . (.priority))) $ maybe (filter (not . isParkingPlace)) (\t -> filter ((== t) . (.placeType))) mbPlaceType $ filterEnforcedAsSubPlace $ filterEndedOrUnPublishedPlaces ticketPlaces
    -- Transform to TicketPlaceResp with subPlaces
    mapM buildTicketPlaceResp filteredPlaces
  where
    filterEndedOrUnPublishedPlaces = filter (\place -> place.status `notElem` [Domain.Types.TicketPlace.Ended, Domain.Types.TicketPlace.Unpublished])
    filterEnforcedAsSubPlace = filter (\place -> not place.enforcedAsSubPlace)

    buildTicketPlaceResp place = do
      subPlaces <- QTicketSubPlace.findAllByTicketPlaceId place.id
      let activeSubPlaces = filter (.isActive) subPlaces
      pure $
        API.Types.UI.TicketService.TicketPlaceResp
          { ticketPlace = place,
            subPlaces = activeSubPlaces,
            parkingZones = Nothing
          }

-- | Live parking clusters in the rider's city with their open zones as map pins; with lat and lon, only zones within radiusMeters (default 2 km), nearest cluster first. With a zone number: only the open zone that has it, at any distance.
-- | The text without surrounding spaces, or nothing when it is blank.
nonBlank :: Kernel.Prelude.Text -> Maybe Kernel.Prelude.Text
nonBlank t = let t' = T.strip t in if T.null t' then Nothing else Just t'

parkingPlacesNear :: (Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person), Kernel.Types.Id.Id Domain.Types.Merchant.Merchant) -> Maybe Double -> Maybe Double -> Maybe Int -> Maybe Kernel.Prelude.Text -> Environment.Flow [API.Types.UI.TicketService.TicketPlaceResp]
parkingPlacesNear (mbPersonId, merchantId) mbLat mbLon mbRadius mbZoneCode = do
  cityId <- case mbPersonId of
    Just personId -> (.merchantOperatingCityId) <$> (QP.findById personId >>= fromMaybeM (PersonNotFound personId.getId))
    Nothing -> (.id) <$> CQM.getDefaultMerchantOperatingCity merchantId
  origin <- case (mbLat, mbLon) of
    (Just lat, Just lon) -> pure $ Just (LatLong lat lon)
    (Nothing, Nothing) -> pure Nothing
    _ -> throwError $ InvalidRequest "lat and lon must be given together"
  let radius = maybe 2000 (min 10000 . max 100) mbRadius
      -- With a zone number, only that zone is wanted, wherever it is: the distance does not narrow it down.
      wantedCode = mbZoneCode >>= nonBlank
      inScope zoneCode distanceMeters = case wantedCode of
        Just code -> zoneCode == Just code
        Nothing -> maybe True (<= radius) distanceMeters
  clusters <- filter (\p -> isParkingPlace p && p.status == Domain.Types.TicketPlace.Active) <$> QTicketPlace.getTicketPlaces cityId
  withPins <- forM clusters $ \cluster -> do
    -- A zone looked up by its number is returned even when closed (flagged), so the app can say it is closed rather than the number being wrong.
    zones <- filter (\z -> z.bookingMode == Domain.Types.TicketService.TimeWindow && (isJust wantedCode || not z.isClosed)) <$> QTicketService.getTicketServicesByPlaceId cluster.id.getId
    let pins =
          sortOn
            (.distanceMeters)
            [ ParkingZonePin {serviceId = z.id, name = z.service, lat, lon, distanceMeters, geomGeoJson = z.geomGeoJson, zoneCode = z.code, isClosed = Just z.isClosed}
              | z <- zones,
                Just lat <- [z.lat <|> cluster.lat],
                Just lon <- [z.lon <|> cluster.lon],
                let distanceMeters = (\o -> round (getHighPrecMeters (distanceBetweenInMeters o (LatLong lat lon)))) <$> origin,
                inScope z.code distanceMeters
            ]
    pure (cluster, pins)
  pure
    [ TicketPlaceResp {ticketPlace = cluster, subPlaces = [], parkingZones = Just pins}
      | (cluster, pins) <- sortOn (fmap (.distanceMeters) . Kernel.Prelude.listToMaybe . snd) withPins,
        not (null pins)
    ]

cityTimeZone :: Kernel.Types.Id.Id MerchantOperatingCity.MerchantOperatingCity -> Environment.Flow Seconds
cityTimeZone cityId = (.timeDiffFromUtc) <$> (getConfig (RiderConfigDimensions {merchantOperatingCityId = cityId.getId}) Nothing >>= fromMaybeM (RiderConfigDoesNotExist cityId.getId))

getTicketFleetVehicles ::
  (Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person), Kernel.Types.Id.Id Domain.Types.Merchant.Merchant) ->
  Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace ->
  Maybe Int ->
  Maybe Int ->
  Maybe Text ->
  Environment.Flow [API.Types.UI.TicketService.TicketFleetVehicleResp]
getTicketFleetVehicles (_, merchantId) placeId mbLimit mbOffset mbSearchString = do
  merchant <- CQM.findById merchantId >>= fromMaybeM (MerchantNotFound merchantId.getId)

  fleetVehicleListResp <- CallBPPInternal.getFleetVehicles merchant placeId.getId mbLimit mbOffset mbSearchString

  return $ map convertToFleetVehicleResp fleetVehicleListResp.vehicles
  where
    convertToFleetVehicleResp fleetVehicleInfo =
      API.Types.UI.TicketService.TicketFleetVehicleResp
        { fleetOwnerId = fleetVehicleInfo.fleetOwnerId,
          fleetOwnerName = fleetVehicleInfo.fleetOwnerName,
          rcId = fleetVehicleInfo.rcId,
          vehicleNo = fleetVehicleInfo.vehicleNo,
          vehicleType = fleetVehicleInfo.vehicleType,
          driverId = fleetVehicleInfo.driverId,
          driverName = fleetVehicleInfo.driverName,
          isActive = fleetVehicleInfo.isActive
        }

getTicketFleetVehiclesV2 ::
  (Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person), Kernel.Types.Id.Id Domain.Types.Merchant.Merchant) ->
  Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace ->
  Maybe Int ->
  Maybe Int ->
  Maybe Text ->
  Environment.Flow [API.Types.UI.TicketService.TicketFleetVehicleResp]
getTicketFleetVehiclesV2 (_, merchantId) placeId mbLimit mbOffset mbSearchString = do
  merchant <- CQM.findById merchantId >>= fromMaybeM (MerchantNotFound merchantId.getId)

  fleetVehicleListResp <- CallBPPInternal.getFleetVehiclesV2 merchant placeId.getId mbLimit mbOffset mbSearchString

  return $ map convertToFleetVehicleResp fleetVehicleListResp.vehicles
  where
    convertToFleetVehicleResp fleetVehicleInfo =
      API.Types.UI.TicketService.TicketFleetVehicleResp
        { fleetOwnerId = fleetVehicleInfo.fleetOwnerId,
          fleetOwnerName = fleetVehicleInfo.fleetOwnerName,
          rcId = fleetVehicleInfo.rcId,
          vehicleNo = fleetVehicleInfo.vehicleNo,
          vehicleType = fleetVehicleInfo.vehicleType,
          driverId = fleetVehicleInfo.driverId,
          driverName = fleetVehicleInfo.driverName,
          isActive = fleetVehicleInfo.isActive
        }
