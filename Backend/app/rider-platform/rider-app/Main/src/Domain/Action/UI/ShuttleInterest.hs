module Domain.Action.UI.ShuttleInterest
  ( postShuttleInterest,
    getShuttleInterest,
    getShuttleEligibility,
    postShuttleTripCancel,
    getShuttleTrip,
    getShuttleStops,
    getShuttleCommute,
    postShuttleCommute,
    postShuttleSubscribe,
    getShuttleSubscription,
  )
where

import qualified API.Types.UI.ShuttleInterest as API
import qualified BecknV2.FRFS.Enums as FRFSEnums
import Data.Hashable (hash)
import Data.List (nub, sortOn)
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import Data.Time (Day, addDays)
import qualified Domain.Action.Dashboard.AppManagement.ShuttleInterest as DShuttleSession
import qualified Domain.Types.IntegratedBPPConfig as DIBC
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.PassOrganization as DPassOrganization
import qualified Domain.Types.Person as DP
import qualified Domain.Types.PurchasedPass as DPurchasedPass
import qualified Domain.Types.PurchasedPassPayment as DPurchasedPassPayment
import qualified Domain.Types.ShuttleInterest as DShuttleInterest
import qualified Domain.Types.ShuttleTrip as DShuttleTrip
import qualified Environment
import Kernel.Prelude
import Kernel.Types.APISuccess (APISuccess (Success))
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified SharedLogic.CorporateMembership as SCorporate
import qualified SharedLogic.CorporateShuttle.RoutePlanner as RP
import qualified SharedLogic.External.Nandi.Flow as NandiFlow
import qualified SharedLogic.External.Nandi.Types as NandiTypes
import qualified SharedLogic.SharedCabPass as SharedCabPass
import qualified SharedLogic.SharedCabPassRules as Rules
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.PurchasedPass as QPurchasedPass
import qualified Storage.Queries.PurchasedPassPayment as QPurchasedPassPayment
import qualified Storage.Queries.ShuttleInterest as QShuttleInterest
import qualified Storage.Queries.ShuttleTrip as QShuttleTrip
import Tools.Error
import qualified Tools.Maps as Maps
import qualified Tools.MultiModal as MM

-- | Submit the corporate shuttle interest form (page 2). Page 1 is the existing business-email OTP flow
-- (/auth/business-email/send-verification and /verify); the form is accepted only after it, and only when the email's
-- domain belongs to a company (SharedLogic.CorporateMembership). A second submission replaces the first (one row per person).
postShuttleInterest :: (Maybe (Id DP.Person), Id DM.Merchant) -> API.ShuttleInterestReq -> Environment.Flow APISuccess
postShuttleInterest (mbPersonId, _) req = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  person <- QPerson.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  (company, companyDomain) <- SCorporate.requireCorporateOrg person
  validateRequest req
  -- the location the employee chose (their GPS position or the address they picked) is kept exactly; only a missing
  -- address is filled in, from those same coordinates
  pickupAddress <- resolveAddress person "pickup" req.pickupLat req.pickupLon req.pickupAddress
  dropAddress <- resolveAddress person "drop" req.dropLat req.dropLon req.dropAddress
  now <- getCurrentTime
  mbExisting <- QShuttleInterest.findByPrimaryKey personId
  let interest =
        DShuttleInterest.ShuttleInterest
          { DShuttleInterest.personId = personId,
            DShuttleInterest.passOrganizationId = company.id,
            DShuttleInterest.companyDomain = companyDomain,
            DShuttleInterest.pickupLat = req.pickupLat,
            DShuttleInterest.pickupLon = req.pickupLon,
            DShuttleInterest.pickupAddress = pickupAddress,
            DShuttleInterest.pickupLocationSource = req.pickupLocationSource,
            DShuttleInterest.pickupAccuracyMeters = req.pickupAccuracyMeters,
            DShuttleInterest.dropLat = req.dropLat,
            DShuttleInterest.dropLon = req.dropLon,
            DShuttleInterest.dropAddress = dropAddress,
            DShuttleInterest.dropLocationSource = req.dropLocationSource,
            DShuttleInterest.dropAccuracyMeters = req.dropAccuracyMeters,
            DShuttleInterest.tripType = req.tripType,
            -- a leg the employee did not ask for keeps no time
            DShuttleInterest.pickupTime = if needsPickupTime req.tripType then req.pickupTime else Nothing,
            DShuttleInterest.dropTime = if needsDropTime req.tripType then req.dropTime else Nothing,
            DShuttleInterest.daysOfWeek = nub req.daysOfWeek,
            DShuttleInterest.merchantId = person.merchantId,
            DShuttleInterest.merchantOperatingCityId = person.merchantOperatingCityId,
            DShuttleInterest.createdAt = maybe now (.createdAt) mbExisting,
            DShuttleInterest.updatedAt = now
          }
  case mbExisting of
    Just _ -> QShuttleInterest.updateByPrimaryKey interest
    Nothing -> QShuttleInterest.create interest
  pure Success

-- | The caller's saved interest form, so the app can show it with an edit option (POST /shuttle/interest saves the
-- edit, replacing it). None for a new user, who gets the empty form.
getShuttleInterest :: (Maybe (Id DP.Person), Id DM.Merchant) -> Environment.Flow API.ShuttleInterestResp
getShuttleInterest (mbPersonId, _) = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  mbInterest <- QShuttleInterest.findByPrimaryKey personId
  pure API.ShuttleInterestResp {API.interest = mkInterestDetails <$> mbInterest}

mkInterestDetails :: DShuttleInterest.ShuttleInterest -> API.ShuttleInterestDetails
mkInterestDetails i =
  API.ShuttleInterestDetails
    { API.companyDomain = i.companyDomain,
      API.pickupLat = i.pickupLat,
      API.pickupLon = i.pickupLon,
      API.pickupAddress = i.pickupAddress,
      API.pickupLocationSource = i.pickupLocationSource,
      API.pickupAccuracyMeters = i.pickupAccuracyMeters,
      API.dropLat = i.dropLat,
      API.dropLon = i.dropLon,
      API.dropAddress = i.dropAddress,
      API.dropLocationSource = i.dropLocationSource,
      API.dropAccuracyMeters = i.dropAccuracyMeters,
      API.tripType = i.tripType,
      API.pickupTime = i.pickupTime,
      API.dropTime = i.dropTime,
      API.daysOfWeek = i.daysOfWeek,
      API.submittedAt = i.createdAt,
      API.updatedAt = i.updatedAt
    }

-- | Between the work-email OTP and the form: whether the caller can fill it, and for which company. The company's
-- address prefills the form's drop.
getShuttleEligibility :: (Maybe (Id DP.Person), Id DM.Merchant) -> Environment.Flow API.ShuttleEligibilityResp
getShuttleEligibility (mbPersonId, _) = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  person <- QPerson.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  mbCompany <- fmap fst <$> SCorporate.findCorporateOrg person
  hasSubmittedInterest <- isJust <$> QShuttleInterest.findByPrimaryKey personId
  pure $ mkEligibility person mbCompany hasSubmittedInterest

mkEligibility :: DP.Person -> Maybe DPassOrganization.PassOrganization -> Bool -> API.ShuttleEligibilityResp
mkEligibility person mbCompany hasSubmittedInterest =
  API.ShuttleEligibilityResp
    { API.workEmailVerified = person.businessProfileVerified == Just True,
      API.eligible = isJust mbCompany,
      API.companyName = (.name) <$> mbCompany,
      API.officeAddress = mbCompany >>= (.address),
      API.officeLat = mbCompany >>= (.officeLat),
      API.officeLon = mbCompany >>= (.officeLon),
      API.hasSubmittedInterest = hasSubmittedInterest
    }

needsPickupTime :: DShuttleInterest.ShuttleTripType -> Bool
needsPickupTime tripType = tripType /= DShuttleInterest.TO_HOME

needsDropTime :: DShuttleInterest.ShuttleTripType -> Bool
needsDropTime tripType = tripType /= DShuttleInterest.TO_OFFICE

validateRequest :: API.ShuttleInterestReq -> Environment.Flow ()
validateRequest req = do
  unless (validLatLon req.pickupLat req.pickupLon) $ throwError $ InvalidRequest "Invalid pickup location"
  unless (validLatLon req.dropLat req.dropLon) $ throwError $ InvalidRequest "Invalid drop location"
  checkGps "pickup" req.pickupLocationSource req.pickupAccuracyMeters
  checkGps "drop" req.dropLocationSource req.dropAccuracyMeters
  when (needsPickupTime req.tripType && isNothing req.pickupTime) $
    throwError $
      InvalidRequest "Pickup time is required for this trip type"
  when (needsDropTime req.tripType && isNothing req.dropTime) $
    throwError $
      InvalidRequest "Drop time is required for this trip type"
  when (null req.daysOfWeek) $ throwError $ InvalidRequest "Select at least one day of the week"
  where
    validLatLon lat lon = lat >= -90 && lat <= 90 && lon >= -180 && lon <= 180 && not (lat == 0 && lon == 0)
    -- a GPS location must say how accurate it is, and be accurate enough to plan a pickup point 500 m away from; else
    -- the employee is asked to search for their address instead of the form keeping an approximate point
    checkGps leg source accuracy = when (source == Just DShuttleInterest.GPS) $ case accuracy of
      Nothing -> throwError $ InvalidRequest ("The " <> leg <> " GPS location has no accuracy; search for the address instead")
      Just meters
        | meters <= 0 || meters > maxGpsAccuracyMeters ->
          throwError $ InvalidRequest ("The " <> leg <> " GPS location is only accurate to " <> show (round meters :: Int) <> " m; search for the address instead")
      Just _ -> pure ()

-- | A rider is offered the pickup stops this close to their saved home (straight-line metres).
maxStopMeters :: Int
maxStopMeters = 2500

-- | Worse than this, a GPS fix could be on the wrong street.
maxGpsAccuracyMeters :: Double
maxGpsAccuracyMeters = 50

-- | The address given, or else the formatted address of those exact coordinates (the coordinates are never changed).
resolveAddress :: DP.Person -> Text -> Double -> Double -> Maybe Text -> Environment.Flow Text
resolveAddress person leg lat lon mbAddress = case mfilter (not . T.null) (T.strip <$> mbAddress) of
  Just address -> pure address
  Nothing -> do
    res <- withTryCatch "shuttleInterest:address" (Maps.getPlaceName person.merchantId person.merchantOperatingCityId Nothing (Maps.GetPlaceNameReq (Maps.ByLatLong (Maps.LatLong lat lon)) Nothing Nothing))
    case either (const Nothing) (\places -> listToMaybe (mapMaybe (mfilter (not . T.null) . (.formattedAddress)) places)) res of
      Just address -> pure address
      Nothing -> throwError $ InvalidRequest ("Could not find the " <> leg <> " address; search for it and pick it from the list")

-- | Cancel one trip (a service date and session), or take the cancellation back, while the session's cancellation window
-- is open. Morning and evening are separate trips.
postShuttleTripCancel :: (Maybe (Id DP.Person), Id DM.Merchant) -> API.ShuttleTripCancelReq -> Environment.Flow APISuccess
postShuttleTripCancel (mbPersonId, _) req = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  person <- QPerson.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  DShuttleSession.cancelTrip person req.serviceDate req.session req.cancel
  pure Success

-- | The employee's trip on a date and session: cancelled or not, and once planned its stop, route and trip (to track
-- the shuttle) and ticket.
getShuttleTrip :: (Maybe (Id DP.Person), Id DM.Merchant) -> Day -> DShuttleTrip.ShuttleSession -> Environment.Flow API.ShuttleTripResp
getShuttleTrip (mbPersonId, _) serviceDate session = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  person <- QPerson.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  trip <- QShuttleTrip.findByPersonIdAndServiceDateAndSession personId serviceDate session
  finalised <- DShuttleSession.isFinalised person.merchantOperatingCityId serviceDate session
  pure
    API.ShuttleTripResp
      { serviceDate,
        session,
        status = (.status) <$> trip,
        finalised,
        stopCode = trip >>= (.stopCode),
        routeId = trip >>= (.routeId),
        tripId = trip >>= (.tripId),
        ticketId = trip >>= (.ticketId)
      }

-- | The company's stops as GIMS serves them: every stop on the company's routes (CORP-<ORG>-...) in the city's corporate
-- feed. The one nearest the company's office is the office stop; the rest are pickups, nearest the employee's home first.
-- Empty until ops load the planned feed into GIMS.
getShuttleStops :: (Maybe (Id DP.Person), Id DM.Merchant) -> Environment.Flow API.ShuttleStopsResp
getShuttleStops (mbPersonId, _) = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  person <- QPerson.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  (company, _) <- SCorporate.requireCorporateOrg person
  home <- fmap (\i -> Maps.LatLong i.pickupLat i.pickupLon) <$> QShuttleInterest.findByPrimaryKey personId
  moc <- CQMOC.findById person.merchantOperatingCityId >>= fromMaybeM (MerchantOperatingCityNotFound person.merchantOperatingCityId.getId)
  stops <-
    DShuttleSession.findCorpConfig moc >>= \case
      Nothing -> pure []
      Just (config :: DIBC.IntegratedBPPConfig) -> do
        baseUrl <- MM.getOTPRestServiceReq config.merchantId config.merchantOperatingCityId
        let prefix = "CORP-" <> DShuttleSession.orgCode company.name <> "-"
            codeOf (r :: NandiTypes.RouteInfoNandi) = T.takeWhileEnd (/= ':') r.id
        routes <- filter (prefix `T.isPrefixOf`) . map codeOf <$> NandiFlow.getRoutesByGtfsId baseUrl config.feedKey
        mappings <- concat <$> mapM (\code -> NandiFlow.getRouteStopMappingInMemoryServer baseUrl config.feedKey (Just code) Nothing Nothing) routes
        pure (Map.elems (Map.fromList [(m.stopCode, m) | (m :: NandiTypes.RouteStopMappingInMemoryServer) <- mappings]))
  let stopPointOf (m :: NandiTypes.RouteStopMappingInMemoryServer) = m.stopPoint
      office = case (company.officeLat, company.officeLon) of
        (Just lat, Just lon) -> listToMaybe (sortOn (RP.metersBetween (Maps.LatLong lat lon) . stopPointOf) stops)
        _ -> Nothing
      pickups = filter (\m -> Just m.stopCode /= ((.stopCode) <$> office)) stops
      distance m = round . RP.metersBetween (stopPointOf m) <$> home
      item m = API.ShuttleStopItem {stopCode = m.stopCode, name = m.stopName, lat = (stopPointOf m).lat, lon = (stopPointOf m).lon, distanceMeters = distance m}
  pure
    API.ShuttleStopsResp
      { companyName = Just company.name,
        officeStopCode = (.stopCode) <$> office,
        officeName = (.stopName) <$> office,
        stops = map item (sortOn distance (filter (\m -> maybe True (<= maxStopMeters) (distance m)) pickups))
      }

-- | The subscription page's commute choices: the days and direction saved on the employee's interest form.
getShuttleCommute :: (Maybe (Id DP.Person), Id DM.Merchant) -> Environment.Flow API.ShuttleCommute
getShuttleCommute (mbPersonId, _) = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  interest <- QShuttleInterest.findByPrimaryKey personId >>= fromMaybeM (InvalidRequest "Fill the shuttle interest form first")
  pure API.ShuttleCommute {daysOfWeek = interest.daysOfWeek, tripType = interest.tripType}

-- | Change the days and direction on the subscription page: each session's riders follow them (a morning rider rides
-- TO_OFFICE or ROUND_TRIP on those days, an evening rider TO_HOME or ROUND_TRIP). A direction needs its time from the form.
postShuttleCommute :: (Maybe (Id DP.Person), Id DM.Merchant) -> API.ShuttleCommute -> Environment.Flow APISuccess
postShuttleCommute (mbPersonId, _) req = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  interest <- QShuttleInterest.findByPrimaryKey personId >>= fromMaybeM (InvalidRequest "Fill the shuttle interest form first")
  when (null req.daysOfWeek) $ throwError $ InvalidRequest "Select at least one day of the week"
  when (needsPickupTime req.tripType && isNothing interest.pickupTime) $ throwError $ InvalidRequest "Add your office arrival time on the interest form first"
  when (needsDropTime req.tripType && isNothing interest.dropTime) $ throwError $ InvalidRequest "Add your leaving time on the interest form first"
  now <- getCurrentTime
  QShuttleInterest.updateByPrimaryKey interest {DShuttleInterest.daysOfWeek = nub req.daysOfWeek, DShuttleInterest.tripType = req.tripType, DShuttleInterest.updatedAt = now}
  pure Success

-- | Subscribe for a month from today (mock payment, for the local demo): the commute is saved on the interest form and
-- the pass term is Active at once, with the chosen pickup stop as its source stop (the session plan puts the rider there).
postShuttleSubscribe :: (Maybe (Id DP.Person), Id DM.Merchant) -> API.ShuttleSubscribeReq -> Environment.Flow API.ShuttleSubscriptionResp
postShuttleSubscribe (mbPersonId, merchantId) req = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  person <- QPerson.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  when (T.null (T.strip req.stopCode)) $ throwError $ InvalidRequest "Pick your pickup stop"
  void $ postShuttleCommute (mbPersonId, merchantId) API.ShuttleCommute {daysOfWeek = req.daysOfWeek, tripType = req.tripType}
  timeDiff <- SharedCabPass.cityTimeDiff person.merchantOperatingCityId
  now <- getCurrentTime
  passId <- Id <$> generateGUID
  paymentId <- Id <$> generateGUID
  orderId <- Id <$> generateGUID
  let today = Rules.localDay timeDiff now
      lastDay = addDays 29 today
      amount = 2400
      passCode = "CORP_SHUTTLE_MONTHLY"
      benefitText = "Corporate shuttle"
  QPurchasedPass.create
    DPurchasedPass.PurchasedPass
      { activatedAt = Just now,
        applicableVehicleServiceTiers = [],
        benefitDescription = benefitText,
        benefitType = Nothing,
        benefitValue = Nothing,
        currentPaymentOrderId = Nothing,
        deviceId = "mock-device",
        deviceSwitchCount = 0,
        endDate = lastDay,
        id = passId,
        maxValidDays = Just 30,
        maxValidTrips = Nothing,
        merchantId = person.merchantId,
        merchantOperatingCityId = person.merchantOperatingCityId,
        passAmount = amount,
        passCode,
        passDescription = Nothing,
        passName = Just "Corporate shuttle monthly",
        passNumber = 800000 + abs (hash passId.getId) `mod` 100000,
        passPhotoMediaId = Nothing,
        passTypeId = Id "mock-corp-shuttle-pass-type",
        personId,
        preferredDestination = Nothing,
        preferredSource = Just req.stopCode,
        profilePicture = Nothing,
        startDate = today,
        status = DPurchasedPass.Active,
        usedTripCount = Nothing,
        vehicleType = FRFSEnums.BUS,
        verificationValidity = 0,
        createdAt = now,
        updatedAt = now
      }
  let payment =
        DPurchasedPassPayment.PurchasedPassPayment
          { activatedAt = Just now,
            amount,
            availableTripCount = Nothing,
            benefitDescription = benefitText,
            benefitType = Nothing,
            benefitValue = Nothing,
            clientSdkVersion = Nothing,
            destinationStopCode = Nothing,
            endDate = lastDay,
            id = paymentId,
            isDashboard = Nothing,
            maximumOverrideableFarePerTicket = Nothing,
            merchantId = person.merchantId,
            merchantOperatingCityId = person.merchantOperatingCityId,
            orderId,
            overrideBenefitConfigJson = Nothing,
            passCode,
            passEnum = Nothing,
            passId = Nothing,
            passName = Just "Corporate shuttle monthly",
            passPhotoChangeCount = Nothing,
            passPhotoMediaId = Nothing,
            personId,
            profilePicture = Nothing,
            purchasedPassId = passId,
            routeId = Nothing,
            skipDays = [],
            slotChanges = [],
            sourceStopCode = Just req.stopCode,
            startDate = today,
            status = DPurchasedPass.Active,
            validityDays = Just 30,
            createdAt = now,
            updatedAt = now
          }
  QPurchasedPassPayment.create payment
  pure API.ShuttleSubscriptionResp {subscription = Just (mkSubscription payment)}

-- | The caller's active subscription covering today, if any.
getShuttleSubscription :: (Maybe (Id DP.Person), Id DM.Merchant) -> Environment.Flow API.ShuttleSubscriptionResp
getShuttleSubscription (mbPersonId, _) = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  person <- QPerson.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  timeDiff <- SharedCabPass.cityTimeDiff person.merchantOperatingCityId
  now <- getCurrentTime
  let today = Rules.localDay timeDiff now
  terms <- QPurchasedPassPayment.findAllByPersonIdAndStatuses (Just 5) Nothing personId [DPurchasedPass.Active, DPurchasedPass.PreBooked]
  pure API.ShuttleSubscriptionResp {subscription = mkSubscription <$> find (\t -> t.startDate <= today && today <= t.endDate) terms}

mkSubscription :: DPurchasedPassPayment.PurchasedPassPayment -> API.ShuttleSubscription
mkSubscription t =
  API.ShuttleSubscription
    { passCode = t.passCode,
      stopCode = t.sourceStopCode,
      amount = t.amount,
      startDate = t.startDate,
      endDate = t.endDate,
      status = show t.status
    }
