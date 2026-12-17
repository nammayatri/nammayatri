module Domain.Action.UI.ShuttleInterest
  ( postShuttleInterest,
    getShuttleInterest,
    getShuttleEligibility,
    postShuttleTripCancel,
    getShuttleTrip,
    getShuttleTripsUpcoming,
    getShuttleTripRescheduleOptions,
    postShuttleTripReschedule,
    getShuttleStops,
    getShuttleStopsNearby,
    getShuttleCommute,
    postShuttleCommute,
    postShuttleSubscribe,
    getShuttleSubscription,
    postShuttleInterestPause,
    postShuttleInterestResume,
    getShuttleBanner,
  )
where

import qualified API.Types.UI.ShuttleInterest as API
import qualified BecknV2.FRFS.Enums as FRFSEnums
import Control.Applicative ((<|>))
import qualified Data.Aeson as A
import qualified Data.Aeson.KeyMap as KM
import Data.Hashable (hash)
import Data.List (nub, sort, sortOn)
import qualified Data.Text as T
import Data.Time (Day, addDays, dayOfWeek)
import qualified Domain.Action.Dashboard.AppManagement.ShuttleInterest as DShuttleSession
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.PassOrganization as DPassOrganization
import qualified Domain.Types.Person as DP
import qualified Domain.Types.PurchasedPass as DPurchasedPass
import qualified Domain.Types.PurchasedPassPayment as DPurchasedPassPayment
import qualified Domain.Types.Ride as DRide
import qualified Domain.Types.RiderConfig as DRC
import qualified Domain.Types.ShuttleInterest as DShuttleInterest
import qualified Domain.Types.ShuttleTrip as DShuttleTrip
import Domain.Types.TranslationKey (textAsReceived)
import qualified Environment
import Kernel.Prelude
import Kernel.Types.APISuccess (APISuccess (Success))
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified Lib.ShuttleRoutePlanner.RoutePlanner as RP
import qualified SharedLogic.CorporateMembership as SCorporate
import qualified SharedLogic.CorporateShuttle.Config as SShuttleConfig
import qualified SharedLogic.CorporateShuttle.Places as Places
import qualified SharedLogic.CorporateShuttle.TripRules as TripRules
import qualified SharedLogic.External.Nandi.Types as NandiTypes
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.PurchasedPass as QPurchasedPass
import qualified Storage.Queries.PurchasedPassPayment as QPurchasedPassPayment
import qualified Storage.Queries.ShuttleInterest as QShuttleInterest
import Tools.Error
import qualified Tools.Maps as Maps

-- | Submit the corporate shuttle interest form (page 2). Page 1 is the existing business-email OTP flow
-- (/auth/business-email/send-verification and /verify); the form is accepted only after it, and only when the email's
-- domain belongs to a company (SharedLogic.CorporateMembership). A second submission replaces the first (one row per person).
-- The rider's places each way (the morning pickup, the evening drop and their stops) are kept in the location tables
-- (SharedLogic.CorporateShuttle.Places), the row's pickup and stop columns copying the morning ones.
postShuttleInterest :: (Maybe (Id DP.Person), Id DM.Merchant) -> API.ShuttleInterestReq -> Environment.Flow APISuccess
postShuttleInterest (mbPersonId, _) req = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  person <- QPerson.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  (company, companyDomain) <- SCorporate.requireCorporateOrg person
  validateRequest req
  -- the location the employee chose (their GPS position or the address they picked) is kept exactly; only a missing
  -- address is filled in, from those same coordinates
  pickupAddress <- resolveAddress person "pickup" req.homePickup
  officeAddress <- resolveAddress person "office" req.office
  let morningHome = Places.Home {lat = req.homePickup.lat, lon = req.homePickup.lon, address = pickupAddress}
  -- the home drop: their own when they set another place and ride home, else the pickup
  eveningHome <- case homeDropOf req of
    Just homeDrop | needsDropTime req.tripType -> do
      address <- resolveAddress person "home drop" homeDrop
      pure Places.Home {lat = homeDrop.lat, lon = homeDrop.lon, address}
    _ -> pure morningHome
  now <- getCurrentTime
  mbExisting <- QShuttleInterest.findByPrimaryKey personId
  mbOld <- forM mbExisting $ \old -> (old,) <$> Places.load old
  shuttleCfg <- SShuttleConfig.getShuttleConfig person.merchantOperatingCityId
  let onBase = mfilter ((== company.id) . (.passOrganizationId) . fst) mbOld
  (morningStop, eveningStop, requestType) <- formStops person company shuttleCfg onBase req morningHome eveningHome
  let places = Places.Places {morningHome, eveningHome, morningStop, eveningStop}
      draft =
        Places.withMorningColumns places $
          DShuttleInterest.ShuttleInterest
            { DShuttleInterest.personId = personId,
              DShuttleInterest.passOrganizationId = company.id,
              DShuttleInterest.companyDomain = companyDomain,
              DShuttleInterest.pickupLat = req.homePickup.lat,
              DShuttleInterest.pickupLon = req.homePickup.lon,
              DShuttleInterest.pickupAddress = pickupAddress,
              DShuttleInterest.pickupLocationSource = req.homePickup.locationSource,
              DShuttleInterest.pickupAccuracyMeters = req.homePickup.accuracyMeters,
              DShuttleInterest.dropLat = req.office.lat,
              DShuttleInterest.dropLon = req.office.lon,
              DShuttleInterest.dropAddress = officeAddress,
              DShuttleInterest.dropLocationSource = req.office.locationSource,
              DShuttleInterest.dropAccuracyMeters = req.office.accuracyMeters,
              DShuttleInterest.tripType = req.tripType,
              -- a leg the employee did not ask for keeps no time
              DShuttleInterest.pickupTime = if needsPickupTime req.tripType then req.pickupTime else Nothing,
              DShuttleInterest.dropTime = if needsDropTime req.tripType then req.dropTime else Nothing,
              DShuttleInterest.daysOfWeek = nub req.daysOfWeek,
              -- editing the form keeps a pause; it ends only by resuming
              DShuttleInterest.pausedFrom = mbExisting >>= (.pausedFrom),
              DShuttleInterest.pausedUntil = mbExisting >>= (.pausedUntil),
              -- the vehicle they prefer (ANY: none); an older app sends none, and the one saved (theirs or ops') is kept
              DShuttleInterest.vehiclePreference = case req.vehiclePreference of
                Nothing -> mbExisting >>= (.vehiclePreference)
                Just API.ANY -> Nothing
                Just vehicle -> Just (show vehicle),
              -- set below: subscribing sets it once, and editing the form keeps it
              DShuttleInterest.startDate = mbExisting >>= (.startDate),
              DShuttleInterest.stopCode = Nothing,
              DShuttleInterest.stopName = Nothing,
              DShuttleInterest.stopLat = Nothing,
              DShuttleInterest.stopLon = Nothing,
              -- ops' review of the form they have, kept only when it is sent again unchanged (below)
              DShuttleInterest.stopStatus = (onBase >>= (.stopStatus) . fst) <|> Just DShuttleInterest.PENDING_APPROVAL,
              DShuttleInterest.stopRequestType = Just requestType,
              DShuttleInterest.stopReviewNote = onBase >>= (.stopReviewNote) . fst,
              DShuttleInterest.stopReviewedAt = onBase >>= (.stopReviewedAt) . fst,
              -- their base place is ops', not the form's: kept while they are with the same company
              DShuttleInterest.morningRouteId = onBase >>= (.morningRouteId) . fst,
              DShuttleInterest.morningTripId = onBase >>= (.morningTripId) . fst,
              DShuttleInterest.morningStopCode = onBase >>= (.morningStopCode) . fst,
              DShuttleInterest.eveningRouteId = onBase >>= (.eveningRouteId) . fst,
              DShuttleInterest.eveningTripId = onBase >>= (.eveningTripId) . fst,
              DShuttleInterest.eveningStopCode = onBase >>= (.eveningStopCode) . fst,
              DShuttleInterest.previousForm = mbOld >>= previousFormOf,
              DShuttleInterest.merchantId = person.merchantId,
              DShuttleInterest.merchantOperatingCityId = person.merchantOperatingCityId,
              DShuttleInterest.createdAt = maybe now (.createdAt) mbExisting,
              DShuttleInterest.updatedAt = now
            }
      -- any change to the form (a place or stop either way, the office, the commute) waits for ops; until they approve
      -- it the rider rides on the form they approved before (previousForm). Sending the same form again keeps ops'
      -- review, unless they rejected it: then it goes to them again.
      unchanged = maybe False (\(old, oldPlaces) -> formKeyOf old oldPlaces == formKeyOf draft places && old.stopStatus /= Just DShuttleInterest.REJECTED) onBase
      -- withdrawing a change: the form ops approved before it, sent back as it was, is that form again, approved
      withdrawn = do
        (old, oldPlaces) <- onBase
        guard (old.stopStatus `elem` [Just DShuttleInterest.PENDING_APPROVAL, Just DShuttleInterest.REJECTED])
        let (approved, approvedPlaces) = SShuttleConfig.inEffect (old, oldPlaces)
        guard (approved.stopStatus == Just DShuttleInterest.APPROVED && requestKeyOf approved approvedPlaces == requestKeyOf draft places)
        let (note, reviewedAt) = maybe (Nothing, Nothing) SShuttleConfig.approvedReview old.previousForm
        pure (approved {DShuttleInterest.stopReviewNote = note, DShuttleInterest.stopReviewedAt = reviewedAt, DShuttleInterest.updatedAt = now}, approvedPlaces)
  (interest, savedPlaces) <- case withdrawn of
    Just restored -> pure restored
    Nothing -> do
      startDate <- startDateOf person now onBase unchanged req (mbExisting >>= (.startDate))
      let subscribing = isNothing (mbExisting >>= (.startDate)) && isJust startDate
          form = if unchanged then draft else awaitingReview draft
      pure
        ( form
            { DShuttleInterest.startDate = startDate,
              -- subscribing again after discontinuing ends that stop
              DShuttleInterest.pausedFrom = if subscribing then Nothing else form.pausedFrom,
              DShuttleInterest.pausedUntil = if subscribing then Nothing else form.pausedUntil
            },
          places
        )
  Places.save interest savedPlaces
  case mbExisting of
    Just _ -> QShuttleInterest.updateByPrimaryKey interest
    Nothing -> QShuttleInterest.create interest
  -- subscribed now: their base route, trip and stop go on their form, so they ride from their start date
  when (isNothing (mbExisting >>= (.startDate)) && isJust interest.startDate) $
    DShuttleSession.subscribeToBase person.merchantOperatingCityId person.id
  pure Success

-- | The start date the form saves. Once set it is fixed (none keeps it; discontinuing clears it). Setting it is
-- subscribing: the form must be the one ops approved, sent unchanged, with the rider's stop on a route; the date a weekday
-- they ride, from tomorrow on (today's plan is fixed already).
startDateOf :: DP.Person -> UTCTime -> Maybe (DShuttleInterest.ShuttleInterest, Places.Places) -> Bool -> API.ShuttleInterestReq -> Maybe Day -> Environment.Flow (Maybe Day)
startDateOf person now onBase unchanged req saved = case (req.startDate, saved) of
  (Nothing, _) -> pure saved
  (Just date, Just kept)
    | date == kept -> pure saved
    | otherwise -> throwError $ InvalidRequest "Your shuttle start date is set already"
  (Just date, Nothing) -> do
    -- their stop is on the saved base (their form gets it only once they subscribe), or ops proposed them a new stop on a
    -- base route (planned there once they subscribe)
    onCopy <- not . null <$> DShuttleSession.basePlacesOf person.merchantOperatingCityId person.id.getId
    proposed <- not . null <$> DShuttleSession.proposedStopsOf person.id.getId
    let onRoute (old, _) = SShuttleConfig.isPlannable old && (onCopy || proposed || isJust (old.morningStopCode <|> old.eveningStopCode))
    unless (maybe False onRoute onBase) $ throwError $ InvalidRequest "You can subscribe once your stop is approved and on a route"
    unless unchanged $ throwError $ InvalidRequest "Subscribe with the commute that was approved; send changes to it on their own"
    timeDiff <- SShuttleConfig.cityTimeDiff person.merchantOperatingCityId
    when (date <= TripRules.localDay timeDiff now) $ throwError $ InvalidRequest "Pick a start date from tomorrow on"
    unless (dayOfWeek date `elem` req.daysOfWeek) $ throwError $ InvalidRequest "Pick a day you go to the office"
    pure (Just date)

-- | The home drop the form sets, when it is not the pickup (none: the same place).
homeDropOf :: API.ShuttleInterestReq -> Maybe API.ShuttlePlaceReq
homeDropOf req = mfilter (\d -> (d.lat, d.lon) /= (req.homePickup.lat, req.homePickup.lon)) req.homeDrop

-- | The form ops last approved, kept while a change waits for them: the app shows the change against it, and the rider is
-- planned on it until ops approve the change (SShuttleConfig.inEffect). Replacing an approved form (or one saved before
-- reviews) keeps that form; replacing a request still waiting, or a rejected one, keeps the approved form from before it.
previousFormOf :: (DShuttleInterest.ShuttleInterest, Places.Places) -> Maybe A.Value
previousFormOf (old, places) = case old.stopStatus of
  Nothing -> Just (approvedSnapshot old places)
  Just DShuttleInterest.APPROVED -> Just (approvedSnapshot old places)
  Just _ -> old.previousForm

-- | An approved form as previousForm keeps it: the app's ShuttleInterestDetails, with the places each way as the planner
-- needs them (stops with their points), what the rider asked for, and the mark that ops approved it.
approvedSnapshot :: DShuttleInterest.ShuttleInterest -> Places.Places -> A.Value
approvedSnapshot i places = case A.toJSON (mkInterestDetails i places) of
  A.Object o ->
    A.Object $
      KM.union
        ( KM.fromList
            [ (SShuttleConfig.approvedFormKey, A.Bool True),
              (SShuttleConfig.approvedPlacesKey, A.toJSON places),
              ("stopRequestType", A.toJSON i.stopRequestType),
              -- ops' review of it, given back when the rider withdraws a change to it
              ("stopReviewNote", A.toJSON i.stopReviewNote),
              ("stopReviewedAt", A.toJSON i.stopReviewedAt)
            ]
        )
        o
  other -> other

type FormKey = (((Double, Double), (Double, Double)), (Double, Double), DShuttleInterest.ShuttleTripType, (Maybe TimeOfDay, Maybe TimeOfDay), [Int], (Maybe Text, Maybe Text, Maybe DShuttleInterest.ShuttleStopRequestType), Maybe Text)

-- | What ops review on a form: the rider's places and stops each way and office, their commute, what they asked for and
-- the vehicle they prefer. Not the start date: subscribing never sends the form to ops.
formKeyOf :: DShuttleInterest.ShuttleInterest -> Places.Places -> FormKey
formKeyOf i p =
  ( ((p.morningHome.lat, p.morningHome.lon), (p.eveningHome.lat, p.eveningHome.lon)),
    (i.dropLat, i.dropLon),
    i.tripType,
    (i.pickupTime, i.dropTime),
    sort (nub (map fromEnum i.daysOfWeek)),
    ((.code) <$> p.morningStop, (.code) <$> p.eveningStop, i.stopRequestType),
    i.vehiclePreference
  )

-- | formKeyOf as the rider sends it: an own-location request carries no stop (the planner gives it one), so its stops are
-- not compared.
requestKeyOf :: DShuttleInterest.ShuttleInterest -> Places.Places -> FormKey
requestKeyOf i p = case formKeyOf i p of
  (homes, office, trip, times, days, (_, _, Just DShuttleInterest.CUSTOM_LOCATION), vehicle) -> (homes, office, trip, times, days, (Nothing, Nothing, Just DShuttleInterest.CUSTOM_LOCATION), vehicle)
  key -> key

-- | A changed form, sent to ops: it waits for their review, and the form they approved before stays the one ridden.
awaitingReview :: DShuttleInterest.ShuttleInterest -> DShuttleInterest.ShuttleInterest
awaitingReview i =
  i
    { DShuttleInterest.stopStatus = Just DShuttleInterest.PENDING_APPROVAL,
      DShuttleInterest.stopReviewNote = Nothing,
      DShuttleInterest.stopReviewedAt = Nothing
    }

-- | The caller's saved interest form, so the app can show it with an edit option (POST /shuttle/interest saves the
-- edit, replacing it). None for a new user, who gets the empty form.
getShuttleInterest :: (Maybe (Id DP.Person), Id DM.Merchant) -> Environment.Flow API.ShuttleInterestResp
getShuttleInterest (mbPersonId, _) = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  person <- QPerson.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  mbInterest <- QShuttleInterest.findByPrimaryKey personId
  mbForm <- forM mbInterest $ \i -> (i,) <$> Places.load i
  shuttleCfg <- SShuttleConfig.findShuttleConfig person.merchantOperatingCityId
  mbCompany <- fmap fst <$> SCorporate.findCorporateOrg person
  currentStop <- maybe (pure Nothing) (baseStopOf person mbCompany) mbForm
  pure
    API.ShuttleInterestResp
      { API.interest = uncurry mkInterestDetails <$> mbForm,
        API.allowNewStops = maybe False (SShuttleConfig.allowsAnyLocation shuttleCfg) mbCompany,
        API.stopStatus = mbInterest >>= (.stopStatus),
        API.stopRequestType = mbInterest >>= (.stopRequestType),
        -- ops typed it: shown to the rider as it is
        API.reviewNote = textAsReceived <$> (mbInterest >>= (.stopReviewNote)),
        API.reviewedAt = mbInterest >>= (.stopReviewedAt),
        API.currentStop = currentStop,
        -- a stored form that no longer reads as the API's shape is left out, not an error
        API.previousInterest = mbInterest >>= (.previousForm) >>= resultToMaybe . A.fromJSON
      }

-- | The stop the rider rides from now: their base stop (morning, else evening), which only saving the base changes. Its
-- name is the saved stop's when it is one of the rider's stops, else GIMS's; GIMS failing only loses the name (the code
-- is shown).
baseStopOf :: DP.Person -> Maybe DPassOrganization.PassOrganization -> (DShuttleInterest.ShuttleInterest, Places.Places) -> Environment.Flow (Maybe API.ShuttleCurrentStop)
baseStopOf person mbCompany (interest, places) = do
  -- before they subscribe their form has no base stop: it is on the saved base
  onCopy <- if isJust (interest.morningStopCode <|> interest.eveningStopCode) then pure [] else DShuttleSession.basePlacesOf person.merchantOperatingCityId interest.personId.getId
  case interest.morningStopCode <|> interest.eveningStopCode <|> listToMaybe [stop | (_, (_, _, stop)) <- sortOn (not . fst) onCopy] of
    Just code -> knownStop code
    -- a new stop ops proposed on a base route: shown until the base has their stop
    Nothing -> do
      proposed <- DShuttleSession.proposedStopsOf interest.personId.getId
      pure $ listToMaybe [API.ShuttleCurrentStop {API.stopCode = o.offerCode, API.name = o.offerName} | (_, o) <- sortOn (not . fst) proposed]
  where
    knownStop code = do
      name <- case find ((== code) . (.code)) (catMaybes [places.morningStop, places.eveningStop]) of
        Just stop -> pure (Just stop.name)
        Nothing -> maybe (pure Nothing) (gimsStopName code) mbCompany
      -- a stop the planner made for the rider (CORP_…) may not be named in GIMS: its name is on their rides there
      name' <- maybe (rideStopName code) (pure . Just) name
      pure $ Just API.ShuttleCurrentStop {API.stopCode = code, API.name = fromMaybe code name'}
    rideStopName code = do
      result <- withTryCatch "getShuttleInterest:rideStopName" $ do
        rides <- DShuttleSession.upcomingRides person
        pure $ listToMaybe [n | (date, session, view) <- rides, let t = mkTripResp date session view, t.stopCode == Just code, Just n <- [t.stopName], not (T.null (T.strip n))]
      pure $ either (const Nothing) identity result
    gimsStopName code company = do
      result <- withTryCatch "getShuttleInterest:baseStopName" $ do
        moc <- CQMOC.findById person.merchantOperatingCityId >>= fromMaybeM (MerchantOperatingCityNotFound person.merchantOperatingCityId.getId)
        mappings <- DShuttleSession.companyGimsMappings moc company
        pure $ (.stopName) <$> find ((== code) . (.stopCode)) mappings
      pure $ either (const Nothing) identity result

-- | The rider's stop each way for the form they submit, and what the form asks for. The company's stop mode (set by ops)
-- decides what it takes:
--
-- * GIMS stops: one of the company's stops in GIMS (from /shuttle/stops or /shuttle/stops/nearby) each way; the evening
--   home drop's own when it is another place, else the pickup's;
-- * any location: their places themselves (the planner plans a stop at each once ops approve it), or GIMS stops.
--
-- A place left as it was keeps the stop the planner gave it. One place both ways always has one stop both ways. Every
-- change waits for ops to approve or reject it (postShuttleInterest).
formStops ::
  DP.Person ->
  DPassOrganization.PassOrganization ->
  DRC.CorporateShuttleConfig ->
  Maybe (DShuttleInterest.ShuttleInterest, Places.Places) ->
  API.ShuttleInterestReq ->
  Places.Home ->
  Places.Home ->
  Environment.Flow (Maybe Places.Stop, Maybe Places.Stop, DShuttleInterest.ShuttleStopRequestType)
formStops person company shuttleCfg sameCompany req morningHome eveningHome =
  case nonEmpty req.homePickup.stopCode of
    Just code -> do
      moc <- CQMOC.findById person.merchantOperatingCityId >>= fromMaybeM (MerchantOperatingCityNotFound person.merchantOperatingCityId.getId)
      (_, pickups) <- DShuttleSession.companyGimsStops moc company
      let gimsStop c = do
            m <- find ((== c) . (.stopCode)) pickups & fromMaybeM (InvalidRequest "That is not one of your company's shuttle stops")
            let point = stopPointOf m
            pure Places.Stop {code = m.stopCode, name = m.stopName, lat = point.lat, lon = point.lon}
      morningStop <- gimsStop code
      eveningStop <-
        if sameHome
          then pure morningStop
          else nonEmpty (req.homeDrop >>= (.stopCode)) & fromMaybeM (InvalidRequest "Pick the shuttle stop for your home drop") >>= gimsStop
      pure (Just morningStop, Just eveningStop, DShuttleInterest.GIMS_STOP)
    Nothing
      | not (SShuttleConfig.allowsAnyLocation (Just shuttleCfg) company) -> throwError $ InvalidRequest "Pick one of your company's shuttle stops"
      | isJust (nonEmpty (req.homeDrop >>= (.stopCode))) -> throwError $ InvalidRequest "Pick the shuttle stop for your pickup too"
      | otherwise -> do
        -- the same location keeps the stop the planner gave it
        let ownLocation = mfilter ((/= Just DShuttleInterest.GIMS_STOP) . (.stopRequestType) . fst) sameCompany
            kept home stopOf homeOf = do
              (_, old) <- ownLocation
              guard (samePoint (homeOf old) home)
              stopOf old
            morningStop = kept morningHome (.morningStop) (.morningHome)
            eveningStop = if sameHome then morningStop else kept eveningHome (.eveningStop) (.eveningHome)
        pure (morningStop, eveningStop, DShuttleInterest.CUSTOM_LOCATION)
  where
    sameHome = samePoint morningHome eveningHome
    samePoint (a :: Places.Home) (b :: Places.Home) = a.lat == b.lat && a.lon == b.lon
    nonEmpty = mfilter (not . T.null) . fmap T.strip

resultToMaybe :: A.Result a -> Maybe a
resultToMaybe r = case r of
  A.Success a -> Just a
  A.Error _ -> Nothing

stopPointOf :: NandiTypes.RouteStopMappingInMemoryServer -> Maps.LatLong
stopPointOf m = m.stopPoint

mkInterestDetails :: DShuttleInterest.ShuttleInterest -> Places.Places -> API.ShuttleInterestDetails
mkInterestDetails i places =
  API.ShuttleInterestDetails
    { API.companyDomain = i.companyDomain,
      API.homePickup = placeOf places.morningHome i.pickupLocationSource i.pickupAccuracyMeters places.morningStop,
      -- the form keeps no GPS details for another drop place
      API.homeDrop = if Places.sameHome places then Nothing else Just (placeOf places.eveningHome Nothing Nothing places.eveningStop),
      API.office = placeOf Places.Home {lat = i.dropLat, lon = i.dropLon, address = i.dropAddress} i.dropLocationSource i.dropAccuracyMeters Nothing,
      API.tripType = i.tripType,
      API.pickupTime = i.pickupTime,
      API.dropTime = i.dropTime,
      API.daysOfWeek = i.daysOfWeek,
      API.pausedFrom = i.pausedFrom,
      API.pausedUntil = i.pausedUntil,
      API.vehiclePreference = i.vehiclePreference,
      API.startDate = i.startDate,
      API.morningRouteId = i.morningRouteId,
      API.eveningRouteId = i.eveningRouteId,
      API.submittedAt = i.createdAt,
      API.updatedAt = i.updatedAt
    }
  where
    placeOf (h :: Places.Home) locationSource accuracyMeters mbStop =
      API.ShuttlePlace
        { API.lat = h.lat,
          API.lon = h.lon,
          API.address = h.address,
          API.locationSource = locationSource,
          API.accuracyMeters = accuracyMeters,
          API.stop = stopOf mbStop
        }
    stopOf mbStop = (\(s :: Places.Stop) status -> API.ShuttleInterestStop {API.stopCode = s.code, API.name = s.name, API.status = status}) <$> mbStop <*> i.stopStatus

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
  checkPlace "pickup" req.homePickup
  checkPlace "office" req.office
  forM_ req.homeDrop (checkPlace "home drop")
  when (isJust (mfilter (not . T.null) (T.strip <$> req.office.stopCode))) $ throwError $ InvalidRequest "The office takes no shuttle stop"
  when (needsPickupTime req.tripType && isNothing req.pickupTime) $
    throwError $
      InvalidRequest "Pickup time is required for this trip type"
  when (needsDropTime req.tripType && isNothing req.dropTime) $
    throwError $
      InvalidRequest "Drop time is required for this trip type"
  when (null req.daysOfWeek) $ throwError $ InvalidRequest "Select at least one day of the week"
  where
    checkPlace leg (place :: API.ShuttlePlaceReq) = do
      unless (validLatLon place.lat place.lon) $ throwError $ InvalidRequest ("Invalid " <> leg <> " location")
      checkGps leg place.locationSource place.accuracyMeters
    validLatLon lat lon = lat >= -90 && lat <= 90 && lon >= -180 && lon <= 180 && not (lat == 0 && lon == 0)
    -- a GPS location must say how accurate it is, and be accurate enough to plan a pickup point 500 m away from; else
    -- the employee is asked to search for their address instead of the form keeping an approximate point
    checkGps leg source accuracy = when (source == Just DShuttleInterest.GPS) $ case accuracy of
      Nothing -> throwError $ InvalidRequest ("The " <> leg <> " GPS location has no accuracy; search for the address instead")
      Just meters
        | meters <= 0 || meters > maxGpsAccuracyMeters ->
          throwError $ InvalidRequest ("The " <> leg <> " GPS location is only accurate to " <> show (round meters :: Int) <> " m; search for the address instead")
      Just _ -> pure ()

-- | Worse than this, a GPS fix could be on the wrong street.
maxGpsAccuracyMeters :: Double
maxGpsAccuracyMeters = 50

-- | The address given, or else the formatted address of those exact coordinates (the coordinates are never changed).
resolveAddress :: DP.Person -> Text -> API.ShuttlePlaceReq -> Environment.Flow Text
resolveAddress person leg API.ShuttlePlaceReq {lat, lon, address = mbAddress} = case mfilter (not . T.null) (T.strip <$> mbAddress) of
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

-- | The employee's trip on a date and session: cancelled or not; once its plan is fixed, its stop, route, trip and times,
-- and whether it can still be cancelled or rescheduled.
getShuttleTrip :: (Maybe (Id DP.Person), Id DM.Merchant) -> Day -> DShuttleTrip.ShuttleSession -> Environment.Flow API.ShuttleTripResp
getShuttleTrip (mbPersonId, _) serviceDate session = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  person <- QPerson.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  mkTripResp serviceDate session <$> DShuttleSession.riderTripView person serviceDate session

-- | The caller's rides to show now, like scheduled rides: from showRideBeforeSec before boarding until the shuttle arrives.
getShuttleTripsUpcoming :: (Maybe (Id DP.Person), Id DM.Merchant) -> Environment.Flow API.ShuttleUpcomingTripsResp
getShuttleTripsUpcoming (mbPersonId, _) = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  person <- QPerson.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  rides <- DShuttleSession.upcomingRides person
  pure API.ShuttleUpcomingTripsResp {trips = [mkTripResp date session view | (date, session, view) <- rides]}

-- | The other times the caller can move their trip of a date and session to: the same stop, a free seat.
getShuttleTripRescheduleOptions :: (Maybe (Id DP.Person), Id DM.Merchant) -> Day -> DShuttleTrip.ShuttleSession -> Environment.Flow API.ShuttleRescheduleOptionsResp
getShuttleTripRescheduleOptions (mbPersonId, _) serviceDate session = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  person <- QPerson.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  options <- DShuttleSession.rescheduleOptions person serviceDate session
  pure
    API.ShuttleRescheduleOptionsResp
      { options =
          [ API.ShuttleRescheduleOption
              { routeId = o.optionRouteId,
                tripId = o.optionTripId,
                boardingTime = o.optionBoardingAt,
                arrivalTime = o.optionArrivalAt,
                freeSeats = o.optionFreeSeats
              }
            | o <- options
          ]
      }

-- | Move the caller's trip onto one of those times, while its change window is open.
postShuttleTripReschedule :: (Maybe (Id DP.Person), Id DM.Merchant) -> API.ShuttleTripRescheduleReq -> Environment.Flow APISuccess
postShuttleTripReschedule (mbPersonId, _) req = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  person <- QPerson.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  DShuttleSession.rescheduleTrip person req.serviceDate req.session req.tripId
  pure Success

mkTripResp :: Day -> DShuttleTrip.ShuttleSession -> DShuttleSession.RiderTripView -> API.ShuttleTripResp
mkTripResp serviceDate session view =
  API.ShuttleTripResp
    { serviceDate,
      session,
      status = (.status) <$> trip,
      finalised = view.viewFinalised,
      stopCode = trip >>= (.stopCode),
      stopName = ((.name) . (.legStop) <$> view.viewLeg) <|> (trip >>= (.stopName)),
      stopLat = ((.lat) . (.legStop) <$> view.viewLeg) <|> (trip >>= (.stopLat)),
      stopLon = ((.lon) . (.legStop) <$> view.viewLeg) <|> (trip >>= (.stopLon)),
      routeId = trip >>= (.routeId),
      tripId = trip >>= (.tripId),
      boardingTime = fst <$> view.viewTimes,
      arrivalTime = snd <$> view.viewTimes,
      showRide = view.viewShowRide,
      changeWindowClosesAt = view.viewChangeClosesAt,
      canCancel = view.viewCanCancel,
      canUndoCancel = view.viewCanUndoCancel,
      canReschedule = view.viewCanReschedule,
      officeName = trip >>= (.officeName),
      plan = trip >>= (.chosenPlan),
      driverName = (.driverName) <$> ride,
      fare = mkPriceAPIEntity <$> view.viewFare,
      driverMobileNumber = ride >>= (.driverMobileNumber),
      vehicleNumber = (.vehicleNumber) <$> ride,
      vehicleModel = (.vehicleModel) <$> ride
    }
  where
    trip = view.viewTrip
    ride :: Maybe DRide.Ride
    ride = view.viewDriverRide

-- | The company's stops as GIMS serves them: every stop on the company's routes (CORP-<ORG>-...) in the city's corporate
-- feed. The one nearest the company's office is the office stop; the rest are pickups, nearest the employee's home first.
-- Every pickup is listed, however far from the saved home: the employee picks their pickup from this list.
-- Empty until ops load the planned feed into GIMS.
getShuttleStops :: (Maybe (Id DP.Person), Id DM.Merchant) -> Environment.Flow API.ShuttleStopsResp
getShuttleStops (mbPersonId, _) = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  person <- QPerson.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  (company, _) <- SCorporate.requireCorporateOrg person
  home <- QShuttleInterest.findByPrimaryKey personId >>= mapM (fmap (\p -> Maps.LatLong p.morningHome.lat p.morningHome.lon) . Places.load)
  moc <- CQMOC.findById person.merchantOperatingCityId >>= fromMaybeM (MerchantOperatingCityNotFound person.merchantOperatingCityId.getId)
  mappings <- DShuttleSession.companyGimsMappings moc company
  let (office, pickups) = DShuttleSession.splitOfficeStop company mappings
      distance m = (\h -> round (RP.metersBetween (stopPointOf m) h)) <$> home
  pure
    API.ShuttleStopsResp
      { companyName = Just company.name,
        officeStopCode = (.stopCode) <$> office,
        officeName = (.stopName) <$> office,
        stops = map (\m -> stopItem (routesOf mappings) m (distance m)) (sortOn distance pickups)
      }

-- | The routes each stop is on.
routesOf :: [NandiTypes.RouteStopMappingInMemoryServer] -> Text -> [Text]
routesOf mappings code = nub [m.routeCode | m <- mappings, m.stopCode == code]

stopItem :: (Text -> [Text]) -> NandiTypes.RouteStopMappingInMemoryServer -> Maybe Int -> API.ShuttleStopItem
stopItem routes m distanceMeters = API.ShuttleStopItem {stopCode = m.stopCode, name = m.stopName, lat = (stopPointOf m).lat, lon = (stopPointOf m).lon, distanceMeters, routeCodes = routes m.stopCode}

-- | For a rider picking their location when new stops are not allowed: the company's stop it is at (within the city's
-- stopSnapMeters), else the nearest nearestStopsCount stops to pick from. Distances are straight-line metres.
getShuttleStopsNearby :: (Maybe (Id DP.Person), Id DM.Merchant) -> Double -> Double -> Environment.Flow API.ShuttleNearbyStopsResp
getShuttleStopsNearby (mbPersonId, _) lat lon = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  person <- QPerson.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  (company, _) <- SCorporate.requireCorporateOrg person
  shuttleCfg <- SShuttleConfig.getShuttleConfig person.merchantOperatingCityId
  moc <- CQMOC.findById person.merchantOperatingCityId >>= fromMaybeM (MerchantOperatingCityNotFound person.merchantOperatingCityId.getId)
  mappings <- DShuttleSession.companyGimsMappings moc company
  let (_, pickups) = DShuttleSession.splitOfficeStop company mappings
      place = Maps.LatLong lat lon
      distance m = round (RP.metersBetween (stopPointOf m) place) :: Int
      sorted = sortOn distance pickups
      item m = stopItem (routesOf mappings) m (Just (distance m))
  pure
    API.ShuttleNearbyStopsResp
      { atStop = item <$> find ((<= shuttleCfg.stopSnapMeters) . distance) (take 1 sorted),
        nearest = map item (take (max 0 shuttleCfg.nearestStopsCount) sorted)
      }

-- | The subscription page's commute choices: the days and direction saved on the employee's interest form.
getShuttleCommute :: (Maybe (Id DP.Person), Id DM.Merchant) -> Environment.Flow API.ShuttleCommute
getShuttleCommute (mbPersonId, _) = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  interest <- QShuttleInterest.findByPrimaryKey personId >>= fromMaybeM (InvalidRequest "Fill the shuttle interest form first")
  pure API.ShuttleCommute {daysOfWeek = interest.daysOfWeek, tripType = interest.tripType}

-- | Change the days and direction on the subscription page (a change waits for ops, as on the form): each session's riders follow them (a morning rider rides
-- TO_OFFICE or ROUND_TRIP on those days, an evening rider TO_HOME or ROUND_TRIP). A direction needs its time from the form.
postShuttleCommute :: (Maybe (Id DP.Person), Id DM.Merchant) -> API.ShuttleCommute -> Environment.Flow APISuccess
postShuttleCommute (mbPersonId, _) req = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  interest <- QShuttleInterest.findByPrimaryKey personId >>= fromMaybeM (InvalidRequest "Fill the shuttle interest form first")
  when (null req.daysOfWeek) $ throwError $ InvalidRequest "Select at least one day of the week"
  when (needsPickupTime req.tripType && isNothing interest.pickupTime) $ throwError $ InvalidRequest "Add your office arrival time on the interest form first"
  when (needsDropTime req.tripType && isNothing interest.dropTime) $ throwError $ InvalidRequest "Add your leaving time on the interest form first"
  now <- getCurrentTime
  places <- Places.load interest
  let edited = interest {DShuttleInterest.daysOfWeek = nub req.daysOfWeek, DShuttleInterest.tripType = req.tripType, DShuttleInterest.updatedAt = now}
  -- new days or a new direction wait for ops, like any change of the form: until then the approved ones are ridden
  QShuttleInterest.updateByPrimaryKey $
    if formKeyOf edited places == formKeyOf interest places
      then edited
      else (awaitingReview edited) {DShuttleInterest.previousForm = previousFormOf (interest, places)}
  pure Success

-- | Subscribe for a month from today (mock payment, for the local demo): the commute is saved on the interest form and
-- the pass term is Active at once, with the chosen pickup stop as its source stop (the session plan puts the rider there).
postShuttleSubscribe :: (Maybe (Id DP.Person), Id DM.Merchant) -> API.ShuttleSubscribeReq -> Environment.Flow API.ShuttleSubscriptionResp
postShuttleSubscribe (mbPersonId, merchantId) req = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  person <- QPerson.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  when (T.null (T.strip req.stopCode)) $ throwError $ InvalidRequest "Pick your pickup stop"
  void $ postShuttleCommute (mbPersonId, merchantId) API.ShuttleCommute {daysOfWeek = req.daysOfWeek, tripType = req.tripType}
  -- the stop subscribed for becomes the one on the form, so every session plans the rider there once ops approved it: the
  -- stop they already had keeps its review, another one is a new request that waits for ops
  (company, _) <- SCorporate.requireCorporateOrg person
  moc <- CQMOC.findById person.merchantOperatingCityId >>= fromMaybeM (MerchantOperatingCityNotFound person.merchantOperatingCityId.getId)
  (_, pickups) <- DShuttleSession.companyGimsStops moc company
  forM_ (find ((== req.stopCode) . (.stopCode)) pickups) $ \m -> do
    interest <- QShuttleInterest.findByPrimaryKey personId >>= fromMaybeM (InvalidRequest "Fill the shuttle interest form first")
    places <- Places.load interest
    stampedAt <- getCurrentTime
    let point = stopPointOf m
        stop = Places.Stop {code = m.stopCode, name = m.stopName, lat = point.lat, lon = point.lon}
        -- the stop subscribed for is the morning one, and the evening one too when they are dropped where they are picked up
        new = places {Places.morningStop = Just stop, Places.eveningStop = if Places.sameHome places then Just stop else places.eveningStop}
        unchanged = ((.code) <$> places.morningStop) == Just m.stopCode && interest.stopStatus /= Just DShuttleInterest.REJECTED
    Places.save interest new
    QShuttleInterest.updateByPrimaryKey
      (Places.withMorningColumns new interest)
        { DShuttleInterest.stopStatus = if unchanged then interest.stopStatus else Just DShuttleInterest.PENDING_APPROVAL,
          DShuttleInterest.stopRequestType = Just DShuttleInterest.GIMS_STOP,
          DShuttleInterest.stopReviewNote = if unchanged then interest.stopReviewNote else Nothing,
          DShuttleInterest.stopReviewedAt = if unchanged then interest.stopReviewedAt else Nothing,
          DShuttleInterest.previousForm = if unchanged then interest.previousForm else previousFormOf (interest, places),
          DShuttleInterest.updatedAt = stampedAt
        }
  timeDiff <- SShuttleConfig.cityTimeDiff person.merchantOperatingCityId
  now <- getCurrentTime
  passId <- Id <$> generateGUID
  paymentId <- Id <$> generateGUID
  orderId <- Id <$> generateGUID
  let today = TripRules.localDay timeDiff now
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
  timeDiff <- SShuttleConfig.cityTimeDiff person.merchantOperatingCityId
  now <- getCurrentTime
  let today = TripRules.localDay timeDiff now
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

-- | Pause the shuttle from a date, through untilDate or (without one) until the rider resumes: they are left out of every
-- session not yet planned on those dates. Stopping it (no untilDate) is discontinuing: it also clears the start date, so
-- the rider is no longer subscribed. Trips on sessions whose cancellation window has closed stay booked (their routes are
-- final), and the answer says how many.
postShuttleInterestPause :: (Maybe (Id DP.Person), Id DM.Merchant) -> API.ShuttlePauseReq -> Environment.Flow API.ShuttlePauseResp
postShuttleInterestPause (mbPersonId, _) req = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  person <- QPerson.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  interest <- QShuttleInterest.findByPrimaryKey personId >>= fromMaybeM (InvalidRequest "Fill the shuttle interest form first")
  timeDiff <- SShuttleConfig.cityTimeDiff person.merchantOperatingCityId
  now <- getCurrentTime
  when (req.fromDate < TripRules.localDay timeDiff now) $ throwError $ InvalidRequest "A pause cannot start in the past"
  whenJust req.untilDate $ \untilDate -> when (untilDate < req.fromDate) $ throwError $ InvalidRequest "A pause cannot end before it starts"
  -- stopping it (no end) also ends the subscription: subscribing again sets a new start date
  let startDate = if isNothing req.untilDate then Nothing else interest.startDate
  QShuttleInterest.updateByPrimaryKey interest {DShuttleInterest.pausedFrom = Just req.fromDate, DShuttleInterest.pausedUntil = req.untilDate, DShuttleInterest.startDate = startDate, DShuttleInterest.updatedAt = now}
  (tripsCancelled, tripsKept) <- DShuttleSession.cancelTripsInPause person req.fromDate req.untilDate
  pure API.ShuttlePauseResp {tripsCancelled, tripsKept}

-- | End the pause: the rider is planned again from the next session whose plan is not fixed yet.
postShuttleInterestResume :: (Maybe (Id DP.Person), Id DM.Merchant) -> Environment.Flow APISuccess
postShuttleInterestResume (mbPersonId, _) = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  interest <- QShuttleInterest.findByPrimaryKey personId >>= fromMaybeM (InvalidRequest "Fill the shuttle interest form first")
  now <- getCurrentTime
  QShuttleInterest.updateByPrimaryKey interest {DShuttleInterest.pausedFrom = Nothing, DShuttleInterest.pausedUntil = Nothing, DShuttleInterest.updatedAt = now}
  pure Success

-- | The home screen's corporate shuttle banner, for the riders the city's corporateShuttleConfig targets (bannerEnabled;
-- employees of bannerCompanyIds, or of any onboarded company; riders without a verified work email only with
-- bannerForUnverifiedRiders). It asks a targeted rider for the next step: verify their work email, fill the interest
-- form, or resume a paused shuttle. Hidden in a city without the corporate shuttle, and for a rider with nothing to do.
getShuttleBanner :: (Maybe (Id DP.Person), Id DM.Merchant) -> Environment.Flow API.ShuttleBannerResp
getShuttleBanner (mbPersonId, _) = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  person <- QPerson.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  action <-
    SShuttleConfig.findShuttleConfig person.merchantOperatingCityId >>= \case
      Just (cfg :: DRC.CorporateShuttleConfig) | cfg.bannerEnabled -> do
        mbCompany <- fmap fst <$> SCorporate.findCorporateOrg person
        mbInterest <- QShuttleInterest.findByPrimaryKey personId
        timeDiff <- SShuttleConfig.cityTimeDiff person.merchantOperatingCityId
        today <- TripRules.localDay timeDiff <$> getCurrentTime
        let targeted company = maybe True (company.id.getId `elem`) cfg.bannerCompanyIds
            verified = person.businessProfileVerified == Just True
        pure $ case (mbCompany, mbInterest) of
          (Just company, _) | not (targeted company) -> Nothing
          (Just _, Nothing) -> Just API.FILL_INTEREST
          (Just _, Just interest) | TripRules.pausedOn today interest -> Just API.RESUME
          (Just _, Just _) -> Nothing
          (Nothing, _) | not verified && cfg.bannerForUnverifiedRiders -> Just API.VERIFY_WORK_EMAIL
          (Nothing, _) -> Nothing
      _ -> pure Nothing
  pure API.ShuttleBannerResp {showBanner = isJust action, action}
