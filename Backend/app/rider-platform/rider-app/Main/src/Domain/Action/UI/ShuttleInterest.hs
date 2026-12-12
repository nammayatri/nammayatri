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
import Data.Time (Day, addDays)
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
  shuttleCfg <- SShuttleConfig.getShuttleConfig person.merchantOperatingCityId
  stop <- formStop person company shuttleCfg mbExisting req
  let onBase = mfilter ((== company.id) . (.passOrganizationId)) mbExisting
      draft =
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
            -- editing the form keeps a pause; it ends only by resuming
            DShuttleInterest.pausedFrom = mbExisting >>= (.pausedFrom),
            DShuttleInterest.pausedUntil = mbExisting >>= (.pausedUntil),
            DShuttleInterest.stopCode = stop.formStopCode,
            DShuttleInterest.stopName = stop.formStopName,
            DShuttleInterest.stopLat = stop.formStopLat,
            DShuttleInterest.stopLon = stop.formStopLon,
            DShuttleInterest.stopStatus = stop.formStopStatus,
            DShuttleInterest.stopRequestType = stop.formRequestType,
            DShuttleInterest.stopReviewNote = stop.formReviewNote,
            DShuttleInterest.stopReviewedAt = stop.formReviewedAt,
            -- their base place is ops', not the form's: kept while they are with the same company
            DShuttleInterest.morningRouteId = onBase >>= (.morningRouteId),
            DShuttleInterest.morningTripId = onBase >>= (.morningTripId),
            DShuttleInterest.morningStopCode = onBase >>= (.morningStopCode),
            DShuttleInterest.eveningRouteId = onBase >>= (.eveningRouteId),
            DShuttleInterest.eveningTripId = onBase >>= (.eveningTripId),
            DShuttleInterest.eveningStopCode = onBase >>= (.eveningStopCode),
            DShuttleInterest.previousForm = mbExisting >>= previousFormOf,
            DShuttleInterest.merchantId = person.merchantId,
            DShuttleInterest.merchantOperatingCityId = person.merchantOperatingCityId,
            DShuttleInterest.createdAt = maybe now (.createdAt) mbExisting,
            DShuttleInterest.updatedAt = now
          }
      -- any change to the form (place, office, commute or stop) waits for ops; until they approve it the rider rides on
      -- the form they approved before (previousForm). Sending the same form again keeps ops' review.
      interest
        | maybe False ((== formKeyOf draft) . formKeyOf) onBase = draft
        | otherwise = awaitingReview draft
  case mbExisting of
    Just _ -> QShuttleInterest.updateByPrimaryKey interest
    Nothing -> QShuttleInterest.create interest
  pure Success

-- | The form ops last approved, kept while a change waits for them: the app shows the change against it, and the rider is
-- planned on it until ops approve the change (SShuttleConfig.inEffect). Replacing an approved form (or one saved before
-- reviews) keeps that form; replacing a request still waiting, or a rejected one, keeps the approved form from before it.
previousFormOf :: DShuttleInterest.ShuttleInterest -> Maybe A.Value
previousFormOf old = case old.stopStatus of
  Nothing -> Just (approvedSnapshot old)
  Just DShuttleInterest.APPROVED -> Just (approvedSnapshot old)
  Just _ -> old.previousForm

-- | An approved form as previousForm keeps it: the app's ShuttleInterestDetails, with the stop the planner needs and the
-- mark that ops approved it.
approvedSnapshot :: DShuttleInterest.ShuttleInterest -> A.Value
approvedSnapshot i = case A.toJSON (mkInterestDetails i) of
  A.Object o ->
    A.Object $
      KM.union
        ( KM.fromList
            [ (SShuttleConfig.approvedFormKey, A.Bool True),
              ("stopCode", A.toJSON i.stopCode),
              ("stopName", A.toJSON i.stopName),
              ("stopLat", A.toJSON i.stopLat),
              ("stopLon", A.toJSON i.stopLon),
              ("stopRequestType", A.toJSON i.stopRequestType)
            ]
        )
        o
  other -> other

-- | What ops review on a form: the rider's place and office, their commute, and their stop.
formKeyOf :: DShuttleInterest.ShuttleInterest -> ((Double, Double), (Double, Double), DShuttleInterest.ShuttleTripType, (Maybe TimeOfDay, Maybe TimeOfDay), [Int], (Maybe Text, Maybe DShuttleInterest.ShuttleStopRequestType))
formKeyOf i = ((i.pickupLat, i.pickupLon), (i.dropLat, i.dropLon), i.tripType, (i.pickupTime, i.dropTime), sort (nub (map fromEnum i.daysOfWeek)), (i.stopCode, i.stopRequestType))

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
  shuttleCfg <- SShuttleConfig.findShuttleConfig person.merchantOperatingCityId
  mbCompany <- fmap fst <$> SCorporate.findCorporateOrg person
  currentStop <- maybe (pure Nothing) (baseStopOf person mbCompany) mbInterest
  pure
    API.ShuttleInterestResp
      { API.interest = mkInterestDetails <$> mbInterest,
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
-- name is the saved stop's when it is that stop, else GIMS's; GIMS failing only loses the name (the code is shown).
baseStopOf :: DP.Person -> Maybe DPassOrganization.PassOrganization -> DShuttleInterest.ShuttleInterest -> Environment.Flow (Maybe API.ShuttleCurrentStop)
baseStopOf person mbCompany interest = case interest.morningStopCode <|> interest.eveningStopCode of
  Nothing -> pure Nothing
  Just code -> do
    name <-
      if interest.stopCode == Just code && isJust interest.stopName
        then pure interest.stopName
        else maybe (pure Nothing) (gimsStopName code) mbCompany
    -- a stop the planner made for the rider (CORP_…) may not be named in GIMS: its name is on their rides there
    name' <- maybe (rideStopName code) (pure . Just) name
    pure $ Just API.ShuttleCurrentStop {API.stopCode = code, API.name = fromMaybe code name'}
  where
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

-- | The stop request a saved form carries, and ops' review of it.
data FormStop = FormStop
  { formStopCode :: Maybe Text,
    formStopName :: Maybe Text,
    formStopLat :: Maybe Double,
    formStopLon :: Maybe Double,
    formStopStatus :: Maybe DShuttleInterest.ShuttleStopStatus,
    formRequestType :: Maybe DShuttleInterest.ShuttleStopRequestType,
    formReviewNote :: Maybe Text,
    formReviewedAt :: Maybe UTCTime
  }

-- | The rider's stop request for the form they submit. The company's stop mode (set by ops) decides what it takes:
--
-- * GIMS stops: one of the company's stops in GIMS (from /shuttle/stops or /shuttle/stops/nearby);
-- * any location: their pickup location itself (the planner plans a stop there once ops approve it), or a GIMS stop.
--
-- Every request waits for ops to approve or reject it. Keeping the same stop keeps ops' review of it here, unless it was
-- rejected; postShuttleInterest then sends any other change of the form (days, times, place) to ops as well.
formStop :: DP.Person -> DPassOrganization.PassOrganization -> DRC.CorporateShuttleConfig -> Maybe DShuttleInterest.ShuttleInterest -> API.ShuttleInterestReq -> Environment.Flow FormStop
formStop person company shuttleCfg mbExisting req = case T.strip <$> req.stopCode of
  Just code | not (T.null code) -> do
    moc <- CQMOC.findById person.merchantOperatingCityId >>= fromMaybeM (MerchantOperatingCityNotFound person.merchantOperatingCityId.getId)
    (_, pickups) <- DShuttleSession.companyGimsStops moc company
    m <- find ((== code) . (.stopCode)) pickups & fromMaybeM (InvalidRequest "That is not one of your company's shuttle stops")
    let point = stopPointOf m
        same old = old.stopRequestType /= Just DShuttleInterest.CUSTOM_LOCATION && old.stopCode == Just m.stopCode
    pure $ reviewed same FormStop {formStopCode = Just m.stopCode, formStopName = Just m.stopName, formStopLat = Just point.lat, formStopLon = Just point.lon, formStopStatus = Nothing, formRequestType = Just DShuttleInterest.GIMS_STOP, formReviewNote = Nothing, formReviewedAt = Nothing}
  _
    | not (SShuttleConfig.allowsAnyLocation (Just shuttleCfg) company) -> throwError $ InvalidRequest "Pick one of your company's shuttle stops"
    | otherwise -> do
      let same old = old.stopRequestType /= Just DShuttleInterest.GIMS_STOP && old.pickupLat == req.pickupLat && old.pickupLon == req.pickupLon
          -- the same location keeps the stop the planner gave it
          kept = mfilter same sameCompany
      pure $
        reviewed
          same
          FormStop
            { formStopCode = kept >>= (.stopCode),
              formStopName = kept >>= (.stopName),
              formStopLat = kept >>= (.stopLat),
              formStopLon = kept >>= (.stopLon),
              formStopStatus = Nothing,
              formRequestType = Just DShuttleInterest.CUSTOM_LOCATION,
              formReviewNote = Nothing,
              formReviewedAt = Nothing
            }
  where
    sameCompany = mfilter ((== company.id) . (.passOrganizationId)) mbExisting
    -- an unchanged request keeps ops' review (approved, or still waiting); anything else waits for ops
    reviewed same fs = case mfilter same sameCompany of
      Just old
        | old.stopStatus /= Just DShuttleInterest.REJECTED ->
          fs {formStopStatus = old.stopStatus <|> Just DShuttleInterest.PENDING_APPROVAL, formReviewNote = old.stopReviewNote, formReviewedAt = old.stopReviewedAt}
      _ -> fs {formStopStatus = Just DShuttleInterest.PENDING_APPROVAL}

resultToMaybe :: A.Result a -> Maybe a
resultToMaybe r = case r of
  A.Success a -> Just a
  A.Error _ -> Nothing

stopPointOf :: NandiTypes.RouteStopMappingInMemoryServer -> Maps.LatLong
stopPointOf m = m.stopPoint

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
      API.pausedFrom = i.pausedFrom,
      API.pausedUntil = i.pausedUntil,
      API.stop = (\code name status -> API.ShuttleInterestStop {API.stopCode = code, API.name = name, API.status = status}) <$> i.stopCode <*> i.stopName <*> i.stopStatus,
      API.morningRouteId = i.morningRouteId,
      API.eveningRouteId = i.eveningRouteId,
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
  home <- fmap (\i -> Maps.LatLong i.pickupLat i.pickupLon) <$> QShuttleInterest.findByPrimaryKey personId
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
  let edited = interest {DShuttleInterest.daysOfWeek = nub req.daysOfWeek, DShuttleInterest.tripType = req.tripType, DShuttleInterest.updatedAt = now}
  -- new days or a new direction wait for ops, like any change of the form: until then the approved ones are ridden
  QShuttleInterest.updateByPrimaryKey $
    if formKeyOf edited == formKeyOf interest
      then edited
      else (awaitingReview edited) {DShuttleInterest.previousForm = previousFormOf interest}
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
    stampedAt <- getCurrentTime
    let point = stopPointOf m
        unchanged = interest.stopCode == Just m.stopCode && interest.stopStatus /= Just DShuttleInterest.REJECTED
    QShuttleInterest.updateByPrimaryKey
      interest
        { DShuttleInterest.stopCode = Just m.stopCode,
          DShuttleInterest.stopName = Just m.stopName,
          DShuttleInterest.stopLat = Just point.lat,
          DShuttleInterest.stopLon = Just point.lon,
          DShuttleInterest.stopStatus = if unchanged then interest.stopStatus else Just DShuttleInterest.PENDING_APPROVAL,
          DShuttleInterest.stopRequestType = Just DShuttleInterest.GIMS_STOP,
          DShuttleInterest.stopReviewNote = if unchanged then interest.stopReviewNote else Nothing,
          DShuttleInterest.stopReviewedAt = if unchanged then interest.stopReviewedAt else Nothing,
          DShuttleInterest.previousForm = if unchanged then interest.previousForm else previousFormOf interest,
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
            studentApplicableRouteIds = Nothing,
            studentNumberOfStages = Nothing,
            studentPassDetailsId = Nothing,
            studentRoutePairs = Nothing,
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
-- session not yet planned on those dates. Trips on sessions whose cancellation window has closed stay booked (their routes are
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
  QShuttleInterest.updateByPrimaryKey interest {DShuttleInterest.pausedFrom = Just req.fromDate, DShuttleInterest.pausedUntil = req.untilDate, DShuttleInterest.updatedAt = now}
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
