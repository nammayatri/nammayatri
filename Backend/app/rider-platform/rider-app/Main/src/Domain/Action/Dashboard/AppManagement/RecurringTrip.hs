-- | Control centre: riders' recurring trips (SharedLogic.RecurringTrip.Store) as a table and as points for a map, the
-- requests waiting for ops, and their review. Scoped to the dashboard's city; programId narrows it to one programme (a
-- corporate shuttle company).
module Domain.Action.Dashboard.AppManagement.RecurringTrip
  ( getRecurringTripList,
    getRecurringTripMapPoints,
    getRecurringTripRequests,
    postRecurringTripRequestsReview,
  )
where

import qualified API.Types.Dashboard.AppManagement.RecurringTrip as API
import Control.Applicative ((<|>))
import Data.List (sortOn)
import qualified Data.Map.Strict as Map
import Data.Ord (Down (..))
import qualified Data.Set as Set
import qualified Data.Text as T
import qualified Domain.Types.Merchant as DMerchant
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.PassOrganization as DPassOrganization
import qualified Domain.Types.Person as DPerson
import qualified Domain.Types.RecurringTrip as DRT
import qualified Domain.Types.RecurringTripLeg as DRTL
import qualified Environment
import Kernel.Prelude
import Kernel.Types.APISuccess (APISuccess (Success))
import qualified Kernel.Types.Beckn.Context as Context
import qualified Kernel.Types.Id as Id
import Kernel.Utils.Common
import qualified SharedLogic.CorporateShuttle.Riders as Riders
import qualified SharedLogic.CorporateShuttle.Sessions as Sessions
import qualified SharedLogic.External.Nandi.Types as NandiTypes
import qualified SharedLogic.RecurringTrip.Store as Store
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.RecurringTrip as QRT
import Tools.Error
import qualified Tools.Notifications as Notify

-- | The map shows every matching trip at once; this caps one response.
maxMapPoints :: Int
maxMapPoints = 5000

-- | Recurring trips of the dashboard's city, newest first, with the rider's and the programme's name. programId narrows
-- them to one programme, status to one status (none: every version but the superseded ones).
getRecurringTripList :: Id.ShortId DMerchant.Merchant -> Context.City -> Maybe (Id.Id DPassOrganization.PassOrganization) -> Maybe DRT.RecurringTripStatus -> Maybe Int -> Maybe Int -> Environment.Flow API.RecurringTripListResp
getRecurringTripList merchantShortId opCity mbProgramId mbStatus mbLimit mbOffset = do
  merchantOperatingCity <- Sessions.findCity merchantShortId opCity
  let limit = min 100 (max 1 (fromMaybe 20 mbLimit))
      offset = max 0 (fromMaybe 0 mbOffset)
  rows <- cityTrips merchantOperatingCity mbProgramId mbStatus
  items <- itemsOf merchantOperatingCity (take limit (drop offset rows))
  pure API.RecurringTripListResp {trips = items, limit, offset}

-- | The riders' places (each leg's ends), for the control-centre map.
getRecurringTripMapPoints :: Id.ShortId DMerchant.Merchant -> Context.City -> Maybe (Id.Id DPassOrganization.PassOrganization) -> Environment.Flow API.RecurringTripMapResp
getRecurringTripMapPoints merchantShortId opCity mbProgramId = do
  merchantOperatingCity <- Sessions.findCity merchantShortId opCity
  rows <- cityTrips merchantOperatingCity mbProgramId (Just DRT.APPROVED)
  API.RecurringTripMapResp <$> itemsOf merchantOperatingCity (take maxMapPoints rows)

-- | The requests for ops: waiting for them, or rejected (status narrows to one), newest first.
getRecurringTripRequests :: Id.ShortId DMerchant.Merchant -> Context.City -> Maybe DRT.RecurringTripStatus -> Maybe (Id.Id DPassOrganization.PassOrganization) -> Environment.Flow API.RecurringRequestListResp
getRecurringTripRequests merchantShortId opCity mbStatus mbProgramId = do
  merchantOperatingCity <- Sessions.findCity merchantShortId opCity
  rows <- filter (\t -> t.status `elem` fromMaybe [DRT.REQUESTED, DRT.REJECTED] (pure <$> mbStatus)) <$> cityTrips merchantOperatingCity mbProgramId Nothing
  API.RecurringRequestListResp <$> itemsOf merchantOperatingCity rows

-- | The city's rows, newest first, of one programme or all, of one status or every status but SUPERSEDED.
cityTrips :: DMOC.MerchantOperatingCity -> Maybe (Id.Id DPassOrganization.PassOrganization) -> Maybe DRT.RecurringTripStatus -> Environment.Flow [DRT.RecurringTrip]
cityTrips merchantOperatingCity mbProgramId mbStatus = do
  rows <- case mbProgramId of
    Just programId -> QRT.findAllByProgramId Nothing Nothing (Just programId)
    Nothing -> Store.cityRows merchantOperatingCity.id Nothing Nothing
  pure $ sortOn (Down . (.createdAt)) [t | t <- rows, t.merchantOperatingCityId == merchantOperatingCity.id, maybe (t.status /= DRT.SUPERSEDED) (== t.status) mbStatus]

itemsOf :: DMOC.MerchantOperatingCity -> [DRT.RecurringTrip] -> Environment.Flow [API.RecurringTripItem]
itemsOf merchantOperatingCity rows = do
  trips <- Store.loadMany rows
  companies <- Riders.corporateCompanies merchantOperatingCity.id
  names <- Riders.employeeNames (map (.riderId) rows)
  stopNames <- baseStopNames merchantOperatingCity companies trips
  let companyNames = Map.fromList [(c.id, c.name) | c <- companies]
  pure (map (mkItem names companyNames stopNames) trips)

-- | A GIMS stopCode -> stopName map for the base stops the trips sit on, built once per programme that appears in them.
-- Degrades to no name when GIMS is unreachable, so the list still loads.
baseStopNames :: DMOC.MerchantOperatingCity -> [DPassOrganization.PassOrganization] -> [Store.Trip] -> Environment.Flow (Map.Map Text Text)
baseStopNames merchantOperatingCity companies trips
  | Set.null wanted = pure Map.empty
  | otherwise = do
    let present = Set.fromList (mapMaybe (.trip.programId) trips)
    perCompany <- forM (filter ((`Set.member` present) . (.id)) companies) $ \company ->
      either (const []) (map (\(m :: NandiTypes.RouteStopMappingInMemoryServer) -> (m.stopCode, m.stopName))) <$> withTryCatch "recurringTripList:gimsStops" (Sessions.companyGimsMappings merchantOperatingCity company)
    pure $ Map.restrictKeys (Map.fromList (concat perCompany)) wanted
  where
    wanted = Set.fromList [code | t <- trips, l <- t.legs, Just code <- [l.leg.baseStopCode]]

mkItem :: Map.Map (Id.Id DPerson.Person) Text -> Map.Map (Id.Id DPassOrganization.PassOrganization) Text -> Map.Map Text Text -> Store.Trip -> API.RecurringTripItem
mkItem names companyNames stopNames t =
  API.RecurringTripItem
    { id = t.trip.id,
      riderId = t.trip.riderId,
      riderName = Map.lookup t.trip.riderId names,
      programId = t.trip.programId,
      programName = t.trip.programId >>= (`Map.lookup` companyNames),
      status = t.trip.status,
      replaces = t.trip.replaces,
      daysOfWeek = t.trip.daysOfWeek,
      vehiclePreference = t.trip.vehiclePreference,
      reviewNote = t.trip.reviewNote,
      reviewedAt = t.trip.reviewedAt,
      committedAt = t.trip.committedAt,
      activeFrom = t.trip.activeFrom,
      pausedFrom = t.trip.pausedFrom,
      pausedUntil = t.trip.pausedUntil,
      createdAt = t.trip.createdAt,
      updatedAt = t.trip.updatedAt,
      legs = map legItem t.legs
    }
  where
    legItem l =
      API.RecurringLegItem
        { id = l.leg.id,
          direction = show <$> l.leg.direction,
          from = placeOf l.origin,
          to = placeOf l.destination,
          departAt = l.leg.departAt,
          stopCode = l.leg.stopCode,
          stopName = l.leg.stopName,
          stopSource = l.leg.stopSource,
          baseRouteCode = l.leg.baseRouteCode,
          baseTripId = l.leg.baseTripId,
          baseStopCode = l.leg.baseStopCode,
          baseStopName = l.leg.baseStopCode >>= (`Map.lookup` stopNames),
          opsRouteCode = l.leg.opsRouteCode,
          opsStopCode = l.leg.opsStopCode
        }
    placeOf (p :: Store.Place) = API.RiderPlace {lat = p.lat, lon = p.lon, address = p.address}

-- | Ops approve or reject a rider's request; the rider is told either way. Approved: it is the trip in force (the planner
-- plans the rider on it; a stop it plans for their own location is set when the routes are published); rejected: they stay
-- on the trip approved before, if any, else are not planned until they send a new request.
postRecurringTripRequestsReview :: Id.ShortId DMerchant.Merchant -> Context.City -> API.RecurringRequestReviewReq -> Environment.Flow APISuccess
postRecurringTripRequestsReview merchantShortId opCity req = do
  merchantOperatingCity <- Sessions.findCity merchantShortId opCity
  row <- QRT.findByPrimaryKey req.id >>= fromMaybeM (InvalidRequest ("No recurring trip " <> req.id.getId))
  unless (row.merchantOperatingCityId == merchantOperatingCity.id) $ throwError (InvalidRequest "That rider is in another city")
  unless (row.status `elem` [DRT.REQUESTED, DRT.REJECTED]) $ throwError (InvalidRequest ("That request is " <> T.toLower (show row.status) <> " already"))
  let note = mfilter (not . T.null) (T.strip <$> req.note)
  when (not req.approve && isNothing note) $ throwError (InvalidRequest "Say why the request is rejected: the rider sees it")
  t <- Store.load row
  if req.approve
    then do
      void (Store.approve t note)
      Sessions.resetOpenTrips row.riderId
    else forM_ note (Store.reject t)
  logInfo ("Recurring trip: request " <> req.id.getId <> " of " <> row.riderId.getId <> (if req.approve then " approved" else " rejected"))
  let asked = Store.legIn DRTL.TO_HUB t <|> listToMaybe t.legs
  withTryCatch "recurringTrip:notify" (QPerson.findById row.riderId >>= mapM_ (\person -> Notify.notifyShuttleStopReviewed person req.approve (asked >>= (.leg.stopCode)) (asked >>= (.leg.stopName)))) >>= \case
    Right () -> pure ()
    Left err -> logError ("Recurring trip: could not tell " <> row.riderId.getId <> " about their review: " <> show err)
  pure Success
