-- | The corporate shuttle's riders: the employees whose recurring trip (SharedLogic.RecurringTrip.Store) ops approved,
-- read as the planner and the sessions need them. A rider's morning is their TO_HUB leg and their evening their FROM_HUB
-- leg; each leg has its own place, time and stop, and where the base and ops put it.
module SharedLogic.CorporateShuttle.Riders
  ( ShuttleRider (..),
    riderKey,
    legDirectionOf,
    sessionOfLeg,
    legOn,
    ridesOn,
    ridesWay,
    homeOn,
    pointOn,
    stopCodeOn,
    chosenStopOn,
    timeOn,
    minutesOn,
    hubOf,
    homeAddressOf,
    homePlaceOf,
    directionsOf,
    basePlaceOn,
    opsPlaceOn,
    startedOn,
    pausedOn,
    committed,
    fingerprint,
    plannerRiders,
    corporateCompanies,
    ridersByCompany,
    corporateRiders,
    ridersByCompanyWithTrial,
    riderOf,
    riderOfTrip,
    employeeNames,
  )
where

import Control.Applicative ((<|>))
import Data.Containers.ListUtils (nubOrd)
import Data.List (sortOn)
import qualified Data.Map.Strict as Map
import Data.Ord (Down (..))
import qualified Data.Set as Set
import qualified Data.Text as T
import Data.Time (Day)
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.PassOrganization as DPassOrganization
import qualified Domain.Types.PassType as DPassType
import qualified Domain.Types.Person as DP
import qualified Domain.Types.RecurringTrip as DRT
import qualified Domain.Types.RecurringTripLeg as DRTL
import qualified Domain.Types.ShuttleTrip as DShuttleTrip
import Environment
import qualified Kernel.External.Maps.Types as Maps
import Kernel.Prelude
import Kernel.Types.Id
import qualified SharedLogic.CorporateShuttle.Planning as Planning
import qualified SharedLogic.RecurringTrip.Store as Store
import qualified Storage.Queries.PassOrganization as QPassOrganization
import qualified Storage.Queries.Person as QPerson

-- | An employee with the recurring trip the shuttle rides on.
data ShuttleRider = ShuttleRider {personId :: Id DP.Person, companyId :: Id DPassOrganization.PassOrganization, trip :: Store.Trip}
  deriving (Generic, Show)

riderKey :: ShuttleRider -> Text
riderKey r = r.personId.getId

legDirectionOf :: DShuttleTrip.ShuttleSession -> DRTL.LegDirection
legDirectionOf = \case
  DShuttleTrip.MORNING -> DRTL.TO_HUB
  DShuttleTrip.EVENING -> DRTL.FROM_HUB

sessionOfLeg :: DRTL.LegDirection -> DShuttleTrip.ShuttleSession
sessionOfLeg = \case
  DRTL.TO_HUB -> DShuttleTrip.MORNING
  DRTL.FROM_HUB -> DShuttleTrip.EVENING

legOn :: DShuttleTrip.ShuttleSession -> ShuttleRider -> Maybe Store.Leg
legOn session r = Store.legIn (legDirectionOf session) r.trip

-- | Rides that way at all (a leg in that direction).
ridesWay :: DShuttleTrip.ShuttleSession -> ShuttleRider -> Bool
ridesWay session = isJust . legOn session

-- | Rides that session on that date: a leg that way, one of their weekdays, and not paused.
ridesOn :: Day -> DShuttleTrip.ShuttleSession -> ShuttleRider -> Bool
ridesOn date session r = Store.inForceOn date r.trip.trip && ridesWay session r

-- | The rider's own place that way (their home side).
homeOn :: DShuttleTrip.ShuttleSession -> ShuttleRider -> Maybe Maps.LatLong
homeOn session r = (\p -> Maps.LatLong p.lat p.lon) . Store.ownPlace <$> legOn session r

-- | Where the planner puts the rider that way: their stop when they have one, else their place.
pointOn :: DShuttleTrip.ShuttleSession -> ShuttleRider -> Maybe Maps.LatLong
pointOn session r = Store.legPoint <$> legOn session r

stopCodeOn :: DShuttleTrip.ShuttleSession -> ShuttleRider -> Maybe Text
stopCodeOn session r = legOn session r >>= (.leg.stopCode)

-- | The stop the rider chose themselves that way (not one the planner gave them).
chosenStopOn :: DShuttleTrip.ShuttleSession -> ShuttleRider -> Maybe Text
chosenStopOn session r = do
  l <- legOn session r
  guard (l.leg.stopSource == Just DRTL.CHOSEN)
  l.leg.stopCode

timeOn :: DShuttleTrip.ShuttleSession -> ShuttleRider -> Maybe TimeOfDay
timeOn session r = (.leg.departAt) <$> legOn session r

minutesOn :: DShuttleTrip.ShuttleSession -> ShuttleRider -> Maybe Int
minutesOn session r = Store.minutesOf <$> timeOn session r

-- | The office, from either leg.
hubOf :: ShuttleRider -> Maybe Maps.LatLong
hubOf r = listToMaybe [Maps.LatLong p.lat p.lon | l <- r.trip.legs, Just p <- [Store.hubPlace l]]

homePlaceOf :: ShuttleRider -> Maybe Store.Place
homePlaceOf r = Store.ownPlace <$> (legOn DShuttleTrip.MORNING r <|> legOn DShuttleTrip.EVENING r)

homeAddressOf :: ShuttleRider -> Maybe Text
homeAddressOf r = (.address) <$> homePlaceOf r

directionsOf :: ShuttleRider -> [DRTL.LegDirection]
directionsOf r = nubOrd (mapMaybe (.leg.direction) r.trip.legs)

-- | The rider's place on the saved base that way: route, trip and stop.
basePlaceOn :: DShuttleTrip.ShuttleSession -> ShuttleRider -> Maybe (Text, Text, Text)
basePlaceOn session r = do
  l <- legOn session r
  (,,) <$> l.leg.baseRouteCode <*> l.leg.baseTripId <*> l.leg.baseStopCode

-- | The route and stop ops put the rider on by hand that way.
opsPlaceOn :: DShuttleTrip.ShuttleSession -> ShuttleRider -> Maybe (Text, Text)
opsPlaceOn session r = do
  l <- legOn session r
  (,) <$> l.leg.opsRouteCode <*> l.leg.opsStopCode

startedOn :: Day -> ShuttleRider -> Bool
startedOn date r = Store.startedOn date r.trip.trip

pausedOn :: Day -> ShuttleRider -> Bool
pausedOn date r = Store.pausedOn date r.trip.trip

-- | Committed to ride (a start date).
committed :: ShuttleRider -> Bool
committed r = isJust r.trip.trip.activeFrom

-- | What the plan depends on: the legs' places, the stops riders chose, their times, the days. A PLANNED stop is left
-- out: the plan wrote it, so it must not make a new plan key (and a needless replan) when the GTFS is downloaded.
fingerprint :: ShuttleRider -> Text
fingerprint r = show (riderKey r, [(l.leg.direction, (l.origin.lat, l.origin.lon), (l.destination.lat, l.destination.lon), Store.chosenStop l, show l.leg.departAt :: Text) | l <- r.trip.legs], map show r.trip.trip.daysOfWeek :: [Text])

-- | The riders as the planner takes them: each way at its own point, with its time, on their days.
plannerRiders :: [ShuttleRider] -> [Planning.Rider]
plannerRiders riders =
  sortOn
    (.riderId)
    [ Planning.Rider
        { riderId = riderKey r,
          home = morning,
          eveningHome = fromMaybe morning (pointOn DShuttleTrip.EVENING r),
          toOffice = minutesOn DShuttleTrip.MORNING r,
          fromOffice = minutesOn DShuttleTrip.EVENING r,
          riderDays = days
        }
      | r <- riders,
        Just morning <- [pointOn DShuttleTrip.MORNING r <|> pointOn DShuttleTrip.EVENING r],
        let days = nubOrd (map (T.toLower . show) r.trip.trip.daysOfWeek),
        not (null days)
    ]

-- | The city's corporate shuttle companies: the pass organisations with email domains.
corporateCompanies :: Id DMOC.MerchantOperatingCity -> Flow [DPassOrganization.PassOrganization]
corporateCompanies cityId = filter (\c -> not (null c.emailDomains)) <$> QPassOrganization.findByMerchantOperatingCityIdAndPassEnum cityId DPassType.RegularPass

-- | Each company of the city with its riders (the approved trips of its programme).
ridersByCompany :: DMOC.MerchantOperatingCity -> Flow [(DPassOrganization.PassOrganization, [ShuttleRider])]
ridersByCompany merchantOperatingCity = do
  companies <- corporateCompanies merchantOperatingCity.id
  trips <- Store.approvedInCity merchantOperatingCity.id
  pure (groupByCompany companies trips)

groupByCompany :: [DPassOrganization.PassOrganization] -> [Store.Trip] -> [(DPassOrganization.PassOrganization, [ShuttleRider])]
groupByCompany companies trips =
  [ (c, [ShuttleRider {personId = t.trip.riderId, companyId = c.id, trip = t} | t <- trips, t.trip.programId == Just c.id])
    | c <- companies
  ]

corporateRiders :: DMOC.MerchantOperatingCity -> Flow [ShuttleRider]
corporateRiders merchantOperatingCity = concatMap snd <$> ridersByCompany merchantOperatingCity

-- | ridersByCompany as if the trial riders' open requests were approved: their request (unless they withdrew it) stands in for their trip in force.
ridersByCompanyWithTrial :: DMOC.MerchantOperatingCity -> Set.Set Text -> Flow [(DPassOrganization.PassOrganization, [ShuttleRider])]
ridersByCompanyWithTrial merchantOperatingCity trial = do
  companies <- corporateCompanies merchantOperatingCity.id
  rows <- Store.cityRows merchantOperatingCity.id Nothing Nothing
  let approvedRows = filter ((== DRT.APPROVED) . (.status)) rows
      trialRows = filter (\t -> Set.member t.riderId.getId trial) rows
  approved <- Store.loadMany approvedRows
  trialVersions <- Store.loadMany (filter (\t -> t.status `elem` [DRT.REQUESTED, DRT.REJECTED, DRT.APPROVED]) trialRows)
  let byRider = Map.fromListWith (<>) [(t.trip.riderId, [t]) | t <- trialVersions]
      requested = Map.mapMaybe (mfilter (not . Store.withdrawn . (.trip)) . Store.riderRequest . sortOn (Down . (.trip.createdAt))) byRider
      stands t = fromMaybe t (Map.lookup t.trip.riderId requested)
      -- a trial rider with no trip in force yet is planned on their request
      firstRequests = [t | (rider, t) <- Map.toList requested, rider `notElem` map (.trip.riderId) approved]
  pure (groupByCompany companies (map stands approved <> firstRequests))

-- | The rider's trip in force, when their programme is a company of the city.
riderOf :: Id DP.Person -> Flow (Maybe ShuttleRider)
riderOf personId = Store.riderApproved personId >>= pure . (>>= riderOfTrip)

riderOfTrip :: Store.Trip -> Maybe ShuttleRider
riderOfTrip t = (\c -> ShuttleRider {personId = t.trip.riderId, companyId = c, trip = t}) <$> t.trip.programId

employeeNames :: [Id DP.Person] -> Flow (Map.Map (Id DP.Person) Text)
employeeNames [] = pure Map.empty
employeeNames ids = do
  persons <- QPerson.findAllByIds (nubOrd ids)
  pure $ Map.fromList [(person.id, name) | person <- persons, let name = T.unwords (catMaybes [person.firstName, person.lastName]), not (T.null name)]
