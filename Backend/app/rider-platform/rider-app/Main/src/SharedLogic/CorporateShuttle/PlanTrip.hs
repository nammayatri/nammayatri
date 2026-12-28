-- | One trip of a corporate shuttle plan on one weekday: its id, day, route, departure and riders. Only in memory and in
-- the plans kept in Redis (base, FR, DR); there is no table (GIMS has the base). The fields and their JSON are what the
-- plans have always been stored with, so a plan already in Redis still reads.
module SharedLogic.CorporateShuttle.PlanTrip (PlanTrip (..)) where

import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import Kernel.Prelude
import Kernel.Types.Id

data PlanTrip = PlanTrip
  { createdAt :: UTCTime,
    day :: Text, -- lower-case day name, e.g. monday
    departure :: Text, -- HH:MM from the route's first stop
    feedKey :: Text, -- corp_<city>
    merchantId :: Id DM.Merchant,
    merchantOperatingCityId :: Id DMOC.MerchantOperatingCity,
    riders :: Int, -- employees planned on this trip that day
    routeCode :: Text, -- CORP-<ORG>-<n>
    tripId :: Text, -- <route>-<HHMM>, as in the GTFS feed
    updatedAt :: UTCTime
  }
  deriving (Generic, Show, ToJSON, FromJSON)
