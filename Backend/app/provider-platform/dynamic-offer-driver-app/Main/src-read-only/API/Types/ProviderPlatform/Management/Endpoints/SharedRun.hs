{-# LANGUAGE StandaloneKindSignatures #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Types.ProviderPlatform.Management.Endpoints.SharedRun where

import Data.OpenApi (ToSchema)
import qualified Data.Singletons.TH
import qualified Data.Time.Calendar
import EulerHS.Prelude hiding (id, state)
import qualified EulerHS.Types
import qualified Kernel.Prelude
import Kernel.Types.Common
import Servant
import Servant.Client

data MaterialiserDayItem = MaterialiserDayItem
  { serviceDate :: Data.Time.Calendar.Day,
    feeds :: Kernel.Prelude.Int,
    trips :: Kernel.Prelude.Int,
    created :: Kernel.Prelude.Int,
    existing :: Kernel.Prelude.Int,
    searching :: Kernel.Prelude.Int,
    redispatched :: Kernel.Prelude.Int,
    failures :: [Kernel.Prelude.Text]
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data MaterialiserRunItem = MaterialiserRunItem {ranAt :: Kernel.Prelude.UTCTime, nextRunAt :: Kernel.Prelude.UTCTime, passError :: Kernel.Prelude.Maybe Kernel.Prelude.Text, days :: [MaterialiserDayItem]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data SharedRunDetailRes = SharedRunDetailRes {run :: SharedRunItem, stops :: [SharedRunStop], searchTries :: [SharedRunSearchTry], upcomingRounds :: [Kernel.Prelude.UTCTime], ranking :: [SharedRunRankedDriver]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data SharedRunItem = SharedRunItem
  { bookingId :: Kernel.Prelude.Text,
    transactionId :: Kernel.Prelude.Text,
    routeCode :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    tripId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    startTime :: Kernel.Prelude.UTCTime,
    firstStopName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    lastStopName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    stopCount :: Kernel.Prelude.Int,
    vehicleServiceTierName :: Kernel.Prelude.Text,
    runState :: SharedRunState,
    searchRound :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    driverId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    driverName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    driverPhoneNo :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    driverNyOwned :: Kernel.Prelude.Bool
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data SharedRunJobsRes = SharedRunJobsRes {materialiserRuns :: [MaterialiserRunItem]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data SharedRunListRes = SharedRunListRes {totalItems :: Kernel.Prelude.Int, runs :: [SharedRunItem]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data SharedRunRankedDriver = SharedRunRankedDriver {driverId :: Kernel.Prelude.Text, driverName :: Kernel.Prelude.Maybe Kernel.Prelude.Text, nyOwned :: Kernel.Prelude.Bool, stopScore :: Kernel.Prelude.Int}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data SharedRunSearchStatus
  = SEARCH_ACTIVE
  | SEARCH_COMPLETED
  | SEARCH_CANCELLED
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data SharedRunSearchTry = SharedRunSearchTry
  { searchTryId :: Kernel.Prelude.Text,
    status :: SharedRunSearchStatus,
    repeatType :: Kernel.Prelude.Text,
    round :: Kernel.Prelude.Int,
    createdAt :: Kernel.Prelude.UTCTime,
    validTill :: Kernel.Prelude.UTCTime
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data SharedRunState
  = WAITING_FOR_SEARCH
  | SEARCHING
  | DEPARTED_UNASSIGNED
  | ASSIGNED_NY_OWNED
  | ASSIGNED_APP_DRIVER
  | IN_PROGRESS
  | COMPLETED
  | CANCELLED_UNASSIGNED
  | CANCELLED
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data SharedRunStop = SharedRunStop
  { position :: Kernel.Prelude.Int,
    stopCode :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    name :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    lat :: Kernel.Prelude.Double,
    lon :: Kernel.Prelude.Double
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

type API = "sharedRun" :> (GetSharedRunList :<|> (GetSharedRunDetail :<|> GetSharedRunJobs))

type GetSharedRunList =
  "list"
    :> ( QueryParam "from" Kernel.Prelude.UTCTime
           :> ( QueryParam "limit" Kernel.Prelude.Int
                  :> ( QueryParam "offset" Kernel.Prelude.Int
                         :> ( QueryParam
                                "to"
                                Kernel.Prelude.UTCTime
                                :> Get ('[JSON]) SharedRunListRes
                            )
                     )
              )
       )

type GetSharedRunDetail = Capture "bookingId" Kernel.Prelude.Text :> ("detail" :> Get ('[JSON]) SharedRunDetailRes)

type GetSharedRunJobs = "jobs" :> Get ('[JSON]) SharedRunJobsRes

data SharedRunAPIs = SharedRunAPIs
  { getSharedRunList :: (Kernel.Prelude.Maybe (Kernel.Prelude.UTCTime) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Int) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Int) -> (Kernel.Prelude.Maybe (Kernel.Prelude.UTCTime) -> EulerHS.Types.EulerClient SharedRunListRes)))),
    getSharedRunDetail :: (Kernel.Prelude.Text -> EulerHS.Types.EulerClient SharedRunDetailRes),
    getSharedRunJobs :: (EulerHS.Types.EulerClient SharedRunJobsRes)
  }

mkSharedRunAPIs :: Client EulerHS.Types.EulerClient API -> SharedRunAPIs
mkSharedRunAPIs sharedRunClient = (SharedRunAPIs {..})
  where
    getSharedRunList :<|> getSharedRunDetail :<|> getSharedRunJobs = sharedRunClient

data SharedRunUserActionType
  = GET_SHARED_RUN_LIST
  | GET_SHARED_RUN_DETAIL
  | GET_SHARED_RUN_JOBS
  deriving stock (Show, Read, Generic, Eq, Ord)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

$(Data.Singletons.TH.genSingletons [(''SharedRunUserActionType)])
