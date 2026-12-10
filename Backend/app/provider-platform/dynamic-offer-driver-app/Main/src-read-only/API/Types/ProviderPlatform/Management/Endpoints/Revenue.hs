{-# LANGUAGE StandaloneKindSignatures #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Types.ProviderPlatform.Management.Endpoints.Revenue where

import qualified Dashboard.Common.Driver
import Data.OpenApi (ToSchema)
import qualified Data.Singletons.TH
import qualified Data.Time
import EulerHS.Prelude hiding (id, state)
import qualified Kernel.Prelude
import Kernel.Types.Common
import Servant

data AllFees = AllFees
  { status :: Dashboard.Common.Driver.DriverFeeStatus,
    numRides :: Kernel.Prelude.Int,
    numDrivers :: Kernel.Prelude.Int,
    totalAmount :: Kernel.Prelude.Int,
    specialZoneAmount :: Kernel.Prelude.Int,
    openMarketAmount :: Kernel.Prelude.Int
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data CollectionList = CollectionList {onlineCollection :: [CollectionListElem], offlineCollection :: [CollectionListElem]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data CollectionListElem = CollectionListElem
  { totalAmount :: Kernel.Prelude.Int,
    specialZoneAmount :: Kernel.Prelude.Int,
    openMarketAmount :: Kernel.Prelude.Int,
    totalRides :: Kernel.Prelude.Int,
    numDrivers :: Kernel.Prelude.Int,
    date :: Data.Time.Day,
    hour :: Kernel.Prelude.Int
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

type GetRevenueCollectionHistory =
  "collectionHistory" :> QueryParam "from" Kernel.Prelude.UTCTime :> QueryParam "place" Kernel.Prelude.Text
    :> QueryParam
         "to"
         Kernel.Prelude.UTCTime
    :> QueryParam "volunteerId" Kernel.Prelude.Text
    :> Get '[JSON] CollectionList

type GetRevenueAllFeeHistory = "allFeeHistory" :> QueryParam "from" Kernel.Prelude.UTCTime :> QueryParam "to" Kernel.Prelude.UTCTime :> Get '[JSON] [AllFees]

data RevenueUserActionType
  = GET_REVENUE_COLLECTION_HISTORY
  | GET_REVENUE_ALL_FEE_HISTORY
  deriving stock (Show, Read, Generic, Eq, Ord)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

$(Data.Singletons.TH.genSingletons [''RevenueUserActionType])
