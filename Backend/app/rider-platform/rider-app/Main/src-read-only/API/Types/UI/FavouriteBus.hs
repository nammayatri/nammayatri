{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Types.UI.FavouriteBus where

import qualified BecknV2.FRFS.Enums
import Data.OpenApi (ToSchema)
import qualified Data.Text
import EulerHS.Prelude hiding (id)
import qualified Kernel.Prelude
import Servant
import Tools.Auth

data CreateFavouriteBusReq = CreateFavouriteBusReq
  { fromStopCode :: Data.Text.Text,
    notifyOnce :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    reminderTime :: Data.Text.Text,
    reminderWindowMins :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    riderGeoHash :: Kernel.Prelude.Maybe Data.Text.Text,
    routeCode :: Data.Text.Text,
    serviceTiers :: Kernel.Prelude.Maybe [BecknV2.FRFS.Enums.ServiceTierType],
    weekDays :: [Kernel.Prelude.Int]
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data FavouriteBusAPIEntity = FavouriteBusAPIEntity
  { fromStopCode :: Data.Text.Text,
    notifyOnce :: Kernel.Prelude.Bool,
    notifyOnceDate :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    reminderTime :: Data.Text.Text,
    reminderWindowMins :: Kernel.Prelude.Int,
    riderGeoHash :: Kernel.Prelude.Maybe Data.Text.Text,
    routeCode :: Data.Text.Text,
    serviceTiers :: [BecknV2.FRFS.Enums.ServiceTierType],
    weekDays :: [Kernel.Prelude.Int]
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data FavouriteBusListRes = FavouriteBusListRes {list :: [FavouriteBusAPIEntity], maxWindowMins :: Kernel.Prelude.Int}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data RegisterActivityTokenReq = RegisterActivityTokenReq {activityPushToken :: Data.Text.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)
