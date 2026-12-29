{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE StandaloneKindSignatures #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Types.ProviderPlatform.Management.Endpoints.DriverGoHome where

import qualified Dashboard.Common
import Data.OpenApi (ToSchema)
import qualified Data.Singletons.TH
import EulerHS.Prelude hiding (id, state)
import qualified Kernel.Prelude
import qualified Kernel.Types.APISuccess
import Kernel.Types.Common
import Kernel.Types.HideSecrets
import qualified Kernel.Types.HideSecrets
import qualified Kernel.Types.Id
import Servant

data CachedGoHomeRequestInfoRes = CachedGoHomeRequestInfoRes
  { status :: Kernel.Prelude.Maybe Kernel.Prelude.String,
    cnt :: Kernel.Prelude.Int,
    validTill :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    driverGoHomeRequestId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Dashboard.Common.DriverGoHomeRequest),
    isOnRide :: Kernel.Prelude.Bool,
    goHomeReferenceTime :: Kernel.Prelude.UTCTime
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data DriverHomeLocationAPIEntity = DriverHomeLocationAPIEntity
  { id :: Kernel.Types.Id.Id Dashboard.Common.DriverHomeLocation,
    lat :: Kernel.Prelude.Double,
    lon :: Kernel.Prelude.Double,
    address :: Kernel.Prelude.Text,
    tag :: Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data DriverHomeLocationAPIEntityT = DriverHomeLocationAPIEntityT {id :: Kernel.Types.Id.Id Dashboard.Common.DriverHomeLocation, lat :: Kernel.Prelude.Double, lon :: Kernel.Prelude.Double, tag :: Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON)

instance Kernel.Types.HideSecrets.HideSecrets DriverHomeLocationAPIEntity where
  type ReqWithoutSecrets DriverHomeLocationAPIEntity = DriverHomeLocationAPIEntityT
  hideSecrets (DriverHomeLocationAPIEntity {..}) = (DriverHomeLocationAPIEntityT {..})

type GetHomeLocationsRes = [DriverHomeLocationAPIEntity]

type UpdateDriverHomeLocationReq = DriverHomeLocationAPIEntity

type GetDriverGoHomeGetHomeLocation = Capture "driverId" (Kernel.Types.Id.Id Dashboard.Common.Driver) :> "getHomeLocation" :> Get '[JSON] GetHomeLocationsRes

type PostDriverGoHomeUpdateHomeLocation =
  Capture "driverId" (Kernel.Types.Id.Id Dashboard.Common.Driver) :> "updateHomeLocation" :> ReqBody '[JSON] UpdateDriverHomeLocationReq
    :> Post
         '[JSON]
         Kernel.Types.APISuccess.APISuccess

type PostDriverGoHomeIncrementGoToCount = Capture "driverId" (Kernel.Types.Id.Id Dashboard.Common.Driver) :> "incrementGoToCount" :> Post '[JSON] Kernel.Types.APISuccess.APISuccess

type GetDriverGoHomeGetGoHomeInfo = Capture "driverId" (Kernel.Types.Id.Id Dashboard.Common.Driver) :> "getGoHomeInfo" :> Get '[JSON] CachedGoHomeRequestInfoRes

data DriverGoHomeUserActionType
  = GET_DRIVER_GO_HOME_GET_HOME_LOCATION
  | POST_DRIVER_GO_HOME_UPDATE_HOME_LOCATION
  | POST_DRIVER_GO_HOME_INCREMENT_GO_TO_COUNT
  | GET_DRIVER_GO_HOME_GET_GO_HOME_INFO
  deriving stock (Show, Read, Generic, Eq, Ord)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

$(Data.Singletons.TH.genSingletons [''DriverGoHomeUserActionType])
