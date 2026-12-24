{-# LANGUAGE StandaloneKindSignatures #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Types.ProviderPlatform.Management.Endpoints.DriverLocation where

import qualified API.Types.ProviderPlatform.Management.Endpoints.Driver
import qualified Dashboard.Common.Driver
import qualified Data.Aeson
import Data.OpenApi (ToSchema)
import qualified Data.Singletons.TH
import EulerHS.Prelude hiding (id, state)
import qualified EulerHS.Types
import qualified Kernel.Prelude
import Kernel.Types.Common
import Servant
import Servant.Client

type API = "driverLocation" :> (PostDriverLocationList)

type PostDriverLocationList =
  "list"
    :> ( QueryParam "limit" Kernel.Prelude.Int
           :> ( QueryParam "offset" Kernel.Prelude.Int
                  :> ( ReqBody ('[JSON]) Dashboard.Common.Driver.DriverIds
                         :> Post ('[JSON]) API.Types.ProviderPlatform.Management.Endpoints.Driver.DriverLocationRes
                     )
              )
       )

newtype DriverLocationAPIs = DriverLocationAPIs {postDriverLocationList :: (Kernel.Prelude.Maybe (Kernel.Prelude.Int) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Int) -> (Dashboard.Common.Driver.DriverIds -> EulerHS.Types.EulerClient API.Types.ProviderPlatform.Management.Endpoints.Driver.DriverLocationRes)))}

mkDriverLocationAPIs :: Client EulerHS.Types.EulerClient API -> DriverLocationAPIs
mkDriverLocationAPIs driverLocationClient = (DriverLocationAPIs {..})
  where
    postDriverLocationList = driverLocationClient

data DriverLocationUserActionType
  = POST_DRIVER_LOCATION_LIST
  deriving stock (Show, Read, Generic, Eq, Ord)
  deriving anyclass (ToSchema)

instance ToJSON DriverLocationUserActionType where
  toJSON (POST_DRIVER_LOCATION_LIST) = Data.Aeson.String "POST_DRIVER_LOCATION_LIST"

instance FromJSON DriverLocationUserActionType where
  parseJSON (Data.Aeson.String "POST_DRIVER_LOCATION_LIST") = pure POST_DRIVER_LOCATION_LIST
  parseJSON _ = fail "POST_DRIVER_LOCATION_LIST expected"

$(Data.Singletons.TH.genSingletons [(''DriverLocationUserActionType)])
