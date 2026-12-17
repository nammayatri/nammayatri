{-# LANGUAGE StandaloneKindSignatures #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Types.ProviderPlatform.Management.Endpoints.GeohashArea where

import qualified Dashboard.Common.GeohashArea
import Data.OpenApi (ToSchema)
import qualified Data.Singletons.TH
import EulerHS.Prelude hiding (id, state)
import qualified Kernel.ServantMultipart
import qualified Kernel.Types.APISuccess
import Kernel.Types.Common
import Servant

type GetGeohashAreaList = "list" :> Get '[JSON] [Dashboard.Common.GeohashArea.GeohashAreaItem]

type PostGeohashAreaUpsert = "upsert" :> ReqBody '[JSON] Dashboard.Common.GeohashArea.GeohashAreaBulkUpsertReq :> Post '[JSON] Kernel.Types.APISuccess.APISuccess

type PostGeohashAreaUpsertCsv =
  "upsert" :> "csv" :> Kernel.ServantMultipart.MultipartForm Kernel.ServantMultipart.Tmp Dashboard.Common.GeohashArea.GeohashAreaCsvReq
    :> Post
         '[JSON]
         Kernel.Types.APISuccess.APISuccess

data GeohashAreaUserActionType
  = GET_GEOHASH_AREA_LIST
  | POST_GEOHASH_AREA_UPSERT
  | POST_GEOHASH_AREA_UPSERT_CSV
  deriving stock (Show, Read, Generic, Eq, Ord)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

$(Data.Singletons.TH.genSingletons [''GeohashAreaUserActionType])
