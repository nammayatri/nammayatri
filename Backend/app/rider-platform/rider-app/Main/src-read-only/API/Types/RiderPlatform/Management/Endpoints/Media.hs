{-# LANGUAGE StandaloneKindSignatures #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Types.RiderPlatform.Management.Endpoints.Media where

import qualified Data.Aeson
import Data.OpenApi (ToSchema)
import qualified Data.Singletons.TH
import qualified Data.Text
import EulerHS.Prelude hiding (id, state)
import Kernel.Types.Common
import Servant

newtype GetMediaFileResponse = GetMediaFileResponse {content :: Data.Text.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

type GetMediaFile = "file" :> MandatoryQueryParam "filePath" Data.Text.Text :> Get '[JSON] GetMediaFileResponse

data MediaUserActionType
  = GET_MEDIA_FILE
  deriving stock (Show, Read, Generic, Eq, Ord)
  deriving anyclass (ToSchema)

instance ToJSON MediaUserActionType where
  toJSON GET_MEDIA_FILE = Data.Aeson.String "GET_MEDIA_FILE"

instance FromJSON MediaUserActionType where
  parseJSON (Data.Aeson.String "GET_MEDIA_FILE") = pure GET_MEDIA_FILE
  parseJSON _ = fail "GET_MEDIA_FILE expected"

$(Data.Singletons.TH.genSingletons [''MediaUserActionType])
