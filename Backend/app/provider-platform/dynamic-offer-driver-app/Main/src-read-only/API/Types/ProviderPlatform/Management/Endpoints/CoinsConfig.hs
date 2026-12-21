{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE StandaloneKindSignatures #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Types.ProviderPlatform.Management.Endpoints.CoinsConfig where

import qualified Dashboard.Common
import qualified Dashboard.Common.DriverCoins
import Data.OpenApi (ToSchema)
import qualified Data.Singletons.TH
import qualified Domain.Types.ServiceTierType
import qualified Domain.Types.VehicleCategory
import EulerHS.Prelude hiding (id, state)
import qualified Kernel.External.Types
import qualified Kernel.Prelude
import qualified Kernel.Types.APISuccess
import Kernel.Types.Common
import Kernel.Types.HideSecrets
import qualified Kernel.Types.HideSecrets
import qualified Kernel.Types.Id
import qualified Kernel.Types.TimeBound
import Servant

data CoinsConfigListItem = CoinsConfigListItem
  { entriesId :: Kernel.Types.Id.Id Dashboard.Common.CoinsConfig,
    eventFunction :: Dashboard.Common.DriverCoins.DriverCoinsFunctionType,
    eventName :: Kernel.Prelude.Text,
    displayName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    coins :: Kernel.Prelude.Int,
    expirationAt :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    active :: Kernel.Prelude.Bool,
    vehicleCategory :: Kernel.Prelude.Maybe Domain.Types.VehicleCategory.VehicleCategory,
    tripCategoryType :: Kernel.Prelude.Maybe Dashboard.Common.DriverCoins.TripCategoryType,
    timeBounds :: Kernel.Types.TimeBound.TimeBound
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data CoinsConfigListRes = CoinsConfigListRes {configs :: [CoinsConfigListItem]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data CreateCoinsConfigReq
  = NewCoinsConfig NewCoinsConfigReq
  | DuplicateCoinsConfig DuplicateCoinsConfigsReq
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data CreateCoinsConfigTReq
  = NewCoinsConfigT NewCoinsConfigTReq
  | DuplicateCoinsConfigT DuplicateCoinsConfigsTReq
  deriving stock (Generic)
  deriving anyclass (ToJSON)

instance Kernel.Types.HideSecrets.HideSecrets CreateCoinsConfigReq where
  type ReqWithoutSecrets CreateCoinsConfigReq = CreateCoinsConfigTReq
  hideSecrets req = case req of
    NewCoinsConfig inner -> NewCoinsConfigT (hideSecrets inner)
    DuplicateCoinsConfig inner -> DuplicateCoinsConfigT (hideSecrets inner)

data DuplicateCoinsConfigsReq = DuplicateCoinsConfigsReq {entriesId :: Kernel.Types.Id.Id Dashboard.Common.CoinsConfig, eventFunction :: Dashboard.Common.DriverCoins.DriverCoinsFunctionType, eventMessages :: [EventMessage]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data DuplicateCoinsConfigsTReq = DuplicateCoinsConfigsTReq {entriesId :: Kernel.Types.Id.Id Dashboard.Common.CoinsConfig, eventFunction :: Dashboard.Common.DriverCoins.DriverCoinsFunctionType, eventMessages :: [EventMessage]}
  deriving stock (Generic)
  deriving anyclass (ToJSON)

instance Kernel.Types.HideSecrets.HideSecrets DuplicateCoinsConfigsReq where
  type ReqWithoutSecrets DuplicateCoinsConfigsReq = DuplicateCoinsConfigsTReq
  hideSecrets (DuplicateCoinsConfigsReq {..}) = (DuplicateCoinsConfigsTReq {eventMessages = map hideSecrets eventMessages, ..})

data EventMessage = EventMessage {message :: Kernel.Prelude.Text, language :: Kernel.External.Types.Language}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets EventMessage where
  hideSecrets = Kernel.Prelude.identity

data NewCoinsConfigReq = NewCoinsConfigReq
  { eventFunction :: Dashboard.Common.DriverCoins.DriverCoinsFunctionType,
    eventName :: Kernel.Prelude.Text,
    displayName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    coins :: Kernel.Prelude.Int,
    expirationAt :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    active :: Kernel.Prelude.Bool,
    vehicleCategory :: Domain.Types.VehicleCategory.VehicleCategory,
    tripCategoryType :: Kernel.Prelude.Maybe Dashboard.Common.DriverCoins.TripCategoryType,
    serviceTierType :: Kernel.Prelude.Maybe Domain.Types.ServiceTierType.ServiceTierType,
    timeBounds :: Kernel.Prelude.Maybe Kernel.Types.TimeBound.TimeBound,
    eventMessages :: [EventMessage]
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data NewCoinsConfigTReq = NewCoinsConfigTReq
  { eventFunction :: Dashboard.Common.DriverCoins.DriverCoinsFunctionType,
    eventName :: Kernel.Prelude.Text,
    displayName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    coins :: Kernel.Prelude.Int,
    expirationAt :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    active :: Kernel.Prelude.Bool,
    vehicleCategory :: Domain.Types.VehicleCategory.VehicleCategory,
    tripCategoryType :: Kernel.Prelude.Maybe Dashboard.Common.DriverCoins.TripCategoryType,
    serviceTierType :: Kernel.Prelude.Maybe Domain.Types.ServiceTierType.ServiceTierType,
    timeBounds :: Kernel.Prelude.Maybe Kernel.Types.TimeBound.TimeBound,
    eventMessages :: [EventMessage]
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON)

instance Kernel.Types.HideSecrets.HideSecrets NewCoinsConfigReq where
  type ReqWithoutSecrets NewCoinsConfigReq = NewCoinsConfigTReq
  hideSecrets (NewCoinsConfigReq {..}) = (NewCoinsConfigTReq {eventMessages = map hideSecrets eventMessages, ..})

data UpdateReq = UpdateReq
  { entriesId :: Kernel.Types.Id.Id Dashboard.Common.CoinsConfig,
    active :: Kernel.Prelude.Bool,
    expirationAt :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    coins :: Kernel.Prelude.Int,
    timeBounds :: Kernel.Prelude.Maybe Kernel.Types.TimeBound.TimeBound,
    displayName :: Kernel.Prelude.Maybe Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets UpdateReq where
  hideSecrets = Kernel.Prelude.identity

type GetCoinsConfigList =
  "list" :> QueryParam "limit" Kernel.Prelude.Int :> QueryParam "offset" Kernel.Prelude.Int :> QueryParam "eventName" Kernel.Prelude.Text
    :> QueryParam
         "vehicleCategory"
         Domain.Types.VehicleCategory.VehicleCategory
    :> Get '[JSON] CoinsConfigListRes

type PutCoinsConfigUpdate = "update" :> ReqBody '[JSON] UpdateReq :> Put '[JSON] Kernel.Types.APISuccess.APISuccess

type PostCoinsConfigCreate = "create" :> ReqBody '[JSON] CreateCoinsConfigReq :> Post '[JSON] Kernel.Types.APISuccess.APISuccess

data CoinsConfigUserActionType
  = GET_COINS_CONFIG_LIST
  | PUT_COINS_CONFIG_UPDATE
  | POST_COINS_CONFIG_CREATE
  deriving stock (Show, Read, Generic, Eq, Ord)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

$(Data.Singletons.TH.genSingletons [''CoinsConfigUserActionType])
