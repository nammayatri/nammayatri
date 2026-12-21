{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE StandaloneKindSignatures #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Types.ProviderPlatform.Management.Endpoints.DomainDiscountConfig where

import qualified Dashboard.Common
import Data.Aeson
import Data.OpenApi (ToSchema)
import qualified Data.Singletons.TH
import EulerHS.Prelude hiding (id, state)
import qualified Kernel.Prelude
import qualified Kernel.Types.APISuccess
import Kernel.Types.Common
import Kernel.Types.HideSecrets
import qualified Kernel.Types.HideSecrets
import Kernel.Utils.TH
import Servant

data BillingCategory
  = PERSONAL
  | BUSINESS
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema, Kernel.Prelude.ToParamSchema)

instance Kernel.Types.HideSecrets.HideSecrets BillingCategory where
  hideSecrets = Kernel.Prelude.identity

data CreateDomainDiscountConfigReq = CreateDomainDiscountConfigReq
  { domain :: Kernel.Prelude.Text,
    billingCategory :: BillingCategory,
    vehicleServiceTier :: Dashboard.Common.ServiceTierType,
    discountPercentage :: Kernel.Prelude.Double,
    enabled :: Kernel.Prelude.Bool,
    extendToPersonal :: Kernel.Prelude.Bool
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data CreateDomainDiscountConfigTReq = CreateDomainDiscountConfigTReq
  { domain :: Kernel.Prelude.Text,
    billingCategory :: BillingCategory,
    vehicleServiceTier :: Dashboard.Common.ServiceTierType,
    discountPercentage :: Kernel.Prelude.Double,
    enabled :: Kernel.Prelude.Bool,
    extendToPersonal :: Kernel.Prelude.Bool
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON)

instance Kernel.Types.HideSecrets.HideSecrets CreateDomainDiscountConfigReq where
  type ReqWithoutSecrets CreateDomainDiscountConfigReq = CreateDomainDiscountConfigTReq
  hideSecrets (CreateDomainDiscountConfigReq {..}) = (CreateDomainDiscountConfigTReq {billingCategory = hideSecrets billingCategory, ..})

data DeleteDomainDiscountConfigReq = DeleteDomainDiscountConfigReq {domain :: Kernel.Prelude.Text, billingCategory :: BillingCategory, vehicleServiceTier :: Dashboard.Common.ServiceTierType}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data DeleteDomainDiscountConfigTReq = DeleteDomainDiscountConfigTReq {domain :: Kernel.Prelude.Text, billingCategory :: BillingCategory, vehicleServiceTier :: Dashboard.Common.ServiceTierType}
  deriving stock (Generic)
  deriving anyclass (ToJSON)

instance Kernel.Types.HideSecrets.HideSecrets DeleteDomainDiscountConfigReq where
  type ReqWithoutSecrets DeleteDomainDiscountConfigReq = DeleteDomainDiscountConfigTReq
  hideSecrets (DeleteDomainDiscountConfigReq {..}) = (DeleteDomainDiscountConfigTReq {billingCategory = hideSecrets billingCategory, ..})

data DomainDiscountConfigRes = DomainDiscountConfigRes
  { domain :: Kernel.Prelude.Text,
    billingCategory :: BillingCategory,
    vehicleServiceTier :: Dashboard.Common.ServiceTierType,
    discountPercentage :: Kernel.Prelude.Double,
    enabled :: Kernel.Prelude.Bool,
    createdAt :: Kernel.Prelude.UTCTime,
    updatedAt :: Kernel.Prelude.UTCTime
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

type PostDomainDiscountConfigCreate = "create" :> ReqBody '[JSON] CreateDomainDiscountConfigReq :> Post '[JSON] Kernel.Types.APISuccess.APISuccess

type GetDomainDiscountConfigList = "list" :> MandatoryQueryParam "billingCategory" BillingCategory :> Get '[JSON] [DomainDiscountConfigRes]

type DeleteDomainDiscountConfigDelete = "delete" :> ReqBody '[JSON] DeleteDomainDiscountConfigReq :> Delete '[JSON] Kernel.Types.APISuccess.APISuccess

data DomainDiscountConfigUserActionType
  = POST_DOMAIN_DISCOUNT_CONFIG_CREATE
  | GET_DOMAIN_DISCOUNT_CONFIG_LIST
  | DELETE_DOMAIN_DISCOUNT_CONFIG_DELETE
  deriving stock (Show, Read, Generic, Eq, Ord)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

$(mkHttpInstancesForEnum ''BillingCategory)

$(Data.Singletons.TH.genSingletons [''DomainDiscountConfigUserActionType])
