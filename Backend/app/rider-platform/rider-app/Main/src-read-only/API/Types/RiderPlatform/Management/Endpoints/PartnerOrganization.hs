{-# LANGUAGE StandaloneKindSignatures #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Types.RiderPlatform.Management.Endpoints.PartnerOrganization where

import Data.OpenApi (ToSchema)
import qualified Data.Singletons.TH
import EulerHS.Prelude hiding (id, state)
import qualified Kernel.Prelude
import qualified Kernel.Types.Beckn.Context
import Kernel.Types.Common
import qualified Kernel.Types.HideSecrets
import Servant

data OfferEnrollmentConfigItem = OfferEnrollmentConfigItem
  { enabled :: Kernel.Prelude.Bool,
    allCities :: Kernel.Prelude.Bool,
    allowedCities :: [Kernel.Types.Beckn.Context.City],
    allowedOfferCodes :: [Kernel.Prelude.Text],
    allowedCountryCodes :: [Kernel.Prelude.Text],
    tagName :: Kernel.Prelude.Text,
    defaultValidityHours :: Kernel.Prelude.Int,
    maxValidityHours :: Kernel.Prelude.Int,
    maxBatchSize :: Kernel.Prelude.Int,
    allowAutoApply :: Kernel.Prelude.Bool,
    allowCreate :: Kernel.Prelude.Bool
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data OfferEnrollmentConfigRes = OfferEnrollmentConfigRes {partnerOrgId :: Kernel.Prelude.Text, config :: Kernel.Prelude.Maybe OfferEnrollmentConfigItem, storedConfig :: Kernel.Prelude.Maybe OfferEnrollmentStoredConfig}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data OfferEnrollmentStoredConfig = OfferEnrollmentStoredConfig
  { enabled :: Kernel.Prelude.Bool,
    allCities :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    allowedCities :: Kernel.Prelude.Maybe [Kernel.Types.Beckn.Context.City],
    allowedOfferCodes :: [Kernel.Prelude.Text],
    allowedCountryCodes :: Kernel.Prelude.Maybe [Kernel.Prelude.Text],
    tagName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    defaultValidityHours :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    maxValidityHours :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    maxBatchSize :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    allowAutoApply :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    allowCreate :: Kernel.Prelude.Maybe Kernel.Prelude.Bool
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data PartnerOrganizationItem = PartnerOrganizationItem {orgId :: Kernel.Prelude.Text, name :: Kernel.Prelude.Text, configTypes :: [Kernel.Prelude.Text]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data PartnerOrganizationListRes = PartnerOrganizationListRes {list :: [PartnerOrganizationItem]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data UpsertOfferEnrollmentConfigReq = UpsertOfferEnrollmentConfigReq
  { enabled :: Kernel.Prelude.Bool,
    allCities :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    allowedCities :: Kernel.Prelude.Maybe [Kernel.Types.Beckn.Context.City],
    allowedOfferCodes :: [Kernel.Prelude.Text],
    allowedCountryCodes :: Kernel.Prelude.Maybe [Kernel.Prelude.Text],
    tagName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    defaultValidityHours :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    maxValidityHours :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    maxBatchSize :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    allowAutoApply :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    allowCreate :: Kernel.Prelude.Maybe Kernel.Prelude.Bool
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets UpsertOfferEnrollmentConfigReq where
  hideSecrets = Kernel.Prelude.identity

type GetPartnerOrganizationList = "list" :> Get ('[JSON]) PartnerOrganizationListRes

type GetPartnerOrganizationOfferEnrollmentConfig = Capture "partnerOrgId" Kernel.Prelude.Text :> "offerEnrollmentConfig" :> Get ('[JSON]) OfferEnrollmentConfigRes

type PostPartnerOrganizationOfferEnrollmentConfig =
  Capture "partnerOrgId" Kernel.Prelude.Text :> "offerEnrollmentConfig" :> ReqBody ('[JSON]) UpsertOfferEnrollmentConfigReq
    :> Post
         ('[JSON])
         OfferEnrollmentConfigRes

data PartnerOrganizationUserActionType
  = GET_PARTNER_ORGANIZATION_LIST
  | GET_PARTNER_ORGANIZATION_OFFER_ENROLLMENT_CONFIG
  | POST_PARTNER_ORGANIZATION_OFFER_ENROLLMENT_CONFIG
  deriving stock (Show, Read, Generic, Eq, Ord)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

$(Data.Singletons.TH.genSingletons [(''PartnerOrganizationUserActionType)])
