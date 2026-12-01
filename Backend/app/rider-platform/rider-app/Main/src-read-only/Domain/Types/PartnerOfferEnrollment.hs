{-# LANGUAGE ApplicativeDo #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Domain.Types.PartnerOfferEnrollment where

import Data.Aeson
import qualified Domain.Types.Merchant
import qualified Domain.Types.MerchantOperatingCity
import qualified Domain.Types.PartnerOrganization
import qualified Domain.Types.Person
import qualified Kernel.External.Encryption
import Kernel.Prelude
import qualified Kernel.Types.Id
import qualified Tools.Beam.UtilsTH

data PartnerOfferEnrollment = PartnerOfferEnrollment
  { createdAt :: Kernel.Prelude.UTCTime,
    externalRef :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    id :: Kernel.Types.Id.Id Domain.Types.PartnerOfferEnrollment.PartnerOfferEnrollment,
    merchantId :: Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    merchantOperatingCityId :: Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity,
    mobileNumberHash :: Kernel.External.Encryption.DbHash,
    offerCode :: Kernel.Prelude.Text,
    outcome :: Domain.Types.PartnerOfferEnrollment.EnrollmentOutcome,
    partnerOrgId :: Kernel.Types.Id.Id Domain.Types.PartnerOrganization.PartnerOrganization,
    personId :: Kernel.Types.Id.Id Domain.Types.Person.Person,
    requestId :: Kernel.Prelude.Text,
    tag :: Kernel.Prelude.Text,
    tagExpiresAt :: Kernel.Prelude.UTCTime,
    updatedAt :: Kernel.Prelude.UTCTime
  }
  deriving (Generic, (Show))

data EnrollmentOutcome
  = CREATED
  | EXISTING_TAGGED
  | TAG_REFRESHED
  deriving (Eq, Ord, Show, Read, Generic, ToJSON, FromJSON, ToSchema)

$(Tools.Beam.UtilsTH.mkBeamInstancesForEnumAndList (''EnrollmentOutcome))
