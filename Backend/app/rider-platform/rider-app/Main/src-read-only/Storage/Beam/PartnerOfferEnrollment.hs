{-# LANGUAGE StandaloneDeriving #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Storage.Beam.PartnerOfferEnrollment where

import qualified Database.Beam as B
import Domain.Types.Common ()
import qualified Domain.Types.PartnerOfferEnrollment
import Kernel.External.Encryption
import qualified Kernel.External.Encryption
import Kernel.Prelude
import qualified Kernel.Prelude
import Tools.Beam.UtilsTH

data PartnerOfferEnrollmentT f = PartnerOfferEnrollmentT
  { createdAt :: (B.C f Kernel.Prelude.UTCTime),
    externalRef :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text)),
    id :: (B.C f Kernel.Prelude.Text),
    merchantId :: (B.C f Kernel.Prelude.Text),
    merchantOperatingCityId :: (B.C f Kernel.Prelude.Text),
    mobileNumberHash :: (B.C f Kernel.External.Encryption.DbHash),
    offerCode :: (B.C f Kernel.Prelude.Text),
    outcome :: (B.C f Domain.Types.PartnerOfferEnrollment.EnrollmentOutcome),
    partnerOrgId :: (B.C f Kernel.Prelude.Text),
    personId :: (B.C f Kernel.Prelude.Text),
    requestId :: (B.C f Kernel.Prelude.Text),
    tag :: (B.C f Kernel.Prelude.Text),
    tagExpiresAt :: (B.C f Kernel.Prelude.UTCTime),
    updatedAt :: (B.C f Kernel.Prelude.UTCTime)
  }
  deriving (Generic, B.Beamable)

instance B.Table PartnerOfferEnrollmentT where
  data PrimaryKey PartnerOfferEnrollmentT f = PartnerOfferEnrollmentId (B.C f Kernel.Prelude.Text) deriving (Generic, B.Beamable)
  primaryKey = PartnerOfferEnrollmentId . id

type PartnerOfferEnrollment = PartnerOfferEnrollmentT Identity

$(enableKVPG (''PartnerOfferEnrollmentT) [('id)] [[('mobileNumberHash)]])

$(mkTableInstances (''PartnerOfferEnrollmentT) "partner_offer_enrollment")
