{-# LANGUAGE ApplicativeDo #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Domain.Types.ApplicationEvent where

import Data.Aeson
import qualified Domain.Types.Merchant
import qualified Domain.Types.MerchantOperatingCity
import qualified Domain.Types.ReviewRequest
import Kernel.Prelude
import qualified Kernel.Types.Id
import qualified Tools.Beam.UtilsTH

data ApplicationEvent = ApplicationEvent
  { actorId :: Kernel.Prelude.Text,
    actorName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    actorType :: Domain.Types.ApplicationEvent.ActorType,
    createdAt :: Kernel.Prelude.UTCTime,
    entityId :: Kernel.Prelude.Text,
    entityType :: Domain.Types.ReviewRequest.EntityType,
    eventType :: Kernel.Prelude.Text,
    id :: Kernel.Types.Id.Id Domain.Types.ApplicationEvent.ApplicationEvent,
    merchantId :: Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    merchantOperatingCityId :: Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity,
    reason :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    updatedAt :: Kernel.Prelude.UTCTime
  }
  deriving (Generic, Show, ToJSON, FromJSON, ToSchema)

data ActorType
  = APPLICANT
  | OFFICIAL
  deriving (Eq, Ord, Show, Read, Generic, ToJSON, FromJSON, ToSchema)

$(Tools.Beam.UtilsTH.mkBeamInstancesForEnumAndList (''ActorType))
