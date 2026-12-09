{-# LANGUAGE ApplicativeDo #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Domain.Types.DisplayTag where

import Data.Aeson
import qualified Domain.Types.Extra.DisplayTag
import qualified Domain.Types.Merchant
import qualified Domain.Types.MerchantOperatingCity
import qualified Kernel.Beam.Lib.UtilsTH
import qualified Kernel.External.Types
import Kernel.Prelude
import qualified Kernel.Types.Id
import qualified Tools.Beam.UtilsTH

data DisplayTag = DisplayTag
  { entityType :: Domain.Types.DisplayTag.DisplayTagEntityType,
    id :: Kernel.Types.Id.Id Domain.Types.DisplayTag.DisplayTag,
    labels :: Kernel.Prelude.Maybe [Domain.Types.DisplayTag.DisplayTagLabel],
    merchantId :: Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    merchantOperatingCityId :: Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity,
    properties :: Kernel.Prelude.Maybe Domain.Types.Extra.DisplayTag.DisplayTagProperties,
    tag :: Kernel.Prelude.Text,
    createdAt :: Kernel.Prelude.UTCTime,
    updatedAt :: Kernel.Prelude.UTCTime
  }
  deriving (Generic, Show, ToJSON, FromJSON, ToSchema)

data DisplayTagEntityType = PassEntity deriving (Show, (Eq), (Ord), (Read), (Generic), (ToJSON), (FromJSON), (ToSchema), (ToParamSchema))

data DisplayTagLabel = DisplayTagLabel {label :: Kernel.Prelude.Text, language :: Kernel.External.Types.Language}
  deriving (Show, (Eq), (Ord), (Read), (Generic), (ToJSON), (FromJSON), (ToSchema))

$(Kernel.Beam.Lib.UtilsTH.mkBeamInstancesForEnum (''DisplayTagEntityType))
