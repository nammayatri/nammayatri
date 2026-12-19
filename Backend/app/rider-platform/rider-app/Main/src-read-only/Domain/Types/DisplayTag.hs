{-# LANGUAGE ApplicativeDo #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Domain.Types.DisplayTag where

import Data.Aeson
import qualified Domain.Types.Merchant
import qualified Domain.Types.MerchantOperatingCity
import qualified Kernel.Beam.Lib.UtilsTH
import Kernel.Prelude
import qualified Kernel.Types.Id
import qualified Kernel.Utils.TH
import qualified Tools.Beam.UtilsTH

data DisplayTag = DisplayTag
  { entityType :: Domain.Types.DisplayTag.DisplayTagEntityType,
    id :: Kernel.Types.Id.Id Domain.Types.DisplayTag.DisplayTag,
    label :: Kernel.Prelude.Text,
    merchantId :: Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    merchantOperatingCityId :: Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity,
    style :: Kernel.Prelude.Maybe Domain.Types.DisplayTag.DisplayTagStyle,
    tag :: Kernel.Prelude.Text,
    createdAt :: Kernel.Prelude.UTCTime,
    updatedAt :: Kernel.Prelude.UTCTime
  }
  deriving (Generic, Show, ToJSON, FromJSON, ToSchema)

data DisplayTagColors = DisplayTagColors {backgroundColor :: Kernel.Prelude.Maybe Kernel.Prelude.Text, borderColor :: Kernel.Prelude.Maybe Kernel.Prelude.Text, textColor :: Kernel.Prelude.Maybe Kernel.Prelude.Text}
  deriving (Show, (Eq), (Ord), (Read), (Generic), (ToJSON), (FromJSON), (ToSchema))

data DisplayTagEntityType
  = PassEntity
  | RouteEntity
  deriving (Show, (Eq), (Ord), (Read), (Generic), (ToJSON), (FromJSON), (ToSchema), (ToParamSchema))

data DisplayTagStyle = DisplayTagStyle
  { borderRadius :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    borderWidth :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    dark :: Kernel.Prelude.Maybe Domain.Types.DisplayTag.DisplayTagColors,
    light :: Domain.Types.DisplayTag.DisplayTagColors,
    paddingHorizontal :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    paddingVertical :: Kernel.Prelude.Maybe Kernel.Prelude.Int
  }
  deriving (Show, (Eq), (Ord), (Read), (Generic), (ToJSON), (FromJSON), (ToSchema))

$(Kernel.Beam.Lib.UtilsTH.mkBeamInstancesForEnum (''DisplayTagEntityType))

$(Kernel.Utils.TH.mkFromHttpInstanceForEnum (''DisplayTagEntityType))
