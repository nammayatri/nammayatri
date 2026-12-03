{-# LANGUAGE ApplicativeDo #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Domain.Types.ShuttleSessionEvent where

import Data.Aeson
import qualified Data.Time
import qualified Domain.Types.Merchant
import qualified Domain.Types.MerchantOperatingCity
import qualified Domain.Types.ShuttleTrip
import Kernel.Prelude
import qualified Kernel.Types.Id
import qualified Tools.Beam.UtilsTH

data ShuttleSessionEvent = ShuttleSessionEvent
  { createdAt :: Data.Time.UTCTime,
    details :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    event :: Kernel.Prelude.Text,
    id :: Kernel.Types.Id.Id Domain.Types.ShuttleSessionEvent.ShuttleSessionEvent,
    merchantId :: Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    merchantOperatingCityId :: Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity,
    plan :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    serviceDate :: Data.Time.Day,
    session :: Domain.Types.ShuttleTrip.ShuttleSession,
    summary :: Kernel.Prelude.Text,
    updatedAt :: Data.Time.UTCTime
  }
  deriving (Generic, Show, ToJSON, FromJSON, ToSchema)
