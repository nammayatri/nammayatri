{-# LANGUAGE ApplicativeDo #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Domain.Types.RecurringTripLeg where

import Data.Aeson
import qualified Data.Time
import qualified Data.Time.LocalTime
import qualified Domain.Types.Location
import qualified Domain.Types.Merchant
import qualified Domain.Types.MerchantOperatingCity
import qualified Domain.Types.RecurringTrip
import qualified Kernel.Beam.Lib.UtilsTH
import Kernel.Prelude
import qualified Kernel.Types.Id
import qualified Kernel.Utils.TH
import qualified Tools.Beam.UtilsTH

data RecurringTripLeg = RecurringTripLeg
  { baseRouteCode :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    baseStopCode :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    baseTripId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    createdAt :: Data.Time.UTCTime,
    departAt :: Data.Time.LocalTime.TimeOfDay,
    destinationLocationId :: Kernel.Types.Id.Id Domain.Types.Location.Location,
    direction :: Kernel.Prelude.Maybe Domain.Types.RecurringTripLeg.LegDirection,
    id :: Kernel.Types.Id.Id Domain.Types.RecurringTripLeg.RecurringTripLeg,
    merchantId :: Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    merchantOperatingCityId :: Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity,
    opsRouteCode :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    opsStopCode :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    originLocationId :: Kernel.Types.Id.Id Domain.Types.Location.Location,
    placeAccuracyMeters :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    placeSource :: Kernel.Prelude.Maybe Domain.Types.RecurringTripLeg.PlaceSource,
    recurringTripId :: Kernel.Types.Id.Id Domain.Types.RecurringTrip.RecurringTrip,
    stopCode :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    stopLat :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    stopLon :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    stopName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    stopSource :: Kernel.Prelude.Maybe Domain.Types.RecurringTripLeg.StopSource,
    updatedAt :: Data.Time.UTCTime
  }
  deriving (Generic, Show, ToJSON, FromJSON, ToSchema)

data LegDirection
  = TO_HUB
  | FROM_HUB
  deriving (Show, (Eq), (Ord), (Read), (Generic), (ToJSON), (FromJSON), (ToSchema), (ToParamSchema))

data PlaceSource
  = GPS
  | MANUAL
  deriving (Show, (Eq), (Ord), (Read), (Generic), (ToJSON), (FromJSON), (ToSchema), (ToParamSchema))

data StopSource
  = CHOSEN
  | PLANNED
  deriving (Show, (Eq), (Ord), (Read), (Generic), (ToJSON), (FromJSON), (ToSchema), (ToParamSchema))

$(Kernel.Beam.Lib.UtilsTH.mkBeamInstancesForEnum (''LegDirection))

$(Kernel.Beam.Lib.UtilsTH.mkBeamInstancesForEnum (''PlaceSource))

$(Kernel.Beam.Lib.UtilsTH.mkBeamInstancesForEnum (''StopSource))

$(Kernel.Utils.TH.mkHttpInstancesForEnum (''LegDirection))
