{-# LANGUAGE TemplateHaskell #-}

module Dashboard.Common.VehicleOwnership where

import Data.Aeson
import Kernel.Beam.Lib.UtilsTH (mkBeamInstancesForEnumAndList)
import Kernel.Prelude
import qualified Kernel.Storage.ClickhouseV2 as CH
import Kernel.Utils.TH (mkHttpInstancesForEnum)

data VehicleOwnership = DriverOwned | FleetOwned
  deriving stock (Eq, Ord, Show, Read, Generic, Bounded, Enum)
  deriving anyclass (ToJSON, FromJSON, ToSchema, ToParamSchema)

instance CH.ClickhouseValue VehicleOwnership

$(mkHttpInstancesForEnum ''VehicleOwnership)

$(mkBeamInstancesForEnumAndList ''VehicleOwnership)
