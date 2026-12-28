{-# LANGUAGE TemplateHaskell #-}

module Domain.Types.Alert.VehicleViolation where

import Data.Aeson
import Kernel.Beam.Lib.UtilsTH (mkBeamInstancesForEnum)
import Kernel.Prelude
import Kernel.Utils.TH (mkHttpInstancesForEnum)

data VehicleViolationType = Warning | Clamping | Towing
  deriving (Show, Eq, Ord, Read, Generic, ToJSON, FromJSON, ToSchema, ToParamSchema, Enum, Bounded)

data ViolationSource = Staff | Citizen | Camera
  deriving (Show, Eq, Ord, Read, Generic, ToJSON, FromJSON, ToSchema, ToParamSchema)

$(mkBeamInstancesForEnum ''VehicleViolationType)

$(mkHttpInstancesForEnum ''VehicleViolationType)

$(mkBeamInstancesForEnum ''ViolationSource)

$(mkHttpInstancesForEnum ''ViolationSource)
