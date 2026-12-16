module Domain.Types.ConsequenceCollectionMode (ConsequenceCollectionMode (..)) where

import Data.Aeson
import Kernel.Beam.Lib.UtilsTH (mkBeamInstancesForEnumAndList)
import Kernel.Prelude

data ConsequenceCollectionMode = NextRideDues | ImmediateCapture | PayBeforeNextRide
  deriving (Eq, Ord, Show, Read, Generic, ToJSON, FromJSON, ToSchema)

$(mkBeamInstancesForEnumAndList ''ConsequenceCollectionMode)
