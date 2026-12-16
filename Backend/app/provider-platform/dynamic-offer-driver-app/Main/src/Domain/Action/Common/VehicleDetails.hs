module Domain.Action.Common.VehicleDetails
  ( forVehicleType,
    toMakeModelTuples,
  )
where

import Data.List (nub)
import qualified Domain.Types.FleetOwnership as DFO
import qualified Domain.Types.VehicleDetails as DVehicleDetails
import EulerHS.Prelude hiding (id)

forVehicleType :: Maybe DFO.VehicleType -> [DVehicleDetails.VehicleDetails] -> [DVehicleDetails.VehicleDetails]
forVehicleType mbVehicleType vehicleDetails =
  let rowsOfType = filter (\vehicleDetail -> isJust mbVehicleType && DVehicleDetails.vehicleType vehicleDetail == mbVehicleType) vehicleDetails
      rowsWithNoType = filter (isNothing . DVehicleDetails.vehicleType) vehicleDetails
   in if null rowsOfType then rowsWithNoType else rowsOfType

toMakeModelTuples :: [DVehicleDetails.VehicleDetails] -> [(Text, [Text])]
toMakeModelTuples vehicleDetails =
  let makes = nub $ map DVehicleDetails.make vehicleDetails
   in map
        ( \make ->
            ( make,
              nub [DVehicleDetails.model vehicleDetail | vehicleDetail <- vehicleDetails, DVehicleDetails.make vehicleDetail == make]
            )
        )
        makes
