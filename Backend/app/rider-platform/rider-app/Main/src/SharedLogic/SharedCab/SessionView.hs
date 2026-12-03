-- | Driver-app contract: the session view types are shared with driver-app (Domain.Types.SharedCabSession) and re-exported here;
-- the rest are rider-app's own. Kept out of spec/API/SharedCabInternal.yaml: the generated module imports Servant and
-- EulerHS.Prelude, whose `route` and `force` clash with these field names.
module SharedLogic.SharedCab.SessionView (module SharedLogic.SharedCab.SessionView, module Domain.Types.SharedCabSession) where

import Domain.Types.SharedCabSession
import Kernel.External.Maps.Types (LatLong (..))
import Kernel.Prelude

-- | A stop as the driver's map reads it.
sessionStopOf :: Text -> Text -> LatLong -> SessionStop
sessionStopOf code name point = SessionStop {code, name, lat = point.lat, lon = point.lon}
