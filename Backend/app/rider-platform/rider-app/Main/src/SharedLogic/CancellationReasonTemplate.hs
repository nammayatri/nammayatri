{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module SharedLogic.CancellationReasonTemplate
  ( cancellationReasonTemplateErrors,
    cancellationReasonTemplateWarnings,
    pickTemplate,
  )
where

import Data.List (nub)
import qualified Data.Text as T
import Domain.Types.CancellationReasonTemplate (CancellationReasonTemplate (..))
import Domain.Types.Extra.CancellationReasonTemplate (CancellationReasonItem (..), knownCancelFixes)
import Domain.Types.ServiceTierType (ServiceTierType)
import Kernel.Prelude

-- | What is wrong with a template row, given the other rows of its city. An empty list means valid.
-- A row is never its own duplicate (same id), so a patched row can be checked against the full list.
cancellationReasonTemplateErrors :: [CancellationReasonTemplate] -> CancellationReasonTemplate -> [Text]
cancellationReasonTemplateErrors others row =
  concat
    [ ["reasons must not be empty" | null row.reasons],
      ["reasons must include the code OTHER" | "OTHER" `notElem` codes],
      ["a reason code must not be blank" | any (T.null . T.strip) codes],
      ["reason codes must be unique" | length (nub codes) /= length codes],
      ["a reason icon must not be blank" | any (T.null . T.strip . (.iconUrl)) row.reasons],
      ["a fix name must not be blank" | any (any (T.null . T.strip) . (.fixes)) row.reasons],
      ["a reason must not list the same fix twice" | any (\r -> length (nub r.fixes) /= length r.fixes) row.reasons],
      ["another row already exists for this vehicle in this city" | any isSameVehicleRow others]
    ]
  where
    codes = map (.code) row.reasons
    isSameVehicleRow o =
      o.id /= row.id
        && o.merchantOperatingCityId == row.merchantOperatingCityId
        && o.vehicleServiceTier == row.vehicleServiceTier

-- | Fix names the app may not show: any name is accepted, but the app only has an action for the known ones.
cancellationReasonTemplateWarnings :: CancellationReasonTemplate -> [Text]
cancellationReasonTemplateWarnings row =
  [ "reason " <> r.code <> ": fix " <> fixName <> " is not one the app knows today, so it may not be shown"
    | r <- row.reasons,
      fixName <- r.fixes,
      fixName `notElem` knownCancelFixes
  ]

-- | The row for exactly this vehicle. There is no broader row: without one the caller uses the existing list.
pickTemplate :: ServiceTierType -> [CancellationReasonTemplate] -> Maybe CancellationReasonTemplate
pickTemplate vehicle = find ((== vehicle) . (.vehicleServiceTier))
