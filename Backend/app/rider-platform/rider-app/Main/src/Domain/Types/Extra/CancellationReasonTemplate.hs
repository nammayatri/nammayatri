{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- This module must not import 'Domain.Types.CancellationReasonTemplate': the generated type imports it.
module Domain.Types.Extra.CancellationReasonTemplate where

import Kernel.Prelude

-- | The fixes the consumer app can act on today. Ops may type any fix name in a row: the app drops a name it has
-- no action for, so this list is only used to warn about names the app may not show.
knownCancelFixes :: [Text]
knownCancelFixes =
  [ "EDIT_PICKUP",
    "WALK_TO_PICKUP",
    "CALL_DRIVER",
    "MESSAGE_DRIVER",
    "FIND_CLOSER_DRIVER",
    "FIND_ANOTHER_DRIVER",
    "SAFETY_HELP"
  ]

data CancellationReasonItem = CancellationReasonItem
  { code :: Text,
    iconUrl :: Text,
    -- | Fix names only; the action behind each one lives in the app.
    fixes :: [Text]
  }
  deriving (Show, Eq, Generic, ToJSON, FromJSON, ToSchema)
