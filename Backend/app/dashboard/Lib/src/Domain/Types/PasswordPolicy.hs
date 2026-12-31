{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Domain.Types.PasswordPolicy where

import Kernel.Prelude

data PasswordPolicy = PasswordPolicy
  { rules :: [PasswordRule],
    expiryDays :: Maybe Int
  }
  deriving (Show, Eq, Generic, FromJSON, ToJSON, ToSchema)

data PasswordRule
  = MinLength Int
  | RequireComplexity
  | NoReuseOfLast Int
  | NotSequential Int
  | NoCommonPasswords
  | NoContextWords [Text]
  deriving (Show, Eq, Generic, FromJSON, ToJSON, ToSchema)
