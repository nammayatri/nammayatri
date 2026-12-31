{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module SharedLogic.CommonPasswords
  ( isCommonPassword,
    isCommonPasswordIn,
    commonPasswords,
  )
where

import Data.Char (isAlpha)
import Data.FileEmbed (embedStringFile, makeRelativeToProject)
import qualified Data.HashSet as HS
import qualified Data.Text as T
import Kernel.Prelude

commonPasswords :: HS.HashSet Text
commonPasswords =
  HS.fromList
    . filter (not . T.null)
    . map (T.toLower . T.strip)
    . T.lines
    . T.pack
    $ $(makeRelativeToProject "resources/common-passwords.txt" >>= embedStringFile)

isCommonPassword :: Text -> Bool
isCommonPassword = isCommonPasswordIn commonPasswords

isCommonPasswordIn :: HS.HashSet Text -> Text -> Bool
isCommonPasswordIn set pwd = any (`HS.member` set) (candidateForms pwd)

candidateForms :: Text -> [Text]
candidateForms pwd =
  let base = T.toLower (T.strip pwd)
      stripped = T.dropWhileEnd (not . isAlpha) base
   in filter (not . T.null) [base, stripped]
