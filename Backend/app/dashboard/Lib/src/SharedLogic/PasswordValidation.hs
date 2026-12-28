{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module SharedLogic.PasswordValidation
  ( PasswordContext (..),
    passwordRuleErrors,
  )
where

import Data.Char (isDigit, isLower, isUpper, ord)
import qualified Data.Text as T
import Domain.Types.PasswordPolicy
import Kernel.Prelude

data PasswordContext = PasswordContext
  { emailLocalPart :: Maybe Text,
    personName :: Maybe Text,
    isCommonPassword :: Text -> Bool
  }

passwordRuleErrors :: PasswordContext -> [PasswordRule] -> Text -> [Text]
passwordRuleErrors ctx rules password = mapMaybe (ruleError ctx password) rules

ruleError :: PasswordContext -> Text -> PasswordRule -> Maybe Text
ruleError _ pwd (MinLength n)
  | T.length pwd >= n = Nothing
  | otherwise = Just $ "Password must be at least " <> show n <> " characters long."
ruleError _ pwd RequireComplexity = complexityError pwd
ruleError _ pwd (NotSequential n)
  | hasRun n pwd = Just $ "Password must not contain " <> show n <> " or more sequential or repeated characters."
  | otherwise = Nothing
ruleError ctx pwd NoCommonPasswords
  | ctx.isCommonPassword pwd = Just "Password is too common or easily guessable."
  | otherwise = Nothing
ruleError ctx pwd (NoContextWords extraWords) =
  let candidates = filter ((>= 3) . T.length) . map T.toLower $ extraWords <> catMaybes [ctx.emailLocalPart, ctx.personName]
   in if any (`T.isInfixOf` T.toLower pwd) candidates
        then Just "Password must not contain your name, email, or other easily guessable words."
        else Nothing
ruleError _ _ (NoReuseOfLast _) = Nothing

complexityError :: Text -> Maybe Text
complexityError pwd
  | not (T.any isUpper pwd) = Just "Password must contain at least one uppercase letter."
  | not (T.any isLower pwd) = Just "Password must contain at least one lowercase letter."
  | not (T.any isDigit pwd) = Just "Password must contain at least one number."
  | not (T.any isSpecial pwd) = Just "Password must contain at least one special character."
  | otherwise = Nothing
  where
    isSpecial c = c `elem` ("!@#$%^&*()-_=+[]{}|;:',.<>?/`~" :: [Char])

hasRun :: Int -> Text -> Bool
hasRun n t
  | n < 2 = False
  | otherwise = any isRun (windows n (T.unpack t))
  where
    isRun xs = allSame xs || step 1 xs || step (-1) xs
    allSame (x : rest) = all (== x) rest
    allSame [] = False
    step d xs = and $ zipWith (\a b -> ord b - ord a == d) xs (drop 1 xs)
    windows k xs
      | null (drop (k - 1) xs) = []
      | otherwise = take k xs : windows k (drop 1 xs)
