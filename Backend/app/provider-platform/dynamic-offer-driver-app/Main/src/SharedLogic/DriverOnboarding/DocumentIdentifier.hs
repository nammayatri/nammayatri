module SharedLogic.DriverOnboarding.DocumentIdentifier
  ( removeSpaceAndDash,
    preProcessDocumentIdentifier,
    normalizeDocumentIdentifier,
    standInDLNumber,
    shownDLNumber,
    documentExpiryToKeep,
  )
where

import qualified Data.Text as T
import Data.Time (utctDay)
import qualified Domain.Types.TransporterConfig as DTC
import Kernel.Prelude

removeSpaceAndDash :: Text -> Text
removeSpaceAndDash = T.replace "-" "" . T.replace " " ""

preProcessDocumentIdentifier :: DTC.TransporterConfig -> Text -> Text
preProcessDocumentIdentifier transporterConfig
  | transporterConfig.preProcessDocumentIdentifiers = removeSpaceAndDash
  | otherwise = identity

normalizeDocumentIdentifier :: DTC.TransporterConfig -> Text -> Text
normalizeDocumentIdentifier transporterConfig
  | transporterConfig.preProcessDocumentIdentifiers = T.toUpper . removeSpaceAndDash
  | otherwise = identity

-- | Stored as the license number of a driver whose city does not ask for one: the column is mandatory, and one value
--   per driver keeps the number's lookups to the driver's own license.
standInDLNumber :: Text -> Text
standInDLNumber personId = standInDLNumberPrefix <> personId

standInDLNumberPrefix :: Text
standInDLNumberPrefix = "NO_DL_NUMBER-"

-- | The license number to show: empty when the driver gave none.
shownDLNumber :: Text -> Text
shownDLNumber dlNumber = if standInDLNumberPrefix `T.isPrefixOf` dlNumber then "" else dlNumber

-- | The typed expiry a licence or registration keeps: none unless the city's configDrivenDocumentDetails is on; a past day is refused.
documentExpiryToKeep :: Maybe Bool -> UTCTime -> Maybe UTCTime -> Either Text (Maybe UTCTime)
documentExpiryToKeep configDriven now mbExpiry
  | configDriven /= Just True = Right Nothing
  | Just expiry <- mbExpiry, utctDay expiry < utctDay now = Left "dateOfExpiry can't be before today"
  | otherwise = Right mbExpiry
