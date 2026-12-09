module SharedLogic.DriverOnboarding.VehicleImageGridVerification
  ( VehicleImageVerdict (..),
    verifyVehicleImagesWithGrid,
  )
where

import qualified Control.Monad.Catch as Catch
import qualified Domain.Types.DocumentVerificationConfig as DVC
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.VehicleRegistrationCertificate as DVRC
import Kernel.External.Encryption (decrypt)
import qualified Kernel.External.Grid.Types as Grid
import Kernel.Prelude
import Kernel.Tools.Metrics.CoreMetrics (CoreMetrics)
import Kernel.Types.Id
import Kernel.Utils.Common
import SharedLogic.Grid.GridDecision (AiVerifyResult (..), aiVerifyDoc, describeGridFailure, isYes)
import qualified Storage.Queries.VehicleRegistrationCertificate as QRC

data VehicleImageVerdict = VehicleImageVerdict
  { plateMatchesRc :: Bool,
    isClean :: Bool
  }
  deriving (Show, Eq)

rcNumberBounds :: (Int, Int)
rcNumberBounds = (5, 12)

-- | Question labels this flow acts on (rows in ai_verification_question).
-- plate_matches_rc must be a CHOICE question with the options "match" and "no_match";
-- is_clean must be a NOUL question. Other labels are still asked, but this flow ignores their answers.
plateMatchesRcKey, isCleanKey :: Grid.QuestionKey
plateMatchesRcKey = "plate_matches_rc"
isCleanKey = "is_clean"

-- | Placeholder for the RC number in question text, e.g. "Does the plate read {rc_number}?".
rcNumberPlaceholder :: Text
rcNumberPlaceholder = "rc_number"

verifyVehicleImagesWithGrid ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r, EncFlow m r, CoreMetrics m, HasRequestId r, MonadReader r m) =>
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  Id DVRC.VehicleRegistrationCertificate ->
  (DVC.DocumentType, Text) ->
  (DVC.DocumentType, Text) ->
  m (Maybe VehicleImageVerdict)
verifyVehicleImagesWithGrid merchantId merchantOpCityId rcId (rcDocType, rcImage) (cleanDocType, cleanImage) = do
  result <- Catch.try @_ @SomeException lookupRcNumber
  case result of
    Left err
      | Just (asyncErr :: SomeAsyncException) <- fromException err -> Catch.throwM asyncErr
      | otherwise -> do
        logWarning $ "Vehicle image RC lookup failed, falling back to manual/provider flow: " <> describeGridFailure err
        pure Nothing
    Right Nothing -> pure Nothing
    Right (Just rcNumber) -> do
      let placeholders = [(rcNumberPlaceholder, rcNumber)]
      plateOutcome <- aiVerifyDoc merchantId merchantOpCityId (show rcDocType) placeholders rcImage
      cleanOutcome <- aiVerifyDoc merchantId merchantOpCityId (show cleanDocType) placeholders cleanImage
      pure $ mergeVerdicts plateOutcome cleanOutcome
  where
    lookupRcNumber =
      QRC.findById rcId >>= \case
        Nothing -> pure Nothing
        Just rc -> do
          rcNumber <- decrypt rc.certificateNumber
          pure (Grid.normalizeIdentifier rcNumberBounds rcNumber)

mergeVerdicts :: Maybe AiVerifyResult -> Maybe AiVerifyResult -> Maybe VehicleImageVerdict
mergeVerdicts plateResult cleanResult = do
  AiVerifyResult {answers} <- plateResult
  plateAnswer <- Grid.getChoice plateMatchesRcKey answers
  plateMatchesRc <- case plateAnswer.choice of
    "match" -> Just True
    "no_match" -> Just False
    _ -> Nothing
  Just VehicleImageVerdict {plateMatchesRc, isClean = fromMaybe False (cleanResult >>= isYes isCleanKey)}
