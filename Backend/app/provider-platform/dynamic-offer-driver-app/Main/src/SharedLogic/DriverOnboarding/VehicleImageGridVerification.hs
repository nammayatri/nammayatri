module SharedLogic.DriverOnboarding.VehicleImageGridVerification
  ( VehicleImageVerdict (..),
    verifyVehicleImagesWithGrid,
  )
where

import qualified Domain.Types.DocumentVerificationConfig as DVC
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Kernel.External.Grid.Types as Grid
import Kernel.Prelude
import Kernel.Tools.Metrics.CoreMetrics (CoreMetrics)
import Kernel.Types.Id
import Kernel.Utils.Common
import SharedLogic.Grid.GridDecision (AiVerifyResult, aiVerifyDoc, isYes)

-- | The vehicle is clean only when every interior photo is judged clean.
newtype VehicleImageVerdict = VehicleImageVerdict
  { isClean :: Bool
  }
  deriving (Show, Eq)

-- | Question label this flow acts on (a row in ai_verification_question): a NOUL question,
-- configured for each interior document type. Other labels are still asked, but this flow ignores their answers.
isCleanKey :: Grid.QuestionKey
isCleanKey = "is_clean"

-- | Asks Grid whether each interior photo is clean. Nothing when any photo gets no answer,
-- so the caller can fall back to manual verification.
verifyVehicleImagesWithGrid ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r, EncFlow m r, CoreMetrics m, HasRequestId r, MonadReader r m) =>
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  NonEmpty (DVC.DocumentType, Text) ->
  m (Maybe VehicleImageVerdict)
verifyVehicleImagesWithGrid merchantId merchantOpCityId images = do
  outcomes <- forM (toList images) $ \(docType, image) ->
    aiVerifyDoc merchantId merchantOpCityId (show docType) [] image
  pure $ mergeVerdicts outcomes

mergeVerdicts :: [Maybe AiVerifyResult] -> Maybe VehicleImageVerdict
mergeVerdicts outcomes = do
  cleanAnswers <- mapM (>>= isYes isCleanKey) outcomes
  Just VehicleImageVerdict {isClean = and cleanAnswers}
