{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Storage.Queries.OrphanInstances.FeedbackForm where

import qualified Data.Aeson
import qualified Domain.Types.FeedbackForm
import Kernel.Beam.Functions
import Kernel.External.Encryption
import Kernel.Prelude
import Kernel.Types.Error
import qualified Kernel.Types.Id
import Kernel.Utils.Common (CacheFlow, EsqDBFlow, MonadFlow, fromMaybeM, getCurrentTime)
import qualified Kernel.Utils.JSON
import qualified Storage.Beam.FeedbackForm as Beam

instance FromTType' Beam.FeedbackForm Domain.Types.FeedbackForm.FeedbackForm where
  fromTType' (Beam.FeedbackFormT {..}) = do
    pure $
      Just
        Domain.Types.FeedbackForm.FeedbackForm
          { answer = answer,
            answerType = answerType,
            badges = Kernel.Utils.JSON.valueToMaybe =<< badges,
            categoryName = categoryName,
            id = Kernel.Types.Id.Id id,
            question = question,
            questionKey = questionKey,
            questionTranslations = Kernel.Utils.JSON.valueToMaybe =<< questionTranslations,
            rating = rating,
            shouldDefault = shouldDefault,
            travelMode = travelMode,
            merchantId = Kernel.Types.Id.Id <$> merchantId,
            merchantOperatingCityId = Kernel.Types.Id.Id <$> merchantOperatingCityId
          }

instance ToTType' Beam.FeedbackForm Domain.Types.FeedbackForm.FeedbackForm where
  toTType' (Domain.Types.FeedbackForm.FeedbackForm {..}) = do
    Beam.FeedbackFormT
      { Beam.answer = answer,
        Beam.answerType = answerType,
        Beam.badges = Data.Aeson.toJSON <$> badges,
        Beam.categoryName = categoryName,
        Beam.id = Kernel.Types.Id.getId id,
        Beam.question = question,
        Beam.questionKey = questionKey,
        Beam.questionTranslations = Data.Aeson.toJSON <$> questionTranslations,
        Beam.rating = rating,
        Beam.shouldDefault = shouldDefault,
        Beam.travelMode = travelMode,
        Beam.merchantId = Kernel.Types.Id.getId <$> merchantId,
        Beam.merchantOperatingCityId = Kernel.Types.Id.getId <$> merchantOperatingCityId
      }
