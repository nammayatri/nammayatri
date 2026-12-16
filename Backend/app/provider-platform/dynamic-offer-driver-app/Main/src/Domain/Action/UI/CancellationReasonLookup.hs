module Domain.Action.UI.CancellationReasonLookup (getRideGetCancellationReasons) where

import qualified API.Types.UI.CancellationReasonLookup
import qualified Data.Aeson as A
import qualified Domain.Types.Merchant
import qualified Domain.Types.MerchantOperatingCity
import qualified Domain.Types.MessageDictionary as DMD
import qualified Domain.Types.Person
import qualified Domain.Types.Ride
import Domain.Types.TranslationKey (translatedTextWithFallback)
import Domain.Types.TranslationKeys (TranslationKey (..))
import qualified Environment
import EulerHS.Prelude hiding (id)
import qualified Kernel.External.Types as Language
import qualified Kernel.Prelude
import qualified Kernel.Types.Id
import Kernel.Utils.Common
import qualified Lib.Yudhishthira.Tools.Utils as LYTU
import qualified Lib.Yudhishthira.Types as Fields
import qualified Storage.CachedQueries.Translations as CQTranslations
import qualified Storage.Queries.MessageDictionary as QMD
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.Ride as QRide
import Tools.Error

getRideGetCancellationReasons ::
  ( ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
      Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
    ) ->
    Kernel.Types.Id.Id Domain.Types.Ride.Ride ->
    Environment.Flow [API.Types.UI.CancellationReasonLookup.CancellationReasonResp]
  )
getRideGetCancellationReasons (mbDriverId, _merchantId, _merchantOpCityId) rideId = do
  ride <- QRide.findById rideId >>= fromMaybeM (RideNotFound rideId.getId)
  let merchantOpCityId = ride.merchantOperatingCityId
      merchantId = ride.merchantId

  -- Get driver's preferred language (default to ENGLISH)
  driverLanguage <- case mbDriverId of
    Just driverId -> do
      person <- QPerson.findById driverId >>= fromMaybeM (PersonNotFound driverId.getId)
      pure $ fromMaybe Language.ENGLISH person.language
    Nothing -> pure Language.ENGLISH

  -- Query all cancellation reason message keys for this merchant/city
  messageEntries <-
    QMD.findAllByMessageTypeAndMerchantOpCityIdAndMerchantId
      DMD.CancellationReason
      merchantOpCityId
      (fromMaybe _merchantId merchantId)

  -- Keep rows whose JsonLogic eligibilityLogic passes for this ride's stage; no eligibilityLogic = always shown.
  -- Fail-open: a malformed rule must not hide a reason (runLogics collects errors instead of throwing).
  now <- getCurrentTime
  let driverWaitingTime = ride.driverArrivalTime <&> \arrivalTime -> (round (diffUTCTime now arrivalTime) :: Int)
      logicContext =
        A.object
          [ "driverArrived" A..= isJust ride.driverArrivalTime,
            "driverWaitingTime" A..= driverWaitingTime
          ]
  visibleEntries <- flip filterM messageEntries $ \entry ->
    case entry.eligibilityLogic of
      Nothing -> pure True
      Just logic -> do
        resp <- LYTU.runLogics [logic] logicContext
        pure $ case (resp.errors, resp.result) of
          ([], A.Bool b) -> b
          _ -> True

  -- For each message key, look up the translation in driver's language (falls back to ENGLISH)
  forM visibleEntries $ \entry -> do
    reasonMessage <- translatedTextWithFallback entry.messageKey <$> CQTranslations.findTextByKey (Just merchantOpCityId) driverLanguage (Untyped_Key entry.messageKey)
    pure $
      API.Types.UI.CancellationReasonLookup.CancellationReasonResp
        { reasonCode = entry.messageKey,
          reasonMessage
        }
