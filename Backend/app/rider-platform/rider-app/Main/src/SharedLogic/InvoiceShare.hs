module SharedLogic.InvoiceShare
  ( InvoiceShareSettings (..),
    getInvoiceShareSettings,
    createInvoiceShareCode,
    findBookingIdByInvoiceShareCode,
  )
where

import qualified Domain.Types.Booking as DBooking
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.RiderConfig as DRC
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Hedis
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getConfig)
import Storage.ConfigPilot.Config.RiderConfig (RiderConfigDimensions (..))

data InvoiceShareSettings = InvoiceShareSettings
  { validityDays :: Int,
    maxAttempts :: Int
  }

defaultInvoiceShareValidityDays :: Int
defaultInvoiceShareValidityDays = 7

defaultInvoiceShareMaxAttempts :: Int
defaultInvoiceShareMaxAttempts = 3

positiveOr :: Int -> Maybe Int -> Int
positiveOr fallback mbValue = case mbValue of
  Just value | value > 0 -> value
  _ -> fallback

getInvoiceShareSettings ::
  (MonadFlow m, CacheFlow m r, EsqDBFlow m r) =>
  Id DMOC.MerchantOperatingCity ->
  m InvoiceShareSettings
getInvoiceShareSettings merchantOperatingCityId = do
  mbRiderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = merchantOperatingCityId.getId}) Nothing
  pure
    InvoiceShareSettings
      { validityDays = positiveOr defaultInvoiceShareValidityDays (mbRiderConfig >>= (.invoiceShareValidityDays)),
        maxAttempts = positiveOr defaultInvoiceShareMaxAttempts (mbRiderConfig >>= (.invoiceShareMaxAttempts))
      }

mkInvoiceShareKey :: Text -> Text
mkInvoiceShareKey code = "InvoiceShare:" <> code

createInvoiceShareCode ::
  (MonadFlow m, Hedis.HedisFlow m env) =>
  InvoiceShareSettings ->
  Id DBooking.Booking ->
  m (Text, UTCTime)
createInvoiceShareCode settings bookingId = go settings.maxAttempts
  where
    validitySeconds = settings.validityDays * 24 * 60 * 60
    go attemptsLeft = do
      shortId <- generateShortId
      let code = getShortId (shortId :: ShortId DBooking.Booking)
      isNew <- Hedis.runInMasterCloudRedisCell $ Hedis.setNxExpire (mkInvoiceShareKey code) validitySeconds bookingId.getId
      now <- getCurrentTime
      if isNew
        then pure (code, addUTCTime (fromIntegral validitySeconds) now)
        else
          if attemptsLeft > 1
            then go (attemptsLeft - 1)
            else throwError $ InternalError "Could not allocate an invoice share code"

findBookingIdByInvoiceShareCode ::
  (Hedis.HedisFlow m env) =>
  Text ->
  m (Maybe (Id DBooking.Booking))
findBookingIdByInvoiceShareCode code =
  fmap Id <$> Hedis.runInMasterCloudRedisCell (Hedis.safeGet @Text (mkInvoiceShareKey code))
