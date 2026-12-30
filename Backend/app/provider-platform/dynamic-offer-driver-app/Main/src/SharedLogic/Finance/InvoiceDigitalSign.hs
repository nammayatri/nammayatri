-- | HTTP client for the invoice PDF digital-signing API.
--
--   Request body matches the signing service contract:
--   @{ applicationName, id, documentBase64, signAbovePhrase }@.
--   The response JSON is not fixed yet, so the signed PDF is read from
--   @documentBase64@ (or a few common aliases) on the response object.
module SharedLogic.Finance.InvoiceDigitalSign
  ( InvoiceDigitalSignReq (..),
    signInvoicePdf,
  )
where

import Control.Applicative ((<|>))
import qualified Data.Aeson as A
import qualified Data.Aeson.Key as AK
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString as BS
import qualified Data.ByteString.Base64 as B64
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Domain.Types.MerchantServiceConfig as DMSC
import qualified EulerHS.Types as Euler
import Kernel.External.Encryption (decrypt)
import Kernel.Prelude
import Kernel.Tools.Metrics.CoreMetrics (CoreMetrics)
import Kernel.Types.Error (GenericError (InternalError))
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import qualified Lib.Finance.Domain.Types.Invoice as FinanceInvoice
import Servant (Header, JSON, Post, ReqBody, (:>))
import Storage.ConfigPilot.Config.MerchantServiceConfig (MerchantServiceConfigDimensions (..))

data InvoiceDigitalSignReq = InvoiceDigitalSignReq
  { applicationName :: Text,
    id :: Text,
    documentBase64 :: Text,
    signAbovePhrase :: Text
  }
  deriving (Generic, Show, ToJSON, FromJSON)

type InvoiceDigitalSignAPI =
  Header "X-Api-Token" Text
    :> ReqBody '[JSON] InvoiceDigitalSignReq
    :> Post '[JSON] A.Value

invoiceDigitalSignAPI :: Proxy InvoiceDigitalSignAPI
invoiceDigitalSignAPI = Proxy

-- | POST the unsigned PDF to the city's signing service and return the signed PDF as base64.
--   Throws when the city has no signing config, the call fails, or the response is not a PDF.
signInvoicePdf ::
  (MonadFlow m, EncFlow m r, CoreMetrics m, CacheFlow m r, EsqDBFlow m r) =>
  FinanceInvoice.Invoice ->
  Text ->
  m Text
signInvoicePdf inv unsignedPdfBase64 = do
  cfg <- findSignConfig inv.merchantOperatingCityId >>= fromMaybeM (InternalError $ "Invoice digital-sign config missing for city " <> inv.merchantOperatingCityId)
  apiToken <- decrypt cfg.apiToken
  let req =
        InvoiceDigitalSignReq
          { applicationName = fromMaybe "SmartRide" cfg.applicationName,
            id = mkDocumentId cfg inv,
            documentBase64 = unsignedPdfBase64,
            signAbovePhrase = fromMaybe "Authorised Signatory" cfg.signAbovePhrase
          }
  resp <-
    callAPI cfg.url (Euler.client invoiceDigitalSignAPI (Just apiToken) req) "invoiceDigitalSign" invoiceDigitalSignAPI
      >>= fromEitherM (\err -> InternalError $ "Invoice digital-sign API failed for " <> inv.id.getId <> ": " <> show err)
  signedBase64 <-
    extractSignedPdfBase64 resp
      & fromMaybeM (InternalError $ "Invoice digital-sign API returned no signed PDF for " <> inv.id.getId)
  unless (isPdfBase64 signedBase64) $
    throwError $ InternalError $ "Invoice digital-sign API returned a non-PDF payload for " <> inv.id.getId
  pure signedBase64

findSignConfig ::
  (CacheFlow m r, EsqDBFlow m r) =>
  Text ->
  m (Maybe DMSC.InvoiceDigitalSignConfig)
findSignConfig merchantOpCityId = do
  mbServiceConfig <-
    getOneConfig
      (MerchantServiceConfigDimensions {merchantOperatingCityId = merchantOpCityId, merchantId = Nothing, serviceName = Just DMSC.InvoiceDigitalSignService})
      Nothing
  pure $ case mbServiceConfig of
    Just sc | DMSC.InvoiceDigitalSignServiceConfig cfg <- sc.serviceConfig -> Just cfg
    _ -> Nothing

mkDocumentId :: DMSC.InvoiceDigitalSignConfig -> FinanceInvoice.Invoice -> Text
mkDocumentId cfg inv =
  fromMaybe "INV-002-" cfg.documentIdPrefix <> inv.invoiceNumber <> ".pdf"

extractSignedPdfBase64 :: A.Value -> Maybe Text
extractSignedPdfBase64 = \case
  A.String s -> Just s
  A.Object obj ->
    firstJust
      [ textField obj "documentBase64",
        textField obj "signedDocumentBase64",
        textField obj "pdfBase64",
        KM.lookup "data" obj >>= extractSignedPdfBase64
      ]
  _ -> Nothing
  where
    textField obj key = case KM.lookup (AK.fromText key) obj of
      Just (A.String s) | not (T.null s) -> Just s
      _ -> Nothing
    firstJust = foldr (<|>) Nothing

isPdfBase64 :: Text -> Bool
isPdfBase64 b64 =
  case B64.decode (TE.encodeUtf8 b64) of
    Right bytes -> "%PDF" `BS.isPrefixOf` bytes
    Left _ -> False
