{-# OPTIONS_GHC -Wno-deprecations #-}

module SharedLogic.RenderInvoiceFromTemplate
  ( renderHtml,
    lineItemsForRender,
  )
where

import qualified Data.Aeson as A
import qualified Data.Aeson.Key as AK
import qualified Data.Aeson.KeyMap as KM
import Data.List (sortOn)
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import qualified Data.Time as DT
import qualified Data.Vector as V
import qualified "beckn-spec" Domain.Types.Invoice
import qualified Domain.Types.MerchantOperatingCity as DMOC
import Domain.Types.TranslationKey (translatedTextToText)
import qualified Domain.Types.TranslationKeys as TK
import qualified Kernel.External.Types
import Kernel.Prelude
import Kernel.Storage.Clickhouse.Config (ClickhouseFlow)
import Kernel.Types.Error
import Kernel.Types.Id (Id, cast)
import Kernel.Utils.Common
import qualified Lib.Finance.Domain.Types.InvoiceTemplate as Fields
import qualified Lib.Finance.Invoice.Interface as InvoiceI
import qualified Lib.Finance.Invoice.RenderTemplate as RT
import qualified Lib.Finance.Storage.Beam.BeamFlow
import qualified Lib.Yudhishthira.Storage.Beam.BeamFlow
import qualified Lib.Yudhishthira.Tools.DebugLog as LYDL
import qualified Lib.Yudhishthira.Types as LYT
import SharedLogic.Finance.DeductionInvoice (ledgerGroupReferenceType)
import Storage.Beam.Yudhishthira ()
import qualified Storage.CachedQueries.InvoiceTemplate as CQIT
import qualified Storage.CachedQueries.Translations as CQTranslations
import Tools.DynamicLogic (getAppDynamicLogic)
import qualified Tools.Fields as Fields

-- | Look up the per-(mocId,scope,language) HTML template + INVOICE_TEMPLATE JL
-- rule, run the rule on the 'InvoiceContext', then substitute the cleaned
-- result into the template. Returns the final HTML; callers pipe through
-- wkhtmltopdf to produce the PDF. Throws 'InvalidRequest' if the template row
-- is missing, or if the JL rule is missing and no generic fallback applies.
renderHtml ::
  ( MonadFlow m,
    CacheFlow m r,
    EsqDBFlow m r,
    ClickhouseFlow m r,
    Lib.Finance.Storage.Beam.BeamFlow.BeamFlow m r,
    Lib.Yudhishthira.Storage.Beam.BeamFlow.BeamFlow m r
  ) =>
  Id DMOC.MerchantOperatingCity ->
  Maybe Domain.Types.Invoice.InvoiceType ->
  Kernel.External.Types.Language ->
  DT.TimeZone ->
  RT.InvoiceContext ->
  m Text
renderHtml mocId mbInvoiceType language tz ctx = do
  tmpl <-
    CQIT.findByMerchantOpCityIdInvoiceTypeAndLanguage mocId mbInvoiceType language Nothing
      >>= fromMaybeM (InvalidRequest $ "InvoiceTemplate not found: mocId=" <> mocId.getId <> " invoiceType=" <> show mbInvoiceType <> " language=" <> show language)

  -- Derive scope from the LOADED template (not caller input), so JL rule
  -- lookup matches whichever template scope was actually returned by the
  -- Specific→Generic fallback in CachedQueries. Keeps the (template, JL) pair coherent.
  let scope = maybe LYT.InvoiceTypeGeneric LYT.InvoiceTypeSpecific tmpl.invoiceType
  now <- getCurrentTime
  (allLogics, _) <- getAppDynamicLogic (cast mocId) (LYT.INVOICE_TEMPLATE scope) now Nothing Nothing
  let fallBackToGeneric =
        null allLogics
          && isJust mbInvoiceType
          && maybe False (/= Domain.Types.Invoice.AggregatedCommission) tmpl.invoiceType
  if fallBackToGeneric
    then do
      logWarning $ "INVOICE_TEMPLATE: no JL rule for scope=" <> show scope <> ", falling back to generic template and rule"
      renderHtml mocId Nothing language tz ctx
    else do
      when (null allLogics) $
        throwError $ InvalidRequest $ "No INVOICE_TEMPLATE JL rule for scope=" <> show scope

      jlResp <- LYDL.runLogicsWithDebugLog LYDL.Driver (cast mocId) (LYT.INVOICE_TEMPLATE scope) Nothing allLogics ctx
      unless (null jlResp.errors) $
        logWarning $ "INVOICE_TEMPLATE JL non-fatal errors: " <> show jlResp.errors
      let cleaned = RT.cleanJson tz jlResp.result

      let mainItemsHtml = RT.renderLineItemsHtml tmpl.lineItemRowTemplate (extractArray "mainTableItems" cleaned)
          externalsHtml = RT.renderLineItemsHtml tmpl.totalsLineRowTemplate (extractArray "externalItems" cleaned)
          adjustmentsHtml = RT.renderLineItemsHtml tmpl.totalsLineRowTemplate (extractArray "adjustmentItems" cleaned)
          vars =
            RT.flatten cleaned
              <> [ ("mainTableItemsHtml", mainItemsHtml),
                   ("externalItemsHtml", externalsHtml),
                   ("adjustmentItemsHtml", adjustmentsHtml)
                 ]
          (rendered, missing) = RT.buildTemplateChecked vars tmpl.template

      unless (null missing) $
        logWarning $ "INVOICE_TEMPLATE: unresolved placeholders: " <> show missing

      pure rendered
  where
    extractArray :: Text -> A.Value -> [A.Value]
    extractArray field (A.Object o) = case KM.lookup (AK.fromText field) o of
      Just (A.Array xs) -> V.toList xs
      _ -> []
    extractArray _ _ = []

-- | The saved rows, as an invoice shows them. An AggregatedCommission shows one row per deduction kind:
--   rows copied from per-ride Commission invoices repeat once per ride under one groupId per kind, so
--   they are summed here (the template then pairs each kind's VAT with it); rows built from the ledger
--   are one per kind already, and are named in the invoice language from the "Wallet" item keys the
--   wallet screen uses, English as the fallback. Other invoice types are left as they are.
lineItemsForRender ::
  (CacheFlow m r, EsqDBFlow m r) =>
  Id DMOC.MerchantOperatingCity ->
  Kernel.External.Types.Language ->
  Domain.Types.Invoice.InvoiceType ->
  [InvoiceI.InvoiceLineItem] ->
  m [InvoiceI.InvoiceLineItem]
lineItemsForRender mocId language invoiceType items
  | invoiceType /= Domain.Types.Invoice.AggregatedCommission = pure items
  | otherwise = do
    let rows = mapMaybe mergeKind kinds
        ledgerRef li = if li.itemType == Just InvoiceI.Fare then ledgerGroupReferenceType li.groupId else Nothing
    nameOf <- CQTranslations.findTranslatedTexts (Just mocId) language (TK.Wallet_Item <$> mapMaybe ledgerRef rows)
    pure $
      rows <&> \li -> case ledgerRef li of
        Just ref -> li {InvoiceI.description = translatedTextToText (nameOf (TK.Wallet_Item ref) li.description)}
        Nothing -> li
  where
    kindOf :: InvoiceI.InvoiceLineItem -> (Maybe Text, Text, Text, Bool)
    kindOf li = (li.groupId, show li.itemType, show li.descriptionType, li.isExternalCharge)
    -- rows of one kind, kinds in the order they first appear
    kinds =
      map snd . sortOn fst . Map.elems $
        Map.fromListWith (\(_, new) (idx, old) -> (idx, old <> new)) [(kindOf li, (idx, [li])) | (idx, li) <- zip [0 :: Int ..] items]
    mergeKind sameKind = case sameKind of
      [] -> Nothing
      kindRow : _ ->
        let total = sum ((.lineTotal) <$> sameKind)
         in Just kindRow {InvoiceI.description = kindDescription kindRow, InvoiceI.quantity = 1, InvoiceI.unitPrice = total, InvoiceI.lineTotal = total}
    -- a per-ride copy is named "<kind> - <booking>"; the kind row keeps "<kind>"
    kindDescription li
      | isJust (ledgerGroupReferenceType li.groupId) = li.description
      | otherwise = fst (T.breakOn " - " li.description)
