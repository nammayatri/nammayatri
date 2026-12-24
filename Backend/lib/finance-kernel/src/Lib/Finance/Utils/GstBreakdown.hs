module Lib.Finance.Utils.GstBreakdown
  ( GstJurisdiction (..),
    GstRateBreakup (..),
    GstRateIntraStateBreakup (..),
    GstRateInterStateBreakup (..),
    compareIndianState,
    compareIndianGstinStateCode,
    computeGstBreakdownFromRates,
    defaultIntraStateGstBreakdown,
    mkComponentRateFromTxn,
    summariseInvoiceTaxTxns,
  )
where

import Data.Char (isAlpha)
import qualified Data.Text as T
import Kernel.Prelude
import Kernel.Types.Common (HighPrecMoney)
import qualified Lib.Finance.Domain.Types.IndirectTaxTransaction as FITxn
import Lib.Finance.Invoice.Interface (GstAmountBreakdown (..))

data GstJurisdiction = IntraState | InterState
  deriving (Eq, Show)

-- The sum of types was made to avoid mutually exclusive tax rates
data GstRateBreakup = IntraStateBreakup GstRateIntraStateBreakup | InterStateBreakup GstRateInterStateBreakup
  deriving (Eq, Show)

data GstRateIntraStateBreakup = GstRateIntraStateBreakup
  { cgstRate :: Maybe HighPrecMoney,
    sgstRate :: Maybe HighPrecMoney
  }
  deriving (Eq, Show)

newtype GstRateInterStateBreakup = GstRateInterStateBreakup
  { igstRate :: Maybe HighPrecMoney
  }
  deriving (Eq, Show)

-- Letters-only lowercase form, so enum-rendered names ("TamilNadu") match
-- free-text geocoder names ("Tamil Nadu", "tamil-nadu").
normalizeGeoComponent :: Maybe Text -> Maybe Text
normalizeGeoComponent mbText =
  case T.filter isAlpha . T.toLower <$> mbText of
    Just value | not (T.null value) -> Just value
    _ -> Nothing

-- | Compare two Indian state names (case-insensitive, ignoring non-letter characters).
--   Returns Nothing (unknown jurisdiction) when either state is missing;
--   state resolution must happen upstream.
compareIndianState :: Maybe Text -> Maybe Text -> Maybe GstJurisdiction
compareIndianState supplierState receiverState =
  case (normalizeGeoComponent supplierState, normalizeGeoComponent receiverState) of
    (Just leftState, Just rightState) ->
      Just $
        if leftState == rightState
          then IntraState
          else InterState
    _ -> Nothing

normaliseGstin :: Maybe Text -> Maybe Text
normaliseGstin mbGstin = do
  gstin <- T.toUpper . T.strip <$> mbGstin
  guard (T.length gstin >= 2)
  pure gstin

-- | Compare the first two characters (state code) of seller and buyer GSTINs.
compareIndianGstinStateCode :: Maybe Text -> Maybe Text -> Maybe GstJurisdiction
compareIndianGstinStateCode sellerGstin buyerGstin =
  case (normaliseGstin sellerGstin, normaliseGstin buyerGstin) of
    (Just seller, Just buyer) ->
      Just $
        if T.take 2 seller == T.take 2 buyer
          then IntraState
          else InterState
    _ -> Nothing

-- | Split a total GST amount into CGST/SGST or IGST proportionally based on GstRateBreakup percentages.
--   Non-positive rates are ignored (neither in the split nor in totalPct), so remaining components sum to totalGst.
--   If the total percentage is 0, returns Nothing.
computeGstBreakdownFromRates :: GstRateBreakup -> HighPrecMoney -> Maybe GstAmountBreakdown
computeGstBreakdownFromRates rateBreakup totalGst
  | totalGst <= 0 = Nothing
  | otherwise = case rateBreakup of
    IntraStateBreakup GstRateIntraStateBreakup {cgstRate, sgstRate} ->
      let cgstPct = positiveRate cgstRate
          sgstPct = positiveRate sgstRate
          totalPct = cgstPct + sgstPct
       in if totalPct <= 0
            then Nothing
            else
              Just
                GstAmountBreakdown
                  { cgstAmount = if cgstPct > 0 then Just (totalGst * cgstPct / totalPct) else Nothing,
                    sgstAmount = if sgstPct > 0 then Just (totalGst * sgstPct / totalPct) else Nothing,
                    igstAmount = Nothing
                  }
    InterStateBreakup GstRateInterStateBreakup {igstRate} ->
      if positiveRate igstRate <= 0
        then Nothing
        else
          Just
            GstAmountBreakdown
              { cgstAmount = Nothing,
                sgstAmount = Nothing,
                igstAmount = Just totalGst
              }
  where
    positiveRate = maybe 0 (max 0)

-- | Conservative fallback when jurisdiction is unknown: assume intra-state 50/50 CGST/SGST.
defaultIntraStateGstBreakdown :: HighPrecMoney -> GstAmountBreakdown
defaultIntraStateGstBreakdown taxAmount =
  let half = taxAmount / 2.0
   in GstAmountBreakdown {cgstAmount = Just half, sgstAmount = Just (taxAmount - half), igstAmount = Nothing}

-- | Component GST rate (%) from an IndirectTaxTransaction amount selector.
mkComponentRateFromTxn ::
  (FITxn.IndirectTaxTransaction -> Maybe HighPrecMoney) ->
  FITxn.IndirectTaxTransaction ->
  Maybe Double
mkComponentRateFromTxn getAmount txn = do
  componentAmount <- getAmount txn
  guard (txn.taxableValue > 0)
  pure $
    if txn.totalGstAmount > 0
      then txn.gstRate * realToFrac (componentAmount / txn.totalGstAmount)
      else realToFrac (componentAmount / txn.taxableValue) * 100.0

-- | Fold a list of ITT rows (all for the same invoice) into one synthesized
--   row that carries invoice-level sums for every numeric field and copies
--   categorical fields (sacCode / counterparty / invoice metadata) from the
--   first row — those are invariant across an invoice's ITT rows.
--
--   Why this exists: each ITT row now stores only a scaled slice of the
--   invoice's cgst/sgst/igst, and a per-component taxable_value. Downstream
--   renderers (invoice PDF, dashboards, e-invoice payload) treat "the tax
--   transaction for this invoice" as a single record, so we hand them an
--   aggregate instead of picking one row (which would be a partial slice).
--
--   Returns Nothing for an empty list (non-taxable invoice).
summariseInvoiceTaxTxns :: [FITxn.IndirectTaxTransaction] -> Maybe FITxn.IndirectTaxTransaction
summariseInvoiceTaxTxns [] = Nothing
summariseInvoiceTaxTxns [row] = Just row
summariseInvoiceTaxTxns allRows@(firstRow : _) =
  -- Only the per-component slice writer populates referenceType. Pre-slice
  -- writers stored invoice-level cgst/sgst/igst (same values repeated in
  -- every row) and a per-row buggy taxableValue — summing those across rows
  -- would amplify the invoice total, so read them off the first row instead.
  -- totalGstAmount and totalTaxAmount were always written per-entry
  -- (= entry.amount) and sum correctly to the invoice total in both modes,
  -- so keep summing them.
  let isSliceWriter = any (isJust . (.referenceType)) allRows
      sumOf f = sum (map f allRows)
      invoiceLevel f = if isSliceWriter then sumOf f else f firstRow
      totalTaxable = invoiceLevel (.taxableValue)
      totalCgst = invoiceLevel (.cgstAmount)
      totalSgst = invoiceLevel (.sgstAmount)
      totalIgst = invoiceLevel (.igstAmount)
      totalGst = sumOf (.totalGstAmount)
      -- VAT rows store 0 in cgst/sgst/igst and the real tax in the generic
      -- totalTaxAmount field; sum that directly so VAT isn't wiped out.
      -- Legacy rows without the generic field fall back to the component sum.
      anyGenericSet = any (isJust . (.totalTaxAmount)) allRows
      totalTax =
        if anyGenericSet
          then sumOf (fromMaybe 0 . (.totalTaxAmount))
          else totalCgst + totalSgst + totalIgst
      -- Effective total-tax rate (works for VAT and GST). Falls back to the
      -- row's own taxRate / gstRate on a zero taxable base.
      effectiveTaxRate =
        if totalTaxable > 0
          then realToFrac (totalTax / totalTaxable) * 100.0
          else fromMaybe firstRow.gstRate firstRow.taxRate
      -- GST-only effective rate: stays 0 for pure-VAT invoices (totalGst = 0),
      -- matches the invoice rate for GST invoices.
      effectiveGstRate =
        if totalTaxable > 0
          then realToFrac (totalGst / totalTaxable) * 100.0
          else firstRow.gstRate
   in Just $
        firstRow
          { FITxn.taxableValue = totalTaxable,
            FITxn.cgstAmount = totalCgst,
            FITxn.sgstAmount = totalSgst,
            FITxn.igstAmount = totalIgst,
            FITxn.totalGstAmount = totalGst,
            FITxn.totalTaxAmount = Just totalTax,
            FITxn.gstRate = effectiveGstRate,
            FITxn.taxRate = Just effectiveTaxRate
          }
