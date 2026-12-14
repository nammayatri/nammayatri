{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Domain.Action.Internal.PopulateTipAmount where

import qualified Data.Aeson as Aeson
import qualified Data.List as List
import qualified Data.Map.Strict as M
import qualified Data.Text as T
import Data.Time hiding (secondsToNominalDiffTime)
import qualified Domain.Types.Booking as Fields
import qualified Domain.Types.DailyStats as Fields
import Domain.Types.Extra.MerchantPaymentMethod
import qualified Domain.Types.MerchantPaymentMethod as Fields
import Domain.Types.Ride
import Environment
import Kernel.Beam.Functions
import Kernel.Prelude
import Kernel.Types.APISuccess
import Kernel.Types.Common
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import Lib.Finance (AccountRole (..), FinanceCtx, transfer)
import qualified Lib.Finance.Domain.Types.IndirectTaxTransaction as FITxn
import qualified Lib.Finance.Domain.Types.Invoice as FInvoice
import qualified Lib.Finance.Domain.Types.LedgerEntry as Fields
import qualified Lib.Finance.FinanceM as Fields
import qualified Lib.Finance.Invoice.Interface as InvoiceI
import qualified Lib.Finance.Invoice.Service as InvoiceSvc
import qualified Lib.Finance.Ledger.Service as LedgerSvc
import qualified Lib.Finance.Storage.Queries.IndirectTaxTransaction as QIndirectTax
import qualified SharedLogic.Finance.InvoiceRegeneration as InvoiceRegen
import SharedLogic.Finance.PostActions (runFinance)
import qualified SharedLogic.Finance.Wallet as Wallet
import qualified Storage.CachedQueries.Merchant as QM
import qualified Storage.CachedQueries.Merchant.MerchantPaymentMethod as CQMPM
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import qualified Storage.Queries.Booking as QBooking
import qualified Storage.Queries.DailyStats as QDailyStats
import qualified Storage.Queries.DriverInformation as QDI
import qualified Storage.Queries.DriverStatsExtra as QDriverStats
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.Ride as QRide
import qualified Tools.ActorInfo as ActorInfo
import Tools.Error
import qualified Tools.Fields as Fields

populateTipAmount :: Id Ride -> HighPrecMoney -> Maybe Text -> Flow APISuccess
populateTipAmount rideId tipAmount apiKey = ActorInfo.withRequestIdActorInfo $ do
  ride <- runInReplica $ QRide.findById rideId >>= fromMaybeM (RideNotFound rideId.getId)
  booking <- runInReplica $ QBooking.findById ride.bookingId >>= fromMaybeM (BookingNotFound ride.bookingId.getId)
  let merchantId = fromMaybe booking.providerId ride.merchantId
  merchant <- QM.findById merchantId >>= fromMaybeM (MerchantNotFound merchantId.getId)
  unless (Just merchant.internalApiKey == apiKey) $
    throwError $ AuthBlocked "Invalid BPP internal api key"

  -- ride was read before the overwrite below, so this is the tip the rider had set previously.
  -- The rider can edit or remove the tip while the ride runs, so this endpoint is called more
  -- than once per ride: ride.tipAmount is overwritten absolutely, but daily_stats is a running
  -- total and must move by the difference, not by the full new amount.
  let previousTipAmount = fromMaybe 0 ride.tipAmount
      tipAmountDelta = tipAmount - previousTipAmount
  QRide.updateTipAmountField (Just tipAmount) ride.id
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = ride.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound ride.merchantOperatingCityId.getId)
  let localTime = addUTCTime (secondsToNominalDiffTime transporterConfig.timeDiffFromUtc) (fromMaybe ride.createdAt ride.tripStartTime)
  mbDailyStats <- QDailyStats.findByDriverIdAndDate ride.driverId (utctDay localTime)
  case mbDailyStats of
    Just stats -> QDailyStats.updateTipAmountByDriverId (max 0 $ stats.tipAmount + tipAmountDelta) ride.driverId (utctDay localTime)
    Nothing -> logError $ "DailyStats not found during updation of tip amount for driverId : " <> show ride.driverId
  QDriverStats.updateTotalTipAmountByDelta (cast ride.driverId) tipAmountDelta

  -- Void prior invoice document (only); preserve original ledger entries.
  -- Append Tips ledger entry; mint a new invoice that re-links original entries + the new Tips entry.
  when (transporterConfig.driverWalletConfig.enableDriverWallet && tipAmount > 0) $ do
    mbPriorCtx <- InvoiceRegen.voidPriorRideInvoice booking.id.getId
    case mbPriorCtx of
      Nothing -> logInfo $ "Skipping invoice regeneration — no prior invoice found for booking " <> booking.id.getId
      Just priorCtx -> do
        mbDriver <- QPerson.findById ride.driverId
        mbDriverInfo <- QDI.findById (cast ride.driverId)
        case mbDriverInfo of
          Nothing -> logError $ "Cannot regenerate invoice for tip: missing driverInfo for ride " <> ride.id.getId
          Just _driverInfo -> do
            mbPanCard <- pure Nothing -- panCard lookup not strictly required for invoice regeneration
            -- A tip on an online ride is platform-mediated via the rider's card; on a cash ride
            -- the rider hands it to the driver directly. Derive the mode the same way EndRide does.
            isOnline <- isOnlineBooking booking transporterConfig
            ctx <- Wallet.buildFinanceCtx booking ride mbDriver mbPanCard mbDriverInfo transporterConfig isOnline Nothing
            -- Step 1a: reverse any prior Tips entries (handles multi-tip-update edge case)
            let priorTipsEntries = List.filter (\e -> e.referenceType == Wallet.walletReferenceTips) priorCtx.priorEntries
            forM_ priorTipsEntries $ \e -> do
              rRes <- LedgerSvc.createReversal e.id "tip-update: superseded by new tip amount"
              case rRes of
                Left err -> logError $ "Failed to reverse prior Tips entry " <> e.id.getId <> ": " <> show err
                Right _ -> pure ()
            -- Step 1b: append the new Tips ledger entry.
            -- Online: BuyerAsset -> OwnerLiability (1 leg). Cash: Control accounts, matching
            -- the tip legs in EndRide.Internal — the money never passes through the platform.
            tipsResult <- runFinance ctx $ do
              if isOnline
                then void $ transfer BuyerAsset OwnerLiability tipAmount Wallet.walletReferenceTips Nothing
                else void $ transfer BuyerControl OwnerControl tipAmount Wallet.walletReferenceTips Nothing
            case tipsResult of
              Left err -> logError $ "Failed to create Tips ledger entry: " <> show err
              Right (_mbInvId, newEntryIds) -> do
                -- Step 2: build a new InvoiceInput cloned from the prior invoice + tip line item
                let priorInv = priorCtx.priorInvoice
                    priorLineItems = parseLineItems priorInv.lineItems
                    tipLineItem =
                      InvoiceI.InvoiceLineItem
                        { description = "Tip",
                          descriptionType = Just InvoiceI.Tip,
                          quantity = 1,
                          unitPrice = tipAmount,
                          lineTotal = tipAmount,
                          isExternalCharge = False,
                          groupId = Nothing,
                          itemType = Just InvoiceI.Adjustment
                        }
                    -- Avoid duplicate Tip rows if this is run multiple times
                    nonTipLineItems = List.filter (\li -> li.descriptionType /= Just InvoiceI.Tip) priorLineItems
                    newLineItems = nonTipLineItems <> [tipLineItem]
                -- Rebuild taxableBaseByEntryRef from the prior invoice's ITT
                -- rows so the regenerated invoice carries the same per-component
                -- taxable base as the original ride end. Otherwise the writer
                -- falls back to its legacy formula (totalAmount − entry.amount
                -- − extCharges), which bloats taxable_value on multi-component
                -- invoices and drifts the per-row gst_rate from the real rate.
                priorBaseByRef <- rebuildTaxableBaseByEntryRef priorInv.invoiceNumber
                let newInvoiceInput = invoiceToInput priorInv ctx newLineItems priorBaseByRef
                    -- Exclude any prior Tips entries — the new Tips entry supersedes them.
                    -- (Handles the case where a pre-ride Tip entry was created at ride end.)
                    priorEntryIds = map (.id) $ List.filter (\e -> e.referenceType /= Wallet.walletReferenceTips) priorCtx.priorEntries
                createRes <- InvoiceSvc.createInvoice newInvoiceInput (priorEntryIds <> newEntryIds)
                case createRes of
                  Left err -> logError $ "Failed to mint regenerated invoice with tip: " <> show err
                  Right newInv -> do
                    -- Update booking.financeInvoiceId so direct lookups by ID
                    -- return the regenerated invoice (with tip) instead of the
                    -- voided original.
                    QBooking.updateFinanceInvoiceId booking.id (Just newInv.id.getId)
                    logInfo $ "Regenerated invoice " <> newInv.id.getId <> " (replacing voided " <> priorInv.id.getId <> ") with tip " <> show tipAmount

  pure Success
  where
    -- Mirrors the ledger write mode computed in Domain.Action.UI.Ride.EndRide.Internal so a
    -- tip is booked through the same accounts as the fare it accompanies.
    isOnlineBooking booking transporterConfig
      | fromMaybe False transporterConfig.driverWalletConfig.forceOnlineLedger = pure True
      | otherwise = do
        mbPaymentMethod <- forM booking.paymentMethodId $ \paymentMethodId ->
          CQMPM.findByIdAndMerchantOpCityId paymentMethodId booking.merchantOperatingCityId
            >>= fromMaybeM (MerchantPaymentMethodNotFound paymentMethodId.getId)
        pure $ case mbPaymentMethod of
          Nothing -> False -- Considering OFFLINE
          Just paymentMethod -> case paymentMethod.paymentInstrument of
            Cash -> False
            BoothOnline -> False
            _ -> True

    parseLineItems :: Aeson.Value -> [InvoiceI.InvoiceLineItem]
    parseLineItems v = case Aeson.fromJSON v of
      Aeson.Success xs
        | all (isJust . (.itemType)) xs -> xs
        | otherwise -> error "PopulateTipAmount.parseLineItems: prior invoice has line item without typed itemType"
      Aeson.Error err -> error $ "PopulateTipAmount.parseLineItems: prior invoice lineItems failed to decode: " <> T.pack err

    -- Each ITT row stamps its originating ledger-entry referenceType on write
    -- (Invoice.Service). Direct read — no matching by tax amount (which
    -- collides when two components produce equal amounts at different rates).
    -- Sibling entries sharing a ref (collected + subsidy on a fixed-price
    -- ride) sum their slices back to the base via fromListWith (+). Rows
    -- written before this column existed have referenceType = Nothing; those
    -- entries fall through to the writer's legacy formula on the new invoice.
    rebuildTaxableBaseByEntryRef :: Text -> Flow (M.Map Text HighPrecMoney)
    rebuildTaxableBaseByEntryRef priorInvoiceNumber = do
      (priorItts :: [FITxn.IndirectTaxTransaction]) <- QIndirectTax.findByInvoiceNumber (Just priorInvoiceNumber)
      pure $ M.fromListWith (+) [(ref, itt.taxableValue) | itt <- priorItts, Just ref <- [itt.referenceType]]

    invoiceToInput :: FInvoice.Invoice -> FinanceCtx -> [InvoiceI.InvoiceLineItem] -> M.Map Text HighPrecMoney -> InvoiceI.InvoiceInput
    invoiceToInput inv ctx lineItems taxableBaseByEntryRef' =
      InvoiceI.InvoiceInput
        { invoiceType = inv.invoiceType,
          entityReferenceId = inv.entityReferenceId,
          referenceInvoiceNumber = Nothing,
          issuedToType = inv.issuedToType,
          issuedToId = inv.issuedToId,
          issuedToName = inv.issuedToName,
          issuedToAddress = inv.issuedToAddress,
          issuedByType = inv.issuedByType,
          issuedById = inv.issuedById,
          issuedByName = inv.issuedByName,
          issuedByAddress = inv.issuedByAddress,
          supplierName = inv.supplierName,
          supplierAddress = inv.supplierAddress,
          supplierGSTIN = inv.supplierGSTIN,
          supplierTaxNo = inv.supplierTaxNo,
          supplierId = inv.supplierId,
          merchantGstin = inv.merchantGstin,
          referenceId = inv.referenceId,
          -- Tax/compliance fields (not on Invoice domain type — pulled from FinanceCtx)
          gstinOfParty = Nothing,
          panOfParty = Nothing,
          panType = Nothing,
          counterpartyId = ctx.counterpartyId,
          tdsRateReason = Nothing,
          tanOfDeductee = Nothing,
          lineItems = lineItems,
          gstBreakdown = Nothing, -- regeneration: tax already booked at original ride end
          taxableBaseByEntryRef = taxableBaseByEntryRef',
          currency = inv.currency,
          dueAt = inv.dueAt,
          merchantId = inv.merchantId,
          merchantOperatingCityId = inv.merchantOperatingCityId,
          merchantShortId = fromMaybe ctx.merchantId ctx.merchantShortId,
          isVat = False, -- regeneration path: tax records unchanged, no need to re-create indirect_tax_transaction
          issuedToTaxNo = Nothing,
          issuedByTaxNo = Nothing,
          paymentMode = inv.paymentMode, -- preserve original; tip regen doesn't change payment method
          periodStart = inv.periodStart, -- preserve original (Nothing for non-aggregated invoices)
          periodEnd = inv.periodEnd
        }
