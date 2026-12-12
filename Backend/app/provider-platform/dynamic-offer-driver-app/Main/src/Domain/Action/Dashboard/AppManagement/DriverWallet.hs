module Domain.Action.Dashboard.AppManagement.DriverWallet
  ( getDriverWalletWalletBalance,
    getDriverWalletWalletTransactions,
    getDriverWalletWalletTransactionHistory,
    getDriverWalletWalletLedgerHistory,
    postDriverWalletWalletPayout,
    postDriverWalletWalletCredit,
    getDriverWalletWalletOfferPayoutList,
    postDriverWalletWalletTopup,
    postDriverWalletWalletAirportCashRecharge,
    getDriverWalletWalletPayoutHistory,
  )
where

import qualified API.Types.Dashboard.AppManagement.DriverWallet as DDashboardDriverWallet
import qualified API.Types.UI.DriverWallet as DriverWallet
import qualified Data.Text as T
import qualified Domain.Action.Dashboard.OfferPayoutList as OfferPayoutList
import qualified Domain.Action.UI.DriverWallet as DDriverWallet
import qualified Domain.Action.UI.Plan as Plan
import qualified Domain.Types.Merchant
import qualified Domain.Types.Person as DP
import qualified Domain.Types.TransporterConfig as DTC
import qualified Environment
import Kernel.External.Types (Language)
import Kernel.Prelude
import qualified Kernel.Types.APISuccess as APISuccess
import qualified Kernel.Types.Beckn.Context
import qualified Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import qualified Lib.Payment.Domain.Types.PayoutRequest as PR
import qualified SharedLogic.Finance.OfferCredit as OfferCredit
import SharedLogic.Finance.Wallet (walletReferenceOfferAmount)
import qualified SharedLogic.Finance.WalletCredit as WalletCredit
import SharedLogic.Merchant (findMerchantByShortId)
import qualified SharedLogic.Payment as SPayment
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import Tools.Error

getDriverWalletWalletBalance ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Kernel.Types.Id.Id DP.Person ->
  Environment.Flow DriverWallet.WalletBalanceResponse
getDriverWalletWalletBalance merchantShortId opCity driverId = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Kernel.Prelude.Nothing merchant (Kernel.Prelude.Just opCity)
  DDriverWallet.getWalletBalance (Kernel.Prelude.Just driverId, merchant.id, merchantOpCityId)

getDriverWalletWalletTransactions ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Language ->
  Kernel.Types.Id.Id DP.Person ->
  Kernel.Prelude.Maybe Kernel.Prelude.UTCTime ->
  Kernel.Prelude.Maybe Kernel.Prelude.UTCTime ->
  Kernel.Prelude.Maybe DriverWallet.AggregationLevel ->
  Kernel.Prelude.Maybe Kernel.Prelude.Bool ->
  Environment.Flow DriverWallet.WalletSummaryResponse
getDriverWalletWalletTransactions merchantShortId opCity language driverId mbFromDate mbToDate mbAggBy mbFetchEarnings = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Kernel.Prelude.Nothing merchant (Kernel.Prelude.Just opCity)
  DDriverWallet.getWalletTransactions' DTC.walletItemGroupsDashboardConfig (Kernel.Prelude.Just language) (Kernel.Prelude.Just driverId, merchant.id, merchantOpCityId) mbFromDate mbToDate mbAggBy mbFetchEarnings

postDriverWalletWalletPayout ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Kernel.Types.Id.Id DP.Person ->
  Kernel.Prelude.Maybe Kernel.Prelude.Text ->
  Kernel.Prelude.Maybe Kernel.Prelude.Text ->
  Environment.Flow APISuccess.APISuccess
postDriverWalletWalletPayout merchantShortId opCity driverId mbCreditEntryId mbRequestorId = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Kernel.Prelude.Nothing merchant (Kernel.Prelude.Just opCity)
  case T.strip <$> mbCreditEntryId of
    Nothing -> DDriverWallet.postWalletPayout (Kernel.Prelude.Just driverId, merchant.id, merchantOpCityId)
    Just creditEntryId -> do
      when (T.null creditEntryId) $ throwError (InvalidRequest "creditEntryId is empty")
      logInfo $ "Paying out wallet credit " <> creditEntryId <> " from the wallet of " <> driverId.getId <> ", requested by " <> fromMaybe "" mbRequestorId
      DDriverWallet.postWalletCreditPayout (Kernel.Prelude.Just driverId, merchant.id, merchantOpCityId) (Kernel.Types.Id.Id creditEntryId)

-- | Credit the wallet of the driver or fleet owner in the path, funded by the platform, once per reference: a
--   repeated request returns the existing credit, whatever amount it gives. The reference type decides the checks
--   and the default amount.
postDriverWalletWalletCredit ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Kernel.Types.Id.Id DP.Person ->
  Kernel.Prelude.Text ->
  DDashboardDriverWallet.WalletCreditReq ->
  Environment.Flow DDashboardDriverWallet.WalletCreditResp
postDriverWalletWalletCredit merchantShortId opCity walletOwnerId requestorId req = do
  let mbRequestedAmount = SPayment.roundToTwoDecimalPlaces <$> req.amount
      referenceId = T.strip req.referenceId
      mbReason = mfilter (not . T.null) (T.strip <$> req.reason)
  whenJust mbRequestedAmount $ \requestedAmount ->
    when (requestedAmount <= 0) $ throwError (InvalidRequest "Amount must be greater than 0")
  when (T.null referenceId) $ throwError (InvalidRequest "referenceId is required")
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  credit <-
    if req.referenceType == walletReferenceOfferAmount
      then OfferCredit.offerAmountCredit merchant merchantOpCityId transporterConfig walletOwnerId (Kernel.Types.Id.Id referenceId) mbRequestedAmount mbReason
      else throwError (InvalidRequest $ "Unsupported referenceType: " <> req.referenceType)
  logInfo $ "Crediting " <> show credit.amount <> " for " <> credit.referenceType <> " " <> credit.referenceId <> " to the wallet of " <> credit.walletOwnerId.getId <> ", requested by " <> requestorId
  result <- WalletCredit.creditWalletOnce transporterConfig credit
  pure
    DDashboardDriverWallet.WalletCreditResp
      { walletOwnerId = result.walletOwnerId,
        ledgerEntryId = result.ledgerEntryId.getId,
        amount = result.amount,
        alreadyCredited = result.alreadyCredited
      }

getDriverWalletWalletOfferPayoutList ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Kernel.Prelude.Maybe DDashboardDriverWallet.OfferPayoutStatus ->
  Kernel.Prelude.Maybe Kernel.Prelude.Text ->
  Kernel.Prelude.Maybe Kernel.Prelude.UTCTime ->
  Kernel.Prelude.Maybe Kernel.Prelude.UTCTime ->
  Kernel.Prelude.Maybe Kernel.Prelude.Bool ->
  Kernel.Prelude.Maybe Kernel.Prelude.Int ->
  Kernel.Prelude.Maybe Kernel.Prelude.Int ->
  Environment.Flow DDashboardDriverWallet.OfferPayoutListRes
getDriverWalletWalletOfferPayoutList = OfferPayoutList.getOfferPayoutList

postDriverWalletWalletTopup ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Kernel.Types.Id.Id DP.Person ->
  DriverWallet.TopUpRequest ->
  Environment.Flow Plan.PlanSubscribeRes
postDriverWalletWalletTopup merchantShortId opCity driverId req = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Kernel.Prelude.Nothing merchant (Kernel.Prelude.Just opCity)
  DDriverWallet.postWalletTopup (Kernel.Prelude.Just driverId, merchant.id, merchantOpCityId) req

postDriverWalletWalletAirportCashRecharge ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Kernel.Types.Id.Id DP.Person ->
  Kernel.Prelude.Maybe Kernel.Prelude.Text ->
  DDashboardDriverWallet.AirportCashRechargeRequest ->
  Environment.Flow APISuccess.APISuccess
postDriverWalletWalletAirportCashRecharge merchantShortId opCity driverId _mbRequestorId req = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Kernel.Prelude.Nothing merchant (Kernel.Prelude.Just opCity)
  DDriverWallet.recordAirportCashRecharge (driverId, merchant.id, merchantOpCityId) req.amount req.referenceId req.reason
  Kernel.Prelude.pure APISuccess.Success

getDriverWalletWalletPayoutHistory ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Kernel.Types.Id.Id DP.Person ->
  Kernel.Prelude.Maybe Kernel.Prelude.UTCTime ->
  Kernel.Prelude.Maybe Kernel.Prelude.UTCTime ->
  Kernel.Prelude.Maybe [PR.PayoutRequestStatus] ->
  Kernel.Prelude.Maybe Kernel.Prelude.Int ->
  Kernel.Prelude.Maybe Kernel.Prelude.Int ->
  Environment.Flow DriverWallet.PayoutHistoryResponse
getDriverWalletWalletPayoutHistory merchantShortId opCity driverId mbFrom mbTo mbStatuses mbLimit mbOffset = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Kernel.Prelude.Nothing merchant (Kernel.Prelude.Just opCity)
  DDriverWallet.getWalletPayoutHistory (Kernel.Prelude.Just driverId, merchant.id, merchantOpCityId) mbFrom mbTo mbStatuses mbLimit mbOffset

getDriverWalletWalletTransactionHistory ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Language ->
  Kernel.Types.Id.Id DP.Person ->
  Kernel.Prelude.Maybe Kernel.Prelude.UTCTime ->
  Kernel.Prelude.Maybe Kernel.Prelude.UTCTime ->
  Kernel.Prelude.Maybe Kernel.Prelude.Int ->
  Kernel.Prelude.Maybe Kernel.Prelude.Int ->
  Environment.Flow DriverWallet.WalletTransactionHistoryResponse
getDriverWalletWalletTransactionHistory merchantShortId opCity language driverId mbFromDate mbToDate mbLimit mbOffset = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Kernel.Prelude.Nothing merchant (Kernel.Prelude.Just opCity)
  DDriverWallet.getWalletTransactionHistory' DTC.walletItemGroupsDashboardConfig (Kernel.Prelude.Just language) (Kernel.Prelude.Just driverId, merchant.id, merchantOpCityId) mbFromDate mbToDate mbLimit mbOffset

getDriverWalletWalletLedgerHistory ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Kernel.Types.Id.Id DP.Person ->
  Kernel.Prelude.Maybe Kernel.Prelude.UTCTime ->
  Kernel.Prelude.Maybe Kernel.Prelude.UTCTime ->
  Kernel.Prelude.Maybe Kernel.Prelude.Int ->
  Kernel.Prelude.Maybe Kernel.Prelude.Int ->
  Kernel.Prelude.Maybe Kernel.Prelude.Text ->
  Kernel.Prelude.Maybe Kernel.Prelude.Bool ->
  Environment.Flow DriverWallet.WalletLedgerEntriesResponse
getDriverWalletWalletLedgerHistory merchantShortId opCity driverId mbFromDate mbToDate mbLimit mbOffset mbEntityId mbFetchEarnings = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Kernel.Prelude.Nothing merchant (Kernel.Prelude.Just opCity)
  DDriverWallet.getWalletLedgerHistory' DTC.walletItemGroupsDashboardConfig (Kernel.Prelude.fromMaybe Kernel.Prelude.False mbFetchEarnings) (Kernel.Prelude.Just driverId, merchant.id, merchantOpCityId) mbFromDate mbToDate mbLimit mbOffset mbEntityId
