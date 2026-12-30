module Domain.Action.Dashboard.AppManagement.DriverWallet
  ( getDriverWalletWalletBalance,
    getDriverWalletWalletTransactions,
    getDriverWalletWalletTransactionHistory,
    getDriverWalletWalletLedgerHistory,
    postDriverWalletWalletPayout,
    postDriverWalletWalletTopup,
    postDriverWalletWalletAirportCashRecharge,
    getDriverWalletWalletPayoutHistory,
    getDriverWalletBankAccounts,
  )
where

import qualified API.Types.Dashboard.AppManagement.DriverWallet as DDashboardDriverWallet
import qualified API.Types.UI.DriverWallet as DriverWallet
import qualified Data.Map as Map
import qualified Domain.Action.UI.DriverWallet as DDriverWallet
import qualified Domain.Action.UI.Plan as Plan
import qualified Domain.Types.DriverBankAccount as DDBA
import qualified Domain.Types.Merchant
import qualified Domain.Types.Person as DP
import qualified Domain.Types.TransporterConfig as DTC
import qualified Environment
import Kernel.External.Types (Language)
import qualified Kernel.Prelude
import qualified Kernel.Types.APISuccess as APISuccess
import qualified Kernel.Types.Beckn.Context
import qualified Kernel.Types.Id
import qualified Lib.Payment.Domain.Types.PayoutRequest as PR
import SharedLogic.Merchant (findMerchantByShortId)
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import qualified Storage.Queries.DriverBankAccountExtra as QDBA
import qualified Storage.Queries.PersonExtra as QPerson

getDriverWalletWalletBalance ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Kernel.Types.Id.Id DP.Person ->
  Environment.Flow DriverWallet.WalletBalanceResponse
getDriverWalletWalletBalance merchantShortId opCity driverId = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Kernel.Prelude.Nothing merchant (Kernel.Prelude.Just opCity)
  DDriverWallet.getWalletBalance (Kernel.Prelude.Just driverId, merchant.id, merchantOpCityId) Kernel.Prelude.Nothing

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
  Environment.Flow APISuccess.APISuccess
postDriverWalletWalletPayout merchantShortId opCity driverId _mbRequestorId = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Kernel.Prelude.Nothing merchant (Kernel.Prelude.Just opCity)
  DDriverWallet.postWalletPayout (Kernel.Prelude.Just driverId, merchant.id, merchantOpCityId)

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
  DDriverWallet.getWalletTransactionHistory' DTC.walletItemGroupsDashboardConfig (Kernel.Prelude.Just language) Kernel.Prelude.Nothing Kernel.Prelude.False (Kernel.Prelude.Just driverId, merchant.id, merchantOpCityId) mbFromDate mbToDate mbLimit mbOffset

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

getDriverWalletBankAccounts ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Kernel.Prelude.Maybe Kernel.Prelude.Text ->
  Kernel.Prelude.Maybe Kernel.Prelude.Int ->
  Kernel.Prelude.Maybe Kernel.Prelude.Int ->
  Environment.Flow DDashboardDriverWallet.BankAccountListResponse
getDriverWalletBankAccounts merchantShortId opCity mbAccountId mbLimit mbOffset = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Kernel.Prelude.Nothing merchant (Kernel.Prelude.Just opCity)
  let limit = Kernel.Prelude.min 500 (Kernel.Prelude.fromMaybe 100 mbLimit)
      offset = Kernel.Prelude.fromMaybe 0 mbOffset
  accounts <- QDBA.findAllByCity merchantOpCityId mbAccountId limit offset
  persons <- QPerson.findAllByPersonIds (Kernel.Prelude.map (\account -> Kernel.Types.Id.getId account.driverId) accounts)
  let personById = Map.fromList [(person.id, person) | person <- persons]
      items =
        [ DDashboardDriverWallet.BankAccountItem
            { accountId = account.accountId,
              personId = Kernel.Types.Id.cast person.id,
              role = person.role,
              firstName = person.firstName,
              lastName = person.lastName,
              chargesEnabled = account.chargesEnabled,
              payoutsEnabled = account.payoutsEnabled,
              detailsSubmitted = account.detailsSubmitted,
              bankName = account.bankName,
              bankAccountLast4 = account.bankAccountLast4,
              createdAt = account.createdAt,
              updatedAt = account.updatedAt
            }
          | account <- accounts,
            Kernel.Prelude.Just person <- [Map.lookup account.driverId personById]
        ]
  Kernel.Prelude.pure DDashboardDriverWallet.BankAccountListResponse {items = items, count = Kernel.Prelude.length items}
