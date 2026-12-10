{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Action.DashboardAuth.AppManagement.DriverWallet
  ( API,
    handler,
  )
where

import qualified API.Types.Dashboard.AppManagement.DriverWallet
import qualified "this" API.Types.UI.DriverWallet
import qualified Control.Lens
import qualified Domain.Action.Dashboard.AppManagement.DriverWallet
import qualified Domain.Action.DashboardAuth.AppManagement.DriverWallet
import qualified "this" Domain.Action.UI.Plan
import qualified Domain.Types.Merchant
import qualified "this" Domain.Types.Person
import qualified Environment
import EulerHS.Prelude
import qualified Kernel.Prelude
import qualified Kernel.Types.APISuccess
import qualified Kernel.Types.Beckn.Context
import qualified Kernel.Types.Id
import Kernel.Utils.Common
import qualified "payment" Lib.Payment.Domain.Types.PayoutRequest
import Servant
import qualified Tools.ActorInfo
import Tools.Auth
import Tools.Auth.DashboardUserAuth

type API = "driverWallet" :> (GetDriverWalletWalletBalance :<|> GetDriverWalletWalletTransactions :<|> PostDriverWalletWalletPayout :<|> PostDriverWalletWalletCredit :<|> GetDriverWalletWalletOfferPayoutList :<|> PostDriverWalletWalletTopup :<|> PostDriverWalletWalletAirportCashRecharge :<|> GetDriverWalletWalletPayoutHistory :<|> GetDriverWalletWalletTransactionHistory :<|> GetDriverWalletWalletLedgerHistory)

type GetDriverWalletWalletBalance =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_APP_MANAGEMENT/DRIVER_WALLET/GET_DRIVER_WALLET_WALLET_BALANCE"
    :> API.Types.Dashboard.AppManagement.DriverWallet.GetDriverWalletWalletBalance

type GetDriverWalletWalletTransactions =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_APP_MANAGEMENT/DRIVER_WALLET/GET_DRIVER_WALLET_WALLET_TRANSACTIONS"
    :> API.Types.Dashboard.AppManagement.DriverWallet.GetDriverWalletWalletTransactions

type PostDriverWalletWalletPayout =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_APP_MANAGEMENT/DRIVER_WALLET/POST_DRIVER_WALLET_WALLET_PAYOUT"
    :> API.Types.Dashboard.AppManagement.DriverWallet.PostDriverWalletWalletPayout

type PostDriverWalletWalletCredit =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_APP_MANAGEMENT/DRIVER_WALLET/POST_DRIVER_WALLET_WALLET_CREDIT"
    :> API.Types.Dashboard.AppManagement.DriverWallet.PostDriverWalletWalletCredit

type GetDriverWalletWalletOfferPayoutList =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_APP_MANAGEMENT/DRIVER_WALLET/GET_DRIVER_WALLET_WALLET_OFFER_PAYOUT_LIST"
    :> API.Types.Dashboard.AppManagement.DriverWallet.GetDriverWalletWalletOfferPayoutList

type PostDriverWalletWalletTopup =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_APP_MANAGEMENT/DRIVER_WALLET/POST_DRIVER_WALLET_WALLET_TOPUP"
    :> API.Types.Dashboard.AppManagement.DriverWallet.PostDriverWalletWalletTopup

type PostDriverWalletWalletAirportCashRecharge =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_APP_MANAGEMENT/DRIVER_WALLET/POST_DRIVER_WALLET_WALLET_AIRPORT_CASH_RECHARGE"
    :> API.Types.Dashboard.AppManagement.DriverWallet.PostDriverWalletWalletAirportCashRecharge

type GetDriverWalletWalletPayoutHistory =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_APP_MANAGEMENT/DRIVER_WALLET/GET_DRIVER_WALLET_WALLET_PAYOUT_HISTORY"
    :> API.Types.Dashboard.AppManagement.DriverWallet.GetDriverWalletWalletPayoutHistory

type GetDriverWalletWalletTransactionHistory =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_APP_MANAGEMENT/DRIVER_WALLET/GET_DRIVER_WALLET_WALLET_TRANSACTION_HISTORY"
    :> API.Types.Dashboard.AppManagement.DriverWallet.GetDriverWalletWalletTransactionHistory

type GetDriverWalletWalletLedgerHistory =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_APP_MANAGEMENT/DRIVER_WALLET/GET_DRIVER_WALLET_WALLET_LEDGER_HISTORY"
    :> API.Types.Dashboard.AppManagement.DriverWallet.GetDriverWalletWalletLedgerHistory

handler :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> Environment.FlowServer API
handler merchantId city = getDriverWalletWalletBalance merchantId city :<|> getDriverWalletWalletTransactions merchantId city :<|> postDriverWalletWalletPayout merchantId city :<|> postDriverWalletWalletCredit merchantId city :<|> getDriverWalletWalletOfferPayoutList merchantId city :<|> postDriverWalletWalletTopup merchantId city :<|> postDriverWalletWalletAirportCashRecharge merchantId city :<|> getDriverWalletWalletPayoutHistory merchantId city :<|> getDriverWalletWalletTransactionHistory merchantId city :<|> getDriverWalletWalletLedgerHistory merchantId city

getDriverWalletWalletBalance :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Types.Id.Id Domain.Types.Person.Driver -> Environment.FlowHandler API.Types.UI.DriverWallet.WalletBalanceResponse
getDriverWalletWalletBalance merchantShortId opCity dashboardUser driverId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.DriverWallet.getDriverWalletWalletBalance merchantShortId opCity driverId
    )

getDriverWalletWalletTransactions :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Types.Id.Id Domain.Types.Person.Driver -> Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> Kernel.Prelude.Maybe API.Types.UI.DriverWallet.AggregationLevel -> Kernel.Prelude.Maybe Kernel.Prelude.Bool -> Environment.FlowHandler API.Types.UI.DriverWallet.WalletSummaryResponse
getDriverWalletWalletTransactions merchantShortId opCity dashboardUser driverId fromDate toDate aggBy fetchEarnings =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.DashboardAuth.AppManagement.DriverWallet.getDriverWalletWalletTransactions merchantShortId opCity dashboardUser driverId fromDate toDate aggBy fetchEarnings
    )

postDriverWalletWalletPayout :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Types.Id.Id Domain.Types.Person.Driver -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess
postDriverWalletWalletPayout merchantShortId opCity dashboardUser driverId creditEntryId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_APP_MANAGEMENT/DRIVER_WALLET/POST_DRIVER_WALLET_WALLET_PAYOUT" dashboardUser (Kernel.Prelude.Nothing :: Kernel.Prelude.Maybe ())
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.DriverWallet.postDriverWalletWalletPayout merchantShortId opCity driverId creditEntryId (Kernel.Prelude.Just (Tools.Auth.DashboardUserAuth.dashboardRequestorId dashboardUser))
    )

postDriverWalletWalletCredit :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Types.Id.Id Domain.Types.Person.Driver -> API.Types.Dashboard.AppManagement.DriverWallet.WalletCreditReq -> Environment.FlowHandler API.Types.Dashboard.AppManagement.DriverWallet.WalletCreditResp
postDriverWalletWalletCredit merchantShortId opCity dashboardUser driverId req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_APP_MANAGEMENT/DRIVER_WALLET/POST_DRIVER_WALLET_WALLET_CREDIT" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.DriverWallet.postDriverWalletWalletCredit merchantShortId opCity driverId (Tools.Auth.DashboardUserAuth.dashboardRequestorId dashboardUser) req
    )

getDriverWalletWalletOfferPayoutList :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Prelude.Maybe API.Types.Dashboard.AppManagement.DriverWallet.OfferPayoutStatus -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> Kernel.Prelude.Maybe Kernel.Prelude.Bool -> Kernel.Prelude.Maybe Kernel.Prelude.Int -> Kernel.Prelude.Maybe Kernel.Prelude.Int -> Environment.FlowHandler API.Types.Dashboard.AppManagement.DriverWallet.OfferPayoutListRes
getDriverWalletWalletOfferPayoutList merchantShortId opCity dashboardUser status search from to sortDesc limit offset =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.DriverWallet.getDriverWalletWalletOfferPayoutList merchantShortId opCity status search from to sortDesc limit offset
    )

postDriverWalletWalletTopup :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Types.Id.Id Domain.Types.Person.Driver -> API.Types.UI.DriverWallet.TopUpRequest -> Environment.FlowHandler Domain.Action.UI.Plan.PlanSubscribeRes
postDriverWalletWalletTopup merchantShortId opCity dashboardUser driverId req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_APP_MANAGEMENT/DRIVER_WALLET/POST_DRIVER_WALLET_WALLET_TOPUP" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.DriverWallet.postDriverWalletWalletTopup merchantShortId opCity driverId req
    )

postDriverWalletWalletAirportCashRecharge :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Types.Id.Id Domain.Types.Person.Driver -> API.Types.Dashboard.AppManagement.DriverWallet.AirportCashRechargeRequest -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess
postDriverWalletWalletAirportCashRecharge merchantShortId opCity dashboardUser driverId req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_APP_MANAGEMENT/DRIVER_WALLET/POST_DRIVER_WALLET_WALLET_AIRPORT_CASH_RECHARGE" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.DriverWallet.postDriverWalletWalletAirportCashRecharge merchantShortId opCity driverId (Kernel.Prelude.Just (Tools.Auth.DashboardUserAuth.dashboardRequestorId dashboardUser)) req
    )

getDriverWalletWalletPayoutHistory :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Types.Id.Id Domain.Types.Person.Driver -> Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> Kernel.Prelude.Maybe [Lib.Payment.Domain.Types.PayoutRequest.PayoutRequestStatus] -> Kernel.Prelude.Maybe Kernel.Prelude.Int -> Kernel.Prelude.Maybe Kernel.Prelude.Int -> Environment.FlowHandler API.Types.UI.DriverWallet.PayoutHistoryResponse
getDriverWalletWalletPayoutHistory merchantShortId opCity dashboardUser driverId from to status limit offset =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.DriverWallet.getDriverWalletWalletPayoutHistory merchantShortId opCity driverId from to status limit offset
    )

getDriverWalletWalletTransactionHistory :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Types.Id.Id Domain.Types.Person.Driver -> Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> Kernel.Prelude.Maybe Kernel.Prelude.Int -> Kernel.Prelude.Maybe Kernel.Prelude.Int -> Environment.FlowHandler API.Types.UI.DriverWallet.WalletTransactionHistoryResponse
getDriverWalletWalletTransactionHistory merchantShortId opCity dashboardUser driverId fromDate toDate limit offset =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.DashboardAuth.AppManagement.DriverWallet.getDriverWalletWalletTransactionHistory merchantShortId opCity dashboardUser driverId fromDate toDate limit offset
    )

getDriverWalletWalletLedgerHistory :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Types.Id.Id Domain.Types.Person.Driver -> Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> Kernel.Prelude.Maybe Kernel.Prelude.Int -> Kernel.Prelude.Maybe Kernel.Prelude.Int -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Kernel.Prelude.Maybe Kernel.Prelude.Bool -> Environment.FlowHandler API.Types.UI.DriverWallet.WalletLedgerEntriesResponse
getDriverWalletWalletLedgerHistory merchantShortId opCity dashboardUser driverId fromDate toDate limit offset entityId fetchEarnings =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.DriverWallet.getDriverWalletWalletLedgerHistory merchantShortId opCity driverId fromDate toDate limit offset entityId fetchEarnings
    )
