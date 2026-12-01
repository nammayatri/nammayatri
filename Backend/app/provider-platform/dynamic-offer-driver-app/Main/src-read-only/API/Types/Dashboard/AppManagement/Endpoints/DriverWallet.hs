{-# LANGUAGE StandaloneKindSignatures #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Types.Dashboard.AppManagement.Endpoints.DriverWallet where

import qualified "this" API.Types.UI.DriverWallet
import Data.OpenApi (ToSchema)
import qualified Data.Singletons.TH
import qualified "this" Domain.Action.UI.Plan
import qualified "this" Domain.Types.Person
import EulerHS.Prelude hiding (id, state)
import qualified EulerHS.Types
import qualified Kernel.Prelude
import qualified Kernel.Types.APISuccess
import Kernel.Types.Common
import qualified Kernel.Types.Common
import qualified Kernel.Types.HideSecrets
import qualified Kernel.Types.Id
import qualified "payment" Lib.Payment.Domain.Types.PayoutRequest
import Servant
import Servant.Client

data AirportCashRechargeRequest = AirportCashRechargeRequest {amount :: Kernel.Types.Common.HighPrecMoney, referenceId :: Kernel.Prelude.Text, reason :: Kernel.Prelude.Maybe Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets AirportCashRechargeRequest where
  hideSecrets = Kernel.Prelude.identity

type API = "driverWallet" :> (GetDriverWalletWalletBalance :<|> (GetDriverWalletWalletTransactions :<|> (PostDriverWalletWalletPayoutHelper :<|> (PostDriverWalletWalletTopup :<|> (PostDriverWalletWalletAirportCashRechargeHelper :<|> (GetDriverWalletWalletPayoutHistory :<|> (GetDriverWalletWalletTransactionHistory :<|> GetDriverWalletWalletLedgerHistory)))))))

type GetDriverWalletWalletBalance = "wallet" :> (Capture "driverId" (Kernel.Types.Id.Id Domain.Types.Person.Driver) :> ("balance" :> Get '[JSON] API.Types.UI.DriverWallet.WalletBalanceResponse))

type GetDriverWalletWalletTransactions =
  "wallet"
    :> ( Capture "driverId" (Kernel.Types.Id.Id Domain.Types.Person.Driver)
           :> ( "transactions"
                  :> ( QueryParam
                         "fromDate"
                         Kernel.Prelude.UTCTime
                         :> ( QueryParam "toDate" Kernel.Prelude.UTCTime
                                :> ( QueryParam
                                       "aggBy"
                                       API.Types.UI.DriverWallet.AggregationLevel
                                       :> ( QueryParam
                                              "fetchEarnings"
                                              Kernel.Prelude.Bool
                                              :> Get
                                                   '[JSON]
                                                   API.Types.UI.DriverWallet.WalletSummaryResponse
                                          )
                                   )
                            )
                     )
              )
       )

type PostDriverWalletWalletPayout = "wallet" :> (Capture "driverId" (Kernel.Types.Id.Id Domain.Types.Person.Driver) :> ("payout" :> Post '[JSON] Kernel.Types.APISuccess.APISuccess))

type PostDriverWalletWalletPayoutHelper =
  "wallet"
    :> ( Capture "driverId" (Kernel.Types.Id.Id Domain.Types.Person.Driver)
           :> ( "payout"
                  :> ( QueryParam
                         "requestorId"
                         Kernel.Prelude.Text
                         :> Post '[JSON] Kernel.Types.APISuccess.APISuccess
                     )
              )
       )

type PostDriverWalletWalletTopup =
  "wallet"
    :> ( Capture "driverId" (Kernel.Types.Id.Id Domain.Types.Person.Driver)
           :> ( "topup"
                  :> ( ReqBody
                         '[JSON]
                         API.Types.UI.DriverWallet.TopUpRequest
                         :> Post '[JSON] Domain.Action.UI.Plan.PlanSubscribeRes
                     )
              )
       )

type PostDriverWalletWalletAirportCashRecharge =
  "wallet"
    :> ( Capture "driverId" (Kernel.Types.Id.Id Domain.Types.Person.Driver)
           :> ( "airportCashRecharge"
                  :> ( ReqBody
                         '[JSON]
                         AirportCashRechargeRequest
                         :> Post '[JSON] Kernel.Types.APISuccess.APISuccess
                     )
              )
       )

type PostDriverWalletWalletAirportCashRechargeHelper =
  "wallet"
    :> ( Capture "driverId" (Kernel.Types.Id.Id Domain.Types.Person.Driver)
           :> ( "airportCashRecharge"
                  :> ( QueryParam
                         "requestorId"
                         Kernel.Prelude.Text
                         :> ( ReqBody '[JSON] AirportCashRechargeRequest
                                :> Post
                                     '[JSON]
                                     Kernel.Types.APISuccess.APISuccess
                            )
                     )
              )
       )

type GetDriverWalletWalletPayoutHistory =
  "wallet"
    :> ( Capture "driverId" (Kernel.Types.Id.Id Domain.Types.Person.Driver)
           :> ( "payoutHistory"
                  :> ( QueryParam
                         "from"
                         Kernel.Prelude.UTCTime
                         :> ( QueryParam "to" Kernel.Prelude.UTCTime
                                :> ( QueryParam
                                       "status"
                                       [Lib.Payment.Domain.Types.PayoutRequest.PayoutRequestStatus]
                                       :> ( QueryParam
                                              "limit"
                                              Kernel.Prelude.Int
                                              :> ( QueryParam
                                                     "offset"
                                                     Kernel.Prelude.Int
                                                     :> Get
                                                          '[JSON]
                                                          API.Types.UI.DriverWallet.PayoutHistoryResponse
                                                 )
                                          )
                                   )
                            )
                     )
              )
       )

type GetDriverWalletWalletTransactionHistory =
  "wallet"
    :> ( Capture "driverId" (Kernel.Types.Id.Id Domain.Types.Person.Driver)
           :> ( "transactionHistory"
                  :> ( QueryParam
                         "fromDate"
                         Kernel.Prelude.UTCTime
                         :> ( QueryParam "toDate" Kernel.Prelude.UTCTime
                                :> ( QueryParam
                                       "limit"
                                       Kernel.Prelude.Int
                                       :> ( QueryParam
                                              "offset"
                                              Kernel.Prelude.Int
                                              :> Get
                                                   '[JSON]
                                                   API.Types.UI.DriverWallet.WalletTransactionHistoryResponse
                                          )
                                   )
                            )
                     )
              )
       )

type GetDriverWalletWalletLedgerHistory =
  "wallet"
    :> ( Capture "driverId" (Kernel.Types.Id.Id Domain.Types.Person.Driver)
           :> ( "ledgerHistory"
                  :> ( QueryParam
                         "fromDate"
                         Kernel.Prelude.UTCTime
                         :> ( QueryParam "toDate" Kernel.Prelude.UTCTime
                                :> ( QueryParam "limit" Kernel.Prelude.Int
                                       :> ( QueryParam
                                              "offset"
                                              Kernel.Prelude.Int
                                              :> ( QueryParam
                                                     "entityId"
                                                     Kernel.Prelude.Text
                                                     :> ( QueryParam
                                                            "fetchEarnings"
                                                            Kernel.Prelude.Bool
                                                            :> Get
                                                                 '[JSON]
                                                                 API.Types.UI.DriverWallet.WalletLedgerEntriesResponse
                                                        )
                                                 )
                                          )
                                   )
                            )
                     )
              )
       )

data DriverWalletAPIs = DriverWalletAPIs
  { getDriverWalletWalletBalance :: Kernel.Types.Id.Id Domain.Types.Person.Driver -> EulerHS.Types.EulerClient API.Types.UI.DriverWallet.WalletBalanceResponse,
    getDriverWalletWalletTransactions :: Kernel.Types.Id.Id Domain.Types.Person.Driver -> (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> (Kernel.Prelude.Maybe API.Types.UI.DriverWallet.AggregationLevel -> (Kernel.Prelude.Maybe Kernel.Prelude.Bool -> EulerHS.Types.EulerClient API.Types.UI.DriverWallet.WalletSummaryResponse)))),
    postDriverWalletWalletPayout :: Kernel.Types.Id.Id Domain.Types.Person.Driver -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess),
    postDriverWalletWalletTopup :: Kernel.Types.Id.Id Domain.Types.Person.Driver -> (API.Types.UI.DriverWallet.TopUpRequest -> EulerHS.Types.EulerClient Domain.Action.UI.Plan.PlanSubscribeRes),
    postDriverWalletWalletAirportCashRecharge :: Kernel.Types.Id.Id Domain.Types.Person.Driver -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (AirportCashRechargeRequest -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess)),
    getDriverWalletWalletPayoutHistory :: Kernel.Types.Id.Id Domain.Types.Person.Driver -> (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> (Kernel.Prelude.Maybe [Lib.Payment.Domain.Types.PayoutRequest.PayoutRequestStatus] -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> EulerHS.Types.EulerClient API.Types.UI.DriverWallet.PayoutHistoryResponse))))),
    getDriverWalletWalletTransactionHistory :: Kernel.Types.Id.Id Domain.Types.Person.Driver -> (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> EulerHS.Types.EulerClient API.Types.UI.DriverWallet.WalletTransactionHistoryResponse)))),
    getDriverWalletWalletLedgerHistory :: Kernel.Types.Id.Id Domain.Types.Person.Driver -> (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Bool -> EulerHS.Types.EulerClient API.Types.UI.DriverWallet.WalletLedgerEntriesResponse))))))
  }

mkDriverWalletAPIs :: Client EulerHS.Types.EulerClient API -> DriverWalletAPIs
mkDriverWalletAPIs driverWalletClient = (DriverWalletAPIs {..})
  where
    getDriverWalletWalletBalance :<|> getDriverWalletWalletTransactions :<|> postDriverWalletWalletPayout :<|> postDriverWalletWalletTopup :<|> postDriverWalletWalletAirportCashRecharge :<|> getDriverWalletWalletPayoutHistory :<|> getDriverWalletWalletTransactionHistory :<|> getDriverWalletWalletLedgerHistory = driverWalletClient

data DriverWalletUserActionType
  = GET_DRIVER_WALLET_WALLET_BALANCE
  | GET_DRIVER_WALLET_WALLET_TRANSACTIONS
  | POST_DRIVER_WALLET_WALLET_PAYOUT
  | POST_DRIVER_WALLET_WALLET_TOPUP
  | POST_DRIVER_WALLET_WALLET_AIRPORT_CASH_RECHARGE
  | GET_DRIVER_WALLET_WALLET_PAYOUT_HISTORY
  | GET_DRIVER_WALLET_WALLET_TRANSACTION_HISTORY
  | GET_DRIVER_WALLET_WALLET_LEDGER_HISTORY
  deriving stock (Show, Read, Generic, Eq, Ord)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

$(Data.Singletons.TH.genSingletons [''DriverWalletUserActionType])
