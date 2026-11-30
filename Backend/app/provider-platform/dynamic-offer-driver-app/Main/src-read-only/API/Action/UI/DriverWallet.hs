{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Action.UI.DriverWallet
  ( API,
    handler,
  )
where

import qualified API.Types.UI.DriverWallet
import qualified Control.Lens
import qualified Data.Time
import qualified Domain.Action.UI.DriverWallet
import qualified Domain.Action.UI.Plan
import qualified Domain.Types.Merchant
import qualified Domain.Types.MerchantOperatingCity
import qualified Domain.Types.Person
import qualified Environment
import EulerHS.Prelude
import qualified Kernel.Prelude
import qualified Kernel.Types.APISuccess
import qualified Kernel.Types.Id
import Kernel.Utils.Common
import qualified Lib.Payment.Domain.Types.PayoutRequest
import Servant
import Storage.Beam.SystemConfigs ()
import qualified Tools.ActorInfo
import Tools.Auth

type API =
  (TokenAuth :> ("wallet" :> ("balance" :> Get ('[JSON]) API.Types.UI.DriverWallet.WalletBalanceResponse)))
    :<|> ( ( TokenAuth
               :> ( "wallet"
                      :> ( "transactions"
                             :> ( QueryParam
                                    "fromDate"
                                    Data.Time.UTCTime
                                    :> ( QueryParam "toDate" Data.Time.UTCTime
                                           :> ( QueryParam
                                                  "aggBy"
                                                  API.Types.UI.DriverWallet.AggregationLevel
                                                  :> ( QueryParam
                                                         "fetchEarnings"
                                                         Kernel.Prelude.Bool
                                                         :> Get
                                                              ('[JSON])
                                                              API.Types.UI.DriverWallet.WalletSummaryResponse
                                                     )
                                              )
                                       )
                                )
                         )
                  )
           )
             :<|> ( ( TokenAuth
                        :> ( "wallet"
                               :> ( "payout"
                                      :> Post
                                           ('[JSON])
                                           Kernel.Types.APISuccess.APISuccess
                                  )
                           )
                    )
                      :<|> ( ( TokenAuth
                                 :> ( "wallet"
                                        :> ( "topup"
                                               :> ( ReqBody
                                                      ('[JSON])
                                                      API.Types.UI.DriverWallet.TopUpRequest
                                                      :> Post
                                                           ('[JSON])
                                                           Domain.Action.UI.Plan.PlanSubscribeRes
                                                  )
                                           )
                                    )
                             )
                               :<|> ( ( TokenAuth
                                          :> ( "wallet"
                                                 :> ( "payoutHistory"
                                                        :> ( QueryParam
                                                               "from"
                                                               Data.Time.UTCTime
                                                               :> ( QueryParam
                                                                      "to"
                                                                      Data.Time.UTCTime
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
                                                                                                ('[JSON])
                                                                                                API.Types.UI.DriverWallet.PayoutHistoryResponse
                                                                                       )
                                                                                )
                                                                         )
                                                                  )
                                                           )
                                                    )
                                             )
                                      )
                                        :<|> ( ( TokenAuth
                                                   :> ( "wallet"
                                                          :> ( "transactionHistory"
                                                                 :> ( QueryParam
                                                                        "fromDate"
                                                                        Data.Time.UTCTime
                                                                        :> ( QueryParam
                                                                               "toDate"
                                                                               Data.Time.UTCTime
                                                                               :> ( QueryParam
                                                                                      "limit"
                                                                                      Kernel.Prelude.Int
                                                                                      :> ( QueryParam
                                                                                             "offset"
                                                                                             Kernel.Prelude.Int
                                                                                             :> Get
                                                                                                  ('[JSON])
                                                                                                  API.Types.UI.DriverWallet.WalletTransactionHistoryResponse
                                                                                         )
                                                                                  )
                                                                           )
                                                                    )
                                                             )
                                                      )
                                               )
                                                 :<|> ( TokenAuth
                                                          :> ( "wallet"
                                                                 :> ( "ledgerHistory"
                                                                        :> ( QueryParam
                                                                               "fromDate"
                                                                               Data.Time.UTCTime
                                                                               :> ( QueryParam
                                                                                      "toDate"
                                                                                      Data.Time.UTCTime
                                                                                      :> ( QueryParam
                                                                                             "limit"
                                                                                             Kernel.Prelude.Int
                                                                                             :> ( QueryParam
                                                                                                    "offset"
                                                                                                    Kernel.Prelude.Int
                                                                                                    :> ( QueryParam
                                                                                                           "entityId"
                                                                                                           Kernel.Prelude.Text
                                                                                                           :> Get
                                                                                                                ('[JSON])
                                                                                                                API.Types.UI.DriverWallet.WalletLedgerEntriesResponse
                                                                                                       )
                                                                                                )
                                                                                         )
                                                                                  )
                                                                           )
                                                                    )
                                                             )
                                                      )
                                             )
                                    )
                           )
                  )
         )

handler :: Environment.FlowServer API
handler = getWalletBalance :<|> getWalletTransactions :<|> postWalletPayout :<|> postWalletTopup :<|> getWalletPayoutHistory :<|> getWalletTransactionHistory :<|> getWalletLedgerHistory

getWalletBalance ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
  ) ->
  Environment.FlowHandler API.Types.UI.DriverWallet.WalletBalanceResponse
getWalletBalance a1 = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 a1) $ Domain.Action.UI.DriverWallet.getWalletBalance (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just a1)

getWalletTransactions ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
  ) ->
  (Kernel.Prelude.Maybe (Data.Time.UTCTime) -> (Kernel.Prelude.Maybe (Data.Time.UTCTime) -> (Kernel.Prelude.Maybe (API.Types.UI.DriverWallet.AggregationLevel) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Bool) -> Environment.FlowHandler API.Types.UI.DriverWallet.WalletSummaryResponse))))
getWalletTransactions a5 a4 a3 a2 a1 = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 a5) $ Domain.Action.UI.DriverWallet.getWalletTransactions (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just a5) a4 a3 a2 a1

postWalletPayout ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
  ) ->
  Environment.FlowHandler Kernel.Types.APISuccess.APISuccess
postWalletPayout a1 = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 a1) $ Domain.Action.UI.DriverWallet.postWalletPayout (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just a1)

postWalletTopup ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
  ) ->
  (API.Types.UI.DriverWallet.TopUpRequest -> Environment.FlowHandler Domain.Action.UI.Plan.PlanSubscribeRes)
postWalletTopup a2 a1 = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 a2) $ Domain.Action.UI.DriverWallet.postWalletTopup (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just a2) a1

getWalletPayoutHistory ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
  ) ->
  (Kernel.Prelude.Maybe (Data.Time.UTCTime) -> (Kernel.Prelude.Maybe (Data.Time.UTCTime) -> (Kernel.Prelude.Maybe ([Lib.Payment.Domain.Types.PayoutRequest.PayoutRequestStatus]) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Int) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Int) -> Environment.FlowHandler API.Types.UI.DriverWallet.PayoutHistoryResponse)))))
getWalletPayoutHistory a6 a5 a4 a3 a2 a1 = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 a6) $ Domain.Action.UI.DriverWallet.getWalletPayoutHistory (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just a6) a5 a4 a3 a2 a1

getWalletTransactionHistory ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
  ) ->
  (Kernel.Prelude.Maybe (Data.Time.UTCTime) -> (Kernel.Prelude.Maybe (Data.Time.UTCTime) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Int) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Int) -> Environment.FlowHandler API.Types.UI.DriverWallet.WalletTransactionHistoryResponse))))
getWalletTransactionHistory a5 a4 a3 a2 a1 = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 a5) $ Domain.Action.UI.DriverWallet.getWalletTransactionHistory (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just a5) a4 a3 a2 a1

getWalletLedgerHistory ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
  ) ->
  (Kernel.Prelude.Maybe (Data.Time.UTCTime) -> (Kernel.Prelude.Maybe (Data.Time.UTCTime) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Int) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Int) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Text) -> Environment.FlowHandler API.Types.UI.DriverWallet.WalletLedgerEntriesResponse)))))
getWalletLedgerHistory a6 a5 a4 a3 a2 a1 = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 a6) $ Domain.Action.UI.DriverWallet.getWalletLedgerHistory (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just a6) a5 a4 a3 a2 a1
