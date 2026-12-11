{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Action.UI.DriverOnboardingV2
  ( API,
    handler,
  )
where

import qualified API.Types.UI.DriverOnboardingV2
import qualified Control.Lens
import qualified Domain.Action.UI.DriverOnboardingV2
import qualified Domain.Types.Common
import qualified Domain.Types.Extra.MerchantPaymentMethod
import qualified Domain.Types.Image
import qualified Domain.Types.InitiatedBy
import qualified Domain.Types.Merchant
import qualified Domain.Types.MerchantOperatingCity
import qualified Domain.Types.Person
import qualified Environment
import EulerHS.Prelude
import qualified Kernel.External.Verification.Interface.Types
import qualified Kernel.External.Verification.Types
import qualified Kernel.Prelude
import qualified Kernel.Types.APISuccess
import qualified Kernel.Types.Common
import qualified Kernel.Types.Id
import Kernel.Utils.Common
import Servant
import Storage.Beam.SystemConfigs ()
import qualified Tools.ActorInfo
import Tools.Auth

type API =
  ( TokenAuth
      :> ( "onboarding"
             :> ( "configs"
                    :> ( QueryParam "makeSelfieAadhaarPanMandatory" Kernel.Prelude.Bool
                           :> ( QueryParam "onlyVehicle" Kernel.Prelude.Bool
                                  :> Get
                                       '[JSON]
                                       API.Types.UI.DriverOnboardingV2.DocumentVerificationConfigList
                              )
                       )
                )
         )
  )
    :<|> ( ( TokenAuth
               :> ( "onboarding"
                      :> ( "flows"
                             :> Get
                                  '[JSON]
                                  [API.Types.UI.DriverOnboardingV2.OnboardingFlowAPIEntity]
                         )
                  )
           )
             :<|> ( ( TokenAuth
                        :> ( "driver"
                               :> ( "rateCard"
                                      :> ( QueryParam
                                             "distance"
                                             Kernel.Types.Common.Meters
                                             :> ( QueryParam
                                                    "durationInMin"
                                                    Kernel.Types.Common.Minutes
                                                    :> ( QueryParam
                                                           "tripCategory"
                                                           Domain.Types.Common.TripCategory
                                                           :> ( QueryParam
                                                                  "vehicleServiceTier"
                                                                  Domain.Types.Common.ServiceTierType
                                                                  :> Get
                                                                       '[JSON]
                                                                       [API.Types.UI.DriverOnboardingV2.RateCardResp]
                                                              )
                                                       )
                                                )
                                         )
                                  )
                           )
                    )
                      :<|> ( ( TokenAuth
                                 :> ( "driver"
                                        :> ( "vehiclePhotos"
                                               :> ( MandatoryQueryParam
                                                      "rcNo"
                                                      Kernel.Prelude.Text
                                                      :> Get
                                                           '[JSON]
                                                           API.Types.UI.DriverOnboardingV2.VehiclePhotosResp
                                                  )
                                           )
                                    )
                             )
                               :<|> ( ( TokenAuth
                                          :> ( "driver"
                                                 :> ( "vehiclePhotosB64"
                                                        :> ( QueryParam
                                                               "back"
                                                               Kernel.Prelude.Bool
                                                               :> ( QueryParam
                                                                      "backInterior"
                                                                      Kernel.Prelude.Bool
                                                                      :> ( QueryParam
                                                                             "front"
                                                                             Kernel.Prelude.Bool
                                                                             :> ( QueryParam
                                                                                    "frontInterior"
                                                                                    Kernel.Prelude.Bool
                                                                                    :> ( QueryParam
                                                                                           "left"
                                                                                           Kernel.Prelude.Bool
                                                                                           :> ( QueryParam
                                                                                                  "odometer"
                                                                                                  Kernel.Prelude.Bool
                                                                                                  :> ( QueryParam
                                                                                                         "onlyLatest"
                                                                                                         Kernel.Prelude.Bool
                                                                                                         :> ( QueryParam
                                                                                                                "right"
                                                                                                                Kernel.Prelude.Bool
                                                                                                                :> ( MandatoryQueryParam
                                                                                                                       "rcNo"
                                                                                                                       Kernel.Prelude.Text
                                                                                                                       :> Get
                                                                                                                            '[JSON]
                                                                                                                            API.Types.UI.DriverOnboardingV2.VehiclePhotosResp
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
                                        :<|> ( ( TokenAuth
                                                   :> ( "driver"
                                                          :> ( "rc"
                                                                 :> ( "takeover"
                                                                        :> ( "verifyPhoto"
                                                                               :> ( ReqBody
                                                                                      '[JSON]
                                                                                      API.Types.UI.DriverOnboardingV2.RCTakeoverPhotoReq
                                                                                      :> Post
                                                                                           '[JSON]
                                                                                           API.Types.UI.DriverOnboardingV2.RCTakeoverPhotoResp
                                                                                  )
                                                                           )
                                                                    )
                                                             )
                                                      )
                                               )
                                                 :<|> ( ( TokenAuth
                                                            :> ( "driver"
                                                                   :> ( "dl"
                                                                          :> ( "takeover"
                                                                                 :> ( ReqBody
                                                                                        '[JSON]
                                                                                        API.Types.UI.DriverOnboardingV2.DLTakeoverReq
                                                                                        :> Post
                                                                                             '[JSON]
                                                                                             Kernel.Types.APISuccess.APISuccess
                                                                                    )
                                                                             )
                                                                      )
                                                               )
                                                        )
                                                          :<|> ( ( TokenAuth
                                                                     :> ( "driver"
                                                                            :> ( "updateAirCondition"
                                                                                   :> ( ReqBody
                                                                                          '[JSON]
                                                                                          API.Types.UI.DriverOnboardingV2.UpdateAirConditionUpdateRequest
                                                                                          :> Post
                                                                                               '[JSON]
                                                                                               Kernel.Types.APISuccess.APISuccess
                                                                                      )
                                                                               )
                                                                        )
                                                                 )
                                                                   :<|> ( ( TokenAuth
                                                                              :> ( "driver"
                                                                                     :> ( "vehicleServiceTiers"
                                                                                            :> Get
                                                                                                 '[JSON]
                                                                                                 API.Types.UI.DriverOnboardingV2.DriverVehicleServiceTiers
                                                                                        )
                                                                                 )
                                                                          )
                                                                            :<|> ( ( TokenAuth
                                                                                       :> ( "driver"
                                                                                              :> ( "updateServiceTiers"
                                                                                                     :> ( ReqBody
                                                                                                            '[JSON]
                                                                                                            API.Types.UI.DriverOnboardingV2.UpdateServiceTiersReq
                                                                                                            :> Post
                                                                                                                 '[JSON]
                                                                                                                 Kernel.Types.APISuccess.APISuccess
                                                                                                        )
                                                                                                 )
                                                                                          )
                                                                                   )
                                                                                     :<|> ( ( TokenAuth
                                                                                                :> ( "driver"
                                                                                                       :> ( "register"
                                                                                                              :> ( "ssn"
                                                                                                                     :> ( ReqBody
                                                                                                                            '[JSON]
                                                                                                                            API.Types.UI.DriverOnboardingV2.SSNReq
                                                                                                                            :> Post
                                                                                                                                 '[JSON]
                                                                                                                                 Kernel.Types.APISuccess.APISuccess
                                                                                                                        )
                                                                                                                 )
                                                                                                          )
                                                                                                   )
                                                                                            )
                                                                                              :<|> ( ( TokenAuth
                                                                                                         :> ( "driver"
                                                                                                                :> ( "verify"
                                                                                                                       :> ( "bankAccount"
                                                                                                                              :> ( ReqBody
                                                                                                                                     '[JSON]
                                                                                                                                     API.Types.UI.DriverOnboardingV2.VerifyBankAccReq
                                                                                                                                     :> Post
                                                                                                                                          '[JSON]
                                                                                                                                          Kernel.External.Verification.Interface.Types.VerifyAsyncResp
                                                                                                                                 )
                                                                                                                          )
                                                                                                                   )
                                                                                                            )
                                                                                                     )
                                                                                                       :<|> ( ( TokenAuth
                                                                                                                  :> ( Capture
                                                                                                                         "requestId"
                                                                                                                         Kernel.Prelude.Text
                                                                                                                         :> ( "info"
                                                                                                                                :> ( "bankAccount"
                                                                                                                                       :> ( MandatoryQueryParam
                                                                                                                                              "driverId"
                                                                                                                                              (Kernel.Types.Id.Id Domain.Types.Person.Driver)
                                                                                                                                              :> Get
                                                                                                                                                   '[JSON]
                                                                                                                                                   Kernel.External.Verification.Types.BankAccountVerificationResponse
                                                                                                                                          )
                                                                                                                                   )
                                                                                                                            )
                                                                                                                     )
                                                                                                              )
                                                                                                                :<|> ( ( TokenAuth
                                                                                                                           :> ( "driver"
                                                                                                                                  :> ( "delete"
                                                                                                                                         :> ( "bankAccount"
                                                                                                                                                :> Post
                                                                                                                                                     '[JSON]
                                                                                                                                                     Kernel.Types.APISuccess.APISuccess
                                                                                                                                            )
                                                                                                                                     )
                                                                                                                              )
                                                                                                                       )
                                                                                                                         :<|> ( ( TokenAuth
                                                                                                                                    :> ( "driver"
                                                                                                                                           :> ( "backgroundVerification"
                                                                                                                                                  :> Post
                                                                                                                                                       '[JSON]
                                                                                                                                                       Kernel.Types.APISuccess.APISuccess
                                                                                                                                              )
                                                                                                                                       )
                                                                                                                                )
                                                                                                                                  :<|> ( ( TokenAuth
                                                                                                                                             :> ( "driver"
                                                                                                                                                    :> ( "register"
                                                                                                                                                           :> ( "pancard"
                                                                                                                                                                  :> ( ReqBody
                                                                                                                                                                         '[JSON]
                                                                                                                                                                         API.Types.UI.DriverOnboardingV2.DriverPanReq
                                                                                                                                                                         :> Post
                                                                                                                                                                              '[JSON]
                                                                                                                                                                              Kernel.Types.APISuccess.APISuccess
                                                                                                                                                                     )
                                                                                                                                                              )
                                                                                                                                                       )
                                                                                                                                                )
                                                                                                                                         )
                                                                                                                                           :<|> ( ( TokenAuth
                                                                                                                                                      :> ( "driver"
                                                                                                                                                             :> ( "register"
                                                                                                                                                                    :> ( "bankAccount"
                                                                                                                                                                           :> ( "link"
                                                                                                                                                                                  :> ( QueryParam
                                                                                                                                                                                         "initiatedBy"
                                                                                                                                                                                         Domain.Types.InitiatedBy.InitiatedBy
                                                                                                                                                                                         :> ( QueryParam
                                                                                                                                                                                                "paymentMode"
                                                                                                                                                                                                Domain.Types.Extra.MerchantPaymentMethod.PaymentMode
                                                                                                                                                                                                :> ( QueryParam
                                                                                                                                                                                                       "returnUrlHost"
                                                                                                                                                                                                       Kernel.Prelude.Text
                                                                                                                                                                                                       :> Get
                                                                                                                                                                                                            '[JSON]
                                                                                                                                                                                                            API.Types.UI.DriverOnboardingV2.BankAccountLinkResp
                                                                                                                                                                                                   )
                                                                                                                                                                                            )
                                                                                                                                                                                     )
                                                                                                                                                                              )
                                                                                                                                                                       )
                                                                                                                                                                )
                                                                                                                                                         )
                                                                                                                                                  )
                                                                                                                                                    :<|> ( ( TokenAuth
                                                                                                                                                               :> ( "driver"
                                                                                                                                                                      :> ( "register"
                                                                                                                                                                             :> ( "bankAccount"
                                                                                                                                                                                    :> ( "status"
                                                                                                                                                                                           :> ( QueryParam
                                                                                                                                                                                                  "forceRefresh"
                                                                                                                                                                                                  Kernel.Prelude.Bool
                                                                                                                                                                                                  :> Get
                                                                                                                                                                                                       '[JSON]
                                                                                                                                                                                                       API.Types.UI.DriverOnboardingV2.BankAccountResp
                                                                                                                                                                                              )
                                                                                                                                                                                       )
                                                                                                                                                                                )
                                                                                                                                                                         )
                                                                                                                                                                  )
                                                                                                                                                           )
                                                                                                                                                             :<|> ( ( TokenAuth
                                                                                                                                                                        :> ( "driver"
                                                                                                                                                                               :> ( "register"
                                                                                                                                                                                      :> ( "getLiveSelfie"
                                                                                                                                                                                             :> ( MandatoryQueryParam
                                                                                                                                                                                                    "status"
                                                                                                                                                                                                    Domain.Types.Image.SelfieFetchStatus
                                                                                                                                                                                                    :> Get
                                                                                                                                                                                                         '[JSON]
                                                                                                                                                                                                         API.Types.UI.DriverOnboardingV2.GetLiveSelfieResp
                                                                                                                                                                                                )
                                                                                                                                                                                         )
                                                                                                                                                                                  )
                                                                                                                                                                           )
                                                                                                                                                                    )
                                                                                                                                                                      :<|> ( ( TokenAuth
                                                                                                                                                                                 :> ( "driver"
                                                                                                                                                                                        :> ( "register"
                                                                                                                                                                                               :> ( "aadhaarCard"
                                                                                                                                                                                                      :> ( ReqBody
                                                                                                                                                                                                             '[JSON]
                                                                                                                                                                                                             API.Types.UI.DriverOnboardingV2.AadhaarCardReq
                                                                                                                                                                                                             :> Post
                                                                                                                                                                                                                  '[JSON]
                                                                                                                                                                                                                  Kernel.Types.APISuccess.APISuccess
                                                                                                                                                                                                         )
                                                                                                                                                                                                  )
                                                                                                                                                                                           )
                                                                                                                                                                                    )
                                                                                                                                                                             )
                                                                                                                                                                               :<|> ( ( TokenAuth
                                                                                                                                                                                          :> ( "driver"
                                                                                                                                                                                                 :> ( "register"
                                                                                                                                                                                                        :> ( "logHvSdkCall"
                                                                                                                                                                                                               :> ( ReqBody
                                                                                                                                                                                                                      '[JSON]
                                                                                                                                                                                                                      API.Types.UI.DriverOnboardingV2.HVSdkCallLogReq
                                                                                                                                                                                                                      :> Post
                                                                                                                                                                                                                           '[JSON]
                                                                                                                                                                                                                           Kernel.Types.APISuccess.APISuccess
                                                                                                                                                                                                                  )
                                                                                                                                                                                                           )
                                                                                                                                                                                                    )
                                                                                                                                                                                             )
                                                                                                                                                                                      )
                                                                                                                                                                                        :<|> ( ( TokenAuth
                                                                                                                                                                                                   :> ( "driver"
                                                                                                                                                                                                          :> ( "register"
                                                                                                                                                                                                                 :> ( "commonDocument"
                                                                                                                                                                                                                        :> ( ReqBody
                                                                                                                                                                                                                               '[JSON]
                                                                                                                                                                                                                               API.Types.UI.DriverOnboardingV2.CommonDocumentReq
                                                                                                                                                                                                                               :> Post
                                                                                                                                                                                                                                    '[JSON]
                                                                                                                                                                                                                                    Kernel.Types.APISuccess.APISuccess
                                                                                                                                                                                                                           )
                                                                                                                                                                                                                    )
                                                                                                                                                                                                             )
                                                                                                                                                                                                      )
                                                                                                                                                                                               )
                                                                                                                                                                                                 :<|> ( ( TokenAuth
                                                                                                                                                                                                            :> ( "driver"
                                                                                                                                                                                                                   :> ( "fleet"
                                                                                                                                                                                                                          :> ( "rcs"
                                                                                                                                                                                                                                 :> ( QueryParam
                                                                                                                                                                                                                                        "limit"
                                                                                                                                                                                                                                        Kernel.Prelude.Int
                                                                                                                                                                                                                                        :> ( QueryParam
                                                                                                                                                                                                                                               "offset"
                                                                                                                                                                                                                                               Kernel.Prelude.Int
                                                                                                                                                                                                                                               :> ( QueryParam
                                                                                                                                                                                                                                                      "searchString"
                                                                                                                                                                                                                                                      Kernel.Prelude.Text
                                                                                                                                                                                                                                                      :> Get
                                                                                                                                                                                                                                                           '[JSON]
                                                                                                                                                                                                                                                           API.Types.UI.DriverOnboardingV2.FleetRCListRes
                                                                                                                                                                                                                                                  )
                                                                                                                                                                                                                                           )
                                                                                                                                                                                                                                    )
                                                                                                                                                                                                                             )
                                                                                                                                                                                                                      )
                                                                                                                                                                                                               )
                                                                                                                                                                                                        )
                                                                                                                                                                                                          :<|> ( ( TokenAuth
                                                                                                                                                                                                                     :> ( "driver"
                                                                                                                                                                                                                            :> ( "linkToFleet"
                                                                                                                                                                                                                                   :> ( ReqBody
                                                                                                                                                                                                                                          '[JSON]
                                                                                                                                                                                                                                          API.Types.UI.DriverOnboardingV2.LinkToFleetReq
                                                                                                                                                                                                                                          :> Post
                                                                                                                                                                                                                                               '[JSON]
                                                                                                                                                                                                                                               Kernel.Types.APISuccess.APISuccess
                                                                                                                                                                                                                                      )
                                                                                                                                                                                                                               )
                                                                                                                                                                                                                        )
                                                                                                                                                                                                                 )
                                                                                                                                                                                                                   :<|> ( ( TokenAuth
                                                                                                                                                                                                                              :> ( "driver"
                                                                                                                                                                                                                                     :> ( "onboarding"
                                                                                                                                                                                                                                            :> ( "shareLink"
                                                                                                                                                                                                                                                   :> Post
                                                                                                                                                                                                                                                        '[JSON]
                                                                                                                                                                                                                                                        API.Types.UI.DriverOnboardingV2.ShareLinkRes
                                                                                                                                                                                                                                               )
                                                                                                                                                                                                                                        )
                                                                                                                                                                                                                                 )
                                                                                                                                                                                                                          )
                                                                                                                                                                                                                            :<|> ( ( TokenAuth
                                                                                                                                                                                                                                       :> ( "driver"
                                                                                                                                                                                                                                              :> ( "register"
                                                                                                                                                                                                                                                     :> ( "vehicleStatus"
                                                                                                                                                                                                                                                            :> ( QueryParam
                                                                                                                                                                                                                                                                   "registrationNo"
                                                                                                                                                                                                                                                                   Kernel.Prelude.Text
                                                                                                                                                                                                                                                                   :> ( QueryParam
                                                                                                                                                                                                                                                                          "rcId"
                                                                                                                                                                                                                                                                          Kernel.Prelude.Text
                                                                                                                                                                                                                                                                          :> Get
                                                                                                                                                                                                                                                                               '[JSON]
                                                                                                                                                                                                                                                                               API.Types.UI.DriverOnboardingV2.RcVerifyStatusResp
                                                                                                                                                                                                                                                                      )
                                                                                                                                                                                                                                                               )
                                                                                                                                                                                                                                                        )
                                                                                                                                                                                                                                                 )
                                                                                                                                                                                                                                          )
                                                                                                                                                                                                                                   )
                                                                                                                                                                                                                                     :<|> ( ( TokenAuth
                                                                                                                                                                                                                                                :> ( "driver"
                                                                                                                                                                                                                                                       :> ( "digilocker"
                                                                                                                                                                                                                                                              :> ( "initiate"
                                                                                                                                                                                                                                                                     :> ( ReqBody
                                                                                                                                                                                                                                                                            '[JSON]
                                                                                                                                                                                                                                                                            API.Types.UI.DriverOnboardingV2.DigiLockerInitiateReq
                                                                                                                                                                                                                                                                            :> Post
                                                                                                                                                                                                                                                                                 '[JSON]
                                                                                                                                                                                                                                                                                 API.Types.UI.DriverOnboardingV2.DigiLockerInitiateResp
                                                                                                                                                                                                                                                                        )
                                                                                                                                                                                                                                                                 )
                                                                                                                                                                                                                                                          )
                                                                                                                                                                                                                                                   )
                                                                                                                                                                                                                                            )
                                                                                                                                                                                                                                              :<|> ( TokenAuth
                                                                                                                                                                                                                                                       :> ( "driver"
                                                                                                                                                                                                                                                              :> ( "digilocker"
                                                                                                                                                                                                                                                                     :> ( "pullDocuments"
                                                                                                                                                                                                                                                                            :> ( ReqBody
                                                                                                                                                                                                                                                                                   '[JSON]
                                                                                                                                                                                                                                                                                   API.Types.UI.DriverOnboardingV2.PullDocumentReq
                                                                                                                                                                                                                                                                                   :> Post
                                                                                                                                                                                                                                                                                        '[JSON]
                                                                                                                                                                                                                                                                                        Kernel.Types.APISuccess.APISuccess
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
                                             )
                                    )
                           )
                  )
         )

handler :: Environment.FlowServer API
handler = getOnboardingConfigs :<|> getOnboardingFlows :<|> getDriverRateCard :<|> getDriverVehiclePhotos :<|> getDriverVehiclePhotosB64 :<|> postDriverRcTakeoverVerifyPhoto :<|> postDriverDlTakeover :<|> postDriverUpdateAirCondition :<|> getDriverVehicleServiceTiers :<|> postDriverUpdateServiceTiers :<|> postDriverRegisterSsn :<|> postDriverVerifyBankAccount :<|> getInfoBankAccount :<|> postDriverDeleteBankAccount :<|> postDriverBackgroundVerification :<|> postDriverRegisterPancard :<|> getDriverRegisterBankAccountLink :<|> getDriverRegisterBankAccountStatus :<|> getDriverRegisterGetLiveSelfie :<|> postDriverRegisterAadhaarCard :<|> postDriverRegisterLogHvSdkCall :<|> postDriverRegisterCommonDocument :<|> getDriverFleetRcs :<|> postDriverLinkToFleet :<|> postDriverOnboardingShareLink :<|> getDriverRegisterVehicleStatus :<|> postDriverDigilockerInitiate :<|> postDriverDigilockerPullDocuments

getOnboardingConfigs ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
  ) ->
  (Kernel.Prelude.Maybe Kernel.Prelude.Bool -> (Kernel.Prelude.Maybe Kernel.Prelude.Bool -> Environment.FlowHandler API.Types.UI.DriverOnboardingV2.DocumentVerificationConfigList))
getOnboardingConfigs a3 a2 a1 = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 a3) $ Domain.Action.UI.DriverOnboardingV2.getOnboardingConfigs (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just a3) a2 a1

getOnboardingFlows ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
  ) ->
  Environment.FlowHandler [API.Types.UI.DriverOnboardingV2.OnboardingFlowAPIEntity]
getOnboardingFlows a1 = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 a1) $ Domain.Action.UI.DriverOnboardingV2.getOnboardingFlows (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just a1)

getDriverRateCard ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
  ) ->
  (Kernel.Prelude.Maybe Kernel.Types.Common.Meters -> (Kernel.Prelude.Maybe Kernel.Types.Common.Minutes -> (Kernel.Prelude.Maybe Domain.Types.Common.TripCategory -> (Kernel.Prelude.Maybe Domain.Types.Common.ServiceTierType -> Environment.FlowHandler [API.Types.UI.DriverOnboardingV2.RateCardResp]))))
getDriverRateCard a5 a4 a3 a2 a1 = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 a5) $ Domain.Action.UI.DriverOnboardingV2.getDriverRateCard (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just a5) a4 a3 a2 a1

getDriverVehiclePhotos ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
  ) ->
  (Kernel.Prelude.Text -> Environment.FlowHandler API.Types.UI.DriverOnboardingV2.VehiclePhotosResp)
getDriverVehiclePhotos a2 a1 = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 a2) $ Domain.Action.UI.DriverOnboardingV2.getDriverVehiclePhotos (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just a2) a1

getDriverVehiclePhotosB64 ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
  ) ->
  (Kernel.Prelude.Maybe Kernel.Prelude.Bool -> (Kernel.Prelude.Maybe Kernel.Prelude.Bool -> (Kernel.Prelude.Maybe Kernel.Prelude.Bool -> (Kernel.Prelude.Maybe Kernel.Prelude.Bool -> (Kernel.Prelude.Maybe Kernel.Prelude.Bool -> (Kernel.Prelude.Maybe Kernel.Prelude.Bool -> (Kernel.Prelude.Maybe Kernel.Prelude.Bool -> (Kernel.Prelude.Maybe Kernel.Prelude.Bool -> (Kernel.Prelude.Text -> Environment.FlowHandler API.Types.UI.DriverOnboardingV2.VehiclePhotosResp)))))))))
getDriverVehiclePhotosB64 a10 a9 a8 a7 a6 a5 a4 a3 a2 a1 = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 a10) $ Domain.Action.UI.DriverOnboardingV2.getDriverVehiclePhotosB64 (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just a10) a9 a8 a7 a6 a5 a4 a3 a2 a1

postDriverRcTakeoverVerifyPhoto ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
  ) ->
  (API.Types.UI.DriverOnboardingV2.RCTakeoverPhotoReq -> Environment.FlowHandler API.Types.UI.DriverOnboardingV2.RCTakeoverPhotoResp)
postDriverRcTakeoverVerifyPhoto a2 a1 = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 a2) $ Domain.Action.UI.DriverOnboardingV2.postDriverRcTakeoverVerifyPhoto (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just a2) a1

postDriverDlTakeover ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
  ) ->
  (API.Types.UI.DriverOnboardingV2.DLTakeoverReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess)
postDriverDlTakeover a2 a1 = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 a2) $ Domain.Action.UI.DriverOnboardingV2.postDriverDlTakeover (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just a2) a1

postDriverUpdateAirCondition ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
  ) ->
  (API.Types.UI.DriverOnboardingV2.UpdateAirConditionUpdateRequest -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess)
postDriverUpdateAirCondition a2 a1 = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 a2) $ Domain.Action.UI.DriverOnboardingV2.postDriverUpdateAirCondition (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just a2) a1

getDriverVehicleServiceTiers ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
  ) ->
  Environment.FlowHandler API.Types.UI.DriverOnboardingV2.DriverVehicleServiceTiers
getDriverVehicleServiceTiers a1 = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 a1) $ Domain.Action.UI.DriverOnboardingV2.getDriverVehicleServiceTiers (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just a1)

postDriverUpdateServiceTiers ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
  ) ->
  (API.Types.UI.DriverOnboardingV2.UpdateServiceTiersReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess)
postDriverUpdateServiceTiers a2 a1 = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 a2) $ Domain.Action.UI.DriverOnboardingV2.postDriverUpdateServiceTiers (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just a2) a1

postDriverRegisterSsn ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
  ) ->
  (API.Types.UI.DriverOnboardingV2.SSNReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess)
postDriverRegisterSsn a2 a1 = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 a2) $ Domain.Action.UI.DriverOnboardingV2.postDriverRegisterSsn (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just a2) a1

postDriverVerifyBankAccount ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
  ) ->
  (API.Types.UI.DriverOnboardingV2.VerifyBankAccReq -> Environment.FlowHandler Kernel.External.Verification.Interface.Types.VerifyAsyncResp)
postDriverVerifyBankAccount a2 a1 = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 a2) $ Domain.Action.UI.DriverOnboardingV2.postDriverVerifyBankAccount (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just a2) a1

getInfoBankAccount ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
  ) ->
  (Kernel.Prelude.Text -> (Kernel.Types.Id.Id Domain.Types.Person.Driver -> Environment.FlowHandler Kernel.External.Verification.Types.BankAccountVerificationResponse))
getInfoBankAccount a3 a2 a1 = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 a3) $ Domain.Action.UI.DriverOnboardingV2.getInfoBankAccount (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just a3) a2 a1

postDriverDeleteBankAccount ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
  ) ->
  Environment.FlowHandler Kernel.Types.APISuccess.APISuccess
postDriverDeleteBankAccount a1 = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 a1) $ Domain.Action.UI.DriverOnboardingV2.postDriverDeleteBankAccount (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just a1)

postDriverBackgroundVerification ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
  ) ->
  Environment.FlowHandler Kernel.Types.APISuccess.APISuccess
postDriverBackgroundVerification a1 = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 a1) $ Domain.Action.UI.DriverOnboardingV2.postDriverBackgroundVerification (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just a1)

postDriverRegisterPancard ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
  ) ->
  (API.Types.UI.DriverOnboardingV2.DriverPanReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess)
postDriverRegisterPancard a2 a1 = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 a2) $ Domain.Action.UI.DriverOnboardingV2.postDriverRegisterPancard (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just a2) a1

getDriverRegisterBankAccountLink ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
  ) ->
  (Kernel.Prelude.Maybe Domain.Types.InitiatedBy.InitiatedBy -> (Kernel.Prelude.Maybe Domain.Types.Extra.MerchantPaymentMethod.PaymentMode -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> Environment.FlowHandler API.Types.UI.DriverOnboardingV2.BankAccountLinkResp)))
getDriverRegisterBankAccountLink a4 a3 a2 a1 = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 a4) $ Domain.Action.UI.DriverOnboardingV2.getDriverRegisterBankAccountLink (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just a4) a3 a2 a1

getDriverRegisterBankAccountStatus ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
  ) ->
  (Kernel.Prelude.Maybe Kernel.Prelude.Bool -> Environment.FlowHandler API.Types.UI.DriverOnboardingV2.BankAccountResp)
getDriverRegisterBankAccountStatus a2 a1 = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 a2) $ Domain.Action.UI.DriverOnboardingV2.getDriverRegisterBankAccountStatus (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just a2) a1

getDriverRegisterGetLiveSelfie ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
  ) ->
  (Domain.Types.Image.SelfieFetchStatus -> Environment.FlowHandler API.Types.UI.DriverOnboardingV2.GetLiveSelfieResp)
getDriverRegisterGetLiveSelfie a2 a1 = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 a2) $ Domain.Action.UI.DriverOnboardingV2.getDriverRegisterGetLiveSelfie (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just a2) a1

postDriverRegisterAadhaarCard ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
  ) ->
  (API.Types.UI.DriverOnboardingV2.AadhaarCardReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess)
postDriverRegisterAadhaarCard a2 a1 = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 a2) $ Domain.Action.UI.DriverOnboardingV2.postDriverRegisterAadhaarCard (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just a2) a1

postDriverRegisterLogHvSdkCall ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
  ) ->
  (API.Types.UI.DriverOnboardingV2.HVSdkCallLogReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess)
postDriverRegisterLogHvSdkCall a2 a1 = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 a2) $ Domain.Action.UI.DriverOnboardingV2.postDriverRegisterLogHvSdkCall (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just a2) a1

postDriverRegisterCommonDocument ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
  ) ->
  (API.Types.UI.DriverOnboardingV2.CommonDocumentReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess)
postDriverRegisterCommonDocument a2 a1 = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 a2) $ Domain.Action.UI.DriverOnboardingV2.postDriverRegisterCommonDocument (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just a2) a1

getDriverFleetRcs ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
  ) ->
  (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> Environment.FlowHandler API.Types.UI.DriverOnboardingV2.FleetRCListRes)))
getDriverFleetRcs a4 a3 a2 a1 = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 a4) $ Domain.Action.UI.DriverOnboardingV2.getDriverFleetRcs (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just a4) a3 a2 a1

postDriverLinkToFleet ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
  ) ->
  (API.Types.UI.DriverOnboardingV2.LinkToFleetReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess)
postDriverLinkToFleet a2 a1 = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 a2) $ Domain.Action.UI.DriverOnboardingV2.postDriverLinkToFleet (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just a2) a1

postDriverOnboardingShareLink ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
  ) ->
  Environment.FlowHandler API.Types.UI.DriverOnboardingV2.ShareLinkRes
postDriverOnboardingShareLink a1 = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 a1) $ Domain.Action.UI.DriverOnboardingV2.postDriverOnboardingShareLink (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just a1)

getDriverRegisterVehicleStatus ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
  ) ->
  (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> Environment.FlowHandler API.Types.UI.DriverOnboardingV2.RcVerifyStatusResp))
getDriverRegisterVehicleStatus a3 a2 a1 = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 a3) $ Domain.Action.UI.DriverOnboardingV2.getDriverRegisterVehicleStatus (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just a3) a2 a1

postDriverDigilockerInitiate ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
  ) ->
  (API.Types.UI.DriverOnboardingV2.DigiLockerInitiateReq -> Environment.FlowHandler API.Types.UI.DriverOnboardingV2.DigiLockerInitiateResp)
postDriverDigilockerInitiate a2 a1 = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 a2) $ Domain.Action.UI.DriverOnboardingV2.postDriverDigilockerInitiate (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just a2) a1

postDriverDigilockerPullDocuments ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
  ) ->
  (API.Types.UI.DriverOnboardingV2.PullDocumentReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess)
postDriverDigilockerPullDocuments a2 a1 = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 a2) $ Domain.Action.UI.DriverOnboardingV2.postDriverDigilockerPullDocuments (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just a2) a1
