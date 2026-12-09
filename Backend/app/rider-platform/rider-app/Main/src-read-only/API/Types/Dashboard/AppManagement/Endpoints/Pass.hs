{-# LANGUAGE StandaloneKindSignatures #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Types.Dashboard.AppManagement.Endpoints.Pass where

import qualified "this" API.Types.UI.Pass
import qualified BecknV2.FRFS.Enums
import qualified Data.Aeson
import qualified Data.ByteString.Lazy
import Data.OpenApi (ToSchema)
import qualified Data.Singletons.TH
import qualified Data.Time
import qualified Domain.Types.DisplayTag
import qualified "this" Domain.Types.Pass
import qualified "this" Domain.Types.PassCategory
import qualified "this" Domain.Types.PassType
import qualified "this" Domain.Types.Person
import qualified "this" Domain.Types.PurchasedPass
import qualified "this" Domain.Types.PurchasedPassPayment
import qualified Domain.Types.TranslationKey
import EulerHS.Prelude hiding (id, state)
import qualified EulerHS.Types
import qualified "shared-services" IssueManagement.Common.UI.Issue
import qualified "shared-services" IssueManagement.Domain.Types.MediaFile
import qualified Kernel.External.Types
import qualified Kernel.Prelude
import qualified Kernel.ServantMultipart
import qualified Kernel.Types.APISuccess
import Kernel.Types.Common
import qualified Kernel.Types.Common
import qualified Kernel.Types.HideSecrets
import qualified Kernel.Types.Id
import qualified "payment" Lib.Payment.Domain.Action
import qualified "payment" Lib.Payment.Domain.Types.PaymentOrder
import Servant
import Servant.Client

data EntityChangeLogEntry = EntityChangeLogEntry
  { actorId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    actorType :: Kernel.Prelude.Text,
    createdAt :: Kernel.Prelude.UTCTime,
    delta :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    operationId :: Kernel.Prelude.Text,
    operationType :: Kernel.Prelude.Text,
    reason :: Kernel.Prelude.Maybe Domain.Types.TranslationKey.TranslatedText,
    status :: Kernel.Prelude.Text,
    valueAfter :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    valueBefore :: Kernel.Prelude.Maybe Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data PassCatalogItem = PassCatalogItem
  { amount :: Kernel.Types.Common.HighPrecMoney,
    applicableVehicleServiceTiers :: [BecknV2.FRFS.Enums.ServiceTierType],
    autoApply :: Kernel.Prelude.Bool,
    benefit :: Kernel.Prelude.Maybe Domain.Types.Pass.Benefit,
    benefitDescription :: Domain.Types.TranslationKey.TranslatedText,
    code :: Kernel.Prelude.Text,
    dayCountRecommendations :: Kernel.Prelude.Maybe [Kernel.Prelude.Int],
    description :: Kernel.Prelude.Maybe Domain.Types.TranslationKey.TranslatedText,
    documentsRequired :: [Domain.Types.Pass.PassDocumentType],
    dynamicDayCount :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    enable :: Kernel.Prelude.Bool,
    formVerificationConfig :: Kernel.Prelude.Maybe Data.Aeson.Value,
    frfsCancelLimit :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    frfsPriceOverrideApplicable :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    id :: Kernel.Types.Id.Id Domain.Types.Pass.Pass,
    maxFare :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    maxSwitchCount :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    maxValidDays :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    maxValidTrips :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    minDaysToSuggestRenewal :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    minFare :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    minTripsAllowingOverlap :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    name :: Kernel.Prelude.Maybe Domain.Types.TranslationKey.TranslatedText,
    order :: Kernel.Prelude.Int,
    overrideBenefitConfigJson :: Kernel.Prelude.Maybe Data.Aeson.Value,
    passCategoryName :: Domain.Types.TranslationKey.TranslatedText,
    passTypeId :: Kernel.Types.Id.Id Domain.Types.PassType.PassType,
    passTypeTitle :: Domain.Types.TranslationKey.TranslatedText,
    pricingTiers :: Kernel.Prelude.Maybe Data.Aeson.Value,
    rules :: Kernel.Prelude.Maybe [API.Types.UI.Pass.PassRuleAPIEntity],
    tags :: Kernel.Prelude.Maybe [Kernel.Prelude.Text],
    termsUrl :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    timeOverlappingFrfsBookingsLimit :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    vehicleType :: BecknV2.FRFS.Enums.VehicleCategory,
    verificationValidity :: Kernel.Types.Common.Seconds
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data PassCategoryCreateReq = PassCategoryCreateReq {description :: Kernel.Prelude.Text, enable :: Kernel.Prelude.Maybe Kernel.Prelude.Bool, name :: Kernel.Prelude.Text, order :: Kernel.Prelude.Maybe Kernel.Prelude.Int}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets PassCategoryCreateReq where
  hideSecrets = Kernel.Prelude.identity

data PassCategoryCreateResp = PassCategoryCreateResp {passCategoryId :: Kernel.Types.Id.Id Domain.Types.PassCategory.PassCategory}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data PassCategoryItem = PassCategoryItem
  { description :: Domain.Types.TranslationKey.TranslatedText,
    enable :: Kernel.Prelude.Bool,
    id :: Kernel.Types.Id.Id Domain.Types.PassCategory.PassCategory,
    name :: Domain.Types.TranslationKey.TranslatedText,
    order :: Kernel.Prelude.Maybe Kernel.Prelude.Int
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data PassCategoryUpdateReq = PassCategoryUpdateReq
  { description :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    enable :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    name :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    order :: Kernel.Prelude.Maybe Kernel.Prelude.Int
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets PassCategoryUpdateReq where
  hideSecrets = Kernel.Prelude.identity

data PassCreateReq = PassCreateReq
  { amount :: Kernel.Types.Common.HighPrecMoney,
    applicableVehicleServiceTiers :: [BecknV2.FRFS.Enums.ServiceTierType],
    autoApply :: Kernel.Prelude.Bool,
    benefit :: Kernel.Prelude.Maybe Domain.Types.Pass.Benefit,
    benefitDescription :: Kernel.Prelude.Text,
    code :: Kernel.Prelude.Text,
    dayCountRecommendations :: Kernel.Prelude.Maybe [Kernel.Prelude.Int],
    description :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    documentsRequired :: [Domain.Types.Pass.PassDocumentType],
    dynamicDayCount :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    enable :: Kernel.Prelude.Bool,
    formVerificationConfig :: Kernel.Prelude.Maybe Data.Aeson.Value,
    frfsCancelLimit :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    frfsPriceOverrideApplicable :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    maxFare :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    maxSwitchCount :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    maxValidDays :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    maxValidTrips :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    minDaysToSuggestRenewal :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    minFare :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    minTripsAllowingOverlap :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    name :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    order :: Kernel.Prelude.Int,
    overrideBenefitConfigJson :: Kernel.Prelude.Maybe Data.Aeson.Value,
    passTypeId :: Kernel.Types.Id.Id Domain.Types.PassType.PassType,
    pricingTiers :: Kernel.Prelude.Maybe Data.Aeson.Value,
    rules :: Kernel.Prelude.Maybe [Domain.Types.Pass.PassRule],
    tags :: Kernel.Prelude.Maybe [Kernel.Prelude.Text],
    termsUrl :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    timeOverlappingFrfsBookingsLimit :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    vehicleType :: BecknV2.FRFS.Enums.VehicleCategory,
    verificationValidity :: Kernel.Prelude.Maybe Kernel.Types.Common.Seconds
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets PassCreateReq where
  hideSecrets = Kernel.Prelude.identity

data PassCreateResp = PassCreateResp {passId :: Kernel.Types.Id.Id Domain.Types.Pass.Pass}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data PassTagItem = PassTagItem
  { backgroundColor :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    labels :: [Domain.Types.DisplayTag.DisplayTagLabel],
    registered :: Kernel.Prelude.Bool,
    tag :: Kernel.Prelude.Text,
    textColor :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    usedBy :: [PassTagUsage]
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data PassTagUpsertReq = PassTagUpsertReq
  { backgroundColor :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    labels :: Kernel.Prelude.Maybe [Domain.Types.DisplayTag.DisplayTagLabel],
    tag :: Kernel.Prelude.Text,
    textColor :: Kernel.Prelude.Maybe Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets PassTagUpsertReq where
  hideSecrets = Kernel.Prelude.identity

data PassTagUsage = PassTagUsage {enable :: Kernel.Prelude.Bool, passCode :: Kernel.Prelude.Text, passId :: Kernel.Types.Id.Id Domain.Types.Pass.Pass, passName :: Kernel.Prelude.Maybe Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data PassTypeCreateReq = PassTypeCreateReq
  { catchline :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    description :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    enable :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    maxPhotoChangeLimit :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    name :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    order :: Kernel.Prelude.Int,
    passCategoryId :: Kernel.Types.Id.Id Domain.Types.PassCategory.PassCategory,
    passEnum :: Kernel.Prelude.Maybe Domain.Types.PassType.PassEnum,
    photoReUploadTimeLimit :: Kernel.Prelude.Maybe Kernel.Types.Common.Seconds,
    title :: Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets PassTypeCreateReq where
  hideSecrets = Kernel.Prelude.identity

data PassTypeCreateResp = PassTypeCreateResp {passTypeId :: Kernel.Types.Id.Id Domain.Types.PassType.PassType}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data PassTypeItem = PassTypeItem
  { catchline :: Kernel.Prelude.Maybe Domain.Types.TranslationKey.TranslatedText,
    description :: Kernel.Prelude.Maybe Domain.Types.TranslationKey.TranslatedText,
    enable :: Kernel.Prelude.Bool,
    id :: Kernel.Types.Id.Id Domain.Types.PassType.PassType,
    maxPhotoChangeLimit :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    name :: Kernel.Prelude.Maybe Domain.Types.TranslationKey.TranslatedText,
    order :: Kernel.Prelude.Int,
    passCategoryId :: Kernel.Types.Id.Id Domain.Types.PassCategory.PassCategory,
    passCategoryName :: Domain.Types.TranslationKey.TranslatedText,
    passEnum :: Kernel.Prelude.Maybe Domain.Types.PassType.PassEnum,
    photoReUploadTimeLimit :: Kernel.Prelude.Maybe Kernel.Types.Common.Seconds,
    title :: Domain.Types.TranslationKey.TranslatedText
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data PassTypeUpdateReq = PassTypeUpdateReq
  { catchline :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    description :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    enable :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    maxPhotoChangeLimit :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    name :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    order :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    passCategoryId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.PassCategory.PassCategory),
    passEnum :: Kernel.Prelude.Maybe Domain.Types.PassType.PassEnum,
    photoReUploadTimeLimit :: Kernel.Prelude.Maybe Kernel.Types.Common.Seconds,
    title :: Kernel.Prelude.Maybe Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets PassTypeUpdateReq where
  hideSecrets = Kernel.Prelude.identity

data PassUpdateReq = PassUpdateReq
  { amount :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    applicableVehicleServiceTiers :: Kernel.Prelude.Maybe [BecknV2.FRFS.Enums.ServiceTierType],
    autoApply :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    benefit :: Kernel.Prelude.Maybe Domain.Types.Pass.Benefit,
    benefitDescription :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    code :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    dayCountRecommendations :: Kernel.Prelude.Maybe [Kernel.Prelude.Int],
    description :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    documentsRequired :: Kernel.Prelude.Maybe [Domain.Types.Pass.PassDocumentType],
    dynamicDayCount :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    enable :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    formVerificationConfig :: Kernel.Prelude.Maybe Data.Aeson.Value,
    frfsCancelLimit :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    frfsPriceOverrideApplicable :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    maxFare :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    maxSwitchCount :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    maxValidDays :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    maxValidTrips :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    minDaysToSuggestRenewal :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    minFare :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    minTripsAllowingOverlap :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    name :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    order :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    overrideBenefitConfigJson :: Kernel.Prelude.Maybe Data.Aeson.Value,
    passTypeId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.PassType.PassType),
    pricingTiers :: Kernel.Prelude.Maybe Data.Aeson.Value,
    rules :: Kernel.Prelude.Maybe [Domain.Types.Pass.PassRule],
    tags :: Kernel.Prelude.Maybe [Kernel.Prelude.Text],
    termsUrl :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    timeOverlappingFrfsBookingsLimit :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    vehicleType :: Kernel.Prelude.Maybe BecknV2.FRFS.Enums.VehicleCategory,
    verificationValidity :: Kernel.Prelude.Maybe Kernel.Types.Common.Seconds
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets PassUpdateReq where
  hideSecrets = Kernel.Prelude.identity

data PurchasedPassPaymentTerminateReq = PurchasedPassPaymentTerminateReq {reason :: Kernel.Prelude.Text, refund :: Kernel.Prelude.Maybe Kernel.Prelude.Bool}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets PurchasedPassPaymentTerminateReq where
  hideSecrets = Kernel.Prelude.identity

data PurchasedPassPaymentTripsAdjustReq = PurchasedPassPaymentTripsAdjustReq {delta :: Kernel.Prelude.Int, operationId :: Kernel.Prelude.Text, reason :: Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets PurchasedPassPaymentTripsAdjustReq where
  hideSecrets = Kernel.Prelude.identity

data PurchasedPassPaymentTripsResp = PurchasedPassPaymentTripsResp
  { destinationStopCode :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    endDate :: Data.Time.Day,
    maximumTripCount :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    passCode :: Kernel.Prelude.Text,
    purchasedPassId :: Kernel.Types.Id.Id Domain.Types.PurchasedPass.PurchasedPass,
    purchasedPassPaymentId :: Kernel.Types.Id.Id Domain.Types.PurchasedPassPayment.PurchasedPassPayment,
    remainingTripCount :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    sourceStopCode :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    startDate :: Data.Time.Day,
    status :: Domain.Types.PurchasedPass.StatusType,
    storedTripCount :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    unlimitedTripCount :: Kernel.Prelude.Bool
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data PurchasedPassSelectReq = PurchasedPassSelectReq {startDay :: Kernel.Prelude.Maybe Data.Time.Day, profilePicture :: Kernel.Prelude.Maybe Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets PurchasedPassSelectReq where
  hideSecrets = Kernel.Prelude.identity

type API = "pass" :> (GetPassCustomerAvailablePasses :<|> (GetPassCustomerPurchasedPasses :<|> (GetPassCustomerTransactions :<|> (PostPassCustomerActivateToday :<|> (PostPassCustomerPassSelectHelper :<|> (GetPassCustomerPaymentStatusHelper :<|> (PostPassCustomerPassResetDeviceSwitchCount :<|> (PostPassCustomerPassUpdateProfilePicture :<|> (GetPassCustomerPassPhoto :<|> (PostPassCustomerPassRestore :<|> (ListPassCatalog :<|> (CreatePass :<|> (UpdatePass :<|> (DeletePass :<|> (GetPassCatalog :<|> (ListPassTag :<|> (UpsertPassTag :<|> (DeletePassTag :<|> (ListPassType :<|> (CreatePassType :<|> (UpdatePassType :<|> (ListPassCategory :<|> (CreatePassCategory :<|> (UpdatePassCategory :<|> (GetPurchasedPassPaymentTrips :<|> (AdjustPurchasedPassPaymentTrips :<|> (TerminatePurchasedPassPayment :<|> (GetPurchasedPassPaymentHistory :<|> GetPassHistory))))))))))))))))))))))))))))

type GetPassCustomerAvailablePasses =
  "customer"
    :> ( Capture "customerId" (Kernel.Types.Id.Id Domain.Types.Person.Person)
           :> ( "availablePasses"
                  :> ( QueryParam
                         "language"
                         Kernel.External.Types.Language
                         :> Get ('[JSON]) [API.Types.UI.Pass.PassInfoAPIEntity]
                     )
              )
       )

type GetPassCustomerPurchasedPasses =
  "customer"
    :> ( Capture "customerId" (Kernel.Types.Id.Id Domain.Types.Person.Person)
           :> ( "purchasedPasses"
                  :> ( QueryParam
                         "language"
                         Kernel.External.Types.Language
                         :> ( QueryParam "status" Domain.Types.PurchasedPass.StatusType
                                :> Get
                                     ('[JSON])
                                     [API.Types.UI.Pass.PurchasedPassAPIEntity]
                            )
                     )
              )
       )

type GetPassCustomerTransactions =
  "customer"
    :> ( Capture "customerId" (Kernel.Types.Id.Id Domain.Types.Person.Person)
           :> ( "transactions"
                  :> ( QueryParam
                         "limit"
                         Kernel.Prelude.Int
                         :> ( QueryParam "offset" Kernel.Prelude.Int
                                :> ( QueryParam "status" Kernel.Prelude.Text
                                       :> Get
                                            ('[JSON])
                                            [API.Types.UI.Pass.PurchasedPassTransactionAPIEntity]
                                   )
                            )
                     )
              )
       )

type PostPassCustomerActivateToday =
  "customer"
    :> ( Capture "customerId" (Kernel.Types.Id.Id Domain.Types.Person.Person)
           :> ( "activateToday"
                  :> ( Capture
                         "passNumber"
                         Kernel.Prelude.Int
                         :> ( QueryParam
                                "purchasedPassPaymentId"
                                (Kernel.Types.Id.Id Domain.Types.PurchasedPassPayment.PurchasedPassPayment)
                                :> ( QueryParam
                                       "startDay"
                                       Data.Time.Day
                                       :> Post
                                            ('[JSON])
                                            Kernel.Types.APISuccess.APISuccess
                                   )
                            )
                     )
              )
       )

type PostPassCustomerPassSelect =
  "customer"
    :> ( Capture "customerId" (Kernel.Types.Id.Id Domain.Types.Person.Person)
           :> ( "pass"
                  :> ( Capture
                         "passId"
                         (Kernel.Types.Id.Id Domain.Types.Pass.Pass)
                         :> ( "select"
                                :> ( ReqBody ('[JSON]) PurchasedPassSelectReq
                                       :> Post
                                            ('[JSON])
                                            API.Types.UI.Pass.PassSelectionAPIEntity
                                   )
                            )
                     )
              )
       )

type PostPassCustomerPassSelectHelper =
  "customer"
    :> ( Capture "customerId" (Kernel.Types.Id.Id Domain.Types.Person.Person)
           :> ( "pass"
                  :> ( Capture
                         "passId"
                         (Kernel.Types.Id.Id Domain.Types.Pass.Pass)
                         :> ( "select"
                                :> ( QueryParam "requestorId" Kernel.Prelude.Text
                                       :> ( ReqBody
                                              ('[JSON])
                                              PurchasedPassSelectReq
                                              :> Post
                                                   ('[JSON])
                                                   API.Types.UI.Pass.PassSelectionAPIEntity
                                          )
                                   )
                            )
                     )
              )
       )

type GetPassCustomerPaymentStatus =
  "customer"
    :> ( Capture "customerId" (Kernel.Types.Id.Id Domain.Types.Person.Person)
           :> ( "payment"
                  :> ( Capture
                         "orderId"
                         (Kernel.Types.Id.Id Lib.Payment.Domain.Types.PaymentOrder.PaymentOrder)
                         :> ("status" :> Get ('[JSON]) Lib.Payment.Domain.Action.PaymentStatusResp)
                     )
              )
       )

type GetPassCustomerPaymentStatusHelper =
  "customer"
    :> ( Capture "customerId" (Kernel.Types.Id.Id Domain.Types.Person.Person)
           :> ( "payment"
                  :> ( Capture
                         "orderId"
                         (Kernel.Types.Id.Id Lib.Payment.Domain.Types.PaymentOrder.PaymentOrder)
                         :> ( "status"
                                :> ( QueryParam
                                       "requestorId"
                                       Kernel.Prelude.Text
                                       :> Get
                                            ('[JSON])
                                            Lib.Payment.Domain.Action.PaymentStatusResp
                                   )
                            )
                     )
              )
       )

type PostPassCustomerPassResetDeviceSwitchCount =
  "customer"
    :> ( Capture "customerId" (Kernel.Types.Id.Id Domain.Types.Person.Person)
           :> ( "pass"
                  :> ( Capture
                         "passId"
                         (Kernel.Types.Id.Id Domain.Types.PurchasedPass.PurchasedPass)
                         :> ( "resetDeviceSwitchCount"
                                :> Post
                                     ('[JSON])
                                     Kernel.Types.APISuccess.APISuccess
                            )
                     )
              )
       )

type PostPassCustomerPassUpdateProfilePicture =
  "customer"
    :> ( Capture "customerId" (Kernel.Types.Id.Id Domain.Types.Person.Person)
           :> ( "pass"
                  :> ( Capture
                         "purchasedPassId"
                         (Kernel.Types.Id.Id Domain.Types.PurchasedPass.PurchasedPass)
                         :> ( "updateProfilePicture"
                                :> ( Kernel.ServantMultipart.MultipartForm
                                       Kernel.ServantMultipart.Tmp
                                       IssueManagement.Common.UI.Issue.IssueMediaUploadReq
                                       :> Post
                                            ('[JSON])
                                            IssueManagement.Common.UI.Issue.IssueMediaUploadRes
                                   )
                            )
                     )
              )
       )

type GetPassCustomerPassPhoto =
  "customer"
    :> ( Capture "customerId" (Kernel.Types.Id.Id Domain.Types.Person.Person)
           :> ( "pass"
                  :> ( "photo"
                         :> ( Capture
                                "mediaId"
                                (Kernel.Types.Id.Id IssueManagement.Domain.Types.MediaFile.MediaFile)
                                :> Get ('[JSON]) Kernel.Prelude.Text
                            )
                     )
              )
       )

type PostPassCustomerPassRestore = "customer" :> (Capture "customerId" (Kernel.Types.Id.Id Domain.Types.Person.Person) :> ("pass" :> ("restore" :> Post ('[JSON]) Kernel.Types.APISuccess.APISuccess)))

type ListPassCatalog =
  "catalog"
    :> ( "list"
           :> ( QueryParam "enable" Kernel.Prelude.Bool
                  :> ( QueryParam "passTypeId" (Kernel.Types.Id.Id Domain.Types.PassType.PassType)
                         :> Get
                              ('[JSON])
                              [PassCatalogItem]
                     )
              )
       )

type CreatePass = "catalog" :> ("create" :> (ReqBody ('[JSON]) PassCreateReq :> Post ('[JSON]) PassCreateResp))

type UpdatePass = "catalog" :> (Capture "passId" (Kernel.Types.Id.Id Domain.Types.Pass.Pass) :> ("update" :> (ReqBody ('[JSON]) PassUpdateReq :> Put ('[JSON]) Kernel.Types.APISuccess.APISuccess)))

type DeletePass = "catalog" :> (Capture "passId" (Kernel.Types.Id.Id Domain.Types.Pass.Pass) :> ("delete" :> Delete ('[JSON]) Kernel.Types.APISuccess.APISuccess))

type GetPassCatalog = "catalog" :> (Capture "passId" (Kernel.Types.Id.Id Domain.Types.Pass.Pass) :> ("info" :> Get ('[JSON]) PassCatalogItem))

type ListPassTag = "catalog" :> ("passTag" :> ("list" :> Get ('[JSON]) [PassTagItem]))

type UpsertPassTag = "catalog" :> ("passTag" :> ("upsert" :> (ReqBody ('[JSON]) PassTagUpsertReq :> Post ('[JSON]) Kernel.Types.APISuccess.APISuccess)))

type DeletePassTag = "catalog" :> ("passTag" :> (Capture "tag" Kernel.Prelude.Text :> ("delete" :> Delete ('[JSON]) Kernel.Types.APISuccess.APISuccess)))

type ListPassType =
  "catalog"
    :> ( "passType"
           :> ( "list"
                  :> ( QueryParam "enable" Kernel.Prelude.Bool
                         :> ( QueryParam
                                "passCategoryId"
                                (Kernel.Types.Id.Id Domain.Types.PassCategory.PassCategory)
                                :> Get ('[JSON]) [PassTypeItem]
                            )
                     )
              )
       )

type CreatePassType = "catalog" :> ("passType" :> ("create" :> (ReqBody ('[JSON]) PassTypeCreateReq :> Post ('[JSON]) PassTypeCreateResp)))

type UpdatePassType =
  "catalog"
    :> ( "passType"
           :> ( Capture "passTypeId" (Kernel.Types.Id.Id Domain.Types.PassType.PassType)
                  :> ( "update"
                         :> ( ReqBody ('[JSON]) PassTypeUpdateReq
                                :> Put
                                     ('[JSON])
                                     Kernel.Types.APISuccess.APISuccess
                            )
                     )
              )
       )

type ListPassCategory = "catalog" :> ("passCategory" :> ("list" :> (QueryParam "enable" Kernel.Prelude.Bool :> Get ('[JSON]) [PassCategoryItem])))

type CreatePassCategory = "catalog" :> ("passCategory" :> ("create" :> (ReqBody ('[JSON]) PassCategoryCreateReq :> Post ('[JSON]) PassCategoryCreateResp)))

type UpdatePassCategory =
  "catalog"
    :> ( "passCategory"
           :> ( Capture "passCategoryId" (Kernel.Types.Id.Id Domain.Types.PassCategory.PassCategory)
                  :> ( "update"
                         :> ( ReqBody
                                ('[JSON])
                                PassCategoryUpdateReq
                                :> Put ('[JSON]) Kernel.Types.APISuccess.APISuccess
                            )
                     )
              )
       )

type GetPurchasedPassPaymentTrips =
  "purchasedPassPayment"
    :> ( Capture "purchasedPassPaymentId" (Kernel.Types.Id.Id Domain.Types.PurchasedPassPayment.PurchasedPassPayment)
           :> ( "trips"
                  :> Get
                       ('[JSON])
                       PurchasedPassPaymentTripsResp
              )
       )

type AdjustPurchasedPassPaymentTrips =
  "purchasedPassPayment"
    :> ( Capture
           "purchasedPassPaymentId"
           (Kernel.Types.Id.Id Domain.Types.PurchasedPassPayment.PurchasedPassPayment)
           :> ( "trips"
                  :> ( "adjust"
                         :> ( ReqBody ('[JSON]) PurchasedPassPaymentTripsAdjustReq
                                :> Post
                                     ('[JSON])
                                     PurchasedPassPaymentTripsResp
                            )
                     )
              )
       )

type TerminatePurchasedPassPayment =
  "purchasedPassPayment"
    :> ( Capture
           "purchasedPassPaymentId"
           (Kernel.Types.Id.Id Domain.Types.PurchasedPassPayment.PurchasedPassPayment)
           :> ("terminate" :> (ReqBody ('[JSON]) PurchasedPassPaymentTerminateReq :> Post ('[JSON]) PurchasedPassPaymentTripsResp))
       )

type GetPurchasedPassPaymentHistory =
  "purchasedPassPayment"
    :> ( Capture
           "purchasedPassPaymentId"
           (Kernel.Types.Id.Id Domain.Types.PurchasedPassPayment.PurchasedPassPayment)
           :> ( "history"
                  :> ( QueryParam "limit" Kernel.Prelude.Int
                         :> ( QueryParam "offset" Kernel.Prelude.Int
                                :> Get
                                     ('[JSON])
                                     [EntityChangeLogEntry]
                            )
                     )
              )
       )

type GetPassHistory =
  "catalog"
    :> ( Capture "passId" (Kernel.Types.Id.Id Domain.Types.Pass.Pass)
           :> ( "history"
                  :> ( QueryParam "limit" Kernel.Prelude.Int
                         :> ( QueryParam
                                "offset"
                                Kernel.Prelude.Int
                                :> Get ('[JSON]) [EntityChangeLogEntry]
                            )
                     )
              )
       )

data PassAPIs = PassAPIs
  { getPassCustomerAvailablePasses :: (Kernel.Types.Id.Id Domain.Types.Person.Person -> (Kernel.Prelude.Maybe (Kernel.External.Types.Language) -> EulerHS.Types.EulerClient [API.Types.UI.Pass.PassInfoAPIEntity])),
    getPassCustomerPurchasedPasses :: (Kernel.Types.Id.Id Domain.Types.Person.Person -> (Kernel.Prelude.Maybe (Kernel.External.Types.Language) -> (Kernel.Prelude.Maybe (Domain.Types.PurchasedPass.StatusType) -> EulerHS.Types.EulerClient [API.Types.UI.Pass.PurchasedPassAPIEntity]))),
    getPassCustomerTransactions :: (Kernel.Types.Id.Id Domain.Types.Person.Person -> (Kernel.Prelude.Maybe (Kernel.Prelude.Int) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Int) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Text) -> EulerHS.Types.EulerClient [API.Types.UI.Pass.PurchasedPassTransactionAPIEntity])))),
    postPassCustomerActivateToday :: (Kernel.Types.Id.Id Domain.Types.Person.Person -> (Kernel.Prelude.Int -> (Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.PurchasedPassPayment.PurchasedPassPayment) -> (Kernel.Prelude.Maybe (Data.Time.Day) -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess)))),
    postPassCustomerPassSelect :: (Kernel.Types.Id.Id Domain.Types.Person.Person -> (Kernel.Types.Id.Id Domain.Types.Pass.Pass -> (Kernel.Prelude.Maybe (Kernel.Prelude.Text) -> (PurchasedPassSelectReq -> EulerHS.Types.EulerClient API.Types.UI.Pass.PassSelectionAPIEntity)))),
    getPassCustomerPaymentStatus :: (Kernel.Types.Id.Id Domain.Types.Person.Person -> (Kernel.Types.Id.Id Lib.Payment.Domain.Types.PaymentOrder.PaymentOrder -> (Kernel.Prelude.Maybe (Kernel.Prelude.Text) -> EulerHS.Types.EulerClient Lib.Payment.Domain.Action.PaymentStatusResp))),
    postPassCustomerPassResetDeviceSwitchCount :: (Kernel.Types.Id.Id Domain.Types.Person.Person -> (Kernel.Types.Id.Id Domain.Types.PurchasedPass.PurchasedPass -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess)),
    postPassCustomerPassUpdateProfilePicture ::
      ( Kernel.Types.Id.Id Domain.Types.Person.Person ->
        ( Kernel.Types.Id.Id Domain.Types.PurchasedPass.PurchasedPass ->
          ( ( Data.ByteString.Lazy.ByteString,
              IssueManagement.Common.UI.Issue.IssueMediaUploadReq
            ) ->
            EulerHS.Types.EulerClient IssueManagement.Common.UI.Issue.IssueMediaUploadRes
          )
        )
      ),
    getPassCustomerPassPhoto :: (Kernel.Types.Id.Id Domain.Types.Person.Person -> (Kernel.Types.Id.Id IssueManagement.Domain.Types.MediaFile.MediaFile -> EulerHS.Types.EulerClient Kernel.Prelude.Text)),
    postPassCustomerPassRestore :: (Kernel.Types.Id.Id Domain.Types.Person.Person -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess),
    listPassCatalog :: (Kernel.Prelude.Maybe (Kernel.Prelude.Bool) -> (Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.PassType.PassType) -> EulerHS.Types.EulerClient [PassCatalogItem])),
    createPass :: (PassCreateReq -> EulerHS.Types.EulerClient PassCreateResp),
    updatePass :: (Kernel.Types.Id.Id Domain.Types.Pass.Pass -> (PassUpdateReq -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess)),
    deletePass :: (Kernel.Types.Id.Id Domain.Types.Pass.Pass -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess),
    getPassCatalog :: (Kernel.Types.Id.Id Domain.Types.Pass.Pass -> EulerHS.Types.EulerClient PassCatalogItem),
    listPassTag :: (EulerHS.Types.EulerClient [PassTagItem]),
    upsertPassTag :: (PassTagUpsertReq -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess),
    deletePassTag :: (Kernel.Prelude.Text -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess),
    listPassType :: (Kernel.Prelude.Maybe (Kernel.Prelude.Bool) -> (Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.PassCategory.PassCategory) -> EulerHS.Types.EulerClient [PassTypeItem])),
    createPassType :: (PassTypeCreateReq -> EulerHS.Types.EulerClient PassTypeCreateResp),
    updatePassType :: (Kernel.Types.Id.Id Domain.Types.PassType.PassType -> (PassTypeUpdateReq -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess)),
    listPassCategory :: (Kernel.Prelude.Maybe (Kernel.Prelude.Bool) -> EulerHS.Types.EulerClient [PassCategoryItem]),
    createPassCategory :: (PassCategoryCreateReq -> EulerHS.Types.EulerClient PassCategoryCreateResp),
    updatePassCategory :: (Kernel.Types.Id.Id Domain.Types.PassCategory.PassCategory -> (PassCategoryUpdateReq -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess)),
    getPurchasedPassPaymentTrips :: (Kernel.Types.Id.Id Domain.Types.PurchasedPassPayment.PurchasedPassPayment -> EulerHS.Types.EulerClient PurchasedPassPaymentTripsResp),
    adjustPurchasedPassPaymentTrips :: (Kernel.Types.Id.Id Domain.Types.PurchasedPassPayment.PurchasedPassPayment -> (PurchasedPassPaymentTripsAdjustReq -> EulerHS.Types.EulerClient PurchasedPassPaymentTripsResp)),
    terminatePurchasedPassPayment :: (Kernel.Types.Id.Id Domain.Types.PurchasedPassPayment.PurchasedPassPayment -> (PurchasedPassPaymentTerminateReq -> EulerHS.Types.EulerClient PurchasedPassPaymentTripsResp)),
    getPurchasedPassPaymentHistory :: (Kernel.Types.Id.Id Domain.Types.PurchasedPassPayment.PurchasedPassPayment -> (Kernel.Prelude.Maybe (Kernel.Prelude.Int) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Int) -> EulerHS.Types.EulerClient [EntityChangeLogEntry]))),
    getPassHistory :: (Kernel.Types.Id.Id Domain.Types.Pass.Pass -> (Kernel.Prelude.Maybe (Kernel.Prelude.Int) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Int) -> EulerHS.Types.EulerClient [EntityChangeLogEntry])))
  }

mkPassAPIs :: Client EulerHS.Types.EulerClient API -> PassAPIs
mkPassAPIs passClient = (PassAPIs {..})
  where
    getPassCustomerAvailablePasses :<|> getPassCustomerPurchasedPasses :<|> getPassCustomerTransactions :<|> postPassCustomerActivateToday :<|> postPassCustomerPassSelect :<|> getPassCustomerPaymentStatus :<|> postPassCustomerPassResetDeviceSwitchCount :<|> postPassCustomerPassUpdateProfilePicture :<|> getPassCustomerPassPhoto :<|> postPassCustomerPassRestore :<|> listPassCatalog :<|> createPass :<|> updatePass :<|> deletePass :<|> getPassCatalog :<|> listPassTag :<|> upsertPassTag :<|> deletePassTag :<|> listPassType :<|> createPassType :<|> updatePassType :<|> listPassCategory :<|> createPassCategory :<|> updatePassCategory :<|> getPurchasedPassPaymentTrips :<|> adjustPurchasedPassPaymentTrips :<|> terminatePurchasedPassPayment :<|> getPurchasedPassPaymentHistory :<|> getPassHistory = passClient

data PassUserActionType
  = GET_PASS_CUSTOMER_AVAILABLE_PASSES
  | GET_PASS_CUSTOMER_PURCHASED_PASSES
  | GET_PASS_CUSTOMER_TRANSACTIONS
  | POST_PASS_CUSTOMER_ACTIVATE_TODAY
  | POST_PASS_CUSTOMER_PASS_SELECT
  | GET_PASS_CUSTOMER_PAYMENT_STATUS
  | POST_PASS_CUSTOMER_PASS_RESET_DEVICE_SWITCH_COUNT
  | POST_PASS_CUSTOMER_PASS_UPDATE_PROFILE_PICTURE
  | GET_PASS_CUSTOMER_PASS_PHOTO
  | POST_PASS_CUSTOMER_PASS_RESTORE
  | LIST_PASS_CATALOG
  | CREATE_PASS
  | UPDATE_PASS
  | DELETE_PASS
  | GET_PASS_CATALOG
  | LIST_PASS_TAG
  | UPSERT_PASS_TAG
  | DELETE_PASS_TAG
  | LIST_PASS_TYPE
  | CREATE_PASS_TYPE
  | UPDATE_PASS_TYPE
  | LIST_PASS_CATEGORY
  | CREATE_PASS_CATEGORY
  | UPDATE_PASS_CATEGORY
  | GET_PURCHASED_PASS_PAYMENT_TRIPS
  | ADJUST_PURCHASED_PASS_PAYMENT_TRIPS
  | TERMINATE_PURCHASED_PASS_PAYMENT
  | GET_PURCHASED_PASS_PAYMENT_HISTORY
  | GET_PASS_HISTORY
  deriving stock (Show, Read, Generic, Eq, Ord)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

$(Data.Singletons.TH.genSingletons [(''PassUserActionType)])
