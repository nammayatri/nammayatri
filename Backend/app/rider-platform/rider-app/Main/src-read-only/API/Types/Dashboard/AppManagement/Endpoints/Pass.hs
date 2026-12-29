{-# LANGUAGE StandaloneKindSignatures #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Types.Dashboard.AppManagement.Endpoints.Pass where

import qualified "this" API.Types.UI.Pass
import qualified BecknV2.FRFS.Enums
import qualified Data.Aeson
import Data.OpenApi (ToSchema)
import qualified Data.Singletons.TH
import qualified Data.Time
import qualified "this" Domain.Types.DisplayTag
import qualified "this" Domain.Types.Pass
import qualified "this" Domain.Types.PassCategory
import qualified Domain.Types.PassOrganization
import qualified "this" Domain.Types.PassType
import qualified "this" Domain.Types.Person
import qualified "this" Domain.Types.PurchasedPass
import qualified "this" Domain.Types.PurchasedPassPayment
import qualified Domain.Types.TranslationKey
import EulerHS.Prelude hiding (id, state)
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

data DisplayTagItem = DisplayTagItem
  { entityType :: Domain.Types.DisplayTag.DisplayTagEntityType,
    id :: Kernel.Types.Id.Id Domain.Types.DisplayTag.DisplayTag,
    label :: Kernel.Prelude.Text,
    labels :: [DisplayTagLabel],
    style :: Kernel.Prelude.Maybe Domain.Types.DisplayTag.DisplayTagStyle,
    tag :: Kernel.Prelude.Text,
    usedBy :: [DisplayTagUsage]
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data DisplayTagLabel = DisplayTagLabel {label :: Kernel.Prelude.Text, language :: Kernel.External.Types.Language}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets DisplayTagLabel where
  hideSecrets = Kernel.Prelude.identity

data DisplayTagUpsertReq = DisplayTagUpsertReq
  { entityType :: Domain.Types.DisplayTag.DisplayTagEntityType,
    isNew :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    label :: Kernel.Prelude.Text,
    labels :: Kernel.Prelude.Maybe [DisplayTagLabel],
    style :: Kernel.Prelude.Maybe Domain.Types.DisplayTag.DisplayTagStyle,
    tag :: Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets DisplayTagUpsertReq where
  hideSecrets = Kernel.Prelude.identity

data DisplayTagUsage = DisplayTagUsage {code :: Kernel.Prelude.Maybe Kernel.Prelude.Text, enable :: Kernel.Prelude.Bool, entityId :: Kernel.Prelude.Text, name :: Kernel.Prelude.Maybe Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data EntityChangeLogEntry = EntityChangeLogEntry
  { actorId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    actorType :: Kernel.Prelude.Text,
    createdAt :: Kernel.Prelude.UTCTime,
    delta :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    operationId :: Kernel.Prelude.Text,
    operationType :: Kernel.Prelude.Text,
    reason :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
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
    passOrganizationId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.PassOrganization.PassOrganization),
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
    passOrganizationId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.PassOrganization.PassOrganization),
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
    passOrganizationId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.PassOrganization.PassOrganization),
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

type GetPassCustomerAvailablePasses =
  "customer" :> Capture "customerId" (Kernel.Types.Id.Id Domain.Types.Person.Person) :> "availablePasses"
    :> QueryParam
         "language"
         Kernel.External.Types.Language
    :> Get '[JSON] [API.Types.UI.Pass.PassInfoAPIEntity]

type GetPassCustomerPurchasedPasses =
  "customer" :> Capture "customerId" (Kernel.Types.Id.Id Domain.Types.Person.Person) :> "purchasedPasses"
    :> QueryParam
         "language"
         Kernel.External.Types.Language
    :> QueryParam "status" Domain.Types.PurchasedPass.StatusType
    :> Get
         '[JSON]
         [API.Types.UI.Pass.PurchasedPassAPIEntity]

type GetPassCustomerTransactions =
  "customer" :> Capture "customerId" (Kernel.Types.Id.Id Domain.Types.Person.Person) :> "transactions"
    :> QueryParam
         "limit"
         Kernel.Prelude.Int
    :> QueryParam "offset" Kernel.Prelude.Int
    :> QueryParam "status" Kernel.Prelude.Text
    :> Get
         '[JSON]
         [API.Types.UI.Pass.PurchasedPassTransactionAPIEntity]

type PostPassCustomerActivateToday =
  "customer" :> Capture "customerId" (Kernel.Types.Id.Id Domain.Types.Person.Person) :> "activateToday"
    :> Capture
         "passNumber"
         Kernel.Prelude.Int
    :> QueryParam
         "purchasedPassPaymentId"
         (Kernel.Types.Id.Id Domain.Types.PurchasedPassPayment.PurchasedPassPayment)
    :> QueryParam
         "startDay"
         Data.Time.Day
    :> Post
         '[JSON]
         Kernel.Types.APISuccess.APISuccess

type PostPassCustomerPassSelect =
  "customer" :> Capture "customerId" (Kernel.Types.Id.Id Domain.Types.Person.Person) :> "pass"
    :> Capture
         "passId"
         (Kernel.Types.Id.Id Domain.Types.Pass.Pass)
    :> "select"
    :> ReqBody '[JSON] PurchasedPassSelectReq
    :> Post
         '[JSON]
         API.Types.UI.Pass.PassSelectionAPIEntity

type GetPassCustomerPaymentStatus =
  "customer" :> Capture "customerId" (Kernel.Types.Id.Id Domain.Types.Person.Person) :> "payment"
    :> Capture
         "orderId"
         (Kernel.Types.Id.Id Lib.Payment.Domain.Types.PaymentOrder.PaymentOrder)
    :> "status"
    :> Get '[JSON] Lib.Payment.Domain.Action.PaymentStatusResp

type PostPassCustomerPassResetDeviceSwitchCount =
  "customer" :> Capture "customerId" (Kernel.Types.Id.Id Domain.Types.Person.Person) :> "pass"
    :> Capture
         "passId"
         (Kernel.Types.Id.Id Domain.Types.PurchasedPass.PurchasedPass)
    :> "resetDeviceSwitchCount"
    :> Post
         '[JSON]
         Kernel.Types.APISuccess.APISuccess

type PostPassCustomerPassUpdateProfilePicture =
  "customer" :> Capture "customerId" (Kernel.Types.Id.Id Domain.Types.Person.Person) :> "pass"
    :> Capture
         "purchasedPassId"
         (Kernel.Types.Id.Id Domain.Types.PurchasedPass.PurchasedPass)
    :> "updateProfilePicture"
    :> Kernel.ServantMultipart.MultipartForm
         Kernel.ServantMultipart.Tmp
         IssueManagement.Common.UI.Issue.IssueMediaUploadReq
    :> Post
         '[JSON]
         IssueManagement.Common.UI.Issue.IssueMediaUploadRes

type GetPassCustomerPassPhoto =
  "customer" :> Capture "customerId" (Kernel.Types.Id.Id Domain.Types.Person.Person) :> "pass" :> "photo"
    :> Capture
         "mediaId"
         (Kernel.Types.Id.Id IssueManagement.Domain.Types.MediaFile.MediaFile)
    :> Get '[JSON] Kernel.Prelude.Text

type PostPassCustomerPassRestore = "customer" :> Capture "customerId" (Kernel.Types.Id.Id Domain.Types.Person.Person) :> "pass" :> "restore" :> Post '[JSON] Kernel.Types.APISuccess.APISuccess

type ListPassCatalog =
  "catalog" :> "list" :> QueryParam "enable" Kernel.Prelude.Bool :> QueryParam "passTypeId" (Kernel.Types.Id.Id Domain.Types.PassType.PassType)
    :> Get
         '[JSON]
         [PassCatalogItem]

type CreatePass = "catalog" :> "create" :> ReqBody '[JSON] PassCreateReq :> Post '[JSON] PassCreateResp

type UpdatePass = "catalog" :> Capture "passId" (Kernel.Types.Id.Id Domain.Types.Pass.Pass) :> "update" :> ReqBody '[JSON] PassUpdateReq :> Put '[JSON] Kernel.Types.APISuccess.APISuccess

type DeletePass = "catalog" :> Capture "passId" (Kernel.Types.Id.Id Domain.Types.Pass.Pass) :> "delete" :> Delete '[JSON] Kernel.Types.APISuccess.APISuccess

type GetPassCatalog = "catalog" :> Capture "passId" (Kernel.Types.Id.Id Domain.Types.Pass.Pass) :> "info" :> Get '[JSON] PassCatalogItem

type ListDisplayTag = "catalog" :> "displayTag" :> "list" :> MandatoryQueryParam "entityType" Domain.Types.DisplayTag.DisplayTagEntityType :> Get '[JSON] [DisplayTagItem]

type UpsertDisplayTag = "catalog" :> "displayTag" :> "upsert" :> ReqBody '[JSON] DisplayTagUpsertReq :> Post '[JSON] Kernel.Types.APISuccess.APISuccess

type DeleteDisplayTag =
  "catalog" :> "displayTag" :> Capture "displayTagId" (Kernel.Types.Id.Id Domain.Types.DisplayTag.DisplayTag) :> "delete"
    :> Delete
         '[JSON]
         Kernel.Types.APISuccess.APISuccess

type ListPassType =
  "catalog" :> "passType" :> "list" :> QueryParam "enable" Kernel.Prelude.Bool
    :> QueryParam
         "passCategoryId"
         (Kernel.Types.Id.Id Domain.Types.PassCategory.PassCategory)
    :> Get '[JSON] [PassTypeItem]

type CreatePassType = "catalog" :> "passType" :> "create" :> ReqBody '[JSON] PassTypeCreateReq :> Post '[JSON] PassTypeCreateResp

type UpdatePassType =
  "catalog" :> "passType" :> Capture "passTypeId" (Kernel.Types.Id.Id Domain.Types.PassType.PassType) :> "update" :> ReqBody '[JSON] PassTypeUpdateReq
    :> Put
         '[JSON]
         Kernel.Types.APISuccess.APISuccess

type ListPassCategory = "catalog" :> "passCategory" :> "list" :> QueryParam "enable" Kernel.Prelude.Bool :> Get '[JSON] [PassCategoryItem]

type CreatePassCategory = "catalog" :> "passCategory" :> "create" :> ReqBody '[JSON] PassCategoryCreateReq :> Post '[JSON] PassCategoryCreateResp

type UpdatePassCategory =
  "catalog" :> "passCategory" :> Capture "passCategoryId" (Kernel.Types.Id.Id Domain.Types.PassCategory.PassCategory) :> "update"
    :> ReqBody
         '[JSON]
         PassCategoryUpdateReq
    :> Put '[JSON] Kernel.Types.APISuccess.APISuccess

type GetPurchasedPassPaymentTrips =
  "purchasedPassPayment" :> Capture "purchasedPassPaymentId" (Kernel.Types.Id.Id Domain.Types.PurchasedPassPayment.PurchasedPassPayment) :> "trips"
    :> Get
         '[JSON]
         PurchasedPassPaymentTripsResp

type AdjustPurchasedPassPaymentTrips =
  "purchasedPassPayment"
    :> Capture
         "purchasedPassPaymentId"
         (Kernel.Types.Id.Id Domain.Types.PurchasedPassPayment.PurchasedPassPayment)
    :> "trips"
    :> "adjust"
    :> ReqBody '[JSON] PurchasedPassPaymentTripsAdjustReq
    :> Post
         '[JSON]
         PurchasedPassPaymentTripsResp

type TerminatePurchasedPassPayment =
  "purchasedPassPayment"
    :> Capture
         "purchasedPassPaymentId"
         (Kernel.Types.Id.Id Domain.Types.PurchasedPassPayment.PurchasedPassPayment)
    :> "terminate"
    :> ReqBody '[JSON] PurchasedPassPaymentTerminateReq
    :> Post '[JSON] PurchasedPassPaymentTripsResp

type GetPurchasedPassPaymentHistory =
  "purchasedPassPayment"
    :> Capture
         "purchasedPassPaymentId"
         (Kernel.Types.Id.Id Domain.Types.PurchasedPassPayment.PurchasedPassPayment)
    :> "history"
    :> QueryParam "limit" Kernel.Prelude.Int
    :> QueryParam "offset" Kernel.Prelude.Int
    :> Get
         '[JSON]
         [EntityChangeLogEntry]

type GetPassHistory =
  "catalog" :> Capture "passId" (Kernel.Types.Id.Id Domain.Types.Pass.Pass) :> "history" :> QueryParam "limit" Kernel.Prelude.Int
    :> QueryParam
         "offset"
         Kernel.Prelude.Int
    :> Get '[JSON] [EntityChangeLogEntry]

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
  | LIST_DISPLAY_TAG
  | UPSERT_DISPLAY_TAG
  | DELETE_DISPLAY_TAG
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

$(Data.Singletons.TH.genSingletons [''PassUserActionType])
