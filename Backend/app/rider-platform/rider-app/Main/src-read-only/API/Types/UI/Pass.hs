{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Types.UI.Pass where

import qualified BecknV2.FRFS.Enums
import qualified Data.Aeson
import qualified Data.Maybe
import Data.OpenApi (ToSchema)
import qualified Data.Text
import qualified Data.Time
import qualified Domain.Types.DisplayTag
import qualified Domain.Types.Pass
import qualified Domain.Types.PassCategory
import qualified Domain.Types.PassDetails
import qualified Domain.Types.PassType
import qualified Domain.Types.PurchasedPass
import qualified Domain.Types.PurchasedPassPayment
import qualified Domain.Types.TranslationKey
import EulerHS.Prelude hiding (id)
import qualified IssueManagement.Domain.Types.MediaFile
import qualified Kernel.External.Payment.Interface
import qualified Kernel.External.Payment.Juspay.Types.CreateOrder
import qualified Kernel.Prelude
import qualified Kernel.Types.Common
import qualified Kernel.Types.Id
import qualified Lib.Payment.Domain.Types.Refunds
import Servant
import qualified SharedLogic.Offer
import Tools.Auth

data FRFSPassDailyTicketStatAPIEntity = FRFSPassDailyTicketStatAPIEntity {date :: Data.Time.Day, fareAmount :: Kernel.Types.Common.HighPrecMoney, savedAmount :: Kernel.Types.Common.HighPrecMoney, ticketCount :: Kernel.Prelude.Int}
  deriving stock (Generic, Show)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data FRFSPassTicketStatisticsResp = FRFSPassTicketStatisticsResp
  { daily :: [FRFSPassDailyTicketStatAPIEntity],
    endDate :: Data.Time.Day,
    purchasedPassPaymentId :: Kernel.Types.Id.Id Domain.Types.PurchasedPassPayment.PurchasedPassPayment,
    startDate :: Data.Time.Day,
    totalFareAmount :: Kernel.Types.Common.HighPrecMoney,
    totalSavedAmount :: Kernel.Types.Common.HighPrecMoney,
    totalTicketCount :: Kernel.Prelude.Int
  }
  deriving stock (Generic, Show)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data FrfsOverrideConfigAPIEntity = FrfsOverrideConfigAPIEntity
  { allowCheaperStopPairs :: Data.Maybe.Maybe Kernel.Prelude.Bool,
    allowRoundTrip :: Data.Maybe.Maybe Kernel.Prelude.Bool,
    breakoffTripCount :: Data.Maybe.Maybe Kernel.Prelude.Int,
    enforceStopPair :: Data.Maybe.Maybe Kernel.Prelude.Bool,
    fixedApplicable :: Data.Maybe.Maybe Kernel.Types.Common.HighPrecMoney,
    maxTicketQuantityPerOverride :: Data.Maybe.Maybe Kernel.Prelude.Int,
    maximumTripCount :: Data.Maybe.Maybe Kernel.Prelude.Int,
    percentageApplicable :: Data.Maybe.Maybe Kernel.Types.Common.HighPrecMoney,
    unlimitedTripCount :: Kernel.Prelude.Bool
  }
  deriving stock (Generic, Show)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data OnePassAPIEntity = OnePassAPIEntity
  { applicableVehicleTypes :: [BecknV2.FRFS.Enums.VehicleCategory],
    availablePoints :: Kernel.Types.Common.HighPrecMoney,
    bonusPercentage :: Data.Maybe.Maybe Kernel.Types.Common.HighPrecMoney,
    grantedPoints :: Kernel.Types.Common.HighPrecMoney,
    maxFarePerTicket :: Data.Maybe.Maybe Kernel.Types.Common.HighPrecMoney,
    maxLegsPerJourney :: Kernel.Prelude.Int,
    maxSavedJourneys :: Kernel.Prelude.Int,
    maxTicketsPerBooking :: Data.Maybe.Maybe Kernel.Prelude.Int,
    savedJourneys :: [SavedJourneyAPIEntity],
    topUpRecommendations :: Data.Maybe.Maybe [Kernel.Types.Common.HighPrecMoney]
  }
  deriving stock (Generic, Show)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data PassAPIEntity = PassAPIEntity
  { amount :: Kernel.Types.Common.HighPrecMoney,
    autoApply :: Kernel.Prelude.Bool,
    benefit :: Data.Maybe.Maybe Domain.Types.Pass.Benefit,
    benefitDescription :: Domain.Types.TranslationKey.TranslatedText,
    code :: Data.Text.Text,
    dayCountRecommendations :: Data.Maybe.Maybe [Kernel.Prelude.Int],
    description :: Data.Maybe.Maybe Domain.Types.TranslationKey.TranslatedText,
    documentsRequired :: [Domain.Types.Pass.PassDocumentType],
    dynamicDayCount :: Data.Maybe.Maybe Kernel.Prelude.Bool,
    eligibility :: Kernel.Prelude.Bool,
    formVerificationConfig :: Data.Maybe.Maybe Data.Aeson.Value,
    frfsCancelLimit :: Data.Maybe.Maybe Kernel.Prelude.Int,
    frfsOverrideConfig :: Data.Maybe.Maybe FrfsOverrideConfigAPIEntity,
    id :: Kernel.Types.Id.Id Domain.Types.Pass.Pass,
    maxDays :: Data.Maybe.Maybe Kernel.Prelude.Int,
    maxFare :: Data.Maybe.Maybe Kernel.Types.Common.HighPrecMoney,
    maxSwitchCount :: Data.Maybe.Maybe Kernel.Prelude.Int,
    maxTrips :: Data.Maybe.Maybe Kernel.Prelude.Int,
    minDaysToSuggestRenewal :: Data.Maybe.Maybe Kernel.Prelude.Int,
    minFare :: Data.Maybe.Maybe Kernel.Types.Common.HighPrecMoney,
    minTripsAllowingOverlap :: Data.Maybe.Maybe Kernel.Prelude.Int,
    name :: Data.Maybe.Maybe Domain.Types.TranslationKey.TranslatedText,
    offer :: Data.Maybe.Maybe SharedLogic.Offer.CumulativeOfferResp,
    originalAmount :: Kernel.Types.Common.HighPrecMoney,
    passTypeId :: Data.Maybe.Maybe (Kernel.Types.Id.Id Domain.Types.PassType.PassType),
    referenceNumber :: Data.Maybe.Maybe Kernel.Prelude.Int,
    routePassConfig :: Data.Maybe.Maybe RoutePassConfigAPIEntity,
    rules :: Data.Maybe.Maybe [PassRuleAPIEntity],
    savings :: Data.Maybe.Maybe Kernel.Types.Common.HighPrecMoney,
    tags :: Data.Maybe.Maybe [PassTagAPIEntity],
    termsUrl :: Data.Maybe.Maybe Data.Text.Text,
    timeOverlappingFrfsBookingsLimit :: Data.Maybe.Maybe Kernel.Prelude.Int,
    topUpRecommendations :: Data.Maybe.Maybe [Kernel.Types.Common.HighPrecMoney],
    vehicleServiceTierType :: [BecknV2.FRFS.Enums.ServiceTierType],
    vehicleType :: BecknV2.FRFS.Enums.VehicleCategory,
    verificationStatus :: Data.Maybe.Maybe Domain.Types.PassDetails.VerificationStatus
  }
  deriving stock (Generic, Show)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data PassCalculateFareReq = PassCalculateFareReq
  { destinationStopCode :: Data.Text.Text,
    roundTrip :: Data.Maybe.Maybe Kernel.Prelude.Bool,
    sourceStopCode :: Data.Text.Text,
    tripCount :: Data.Maybe.Maybe Kernel.Prelude.Int,
    validityDays :: Data.Maybe.Maybe Kernel.Prelude.Int
  }
  deriving stock (Generic, Show)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data PassCalculateFareResp = PassCalculateFareResp
  { amount :: Kernel.Types.Common.HighPrecMoney,
    originalAmount :: Kernel.Types.Common.HighPrecMoney,
    perTripAmount :: Kernel.Types.Common.HighPrecMoney,
    referenceFare :: Kernel.Types.Common.HighPrecMoney,
    serviceTier :: BecknV2.FRFS.Enums.ServiceTierType,
    tripCount :: Kernel.Prelude.Int,
    validityDays :: Data.Maybe.Maybe Kernel.Prelude.Int
  }
  deriving stock (Generic, Show)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data PassCategoryAPIEntity = PassCategoryAPIEntity {description :: Domain.Types.TranslationKey.TranslatedText, id :: Kernel.Types.Id.Id Domain.Types.PassCategory.PassCategory, name :: Domain.Types.TranslationKey.TranslatedText}
  deriving stock (Generic, Show)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data PassDetailsAPIEntity = PassDetailsAPIEntity {category :: PassCategoryAPIEntity, passDetails :: PassAPIEntity, passType :: PassTypeAPIEntity}
  deriving stock (Generic, Show)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data PassInfoAPIEntity = PassInfoAPIEntity {dynamicPasses :: [PassAPIEntity], passCategory :: PassCategoryAPIEntity, passTypes :: [PassTypeAPIEntity], passes :: [PassAPIEntity]}
  deriving stock (Generic, Show)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data PassRuleAPIEntity = PassRuleAPIEntity {description :: Domain.Types.TranslationKey.TranslatedText, key :: Data.Maybe.Maybe Data.Text.Text, title :: Domain.Types.TranslationKey.TranslatedText}
  deriving stock (Generic, Show)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data PassSelectReq = PassSelectReq
  { destinationStopCode :: Data.Maybe.Maybe Data.Text.Text,
    imeiNumber :: Data.Text.Text,
    passPhotoMediaId :: Data.Maybe.Maybe (Kernel.Types.Id.Id IssueManagement.Domain.Types.MediaFile.MediaFile),
    profilePicture :: Data.Maybe.Maybe Data.Text.Text,
    roundTrip :: Data.Maybe.Maybe Kernel.Prelude.Bool,
    sourceStopCode :: Data.Maybe.Maybe Data.Text.Text,
    startDate :: Data.Time.Day,
    topUpAmount :: Data.Maybe.Maybe Kernel.Types.Common.HighPrecMoney,
    tripCount :: Data.Maybe.Maybe Kernel.Prelude.Int,
    validityDays :: Data.Maybe.Maybe Kernel.Prelude.Int
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data PassSelectionAPIEntity = PassSelectionAPIEntity
  { paymentOrder :: Data.Maybe.Maybe Kernel.External.Payment.Juspay.Types.CreateOrder.CreateOrderResp,
    purchasedPassId :: Kernel.Types.Id.Id Domain.Types.PurchasedPass.PurchasedPass
  }
  deriving stock (Generic, Show)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data PassSwitchDeviceIdReq = PassSwitchDeviceIdReq {deviceId :: Data.Maybe.Maybe Data.Text.Text, imeiNumber :: Data.Maybe.Maybe Data.Text.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data PassTagAPIEntity = PassTagAPIEntity
  { backgroundColor :: Data.Maybe.Maybe Data.Text.Text,
    label :: Domain.Types.TranslationKey.TranslatedText,
    style :: Data.Maybe.Maybe Domain.Types.DisplayTag.DisplayTagStyle,
    tag :: Data.Text.Text,
    textColor :: Data.Maybe.Maybe Data.Text.Text
  }
  deriving stock (Generic, Show)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data PassTypeAPIEntity = PassTypeAPIEntity
  { catchline :: Data.Maybe.Maybe Domain.Types.TranslationKey.TranslatedText,
    description :: Data.Maybe.Maybe Domain.Types.TranslationKey.TranslatedText,
    id :: Kernel.Types.Id.Id Domain.Types.PassType.PassType,
    name :: Data.Maybe.Maybe Domain.Types.TranslationKey.TranslatedText,
    passEnum :: Data.Maybe.Maybe Domain.Types.PassType.PassEnum,
    title :: Domain.Types.TranslationKey.TranslatedText
  }
  deriving stock (Generic, Show)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data PassUploadProfilePictureReq = PassUploadProfilePictureReq {imeiNumber :: Data.Text.Text, profilePicture :: Data.Text.Text, purchasedPassId :: Kernel.Types.Id.Id Domain.Types.PurchasedPass.PurchasedPass}
  deriving stock (Generic, Show)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data PassVerifyReq = PassVerifyReq
  { autoActivated :: Data.Maybe.Maybe Kernel.Prelude.Bool,
    currentLat :: Data.Maybe.Maybe Kernel.Prelude.Double,
    currentLon :: Data.Maybe.Maybe Kernel.Prelude.Double,
    stopId :: Data.Maybe.Maybe Data.Text.Text,
    vehicleNumber :: Data.Text.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data PurchasedPassAPIEntity = PurchasedPassAPIEntity
  { availableTripCount :: Data.Maybe.Maybe Kernel.Prelude.Int,
    daysToExpire :: Kernel.Prelude.Int,
    deviceMismatch :: Kernel.Prelude.Bool,
    deviceSwitchAllowed :: Kernel.Prelude.Bool,
    expiryDate :: Data.Time.Day,
    futureRenewals :: [PurchasedPassTransactionAPIEntity],
    id :: Kernel.Types.Id.Id Domain.Types.PurchasedPass.PurchasedPass,
    isAutoVerified :: Kernel.Prelude.Bool,
    isPreferredSourceAndDestinationSet :: Kernel.Prelude.Bool,
    lastVerifiedVehicleNumber :: Data.Maybe.Maybe Data.Text.Text,
    maxPhotoChangeConfigCount :: Data.Maybe.Maybe Kernel.Prelude.Int,
    neverExpires :: Kernel.Prelude.Bool,
    onePass :: Data.Maybe.Maybe OnePassAPIEntity,
    overlappingPasses :: [PurchasedPassTransactionAPIEntity],
    passEntity :: PassDetailsAPIEntity,
    passNumber :: Data.Text.Text,
    passPhotoMediaId :: Data.Maybe.Maybe (Kernel.Types.Id.Id IssueManagement.Domain.Types.MediaFile.MediaFile),
    photoChangedCount :: Data.Maybe.Maybe Kernel.Prelude.Int,
    photoUploadTimeLimit :: Data.Maybe.Maybe Kernel.Prelude.UTCTime,
    profilePicture :: Data.Maybe.Maybe Data.Text.Text,
    purchaseDate :: Data.Time.Day,
    purchasedPassPaymentId :: Data.Maybe.Maybe (Kernel.Types.Id.Id Domain.Types.PurchasedPassPayment.PurchasedPassPayment),
    routePass :: Data.Maybe.Maybe RoutePassAPIEntity,
    startDate :: Data.Time.Day,
    status :: Domain.Types.PurchasedPass.StatusType,
    tripsLeft :: Data.Maybe.Maybe Kernel.Prelude.Int,
    unlimitedTripCount :: Kernel.Prelude.Bool
  }
  deriving stock (Generic, Show)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data PurchasedPassTransactionAPIEntity = PurchasedPassTransactionAPIEntity
  { amount :: Kernel.Types.Common.HighPrecMoney,
    applicableVehicleServiceTiers :: [BecknV2.FRFS.Enums.ServiceTierType],
    availableTripCount :: Data.Maybe.Maybe Kernel.Prelude.Int,
    createdAt :: Kernel.Prelude.UTCTime,
    endDate :: Data.Time.Day,
    frfsOverrideConfig :: Data.Maybe.Maybe FrfsOverrideConfigAPIEntity,
    id :: Kernel.Types.Id.Id Domain.Types.PurchasedPassPayment.PurchasedPassPayment,
    passCode :: Data.Text.Text,
    passId :: Data.Maybe.Maybe (Kernel.Types.Id.Id Domain.Types.Pass.Pass),
    passName :: Data.Maybe.Maybe Domain.Types.TranslationKey.TranslatedText,
    passType :: Data.Maybe.Maybe Domain.Types.PassType.PassEnum,
    purchasedPassPaymentId :: Kernel.Types.Id.Id Domain.Types.PurchasedPassPayment.PurchasedPassPayment,
    refunds :: [RefundAPIEntity],
    routePass :: Data.Maybe.Maybe RoutePassAPIEntity,
    startDate :: Data.Time.Day,
    status :: Domain.Types.PurchasedPass.StatusType,
    unlimitedTripCount :: Kernel.Prelude.Bool,
    validityDays :: Data.Maybe.Maybe Kernel.Prelude.Int
  }
  deriving stock (Generic, Show)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data RefundAPIEntity = RefundAPIEntity
  { amount :: Kernel.Types.Common.HighPrecMoney,
    arn :: Data.Maybe.Maybe Data.Text.Text,
    completedAt :: Data.Maybe.Maybe Kernel.Prelude.UTCTime,
    createdAt :: Kernel.Prelude.UTCTime,
    id :: Kernel.Types.Id.Id Lib.Payment.Domain.Types.Refunds.Refunds,
    status :: Kernel.External.Payment.Interface.RefundStatus,
    updatedAt :: Kernel.Prelude.UTCTime
  }
  deriving stock (Generic, Show)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data RoutePassAPIEntity = RoutePassAPIEntity
  { destinationStopCode :: Data.Maybe.Maybe Data.Text.Text,
    destinationStopName :: Data.Maybe.Maybe Domain.Types.TranslationKey.TranslatedText,
    sourceStopCode :: Data.Maybe.Maybe Data.Text.Text,
    sourceStopName :: Data.Maybe.Maybe Domain.Types.TranslationKey.TranslatedText
  }
  deriving stock (Generic, Show)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data RoutePassConfigAPIEntity = RoutePassConfigAPIEntity
  { allowRoundTripPurchase :: Kernel.Prelude.Bool,
    maximumPurchaseableTripCount :: Kernel.Prelude.Int,
    primaryServiceTier :: BecknV2.FRFS.Enums.ServiceTierType,
    roundTripRecommendations :: [Kernel.Prelude.Int],
    tripCountRecommendations :: [Kernel.Prelude.Int],
    variableTripCount :: Kernel.Prelude.Bool
  }
  deriving stock (Generic, Show)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data SavedJourneyAPIEntity = SavedJourneyAPIEntity {id :: Data.Text.Text, label :: Data.Text.Text, legs :: [SavedJourneyLegAPIEntity]}
  deriving stock (Generic, Show)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data SavedJourneyLegAPIEntity = SavedJourneyLegAPIEntity
  { fromStopCode :: Data.Text.Text,
    fromStopName :: Data.Maybe.Maybe Data.Text.Text,
    sequenceNumber :: Kernel.Prelude.Int,
    toStopCode :: Data.Text.Text,
    toStopName :: Data.Maybe.Maybe Data.Text.Text,
    vehicleType :: BecknV2.FRFS.Enums.VehicleCategory
  }
  deriving stock (Generic, Show)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data SavedJourneyLegReq = SavedJourneyLegReq {fromStopCode :: Data.Text.Text, sequenceNumber :: Kernel.Prelude.Int, toStopCode :: Data.Text.Text, vehicleType :: BecknV2.FRFS.Enums.VehicleCategory}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data SavedJourneyReq = SavedJourneyReq {id :: Data.Text.Text, label :: Data.Text.Text, legs :: [SavedJourneyLegReq]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data SetPassPrefSrcAndDestReq = SetPassPrefSrcAndDestReq {prefDest :: Data.Text.Text, prefSrc :: Data.Text.Text}
  deriving stock (Generic, Show)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data SetSavedJourneysReq = SetSavedJourneysReq {journeys :: [SavedJourneyReq]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)
