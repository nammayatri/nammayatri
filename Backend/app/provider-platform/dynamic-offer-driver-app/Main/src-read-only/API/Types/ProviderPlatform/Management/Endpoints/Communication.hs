{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE StandaloneKindSignatures #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Types.ProviderPlatform.Management.Endpoints.Communication where

import qualified Dashboard.Common
import Data.Aeson
import Data.OpenApi (ToSchema)
import qualified Data.Singletons.TH
import qualified Data.Time.Calendar
import EulerHS.Prelude hiding (id, state)
import qualified Kernel.Prelude
import qualified Kernel.Types.APISuccess
import Kernel.Types.Common
import Kernel.Types.HideSecrets
import qualified Kernel.Types.HideSecrets
import qualified Kernel.Types.Id
import Kernel.Utils.TH
import Servant

data CTAButtonReq = CTAButtonReq {label :: Kernel.Prelude.Text, url :: Kernel.Prelude.Text, linkType :: Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets CTAButtonReq where
  hideSecrets = Kernel.Prelude.identity

data CommunicationChannelType
  = CH_PUSH
  | CH_SMS
  | CH_EMAIL
  | CH_WHATSAPP
  | CH_WEB
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema, Kernel.Prelude.ToParamSchema)

instance Kernel.Types.HideSecrets.HideSecrets CommunicationChannelType where
  hideSecrets = Kernel.Prelude.identity

data CommunicationContentTypeEnum
  = CONTENT_TEXT
  | CONTENT_IMAGE
  | CONTENT_VIDEO
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema, Kernel.Prelude.ToParamSchema)

instance Kernel.Types.HideSecrets.HideSecrets CommunicationContentTypeEnum where
  hideSecrets = Kernel.Prelude.identity

data CommunicationDeliveryStatusType
  = DLV_PENDING
  | DLV_SENT
  | DLV_DELIVERED
  | DLV_READ
  | DLV_FAILED
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema, Kernel.Prelude.ToParamSchema)

data CommunicationDomainType
  = COMM_FLEET
  | COMM_RIDE_HAILING
  | COMM_GENERAL
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema, Kernel.Prelude.ToParamSchema)

instance Kernel.Types.HideSecrets.HideSecrets CommunicationDomainType where
  hideSecrets = Kernel.Prelude.identity

data CommunicationInfoResponse = CommunicationInfoResponse
  { id :: Kernel.Types.Id.Id Dashboard.Common.Communication,
    title :: Kernel.Prelude.Text,
    body :: Kernel.Prelude.Text,
    htmlBody :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    msgContentType :: CommunicationContentTypeEnum,
    mediaUrls :: Kernel.Prelude.Maybe [CommunicationMediaFile],
    channels :: [CommunicationChannelType],
    ctaButton :: Kernel.Prelude.Maybe CTAButtonReq,
    variables :: Kernel.Prelude.Maybe [Kernel.Prelude.Text],
    domain :: CommunicationDomainType,
    senderName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    senderRole :: CommunicationRoleType,
    status :: CommunicationStatusType,
    deliverySummary :: Kernel.Prelude.Maybe DeliverySummary,
    createdAt :: Kernel.Prelude.UTCTime,
    updatedAt :: Kernel.Prelude.UTCTime,
    triggerType :: Kernel.Prelude.Maybe CommunicationTriggerType
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data CommunicationListItem = CommunicationListItem
  { id :: Kernel.Types.Id.Id Dashboard.Common.Communication,
    title :: Kernel.Prelude.Text,
    body :: Kernel.Prelude.Text,
    msgContentType :: CommunicationContentTypeEnum,
    channels :: [CommunicationChannelType],
    status :: CommunicationStatusType,
    domain :: CommunicationDomainType,
    senderName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    senderRole :: CommunicationRoleType,
    deliverySummary :: Kernel.Prelude.Maybe DeliverySummary,
    isRead :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    channel :: Kernel.Prelude.Maybe CommunicationChannelType,
    createdAt :: Kernel.Prelude.UTCTime,
    sentAt :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data CommunicationListResponse = CommunicationListResponse {communications :: [CommunicationListItem], summary :: Dashboard.Common.Summary}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data CommunicationListType
  = LIST_SENT
  | LIST_RECEIVED
  | LIST_DRAFT
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema, Kernel.Prelude.ToParamSchema)

data CommunicationMediaFile = CommunicationMediaFile
  { fileId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Dashboard.Common.File),
    url :: Kernel.Prelude.Text,
    fileType :: Kernel.Prelude.Text,
    thumbnailUrl :: Kernel.Prelude.Maybe Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data CommunicationMessageStatus
  = SEND_NOW
  | SAVE_AS_DRAFT
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets CommunicationMessageStatus where
  hideSecrets = Kernel.Prelude.identity

data CommunicationRoleType
  = ROLE_DRIVER
  | ROLE_FLEET_OWNER
  | ROLE_OPERATOR
  | ROLE_ADMIN
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema, Kernel.Prelude.ToParamSchema)

instance Kernel.Types.HideSecrets.HideSecrets CommunicationRoleType where
  hideSecrets = Kernel.Prelude.identity

data CommunicationStatusType
  = CS_DRAFT
  | CS_QUEUED
  | CS_SENDING
  | CS_SENT
  | CS_FAILED
  | CS_SCHEDULED
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema, Kernel.Prelude.ToParamSchema)

data CommunicationTemplateResponse = CommunicationTemplateResponse {templateId :: Kernel.Prelude.Text, messageBody :: Kernel.Prelude.Text, templateName :: Kernel.Prelude.Maybe Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data CommunicationTriggerType
  = MANUAL
  | SYSTEM
  | SCHEDULED
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema, Kernel.Prelude.ToParamSchema)

data CreateCommunicationRequest = CreateCommunicationRequest
  { title :: Kernel.Prelude.Text,
    body :: Kernel.Prelude.Text,
    htmlBody :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    msgContentType :: CommunicationContentTypeEnum,
    mediaFileIds :: Kernel.Prelude.Maybe [Kernel.Types.Id.Id Dashboard.Common.File],
    channels :: [CommunicationChannelType],
    ctaButton :: Kernel.Prelude.Maybe CTAButtonReq,
    variables :: Kernel.Prelude.Maybe [Kernel.Prelude.Text],
    domain :: CommunicationDomainType,
    recipientIds :: Kernel.Prelude.Maybe [Kernel.Prelude.Text],
    selectAll :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    selectAllRoles :: Kernel.Prelude.Maybe [CommunicationRoleType],
    fleetOwnerId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    operatorId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    messageStatus :: CommunicationMessageStatus,
    templateId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    templateName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    senderName :: Kernel.Prelude.Maybe Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data CreateCommunicationRequestT = CreateCommunicationRequestT
  { title :: Kernel.Prelude.Text,
    body :: Kernel.Prelude.Text,
    htmlBody :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    msgContentType :: CommunicationContentTypeEnum,
    mediaFileIds :: Kernel.Prelude.Maybe [Kernel.Types.Id.Id Dashboard.Common.File],
    channels :: [CommunicationChannelType],
    ctaButton :: Kernel.Prelude.Maybe CTAButtonReq,
    variables :: Kernel.Prelude.Maybe [Kernel.Prelude.Text],
    domain :: CommunicationDomainType,
    recipientIds :: Kernel.Prelude.Maybe [Kernel.Prelude.Text],
    selectAll :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    selectAllRoles :: Kernel.Prelude.Maybe [CommunicationRoleType],
    fleetOwnerId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    operatorId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    messageStatus :: CommunicationMessageStatus,
    templateId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    templateName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    senderName :: Kernel.Prelude.Maybe Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON)

instance Kernel.Types.HideSecrets.HideSecrets CreateCommunicationRequest where
  type ReqWithoutSecrets CreateCommunicationRequest = CreateCommunicationRequestT
  hideSecrets (CreateCommunicationRequest {..}) = (CreateCommunicationRequestT {msgContentType = hideSecrets msgContentType, channels = map hideSecrets channels, ctaButton = hideSecrets <$> ctaButton, domain = hideSecrets domain, selectAllRoles = fmap (map hideSecrets) selectAllRoles, messageStatus = hideSecrets messageStatus, ..})

data CreateCommunicationResponse = CreateCommunicationResponse {communicationId :: Kernel.Types.Id.Id Dashboard.Common.Communication, status :: CommunicationStatusType}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data DeliveryStatusItem = DeliveryStatusItem
  { id :: Kernel.Prelude.Text,
    recipientId :: Kernel.Prelude.Text,
    recipientName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    recipientRole :: CommunicationRoleType,
    channel :: CommunicationChannelType,
    status :: CommunicationDeliveryStatusType,
    failureReason :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    deliveredAt :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    readAt :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    createdAt :: Kernel.Prelude.UTCTime
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data DeliveryStatusResponse = DeliveryStatusResponse {deliveries :: [DeliveryStatusItem], summary :: Dashboard.Common.Summary}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data DeliverySummary = DeliverySummary {total :: Kernel.Prelude.Int, sent :: Kernel.Prelude.Int, delivered :: Kernel.Prelude.Int, read :: Kernel.Prelude.Int, failed :: Kernel.Prelude.Int}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data EditCommunicationRequest = EditCommunicationRequest
  { title :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    body :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    htmlBody :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    msgContentType :: Kernel.Prelude.Maybe CommunicationContentTypeEnum,
    mediaFileIds :: Kernel.Prelude.Maybe [Kernel.Types.Id.Id Dashboard.Common.File],
    channels :: Kernel.Prelude.Maybe [CommunicationChannelType],
    ctaButton :: Kernel.Prelude.Maybe CTAButtonReq,
    variables :: Kernel.Prelude.Maybe [Kernel.Prelude.Text]
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data EditCommunicationRequestT = EditCommunicationRequestT
  { title :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    body :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    htmlBody :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    msgContentType :: Kernel.Prelude.Maybe CommunicationContentTypeEnum,
    mediaFileIds :: Kernel.Prelude.Maybe [Kernel.Types.Id.Id Dashboard.Common.File],
    channels :: Kernel.Prelude.Maybe [CommunicationChannelType],
    ctaButton :: Kernel.Prelude.Maybe CTAButtonReq,
    variables :: Kernel.Prelude.Maybe [Kernel.Prelude.Text]
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON)

instance Kernel.Types.HideSecrets.HideSecrets EditCommunicationRequest where
  type ReqWithoutSecrets EditCommunicationRequest = EditCommunicationRequestT
  hideSecrets (EditCommunicationRequest {..}) = (EditCommunicationRequestT {msgContentType = hideSecrets <$> msgContentType, channels = fmap (map hideSecrets) channels, ctaButton = hideSecrets <$> ctaButton, ..})

data RecipientItem = RecipientItem
  { id :: Kernel.Prelude.Text,
    name :: Kernel.Prelude.Text,
    role :: CommunicationRoleType,
    phone :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    mobileCountryCode :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    email :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    fleetOwnerName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    operatorName :: Kernel.Prelude.Maybe Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data RecipientsResponse = RecipientsResponse {recipients :: [RecipientItem], summary :: Dashboard.Common.Summary}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data SendCommunicationRequest = SendCommunicationRequest
  { recipientIds :: Kernel.Prelude.Maybe [Kernel.Prelude.Text],
    selectAll :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    selectAllRoles :: Kernel.Prelude.Maybe [CommunicationRoleType],
    fleetOwnerId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    operatorId :: Kernel.Prelude.Maybe Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data SendCommunicationRequestT = SendCommunicationRequestT
  { recipientIds :: Kernel.Prelude.Maybe [Kernel.Prelude.Text],
    selectAll :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    selectAllRoles :: Kernel.Prelude.Maybe [CommunicationRoleType],
    fleetOwnerId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    operatorId :: Kernel.Prelude.Maybe Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON)

instance Kernel.Types.HideSecrets.HideSecrets SendCommunicationRequest where
  type ReqWithoutSecrets SendCommunicationRequest = SendCommunicationRequestT
  hideSecrets (SendCommunicationRequest {..}) = (SendCommunicationRequestT {selectAllRoles = fmap (map hideSecrets) selectAllRoles, ..})

type PostCommunicationCreate =
  "create" :> MandatoryQueryParam "personId" (Kernel.Types.Id.Id Dashboard.Common.Person) :> ReqBody '[JSON] CreateCommunicationRequest
    :> Post
         '[JSON]
         CreateCommunicationResponse

type GetCommunicationList =
  "list" :> QueryParam "listType" CommunicationListType :> QueryParam "channel" CommunicationChannelType
    :> QueryParam
         "domain"
         CommunicationDomainType
    :> QueryParam "search" Kernel.Prelude.Text
    :> QueryParam "limit" Kernel.Prelude.Int
    :> QueryParam
         "offset"
         Kernel.Prelude.Int
    :> QueryParam
         "fromDate"
         Data.Time.Calendar.Day
    :> QueryParam
         "toDate"
         Data.Time.Calendar.Day
    :> MandatoryQueryParam
         "personId"
         (Kernel.Types.Id.Id Dashboard.Common.Person)
    :> Get
         '[JSON]
         CommunicationListResponse

type GetCommunicationInfo = Capture "communicationId" (Kernel.Types.Id.Id Dashboard.Common.Communication) :> "info" :> Get '[JSON] CommunicationInfoResponse

type PostCommunicationSend =
  Capture "communicationId" (Kernel.Types.Id.Id Dashboard.Common.Communication) :> "send" :> ReqBody '[JSON] SendCommunicationRequest
    :> Post
         '[JSON]
         Kernel.Types.APISuccess.APISuccess

type PutCommunicationEdit =
  Capture "communicationId" (Kernel.Types.Id.Id Dashboard.Common.Communication) :> "edit" :> ReqBody '[JSON] EditCommunicationRequest
    :> Put
         '[JSON]
         Kernel.Types.APISuccess.APISuccess

type DeleteCommunicationDelete = Capture "communicationId" (Kernel.Types.Id.Id Dashboard.Common.Communication) :> "delete" :> Delete '[JSON] Kernel.Types.APISuccess.APISuccess

type GetCommunicationDeliveryStatus =
  Capture "communicationId" (Kernel.Types.Id.Id Dashboard.Common.Communication) :> "deliveryStatus"
    :> QueryParam
         "channel"
         CommunicationChannelType
    :> QueryParam "status" CommunicationDeliveryStatusType
    :> QueryParam "limit" Kernel.Prelude.Int
    :> QueryParam
         "offset"
         Kernel.Prelude.Int
    :> Get
         '[JSON]
         DeliveryStatusResponse

type GetCommunicationRecipients =
  "recipients" :> QueryParam "role" CommunicationRoleType :> QueryParam "fleetOwnerId" Kernel.Prelude.Text
    :> QueryParam
         "operatorId"
         Kernel.Prelude.Text
    :> QueryParam "search" Kernel.Prelude.Text
    :> QueryParam "selectAll" Kernel.Prelude.Bool
    :> QueryParam
         "limit"
         Kernel.Prelude.Int
    :> QueryParam
         "offset"
         Kernel.Prelude.Int
    :> Get
         '[JSON]
         RecipientsResponse

type GetCommunicationTemplate =
  "template" :> MandatoryQueryParam "domain" CommunicationDomainType :> MandatoryQueryParam "channel" CommunicationChannelType
    :> Get
         '[JSON]
         CommunicationTemplateResponse

data CommunicationUserActionType
  = POST_COMMUNICATION_CREATE
  | GET_COMMUNICATION_LIST
  | GET_COMMUNICATION_INFO
  | POST_COMMUNICATION_SEND
  | PUT_COMMUNICATION_EDIT
  | DELETE_COMMUNICATION_DELETE
  | GET_COMMUNICATION_DELIVERY_STATUS
  | GET_COMMUNICATION_RECIPIENTS
  | GET_COMMUNICATION_TEMPLATE
  deriving stock (Show, Read, Generic, Eq, Ord)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

$(mkHttpInstancesForEnum ''CommunicationChannelType)

$(mkHttpInstancesForEnum ''CommunicationContentTypeEnum)

$(mkHttpInstancesForEnum ''CommunicationDeliveryStatusType)

$(mkHttpInstancesForEnum ''CommunicationDomainType)

$(mkHttpInstancesForEnum ''CommunicationListType)

$(mkHttpInstancesForEnum ''CommunicationRoleType)

$(mkHttpInstancesForEnum ''CommunicationStatusType)

$(mkHttpInstancesForEnum ''CommunicationTriggerType)

$(Data.Singletons.TH.genSingletons [''CommunicationUserActionType])
