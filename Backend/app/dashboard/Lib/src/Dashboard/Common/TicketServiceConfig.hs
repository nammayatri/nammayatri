-- | Dashboard view of the issue ticket providers (Kapture, Zendesk, XyneSpaces)
-- kept in merchant_service_config.
--
-- Those rows hold credentials, so the generic config read APIs refuse to serve
-- them. The types here carry no readable secret out: a response has the saved
-- secrets only in encrypted form. A request sends a secret only to set or replace it.
--
-- A provider's form is not written here: its fields are read from the kernel
-- config type (see "Dashboard.Common.TicketServiceConfig.Field"), so a field
-- added to or removed from that type needs no change here or in the dashboard.
module Dashboard.Common.TicketServiceConfig
  ( TicketField (..),
    TicketFieldKind (..),
    TicketServiceForm (..),
    SavedTicketConfig (..),
    SavedTicketSecret (..),
    TicketServiceConfigs (..),
    TicketServiceConfigUpdateReq (..),
    TicketServiceConfigCopyReq (..),
    mkTicketServiceConfigs,
    buildTicketServiceConfigs,
    getTicketService,
    getSelectableTicketServices,
    hasXyneSosChannel,
    resolveTicketServiceCopy,
    validateTicketServiceSwitch,
    validateKaptureRouting,
  )
where

import Dashboard.Common.TicketServiceConfig.Field
import qualified Data.Aeson as A
import qualified Data.Aeson.Key as AK
import qualified Data.Aeson.KeyMap as KM
import qualified Data.Text as T
import GHC.Generics (Rep)
import Kernel.External.Encryption
import qualified Kernel.External.Ticket.Interface.Types as Ticket
import qualified Kernel.External.Ticket.Kapture.Config as Kapture
import qualified Kernel.External.Ticket.XyneSpaces.Config as XyneSpaces
import qualified Kernel.External.Ticket.Zendesk.Config as Zendesk
import Kernel.Prelude
import qualified Kernel.Types.Beckn.Context as Context
import Kernel.Types.Error
import Kernel.Types.HideSecrets
import Kernel.Utils.Common

---------------------------------------------------------
-- providers --------------------------------------------

-- | A provider the dashboard can edit, and how its kernel config is read and written as JSON.
data TicketProvider = TicketProvider
  { service :: Ticket.IssueTicketService,
    fields :: [TicketField],
    -- | The provider's config among a city's rows, as stored.
    savedObject :: [Ticket.IssueTicketServiceConfig] -> Maybe A.Object,
    decodeConfig :: A.Value -> A.Result Ticket.IssueTicketServiceConfig
  }

-- | In the order the dashboard lists them.
ticketProviders :: [TicketProvider]
ticketProviders =
  [ -- The signing secret only checks inbound webhooks and is never sent to the URL, so it survives a move.
    provider @XyneSpaces.XyneSpacesCfg Ticket.XyneSpaces ["webhookSigningSecret"] Ticket.XyneSpacesConfig (\configs -> [cfg | Ticket.XyneSpacesConfig cfg <- configs]),
    provider @Zendesk.ZendeskCfg Ticket.Zendesk [] Ticket.ZendeskConfig (\configs -> [cfg | Ticket.ZendeskConfig cfg <- configs]),
    provider @Kapture.KaptureCfg Ticket.Kapture [] Ticket.KaptureConfig (\configs -> [cfg | Ticket.KaptureConfig cfg <- configs])
  ]

provider ::
  forall cfg.
  (Generic cfg, GTicketFields (Rep cfg), ToJSON cfg, FromJSON cfg) =>
  Ticket.IssueTicketService ->
  -- | Secrets kept when the URL moves to another host.
  [Text] ->
  (cfg -> Ticket.IssueTicketServiceConfig) ->
  ([Ticket.IssueTicketServiceConfig] -> [cfg]) ->
  TicketProvider
provider ticketService keptOnHostChange wrap select =
  TicketProvider
    { service = ticketService,
      fields =
        [ field {keepOnHostChange = field.name `elem` keptOnHostChange}
          | field <- ticketFieldsOf (Proxy @cfg),
            not (looksLikePlainSecret field)
        ],
      savedObject = \configs -> listToMaybe (select configs) >>= asObject . toJSON,
      decodeConfig = fmap wrap . A.fromJSON
    }

-- | A credential a kernel config keeps as plain text instead of 'EncryptedField'.
-- It is left out of the form, so it is never shown, and a save keeps its value.
looksLikePlainSecret :: TicketField -> Bool
looksLikePlainSecret field =
  field.kind /= SecretField && any (`T.isSuffixOf` T.toLower field.name) ["token", "secret", "password", "key", "auth"]

findProvider :: Ticket.IssueTicketService -> Maybe TicketProvider
findProvider ticketService = find ((== ticketService) . (.service)) ticketProviders

---------------------------------------------------------
-- responses --------------------------------------------

-- | One provider: the fields of its form, and the city's own config for it.
data TicketServiceForm = TicketServiceForm
  { service :: Ticket.IssueTicketService,
    fields :: [TicketField],
    -- | 'Nothing' when the city has no row of its own for the provider.
    saved :: Maybe SavedTicketConfig
  }
  deriving stock (Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data SavedTicketConfig = SavedTicketConfig
  { -- | A JSON object with the value of every field that is not a secret, null when it is not set.
    values :: A.Value,
    -- | The secrets that are saved.
    savedSecrets :: [SavedTicketSecret]
  }
  deriving stock (Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data SavedTicketSecret = SavedTicketSecret
  { name :: Text,
    -- | The secret as stored, never decrypted. 'Nothing' when the stored text is not
    -- encrypted, as in a row edited by hand: that would show the secret itself.
    encrypted :: Maybe Text
  }
  deriving stock (Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

newtype TicketServiceConfigs = TicketServiceConfigs
  { services :: [TicketServiceForm]
  }
  deriving stock (Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

mkTicketServiceConfigs :: [Ticket.IssueTicketServiceConfig] -> TicketServiceConfigs
mkTicketServiceConfigs configs =
  TicketServiceConfigs
    { services =
        [ TicketServiceForm
            { service = ticketProvider.service,
              fields = ticketProvider.fields,
              saved = mkSaved ticketProvider.fields <$> ticketProvider.savedObject configs
            }
          | ticketProvider <- ticketProviders
        ]
    }
  where
    mkSaved formFields stored =
      SavedTicketConfig
        { values = A.Object $ KM.fromList [(fieldKey field, fromMaybe A.Null $ KM.lookup (fieldKey field) stored) | field <- formFields, field.kind /= SecretField],
          savedSecrets = [SavedTicketSecret {name = field.name, encrypted = encryptedText value} | field <- formFields, field.kind == SecretField, Just value <- [lookupSet stored field]]
        }
    -- Passetto stores "version|key id|payload".
    encryptedText = \case
      A.String text | [version, keyId, payload] <- T.splitOn "|" text, not (any T.null [version, keyId, payload]) -> Just text
      _ -> Nothing

---------------------------------------------------------
-- requests ---------------------------------------------

-- | Saves one provider's config.
data TicketServiceConfigUpdateReq = TicketServiceConfigUpdateReq
  { service :: Ticket.IssueTicketService,
    -- | A JSON object of field values. A missing field and a blank secret keep
    -- their saved value; any other blank field is cleared.
    values :: A.Value
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

-- | What the audit trail stores: the same request with every secret dropped.
instance HideSecrets TicketServiceConfigUpdateReq where
  hideSecrets req =
    TicketServiceConfigUpdateReq
      { service = req.service,
        values = maybe A.Null (A.Object . KM.filterWithKey (\key _ -> AK.toText key `elem` shown)) (asObject req.values)
      }
    where
      shown = maybe [] (\ticketProvider -> [field.name | field <- ticketProvider.fields, field.kind /= SecretField]) (findProvider req.service)

-- | Copies one provider's row, credentials included, into the city in the URL.
data TicketServiceConfigCopyReq = TicketServiceConfigCopyReq
  { service :: Ticket.IssueTicketService,
    sourceMerchantShortId :: Text,
    sourceCity :: Context.City,
    overwriteExisting :: Bool
  }
  deriving stock (Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance HideSecrets TicketServiceConfigCopyReq where
  hideSecrets = identity

-- | The configs to store for a request. @saved@ is the city's own rows: fields
-- the request leaves out, blank secrets, and fields the form doesn't show are
-- carried over from there. A non-secret field sent as null or blank is cleared.
buildTicketServiceConfigs ::
  EncFlow m r =>
  [Ticket.IssueTicketServiceConfig] ->
  TicketServiceConfigUpdateReq ->
  m [Ticket.IssueTicketServiceConfig]
buildTicketServiceConfigs saved req = do
  ticketProvider <- findProvider req.service & fromMaybeM (InvalidRequest $ show req.service <> " can't be edited here")
  new <- asObject req.values & fromMaybeM (InvalidRequest "values must be a JSON object")
  let stored = fromMaybe mempty (ticketProvider.savedObject saved)
      moved = movesHost ticketProvider.fields stored new
      setOne config field = (\value -> KM.insert (fieldKey field) value config) <$> fieldValue stored new moved field
  merged <- foldM setOne stored ticketProvider.fields
  -- Decoding checks every value against the kernel type. The row is written
  -- from the decoded config, so keys the type no longer has are dropped.
  case ticketProvider.decodeConfig (A.Object merged) of
    A.Success config -> pure [config]
    A.Error err -> throwError (InvalidRequest $ "Invalid " <> show req.service <> " config: " <> T.pack err)

-- | The value to store for one field.
fieldValue :: EncFlow m r => A.Object -> A.Object -> Bool -> TicketField -> m A.Value
fieldValue stored new moved field = do
  value <- case field.kind of
    SecretField -> case lookupSet new field of
      Just (A.String secret) -> do
        encrypted :: Encrypted Text <- encrypt secret
        pure . Just $ toJSON encrypted
      Just _ -> throwError (InvalidRequest $ field.name <> " must be text")
      Nothing -> do
        -- An operator who cannot read a saved secret could otherwise have it sent to a server of their choice.
        when (moved && not field.keepOnHostChange && isJust (lookupSet stored field)) $
          throwError (InvalidRequest $ "The URL points to a different host: enter " <> field.name <> " again")
        pure $ lookupSet stored field
    _ -> case KM.lookup (fieldKey field) new of
      -- A page opened before a field was added doesn't send it, and must not clear it.
      Nothing -> pure $ lookupSet stored field
      Just _ -> do
        let value = lookupSet new field
        case value of
          Just (A.Number number)
            | field.kind == NumberField && number < 0 ->
              throwError (InvalidRequest $ field.name <> " can't be negative")
          _ -> pure ()
        pure value
  when (field.required && isNothing value) $ throwError (InvalidRequest $ field.name <> " is required")
  pure $ fromMaybe A.Null value

-- | Whether a URL field now points at another host than the saved one, or a URL was added.
movesHost :: [TicketField] -> A.Object -> A.Object -> Bool
movesHost formFields stored new = any moved [field | field <- formFields, field.kind == UrlField]
  where
    moved field = case (urlAt new field, urlAt stored field) of
      (Just next, Just previous) -> host next /= host previous
      (Just _, Nothing) -> True
      _ -> False
    urlAt object field = case lookupSet object field of
      Just (A.String url) -> parseBaseUrl url
      _ -> Nothing
    host url = (baseUrlScheme url, T.toLower (T.pack $ baseUrlHost url), baseUrlPort url)

-- | A field's value, if it is set: text is trimmed, and blank text and null count as not set.
lookupSet :: A.Object -> TicketField -> Maybe A.Value
lookupSet object field =
  KM.lookup (fieldKey field) object >>= \case
    A.Null -> Nothing
    A.String text -> let trimmed = T.strip text in if T.null trimmed then Nothing else Just (A.String trimmed)
    value -> Just value

fieldKey :: TicketField -> AK.Key
fieldKey field = AK.fromText field.name

asObject :: A.Value -> Maybe A.Object
asObject = \case
  A.Object object -> Just object
  _ -> Nothing

---------------------------------------------------------
-- helpers ----------------------------------------------

-- | A new service also has to be added to 'ticketProviders' and to the rider's
-- @findTicketServiceConfigs@, which looks services up by name.
getTicketService :: Ticket.IssueTicketServiceConfig -> Ticket.IssueTicketService
getTicketService = \case
  Ticket.KaptureConfig _ -> Ticket.Kapture
  Ticket.ZendeskConfig _ -> Ticket.Zendesk
  Ticket.XyneSpacesConfig _ -> Ticket.XyneSpaces
  Ticket.RadarXyneSpacesConfig _ -> Ticket.RadarXyneSpaces

-- | The services these configs provide. RadarXyneSpaces is left out: it
-- is the desk behind Control Center's RADAR page, not a provider a city picks.
getSelectableTicketServices :: [Ticket.IssueTicketServiceConfig] -> [Ticket.IssueTicketService]
getSelectableTicketServices = filter (/= Ticket.RadarXyneSpaces) . map getTicketService

-- | Whether XyneSpaces has a channel for SOS tickets. Without one it gets none as
-- the secondary SOS service.
hasXyneSosChannel :: [Ticket.IssueTicketServiceConfig] -> Bool
hasXyneSosChannel configs = or [isJust cfg.sosChannelId | Ticket.XyneSpacesConfig cfg <- configs]

-- | The config a copy should write, given the rows of the source and of the target city.
resolveTicketServiceCopy ::
  MonadFlow m =>
  TicketServiceConfigCopyReq ->
  [Ticket.IssueTicketServiceConfig] ->
  [Ticket.IssueTicketServiceConfig] ->
  m Ticket.IssueTicketServiceConfig
resolveTicketServiceCopy req source target = do
  unless (req.service `elem` getSelectableTicketServices source) $
    throwError (InvalidRequest $ show req.service <> " is not configured in " <> req.sourceMerchantShortId <> " " <> show req.sourceCity)
  when (not req.overwriteExisting && req.service `elem` getSelectableTicketServices target) $
    throwError (InvalidRequest $ show req.service <> " is already configured in this city")
  find ((== req.service) . getTicketService) source
    & fromMaybeM (InvalidRequest $ show req.service <> " is not configured in the source city")

-- | A city may only be switched to a service it has a config for, or its tickets
-- would fail to be created. Services already in use are not re-checked, so an
-- unrelated setting can still be saved.
validateTicketServiceSwitch ::
  MonadFlow m =>
  [Ticket.IssueTicketService] ->
  [Ticket.IssueTicketService] ->
  [Ticket.IssueTicketService] ->
  m ()
validateTicketServiceSwitch available inUse requested =
  forM_ requested $ \service ->
    when (service `notElem` inUse && service `notElem` available) $
      throwError (InvalidRequest $ "Add a " <> show service <> " config before using it in this city")

-- | Kapture tickets are created in a queue with a disposition, so neither can be
-- blank while any ticket goes to Kapture.
validateKaptureRouting :: MonadFlow m => [Ticket.IssueTicketService] -> [(Text, Text)] -> m ()
validateKaptureRouting requested settings =
  when (Ticket.Kapture `elem` requested) $
    forM_ settings $ \(label, value) ->
      when (T.null $ T.strip value) $
        throwError (InvalidRequest $ "Kapture " <> label <> " is required while tickets go to Kapture")
