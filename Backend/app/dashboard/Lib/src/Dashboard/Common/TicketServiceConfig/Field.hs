-- | The fields of a ticket provider's config, read from its kernel type.
--
-- The dashboard form is built from this list, so a field added to or removed
-- from a kernel config type shows up in or drops out of the form with no
-- change in the dashboard or here. A field of a type this module does not know
-- fails to compile until it gets a 'TicketFieldType' instance.
module Dashboard.Common.TicketServiceConfig.Field
  ( TicketFieldKind (..),
    TicketField (..),
    TicketFieldType (..),
    GTicketFields,
    ticketFieldsOf,
  )
where

import qualified Data.Text as T
import GHC.Generics
import Kernel.External.Encryption (Encrypted)
import Kernel.Prelude

-- | How a field is edited. Its JSON is the constructor name.
data TicketFieldKind = TextField | NumberField | BoolField | UrlField | SecretField | ChoiceField
  deriving stock (Show, Eq, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data TicketField = TicketField
  { -- | The field's key in the stored config JSON.
    name :: Text,
    kind :: TicketFieldKind,
    required :: Bool,
    -- | The values a 'ChoiceField' can take; empty for other kinds.
    options :: [Text],
    -- | A secret that is never sent to the provider's URL, so it is kept when the URL moves to another host.
    keepOnHostChange :: Bool
  }
  deriving stock (Show, Eq, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

-- | How a field of type @a@ is edited.
class TicketFieldType a where
  fieldKind :: Proxy a -> TicketFieldKind
  fieldOptions :: Proxy a -> [Text]
  fieldOptions _ = []
  fieldOptional :: Proxy a -> Bool
  fieldOptional _ = False

instance TicketFieldType Text where
  fieldKind _ = TextField

instance TicketFieldType Int where
  fieldKind _ = NumberField

instance TicketFieldType Bool where
  fieldKind _ = BoolField

instance TicketFieldType BaseUrl where
  fieldKind _ = UrlField

-- | Only the encrypted type is a secret. A credential kept as plain 'Text' would
-- be shown as text, so kernel configs must keep credentials as 'EncryptedField'.
instance TicketFieldType (Encrypted Text) where
  fieldKind _ = SecretField

instance TicketFieldType a => TicketFieldType (Maybe a) where
  fieldKind _ = fieldKind (Proxy @a)
  fieldOptions _ = fieldOptions (Proxy @a)
  fieldOptional _ = True

-- | An enum, such as Kapture's flow variant: one of its constructor names, as
-- the generic JSON instances store it.
instance {-# OVERLAPPABLE #-} (Generic a, GChoices (Rep a)) => TicketFieldType a where
  fieldKind _ = ChoiceField
  fieldOptions _ = gChoices (Proxy @(Rep a))

-- | The fields of a single-constructor record, in declaration order.
ticketFieldsOf :: forall cfg. (Generic cfg, GTicketFields (Rep cfg)) => Proxy cfg -> [TicketField]
ticketFieldsOf _ = gTicketFields (Proxy @(Rep cfg))

-- | Stands in for a generic representation value, so its metadata can be read without one.
data MetaOf (m :: Meta) (f :: Type -> Type) p = MetaOf

class GTicketFields (f :: Type -> Type) where
  gTicketFields :: Proxy f -> [TicketField]

instance GTicketFields f => GTicketFields (D1 m f) where
  gTicketFields _ = gTicketFields (Proxy @f)

instance GTicketFields f => GTicketFields (C1 m f) where
  gTicketFields _ = gTicketFields (Proxy @f)

instance (GTicketFields f, GTicketFields g) => GTicketFields (f :*: g) where
  gTicketFields _ = gTicketFields (Proxy @f) <> gTicketFields (Proxy @g)

instance (Selector m, TicketFieldType a) => GTicketFields (S1 m (Rec0 a)) where
  gTicketFields _ =
    [ TicketField
        { name = T.pack $ selName (MetaOf :: MetaOf m (Rec0 a) ()),
          kind = fieldKind (Proxy @a),
          required = not $ fieldOptional (Proxy @a),
          options = fieldOptions (Proxy @a),
          keepOnHostChange = False
        }
    ]

class GChoices (f :: Type -> Type) where
  gChoices :: Proxy f -> [Text]

instance GChoices f => GChoices (D1 m f) where
  gChoices _ = gChoices (Proxy @f)

instance (GChoices f, GChoices g) => GChoices (f :+: g) where
  gChoices _ = gChoices (Proxy @f) <> gChoices (Proxy @g)

instance Constructor m => GChoices (C1 m U1) where
  gChoices _ = [T.pack $ conName (MetaOf :: MetaOf m U1 ())]
