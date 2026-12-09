module Domain.Types.Extra.DisplayTag where

import Data.Aeson
import Kernel.Prelude

data PassTagStyle = PassTagStyle
  { backgroundColor :: Maybe Text,
    textColor :: Maybe Text
  }
  deriving (Show, Eq, Ord, Read, Generic, ToJSON, FromJSON, ToSchema)

data DisplayTagProperties = PassTagProperties PassTagStyle
  deriving (Show, Eq, Ord, Read, Generic, ToSchema)

displayTagPropertiesOptions :: Options
displayTagPropertiesOptions = defaultOptions {tagSingleConstructors = True}

instance ToJSON DisplayTagProperties where
  toJSON = genericToJSON displayTagPropertiesOptions

instance FromJSON DisplayTagProperties where
  parseJSON = genericParseJSON displayTagPropertiesOptions
