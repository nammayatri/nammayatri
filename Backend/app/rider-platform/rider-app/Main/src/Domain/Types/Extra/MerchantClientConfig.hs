{-# LANGUAGE ApplicativeDo #-}

module Domain.Types.Extra.MerchantClientConfig where

import Kernel.Prelude
import qualified Text.Show
import Tools.Beam.UtilsTH (mkBeamInstancesForEnum)
import Truecaller.Types (TruecallerClientConfig)

data ClientService
  = ClientTruecallerService
  deriving stock (Eq, Ord, Generic)
  deriving anyclass (FromJSON, ToJSON)

instance Show ClientService where
  show ClientTruecallerService = "Login_Truecaller"

instance Read ClientService where
  readsPrec _ s
    | s == "Login_Truecaller" = [(ClientTruecallerService, "")]
    | otherwise = []

$(mkBeamInstancesForEnum ''ClientService)

data ClientServiceConfig
  = ClientTruecallerServiceConfig TruecallerClientConfig
  deriving (Generic, Eq, Show)

instance FromJSON ClientServiceConfig

instance ToJSON ClientServiceConfig
