module Storage.Queries.Transformers.MerchantClientConfig where

import qualified Data.Aeson as A
import qualified Data.Text as T
import qualified Domain.Types.MerchantClientConfig as Domain
import Kernel.Prelude
import Kernel.Types.Error
import Kernel.Utils.Common

getConfigJSON :: Domain.ClientServiceConfig -> A.Value
getConfigJSON (Domain.ClientTruecallerServiceConfig truecallerConfig) = toJSON truecallerConfig

getServiceName :: Domain.ClientServiceConfig -> Domain.ClientService
getServiceName (Domain.ClientTruecallerServiceConfig _) = Domain.ClientTruecallerService

mkServiceConfig :: (MonadThrow m, Log m) => A.Value -> Domain.ClientService -> m Domain.ClientServiceConfig
mkServiceConfig configJSON serviceName = either (\err -> throwError $ InternalError ("Unable to decode MerchantClientConfigT.configJSON for serviceName: " <> show serviceName <> " Error:" <> err)) return $ case serviceName of
  Domain.ClientTruecallerService -> Domain.ClientTruecallerServiceConfig <$> eitherValue configJSON
  where
    eitherValue :: FromJSON a => A.Value -> Either Text a
    eitherValue value = case A.fromJSON value of
      A.Success a -> Right a
      A.Error err -> Left $ T.pack err
