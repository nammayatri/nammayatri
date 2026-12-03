module Utils.Common.CloudRedis (inIssuingCloud) where

import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Hedis
import Kernel.Types.CloudTag (cloudCodeOfId)
import Kernel.Types.Version (cloudTypeFromCode, localCloudType)
import Kernel.Utils.Common

inIssuingCloud :: (MonadFlow m, CacheFlow m r) => Text -> m a -> m a
inIssuingCloud taggedId action =
  case cloudCodeOfId taggedId >>= cloudTypeFromCode of
    Just issuingCloud | Just issuingCloud /= localCloudType -> do
      peers <- asks (.peerHedisClusterEnvs)
      maybe action (\peerEnv -> local (Hedis.withCloudRedisEnv peerEnv) action) (lookup issuingCloud peers)
    _ -> action
