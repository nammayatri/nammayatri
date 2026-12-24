{-# LANGUAGE AllowAmbiguousTypes #-}

module Utils.Common.CrossCloudProxy.CloudRoute
  ( CloudIdentifier,
    IdFrom (..),
    IdResolve (..),
    CloudRouteOf,
    cloudRuleFor,
  )
where

import Control.Applicative ((<|>))
import qualified Data.List as L
import qualified Data.Text as T
import GHC.TypeLits (KnownSymbol, Symbol, symbolVal)
import Kernel.Prelude
import Kernel.Types.Version (CloudType (..))
import Kernel.Utils.Monitoring.Prometheus.Servant (SanitizedUrl (..))
import Servant (Capture', HasServer (..), type (:<|>), type (:>))
import Servant.Client (HasClient (..))
import qualified Servant.OpenApi as S
import Utils.Common.CrossCloudProxy.LoginRoutes (WebhookCloudRule (..), WebhookIdSource (..), WebhookResolve (..))

data IdFrom
  = IdInBody [Symbol]
  | IdInQuery Symbol
  | IdInHeader Symbol
  | IdNone

data IdResolve
  = ResolveTagged
  | ResolveTaggedId
  | ResolveTaggedShortId
  | ResolveLookup Symbol
  | ResolveFixedCloud Symbol

data CloudIdentifier (from :: IdFrom) (resolve :: IdResolve)

instance HasServer api ctx => HasServer (CloudIdentifier f r :> api) ctx where
  type ServerT (CloudIdentifier f r :> api) m = ServerT api m
  route _ = route (Proxy @api)
  hoistServerWithContext _ = hoistServerWithContext (Proxy @api)

instance HasClient m api => HasClient m (CloudIdentifier f r :> api) where
  type Client m (CloudIdentifier f r :> api) = Client m api
  clientWithRoute mp _ = clientWithRoute mp (Proxy @api)
  hoistClientMonad mp _ = hoistClientMonad mp (Proxy @api)

instance S.HasOpenApi api => S.HasOpenApi (CloudIdentifier f r :> api) where
  toOpenApi _ = S.toOpenApi (Proxy @api)

instance SanitizedUrl (sub :: Type) => SanitizedUrl (CloudIdentifier f r :> sub) where
  getSanitizedUrl _ = getSanitizedUrl (Proxy :: Proxy sub)

class KnownSymbols (ss :: [Symbol]) where
  symbolVals :: [Text]

instance KnownSymbols '[] where
  symbolVals = []

instance (KnownSymbol s, KnownSymbols ss) => KnownSymbols (s ': ss) where
  symbolVals = T.pack (symbolVal (Proxy @s)) : symbolVals @ss

class KnownIdFrom (f :: IdFrom) where
  idSourceVal :: WebhookIdSource

instance KnownSymbols path => KnownIdFrom ('IdInBody path) where
  idSourceVal = FromBodyField (symbolVals @path)

instance KnownSymbol name => KnownIdFrom ('IdInQuery name) where
  idSourceVal = FromQueryParam (T.pack (symbolVal (Proxy @name)))

instance KnownSymbol name => KnownIdFrom ('IdInHeader name) where
  idSourceVal = FromHeader (T.pack (symbolVal (Proxy @name)))

instance KnownIdFrom 'IdNone where
  idSourceVal = NoIdentifier

class KnownIdResolve (r :: IdResolve) where
  resolveVal :: WebhookResolve

instance KnownIdResolve 'ResolveTagged where
  resolveVal = TaggedAny

instance KnownIdResolve 'ResolveTaggedId where
  resolveVal = TaggedId

instance KnownIdResolve 'ResolveTaggedShortId where
  resolveVal = TaggedShortId

instance KnownSymbol name => KnownIdResolve ('ResolveLookup name) where
  resolveVal = LookupEntity (T.pack (symbolVal (Proxy @name)))

instance KnownSymbol cloud => KnownIdResolve ('ResolveFixedCloud cloud) where
  resolveVal = FixedCloud $ case symbolVal (Proxy @cloud) of
    "AWS" -> AWS
    "GCP" -> GCP
    "NAMMA" -> NAMMA
    _ -> UNAVAILABLE

class PathMatches api where
  pathMatches :: [Text] -> Bool

instance {-# OVERLAPPABLE #-} PathMatches api where
  pathMatches = null

instance (PathMatches a, PathMatches b) => PathMatches (a :<|> b) where
  pathMatches segs = pathMatches @a segs || pathMatches @b segs

instance (KnownSymbol s, PathMatches api) => PathMatches ((s :: Symbol) :> api) where
  pathMatches (x : xs) = x == T.pack (symbolVal (Proxy @s)) && pathMatches @api xs
  pathMatches [] = False

instance PathMatches api => PathMatches (Capture' mods s a :> api) where
  pathMatches (_ : xs) = pathMatches @api xs
  pathMatches [] = False

instance {-# OVERLAPPABLE #-} PathMatches api => PathMatches ((x :: k) :> api) where
  pathMatches = pathMatches @api

class CloudRouteOf api where
  cloudRuleOf :: [Text] -> Maybe WebhookCloudRule

instance {-# OVERLAPPABLE #-} CloudRouteOf api where
  cloudRuleOf _ = Nothing

instance (CloudRouteOf a, CloudRouteOf b) => CloudRouteOf (a :<|> b) where
  cloudRuleOf segs = cloudRuleOf @a segs <|> cloudRuleOf @b segs

instance (KnownSymbol s, CloudRouteOf api) => CloudRouteOf ((s :: Symbol) :> api) where
  cloudRuleOf (x : xs) | x == T.pack (symbolVal (Proxy @s)) = cloudRuleOf @api xs
  cloudRuleOf _ = Nothing

instance CloudRouteOf api => CloudRouteOf (Capture' mods s a :> api) where
  cloudRuleOf (_ : xs) = cloudRuleOf @api xs
  cloudRuleOf [] = Nothing

instance (KnownIdFrom f, KnownIdResolve r, PathMatches api) => CloudRouteOf (CloudIdentifier f r :> api) where
  cloudRuleOf segs
    | pathMatches @api segs = Just (WebhookCloudRule (idSourceVal @f) (resolveVal @r))
    | otherwise = Nothing

instance {-# OVERLAPPABLE #-} CloudRouteOf api => CloudRouteOf ((x :: k) :> api) where
  cloudRuleOf = cloudRuleOf @api

cloudRuleFor :: forall api. CloudRouteOf api => Proxy api -> [Text] -> Maybe WebhookCloudRule
cloudRuleFor _ segs = cloudRuleOf @api (L.dropWhileEnd T.null segs)
