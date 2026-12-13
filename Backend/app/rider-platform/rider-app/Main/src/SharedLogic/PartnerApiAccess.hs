-- | Which rider APIs a partner may call with a token from the partner account link.
--
-- Two limits apply, and a call must pass both:
--   * the partner's: the groups its API_ACCESS PartnerOrgConfig allows (RIDE_BOOKING only
--     when it has none);
--   * the rider's: what they granted on the consent page, written into the token itself
--     ("pal-b-<guid>" booking, "pal-bh-<guid>" booking and history). Editing those letters
--     only makes a token the database does not know, which TokenAuth then rejects.
--
-- Only tokens that start with "pal-" are checked. Every other token (the app's, FRFS
-- partners', dashboards') passes straight through, with no lookup, so existing flows are
-- unchanged.
module SharedLogic.PartnerApiAccess
  ( isPartnerAccountLinkToken,
    mkPartnerAccountLinkToken,
    partnerAllowedGroups,
    partnerApiAccessMiddleware,
  )
where

import qualified Control.Exception as E
import qualified Data.ByteString as BS
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Domain.Types.PartnerOrgConfig as DPOC
import Domain.Types.PartnerOrganization (PartnerOrganization)
import qualified Domain.Types.RegistrationToken as DRT
import Environment
import Kernel.Prelude
import Kernel.Types.Id
import Network.HTTP.Types (Method, status403)
import Network.Wai (Middleware, pathInfo, requestHeaders, requestMethod, responseLBS)
import qualified Storage.CachedQueries.PartnerOrgConfig as CQPOC
import qualified Storage.Queries.RegistrationToken as RegistrationToken

partnerTokenPrefix :: Text
partnerTokenPrefix = "pal-"

isPartnerAccountLinkToken :: Text -> Bool
isPartnerAccountLinkToken = T.isPrefixOf partnerTokenPrefix

-- | A new account-link token carrying the groups the rider granted.
mkPartnerAccountLinkToken :: [DPOC.PartnerApiGroup] -> Text -> Text
mkPartnerAccountLinkToken groups guid =
  partnerTokenPrefix <> (if DPOC.RIDE_HISTORY `elem` groups then "bh" else "b") <> "-" <> guid

-- | The groups the rider granted, read back from the token. Booking is always granted.
grantedGroups :: Text -> Maybe [DPOC.PartnerApiGroup]
grantedGroups token = case T.splitOn "-" <$> T.stripPrefix partnerTokenPrefix token of
  Just ("b" : _) -> Just [DPOC.RIDE_BOOKING]
  Just ("bh" : _) -> Just [DPOC.RIDE_BOOKING, DPOC.RIDE_HISTORY]
  _ -> Nothing

-- | The partner's ceiling. A partner without an API_ACCESS config gets booking only.
partnerAllowedGroups :: Id PartnerOrganization -> Flow [DPOC.PartnerApiGroup]
partnerAllowedGroups orgId =
  CQPOC.findByIdAndCfgType orgId DPOC.API_ACCESS >>= \case
    Nothing -> pure [DPOC.RIDE_BOOKING]
    Just pOrgCfg -> (.allowedGroups) <$> DPOC.getApiAccessConfig pOrgCfg.config

data Segment = Lit Text | AnyId

-- | Paths after the "v2" prefix. RIDE_BOOKING is what a partner needs to book and follow
-- a ride: search, quotes, select, the booking and ride by id, driver location, cancel,
-- place search. RIDE_HISTORY is the rider's booking lists. Anything else is refused.
routes :: [(DPOC.PartnerApiGroup, Method, [Segment])]
routes =
  [ (DPOC.RIDE_BOOKING, "POST", [Lit "maps", Lit "autoComplete"]),
    (DPOC.RIDE_BOOKING, "POST", [Lit "maps", Lit "getPlaceName"]),
    (DPOC.RIDE_BOOKING, "POST", [Lit "rideSearch"]),
    (DPOC.RIDE_BOOKING, "GET", [Lit "rideSearch", AnyId, Lit "results"]),
    (DPOC.RIDE_BOOKING, "POST", [Lit "estimate", AnyId, Lit "select2"]),
    (DPOC.RIDE_BOOKING, "GET", [Lit "estimate", AnyId, Lit "results"]),
    (DPOC.RIDE_BOOKING, "POST", [Lit "estimate", AnyId, Lit "cancelSearch"]),
    -- Not a rider-app route (it answers 404); partners poll it, and expect that 404, not a 403.
    (DPOC.RIDE_BOOKING, "GET", [Lit "rideBooking", Lit "select", AnyId, AnyId, Lit "result"]),
    (DPOC.RIDE_BOOKING, "POST", [Lit "rideBooking", AnyId]),
    (DPOC.RIDE_BOOKING, "GET", [Lit "rideBooking", Lit "v2", AnyId]),
    (DPOC.RIDE_BOOKING, "POST", [Lit "rideBooking", AnyId, Lit "cancel"]),
    (DPOC.RIDE_BOOKING, "GET", [Lit "ride", AnyId, Lit "status"]),
    (DPOC.RIDE_BOOKING, "POST", [Lit "ride", AnyId, Lit "driver", Lit "location"]),
    (DPOC.RIDE_BOOKING, "GET", [Lit "cancellationReason", Lit "list"]),
    (DPOC.RIDE_HISTORY, "GET", [Lit "rideBooking", Lit "list"]),
    (DPOC.RIDE_HISTORY, "GET", [Lit "rideBooking", Lit "listV2"])
  ]

matches :: [Segment] -> [Text] -> Bool
matches pattern path = length pattern == length path && and (zipWith seg pattern path)
  where
    seg (Lit a) b = a == b
    seg AnyId b = not (T.null b)

data Verdict = Allow | Deny | NotAPartnerToken

verdictFor :: Text -> Method -> [Text] -> Flow Verdict
verdictFor token method path = case grantedGroups token of
  -- Not one we minted: TokenAuth will reject it with its usual 401.
  Nothing -> pure NotAPartnerToken
  Just granted ->
    RegistrationToken.findByToken token >>= \case
      -- Unknown, replaced or logged out: let TokenAuth answer 401, so the partner knows to
      -- link again, rather than a 403 that reads as "not allowed".
      Nothing -> pure NotAPartnerToken
      Just (regToken :: DRT.RegistrationToken) -> case regToken.createdViaPartnerOrgId of
        Nothing -> pure Deny
        Just orgId -> do
          ceiling' <- partnerAllowedGroups orgId
          let groups = filter (`elem` ceiling') granted
              allowed = any (\(g, m, p) -> g `elem` groups && m == method && matches p path) routes
          pure $ if allowed then Allow else Deny

-- | Placed in front of the API, like the rate limiter. A failure while checking a partner
-- token refuses that call; it never reaches any other token.
partnerApiAccessMiddleware :: (Flow Verdict -> IO Verdict) -> Middleware
partnerApiAccessMiddleware runFlowIO inner req respond =
  case lookup "token" (requestHeaders req) of
    Just raw | TE.encodeUtf8 partnerTokenPrefix `BS.isPrefixOf` raw ->
      case TE.decodeUtf8' raw of
        Left _ -> respond denied
        Right token -> do
          -- Paths are matched after the "v2" API prefix, wherever a gateway mounts it.
          let path = drop 1 (dropWhile (/= "v2") (pathInfo req))
          verdict <- E.try (runFlowIO (verdictFor token (requestMethod req) path))
          case verdict :: Either E.SomeException Verdict of
            Right Allow -> inner req respond
            Right NotAPartnerToken -> inner req respond
            _ -> respond denied
    _ -> inner req respond
  where
    denied =
      responseLBS
        status403
        [("Content-Type", "application/json")]
        "{\"errorCode\":\"PARTNER_API_NOT_ALLOWED\",\"errorMessage\":\"This partner is not allowed to call this API for this rider.\"}"
