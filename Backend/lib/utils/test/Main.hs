module Main (main) where

import Control.Monad (replicateM)
import Data.ByteString (ByteString)
import qualified Data.ByteString.Lazy as LBS
import Data.IORef (IORef, atomicModifyIORef', modifyIORef', newIORef, readIORef, writeIORef)
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import Data.Time.Clock.POSIX (getPOSIXTime)
import qualified EulerHS.Runtime as R
import Kernel.Prelude
import Kernel.Types.Logging (defaultLoggerConfig)
import Kernel.Types.Version (CloudType (..))
import Kernel.Utils.IOLogging (LoggerEnv, prepareLoggerEnv)
import qualified Network.HTTP.Client as Http
import Network.HTTP.Types (RequestHeaders, Status, status200, status429, status502)
import Network.Wai (Application, Request, defaultRequest, pathInfo, rawPathInfo, requestHeaders, requestMethod, responseHeaders, responseLBS, responseStatus, setRequestBodyChunks, strictRequestBody)
import Network.Wai.Handler.Warp (testWithApplication)
import Network.Wai.Internal (ResponseReceived (..))
import Test.Hspec
import Utils.Common.CrossCloudProxy (AuthRoute (..), AuthRouting (..), ForwardSecrets (..), ForwardSigning (..), LoginKind (..), LoginRoutingConfig (..), UnverifiedIdToken (..), appSecretCodeOf, authRouteOf, cloudBaseUrlsFrom, cloudOfAuthId, crossCloudProxyMiddleware, firstCompleteOwner, forwardedClientIpMiddleware, parseForwarderEnabled, parseLoginRoutingConfig, readUnverifiedIdToken, routesLoginForCity, signForward, throttledLogger, verifyForward, xffWithClientIp)
import Utils.Common.RateLimit

main :: IO ()
main = hspec $ do
  pureSpec
  middlewareSpec
  crossCloudSpec
  loginProxySpec

pureSpec :: Spec
pureSpec = do
  describe "clientIpFromXff" $ do
    let nat = ["65.1.235.189", "10.0.0.0/8"]
    it "takes the entry at the given position from the right" $
      clientIpFromXff 3 [] "1.1.1.1, 2.2.2.2, 3.3.3.3, 4.4.4.4" `shouldBe` Just "2.2.2.2"
    it "strips a port" $
      clientIpFromXff 1 [] "1.1.1.1:5555" `shouldBe` Just "1.1.1.1"
    it "keeps IPv6 whole and strips its brackets and port" $ do
      clientIpFromXff 1 [] "2001:db8::1" `shouldBe` Just "2001:db8::1"
      clientIpFromXff 1 [] "[2001:db8::1]" `shouldBe` Just "2001:db8::1"
      clientIpFromXff 1 [] "[2001:db8::1]:443" `shouldBe` Just "2001:db8::1"
    it "returns Nothing when the header has too few entries" $
      clientIpFromXff 3 [] "1.1.1.1, 2.2.2.2" `shouldBe` Nothing
    it "ignores empty entries" $
      clientIpFromXff 2 [] "1.1.1.1,, 2.2.2.2" `shouldBe` Just "1.1.1.1"
    it "resolves the client on the direct load balancer chain" $
      clientIpFromXff 3 nat "152.57.89.201, 136.110.179.139,35.191.57.76" `shouldBe` Just "152.57.89.201"
    it "resolves the client through the nat chain" $
      clientIpFromXff 3 nat "152.58.117.128,10.6.2.152, 65.1.235.189, 136.110.179.139,35.191.69.247" `shouldBe` Just "152.58.117.128"
    it "trusts nothing beyond the load balancer hops when no proxies are configured" $
      clientIpFromXff 3 [] "152.58.117.128,10.6.2.152, 65.1.235.189, 136.110.179.139,35.191.69.247" `shouldBe` Just "65.1.235.189"
    it "skips a configured cidr of internal hops" $
      clientIpFromXff 3 ["10.0.0.0/8"] "152.58.117.128,10.6.2.152, 136.110.179.139,35.191.69.247" `shouldBe` Just "152.58.117.128"
    it "ignores spoofed entries added by the caller on the left" $ do
      clientIpFromXff 3 nat "9.9.9.9, 8.8.8.8, 152.57.89.201, 136.110.179.139,35.191.57.76" `shouldBe` Just "152.57.89.201"
      clientIpFromXff 3 nat "65.1.235.189, 152.57.89.201, 136.110.179.139,35.191.57.76" `shouldBe` Just "152.57.89.201"
    it "falls back to the leftmost entry when every hop is trusted" $
      clientIpFromXff 3 nat "65.1.235.189, 136.110.179.139,35.191.57.76" `shouldBe` Just "65.1.235.189"
    it "keeps an ipv6 client intact" $
      clientIpFromXff 3 nat "2401:4900:1c2a::1, 136.110.179.139,35.191.57.76" `shouldBe` Just "2401:4900:1c2a::1"
  describe "normalizedPath" $ do
    let pathOf segs = normalizedPath defaultRequest {pathInfo = segs}
    it "joins decoded segments" $ pathOf ["v2", "rideSearch"] `shouldBe` "/v2/rideSearch"
    it "drops empty and dot segments" $ do
      pathOf ["v2", "rideSearch", ""] `shouldBe` "/v2/rideSearch"
      pathOf ["", "v2", "", "rideSearch"] `shouldBe` "/v2/rideSearch"
      pathOf ["v2", ".", "rideSearch", "."] `shouldBe` "/v2/rideSearch"
    it "returns the root for an empty path" $ pathOf [] `shouldBe` "/"
  describe "limitWindowSeconds" $ do
    it "prefers seconds" $ limitWindowSeconds (RateLimit 5 (Just 10) (Just 1)) `shouldBe` 10
    it "converts minutes" $ limitWindowSeconds (RateLimit 5 Nothing (Just 2)) `shouldBe` 120
    it "is zero without a window" $ limitWindowSeconds (RateLimit 5 Nothing Nothing) `shouldBe` 0
  describe "ipMatchesEntry" $ do
    it "matches an exact address" $ ipMatchesEntry "10.1.2.3" "10.1.2.3" `shouldBe` True
    it "does not match a different address" $ ipMatchesEntry "10.1.2.4" "10.1.2.3" `shouldBe` False
    it "matches inside a CIDR" $ ipMatchesEntry "10.200.3.4" "10.0.0.0/8" `shouldBe` True
    it "does not match outside a CIDR" $ ipMatchesEntry "11.0.0.1" "10.0.0.0/8" `shouldBe` False
    it "handles /32" $ do
      ipMatchesEntry "1.2.3.4" "1.2.3.4/32" `shouldBe` True
      ipMatchesEntry "1.2.3.5" "1.2.3.4/32" `shouldBe` False
    it "handles /0" $ ipMatchesEntry "8.8.8.8" "0.0.0.0/0" `shouldBe` True
    it "rejects malformed entries" $ do
      ipMatchesEntry "1.2.3.4" "1.2.3.4/33" `shouldBe` False
      ipMatchesEntry "1.2.3.4" "1.2.3/24" `shouldBe` False
      ipMatchesEntry "1.2.3.4" "x/8" `shouldBe` False
      ipMatchesEntry "999.2.3.4" "999.0.0.0/8" `shouldBe` False
  describe "isExcepted" $ do
    let ex = RateLimitExceptions ["65.1.235.189", "10.0.0.0/8"] ["tok-raw", hashToken "tok-hashed"]
    it "exempts a listed ip" $ isExcepted ex (Just "65.1.235.189") Nothing `shouldBe` True
    it "exempts an ip inside a listed cidr" $ isExcepted ex (Just "10.9.9.9") Nothing `shouldBe` True
    it "exempts a listed raw token" $ isExcepted ex Nothing (Just "tok-raw") `shouldBe` True
    it "exempts a token listed by its sha256 hash" $ isExcepted ex Nothing (Just "tok-hashed") `shouldBe` True
    it "exempts when either the ip or the token is listed" $ isExcepted ex (Just "9.9.9.9") (Just "tok-raw") `shouldBe` True
    it "does not exempt unlisted callers" $ isExcepted ex (Just "9.9.9.9") (Just "other") `shouldBe` False
    it "does not exempt when nothing is known" $ isExcepted ex Nothing Nothing `shouldBe` False
  describe "window math" $ do
    it "buckets by window" $ do
      windowBucket 119 60 `shouldBe` 1
      windowBucket 120 60 `shouldBe` 2
    it "computes seconds until the window ends" $ do
      retryAfterSeconds 120 60 `shouldBe` 60
      retryAfterSeconds 179 60 `shouldBe` 1
  describe "compileRules" $ do
    let lim = Just (RateLimit 5 Nothing (Just 1))
        mk n pat i t = RateLimitRule n pat Nothing i t Nothing
    it "accepts a valid rule" $ do
      let (errs, ok) = compileRules [mk "a" ".*/x" lim Nothing]
      errs `shouldBe` []
      length ok `shouldBe` 1
    it "rejects a rule with neither limit" $ do
      let (errs, ok) = compileRules [mk "a" ".*/x" Nothing Nothing]
      length errs `shouldBe` 1
      length ok `shouldBe` 0
    it "rejects non-positive limits" $ do
      fst (compileRules [mk "a" ".*/x" (Just (RateLimit 0 Nothing (Just 1))) Nothing]) `shouldSatisfy` (not . null)
      fst (compileRules [mk "a" ".*/x" Nothing (Just (RateLimit 5 Nothing (Just 0)))]) `shouldSatisfy` (not . null)
      fst (compileRules [mk "a" ".*/x" Nothing (Just (RateLimit 5 Nothing Nothing))]) `shouldSatisfy` (not . null)
    it "accepts a window in seconds" $
      fst (compileRules [mk "a" ".*/x" Nothing (Just (RateLimit 5 (Just 10) Nothing))]) `shouldBe` []
    it "accepts a token only rule and an ip only rule" $ do
      fst (compileRules [mk "t" ".*/x" Nothing lim]) `shouldBe` []
      fst (compileRules [mk "i" ".*/x" lim Nothing]) `shouldBe` []
    it "rejects an invalid regex and keeps the valid rules" $ do
      let (errs, ok) = compileRules [mk "bad" "(" lim Nothing, mk "good" ".*/x" lim Nothing]
      length errs `shouldBe` 1
      map (.rule.name) ok `shouldBe` ["good"]
  describe "matchingRules" $ do
    let rules = snd (compileRules [RateLimitRule "list" ".*/ui/driver/ride/list.*" Nothing (Just (RateLimit 5 Nothing (Just 1))) Nothing Nothing, RateLimitRule "post-only" ".*/confirm" (Just ["POST"]) (Just (RateLimit 5 Nothing (Just 1))) Nothing Nothing])
    it "matches by path regex" $
      map (.rule.name) (matchingRules rules "GET" "/dobpp/ui/driver/ride/list") `shouldBe` ["list"]
    it "respects the method filter" $ do
      map (.rule.name) (matchingRules rules "GET" "/a/confirm") `shouldBe` []
      map (.rule.name) (matchingRules rules "POST" "/a/confirm") `shouldBe` ["post-only"]
    it "returns nothing for unrelated paths" $
      null (matchingRules rules "GET" "/health") `shouldBe` True

data Fixture = Fixture
  { counters :: IORef (Map.Map Text Integer),
    logs :: IORef [Text],
    configs :: IORef (Map.Map Text Text),
    failCounter :: IORef Bool
  }

newFixture :: [(Text, Text)] -> IO Fixture
newFixture cfgs = Fixture <$> newIORef Map.empty <*> newIORef [] <*> newIORef (Map.fromList cfgs) <*> newIORef False

backendOf :: Fixture -> RateLimitBackend
backendOf fx =
  RateLimitBackend
    { fetchConfig = \k -> Map.lookup k <$> readIORef fx.configs,
      incrWithExpire = \key _ -> do
        shouldFail <- readIORef fx.failCounter
        when shouldFail $ ioError (userError "redis down")
        atomicModifyIORef' fx.counters (\m -> let n = Map.findWithDefault 0 key m + 1 in (Map.insert key n m, n)),
      logInfoIO = \l -> modifyIORef' fx.logs (l :),
      logErrorIO = \l -> modifyIORef' fx.logs (l :),
      refreshSeconds = 3600,
      clientIpPositionFromRight = 1
    }

mkRequest :: ByteString -> Maybe ByteString -> Maybe ByteString -> Request
mkRequest path xff tok =
  defaultRequest
    { pathInfo = filter (not . T.null) (T.splitOn "/" (decodeUtf8 path)),
      requestMethod = "GET",
      requestHeaders = maybe [] (\v -> [("x-forwarded-for", v)]) xff <> maybe [] (\v -> [("token", v)]) tok
    }

callWith :: (Application -> Application) -> Request -> IO (Status, Maybe ByteString)
callWith middleware req = do
  out <- newIORef (status200, Nothing)
  let inner _ respond = respond (responseLBS status200 [] "")
      respondTo = writeOut out
  _ <- middleware inner req respondTo
  readIORef out
  where
    writeOut out res = do
      modifyIORef' out (const (responseStatus res, lookup "Retry-After" (responseHeaders res)))
      pure ResponseReceived

rulesJson :: Text
rulesJson =
  "[{\"name\":\"ride_list\",\"pathPattern\":\".*/ui/driver/ride/list.*\",\"ip\":{\"maxRequests\":3,\"windowMinutes\":1},\"token\":{\"maxRequests\":2,\"windowMinutes\":1}}]"

middlewareSpec :: Spec
middlewareSpec = describe "rateLimitMiddleware" $ do
  let path = "/dobpp/ui/driver/ride/list"
      fixtureWithRules extra = newFixture ([("rate_limit_rules", rulesJson)] <> extra)
      runN n mw req = replicateM n (callWith mw req)

  it "allows everything when no rules are configured" $ do
    fx <- newFixture []
    mw <- rateLimitMiddleware (backendOf fx)
    rs <- replicateM 10 (callWith mw (mkRequest path (Just "1.1.1.1") (Just "t")))
    map fst rs `shouldSatisfy` all (== status200)

  it "enforces the token limit with a 429 and Retry-After" $ do
    fx <- fixtureWithRules []
    mw <- rateLimitMiddleware (backendOf fx)
    rs <- runN 3 mw (mkRequest path (Just "1.1.1.1") (Just "tok"))
    map fst rs `shouldBe` [status200, status200, status429]
    (snd (last rs) >>= readMaybe . T.unpack . decodeUtf8) `shouldSatisfy` maybe False (\(n :: Int) -> n >= 1 && n <= 60)

  it "enforces the ip limit independently of tokens" $ do
    fx <- fixtureWithRules []
    mw <- rateLimitMiddleware (backendOf fx)
    rs <- forM [1 .. 4 :: Int] $ \i -> callWith mw (mkRequest path (Just "1.1.1.1") (Just ("tok" <> show i)))
    map fst rs `shouldBe` [status200, status200, status200, status429]

  it "counts different tokens and ips separately" $ do
    fx <- fixtureWithRules []
    mw <- rateLimitMiddleware (backendOf fx)
    a <- runN 2 mw (mkRequest path (Just "1.1.1.1") (Just "tokA"))
    b <- runN 2 mw (mkRequest path (Just "2.2.2.2") (Just "tokB"))
    map fst (a <> b) `shouldSatisfy` all (== status200)

  it "does not rate limit unrelated paths" $ do
    fx <- fixtureWithRules []
    mw <- rateLimitMiddleware (backendOf fx)
    rs <- runN 20 mw (mkRequest "/health" (Just "1.1.1.1") (Just "tok"))
    map fst rs `shouldSatisfy` all (== status200)

  it "applies no rule to an excepted ip and does not count it" $ do
    fx <- fixtureWithRules [("rate_limit_exceptions", "{\"ips\":[\"1.1.1.1\"],\"tokens\":[]}")]
    mw <- rateLimitMiddleware (backendOf fx)
    rs <- runN 20 mw (mkRequest path (Just "1.1.1.1") (Just "tok"))
    map fst rs `shouldSatisfy` all (== status200)
    readIORef fx.counters >>= (`shouldSatisfy` Map.null)

  it "applies no rule to an excepted token even from an unlisted ip" $ do
    fx <- fixtureWithRules [("rate_limit_exceptions", "{\"tokens\":[\"vip\"]}")]
    mw <- rateLimitMiddleware (backendOf fx)
    rs <- runN 20 mw (mkRequest path (Just "5.5.5.5") (Just "vip"))
    map fst rs `shouldSatisfy` all (== status200)

  it "exempts a token listed by hash" $ do
    fx <- fixtureWithRules [("rate_limit_exceptions", "{\"tokens\":[\"" <> hashToken "vip2" <> "\"]}")]
    mw <- rateLimitMiddleware (backendOf fx)
    rs <- runN 20 mw (mkRequest path (Just "5.5.5.5") (Just "vip2"))
    map fst rs `shouldSatisfy` all (== status200)

  it "does not reject in shadow mode but logs the overage" $ do
    let shadowRules = "[{\"name\":\"s\",\"pathPattern\":\".*/ride/list.*\",\"token\":{\"maxRequests\":1,\"windowMinutes\":1},\"shadow\":true}]"
    fx <- newFixture [("rate_limit_rules", shadowRules)]
    mw <- rateLimitMiddleware (backendOf fx)
    rs <- runN 5 mw (mkRequest path (Just "1.1.1.1") (Just "tok"))
    map fst rs `shouldSatisfy` all (== status200)
    logged <- readIORef fx.logs
    length (filter ("Rate limit exceeded" `T.isInfixOf`) logged) `shouldBe` 1

  it "samples the overage log lines" $ do
    let shadowRules = "[{\"name\":\"s\",\"pathPattern\":\".*/ride/list.*\",\"token\":{\"maxRequests\":1,\"windowMinutes\":1},\"shadow\":true}]"
    fx <- newFixture [("rate_limit_rules", shadowRules)]
    mw <- rateLimitMiddleware (backendOf fx)
    _ <- runN 202 mw (mkRequest path (Just "1.1.1.1") (Just "tok"))
    logged <- readIORef fx.logs
    length (filter ("Rate limit exceeded" `T.isInfixOf`) logged) `shouldBe` 3

  it "limits by a window given in seconds" $ do
    let secRules = "[{\"name\":\"s\",\"pathPattern\":\".*/ride/list.*\",\"token\":{\"maxRequests\":2,\"windowSeconds\":30}}]"
    fx <- newFixture [("rate_limit_rules", secRules)]
    mw <- rateLimitMiddleware (backendOf fx)
    rs <- runN 3 mw (mkRequest path (Just "1.1.1.1") (Just "tok"))
    map fst rs `shouldBe` [status200, status200, status429]
    (snd (last rs) >>= readMaybe . T.unpack . decodeUtf8) `shouldSatisfy` maybe False (\(n :: Int) -> n >= 1 && n <= 30)

  it "a token only rule ignores the ip and a rule without ip does not fail the others" $ do
    let mixed = "[{\"name\":\"t\",\"pathPattern\":\".*/ride/list.*\",\"token\":{\"maxRequests\":2,\"windowMinutes\":1}},{\"name\":\"broken\",\"pathPattern\":\".*/ride/list.*\"}]"
    fx <- newFixture [("rate_limit_rules", mixed)]
    mw <- rateLimitMiddleware (backendOf fx)
    sameToken <- forM [1 .. 3 :: Int] $ \i -> callWith mw (mkRequest path (Just ("9.9.9." <> show i)) (Just "tok"))
    map fst sameToken `shouldBe` [status200, status200, status429]
    otherTokens <- forM [1 .. 5 :: Int] $ \i -> callWith mw (mkRequest path (Just "1.1.1.1") (Just ("t" <> show i)))
    map fst otherTokens `shouldSatisfy` all (== status200)
    logged <- readIORef fx.logs
    length (filter ("rule ignored" `T.isInfixOf`) logged) `shouldBe` 1

  it "an ip only rule does not need a token" $ do
    let ipOnly = "[{\"name\":\"i\",\"pathPattern\":\".*/ride/list.*\",\"ip\":{\"maxRequests\":2,\"windowMinutes\":1}}]"
    fx <- newFixture [("rate_limit_rules", ipOnly)]
    mw <- rateLimitMiddleware (backendOf fx)
    rs <- runN 3 mw (mkRequest path (Just "1.1.1.1") Nothing)
    map fst rs `shouldBe` [status200, status200, status429]

  it "cannot be bypassed with trailing slashes, empty or dot segments" $ do
    let anchored = "[{\"name\":\"a\",\"pathPattern\":\"^/v2/rideSearch$\",\"token\":{\"maxRequests\":1,\"windowMinutes\":1}}]"
    fx <- newFixture [("rate_limit_rules", anchored)]
    mw <- rateLimitMiddleware (backendOf fx)
    initial <- callWith mw (mkRequest "/v2/rideSearch" Nothing (Just "tok"))
    fst initial `shouldBe` status200
    forM_ ["/v2/rideSearch/", "//v2//rideSearch", "/v2/rideSearch/."] $ \variant -> do
      r <- callWith mw (mkRequest variant Nothing (Just "tok"))
      fst r `shouldBe` status429

  it "limits each client behind the nat separately and exempts the nat itself" $ do
    fx <- fixtureWithRules [("rate_limit_exceptions", "{\"ips\":[\"65.1.235.189\"]}"), ("rate_limit_trusted_proxies", "[\"65.1.235.189\", \"10.0.0.0/8\"]")]
    mw <- rateLimitMiddleware ((backendOf fx) {clientIpPositionFromRight = 3})
    let viaNat client = client <> ",10.6.2.152, 65.1.235.189, 136.110.179.139,35.191.69.247"
    a <- forM [1 .. 4 :: Int] $ \i -> callWith mw (mkRequest path (Just (viaNat "152.58.1.1")) (Just ("tok" <> show i)))
    map fst a `shouldBe` [status200, status200, status200, status429]
    b <- callWith mw (mkRequest path (Just (viaNat "152.58.1.2")) (Just "tokB"))
    fst b `shouldBe` status200
    own <- replicateM 10 (callWith mw (mkRequest path (Just "65.1.235.189, 136.110.179.139,35.191.69.247") (Just "ownTok")))
    map fst own `shouldSatisfy` all (== status200)

  it "stays open when the trusted proxies row is invalid" $ do
    fx <- fixtureWithRules [("rate_limit_trusted_proxies", "oops")]
    mw <- rateLimitMiddleware (backendOf fx)
    rs <- runN 2 mw (mkRequest path (Just "1.1.1.1") (Just "tok"))
    map fst rs `shouldBe` [status200, status200]

  it "never logs the raw token" $ do
    fx <- fixtureWithRules []
    mw <- rateLimitMiddleware (backendOf fx)
    _ <- runN 5 mw (mkRequest path Nothing (Just "super-secret-token"))
    logged <- readIORef fx.logs
    logged `shouldSatisfy` (not . any (T.isInfixOf "super-secret-token"))
    keys <- Map.keys <$> readIORef fx.counters
    keys `shouldSatisfy` (not . any (T.isInfixOf "super-secret-token"))

  it "fails open when the counter store is down" $ do
    fx <- fixtureWithRules []
    writeIORef' fx.failCounter True
    mw <- rateLimitMiddleware (backendOf fx)
    rs <- runN 10 mw (mkRequest path (Just "1.1.1.1") (Just "tok"))
    map fst rs `shouldSatisfy` all (== status200)

  it "keeps the last good rules when a refresh returns invalid json" $ do
    fx <- fixtureWithRules []
    let backend = (backendOf fx) {refreshSeconds = 0}
    mw <- rateLimitMiddleware backend
    firstRound <- runN 3 mw (mkRequest path (Just "1.1.1.1") (Just "tok"))
    map fst firstRound `shouldBe` [status200, status200, status429]
    modifyIORef' fx.configs (Map.insert "rate_limit_rules" "not json")
    afterChange <- callWith mw (mkRequest path (Just "1.1.1.1") (Just "tok"))
    fst afterChange `shouldBe` status429

  it "picks up a changed rule without any restart" $ do
    fx <- fixtureWithRules []
    let backend = (backendOf fx) {refreshSeconds = 0}
    mw <- rateLimitMiddleware backend
    firstRound <- runN 3 mw (mkRequest path (Just "1.1.1.1") (Just "tok"))
    fst (last firstRound) `shouldBe` status429
    modifyIORef' fx.configs (Map.delete "rate_limit_rules")
    afterChange <- callWith mw (mkRequest path (Just "1.1.1.1") (Just "tok"))
    fst afterChange `shouldBe` status200
  where
    writeIORef' ref v = modifyIORef' ref (const v)

crossCloudSpec :: Spec
crossCloudSpec = do
  describe "authRouteOf" $ do
    let post segments = defaultRequest {requestMethod = "POST", pathInfo = segments}
    it "matches the first call of each routed login" $ do
      authRouteOf (post ["ui", "auth"]) `shouldBe` Just (LoginStart OtpLogin)
      authRouteOf (post ["v2", "auth", "email", "v2"]) `shouldBe` Just (LoginStart EmailOtpLogin)
      authRouteOf (post ["v2", "social", "login"]) `shouldBe` Just (LoginStart SocialLogin)
      authRouteOf (post ["v2", "social", "login", "v2"]) `shouldBe` Just (LoginStart (SocialLoginV2 Nothing Nothing))
      authRouteOf (post ["ui", "auth", "signature"]) `shouldBe` Just (LoginStart SignatureLogin)
      authRouteOf (post ["v2", "auth", "password"]) `shouldBe` Just (LoginStart PasswordLogin)
      authRouteOf (post ["ui", "auth", "attestation", "ios", "key"]) `shouldBe` Just (LoginStart AttestKeyRegistration)
    it "keeps the forwarded IPs and the app's package name of a social login" $
      authRouteOf ((post ["v2", "social", "login", "v2"]) {requestHeaders = [("x-forwarded-for", "1.2.3.4"), ("x-package", "in.juspay.nammayatri")]}) `shouldBe` Just (LoginStart (SocialLoginV2 (Just "1.2.3.4") (Just "in.juspay.nammayatri")))
    it "matches verify with its auth id" $ authRouteOf (post ["v2", "auth", "abc", "verify"]) `shouldBe` Just (AuthById "abc")
    it "matches resend with its auth id" $ authRouteOf (post ["ui", "auth", "otp", "abc", "resend"]) `shouldBe` Just (AuthById "abc")
    it "matches get-token, routed by the code in its body" $ authRouteOf (post ["ui", "auth", "get-token"]) `shouldBe` Just ByTempAppCode
    it "reads the code from a get-token body" $ do
      appSecretCodeOf "{\"appSecretCode\":\"c0de\"}" `shouldBe` Just "c0de"
      appSecretCodeOf "{}" `shouldBe` Nothing
      appSecretCodeOf "not json" `shouldBe` Nothing
    it "matches email OTP verify with its auth id" $ authRouteOf (post ["v2", "auth", "email", "abc", "verify", "v2"]) `shouldBe` Just (AuthById "abc")
    it "ignores other auth paths" $ do
      authRouteOf (post ["v2", "auth", "generate-temp-app-code"]) `shouldBe` Nothing
      authRouteOf (post ["v2", "auth", "attestation", "challenge"]) `shouldBe` Nothing
      authRouteOf (post ["v2", "social", "link"]) `shouldBe` Nothing
    it "ignores non-POST requests" $
      authRouteOf ((post ["ui", "auth"]) {requestMethod = "GET"}) `shouldBe` Nothing

  describe "readUnverifiedIdToken" $ do
    -- An unsigned test token from its base64url header and claims (made-up values),
    -- with a dummy signature; joined here so no whole token sits in the source.
    let fakeIdToken header claims = T.intercalate "." [header, claims, "c2lnbmF0dXJl"]
    it "reads the subject and email claims, booleans as Google and Apple send them" $
      readUnverifiedIdToken (fakeIdToken "eyJhbGciOiJSUzI1NiIsInR5cCI6IkpXVCIsImtpZCI6ImsxIn0" "eyJzdWIiOiJzdWJqZWN0LTEiLCJlbWFpbCI6InJpZGVyQGV4YW1wbGUuY29tIiwiZW1haWxfdmVyaWZpZWQiOiJ0cnVlIiwiaXNfcHJpdmF0ZV9lbWFpbCI6ZmFsc2V9")
        `shouldBe` Just (UnverifiedIdToken "subject-1" (Just "rider@example.com") True False)
    it "is Nothing for a token without a subject" $
      readUnverifiedIdToken (fakeIdToken "eyJhbGciOiJSUzI1NiIsInR5cCI6IkpXVCJ9" "eyJlbWFpbCI6InJpZGVyQGV4YW1wbGUuY29tIn0") `shouldBe` Nothing
    it "is Nothing for a malformed token" $ readUnverifiedIdToken "not-a-token" `shouldBe` Nothing
  describe "cloudOfAuthId" $ do
    it "reads the cloud tag of a generated id" $ do
      cloudOfAuthId "8b26296a-19ee-4c7a-9f21-7d4e5f6a8b90" `shouldBe` Just AWS
      cloudOfAuthId "8b26296a-19ee-4c7a-9f21-7d4e5f6a8b91" `shouldBe` Just GCP
      cloudOfAuthId "8b26296a-19ee-4c7a-9f21-7d4e5f6a8b92" `shouldBe` Just NAMMA
    it "returns Nothing for an untagged or non-guid id" $ do
      cloudOfAuthId "8b26296a-19ee-4c7a-9f21-7d4e5f6a8b9f" `shouldBe` Nothing
      cloudOfAuthId "business-email" `shouldBe` Nothing

  describe "cloudBaseUrlsFrom" $
    it "keeps the first complete row per cloud and skips incomplete or unavailable ones" $ do
      gcp <- parseBaseUrl "https://gcp.example.com/dobpp"
      aws <- parseBaseUrl "https://aws.example.com/dobpp"
      other <- parseBaseUrl "https://other.example/dobpp"
      cloudBaseUrlsFrom
        [ (Just GCP, Just gcp),
          (Just AWS, Nothing),
          (Nothing, Just other),
          (Just AWS, Just aws),
          (Just GCP, Just other),
          (Just UNAVAILABLE, Just other)
        ]
        `shouldBe` [(GCP, gcp), (AWS, aws)]

  describe "firstCompleteOwner" $ do
    it "takes the first row with both a cloud and a URL" $ do
      gcp <- parseBaseUrl "https://gcp.example.com/dobpp"
      aws <- parseBaseUrl "https://aws.example.com/dobpp"
      firstCompleteOwner [pure (Just GCP, Nothing), pure (Just AWS, Just aws), pure (Just GCP, Just gcp)] >>= (`shouldBe` Just (AWS, aws))
    it "doesn't look up the merchant row when the city row is complete" $ do
      aws <- parseBaseUrl "https://aws.example.com/dobpp"
      merchantLookups <- newIORef (0 :: Int)
      owner <- firstCompleteOwner [pure (Just AWS, Just aws), modifyIORef' merchantLookups (+ 1) >> pure (Nothing, Nothing)]
      owner `shouldBe` Just (AWS, aws)
      readIORef merchantLookups >>= (`shouldBe` 0)
    it "is Nothing when no row is complete" $
      firstCompleteOwner [pure (Just AWS, Nothing), pure (Nothing, Nothing)] >>= (`shouldBe` Nothing)

  describe "login routing config" $ do
    it "reads the switch and the city list" $
      parseLoginRoutingConfig "{\"enabled\": true, \"merchantOperatingCityIds\": [\"moc-1\"]}" `shouldBe` Right (LoginRoutingConfig True ["moc-1"])
    it "is off with no fields" $
      parseLoginRoutingConfig "{}" `shouldBe` Right (LoginRoutingConfig False [])
    it "rejects a value that is not an object" $
      parseLoginRoutingConfig "true" `shouldSatisfy` either (const True) (const False)
    it "routes every city when no city is listed" $
      routesLoginForCity (LoginRoutingConfig True []) "moc-1" `shouldBe` True
    it "routes only the listed cities" $ do
      routesLoginForCity (LoginRoutingConfig True ["moc-1"]) "moc-1" `shouldBe` True
      routesLoginForCity (LoginRoutingConfig True ["moc-1"]) "moc-2" `shouldBe` False
    it "routes nothing when switched off" $
      routesLoginForCity (LoginRoutingConfig False []) "moc-1" `shouldBe` False

  describe "signed forwards" $ do
    let secrets = ForwardSecrets (Just "current-secret") (Just "previous-secret")
        signedAt = "1700000000"
    it "accepts a forward signed with the current or the previous secret" $ do
      verifyForward secrets 1700000000 "AWS" "1.2.3.4" signedAt (signForward "current-secret" "AWS" "1.2.3.4" signedAt) `shouldBe` True
      verifyForward secrets 1700000030 "AWS" "1.2.3.4" signedAt (signForward "previous-secret" "AWS" "1.2.3.4" signedAt) `shouldBe` True
    it "rejects another secret, a changed IP or cloud, and a stale timestamp" $ do
      let signed = signForward "current-secret" "AWS" "1.2.3.4" signedAt
      verifyForward secrets 1700000000 "AWS" "1.2.3.4" signedAt (signForward "other-secret" "AWS" "1.2.3.4" signedAt) `shouldBe` False
      verifyForward secrets 1700000000 "AWS" "5.6.7.8" signedAt signed `shouldBe` False
      verifyForward secrets 1700000000 "GCP" "1.2.3.4" signedAt signed `shouldBe` False
      verifyForward secrets 1700000061 "AWS" "1.2.3.4" signedAt signed `shouldBe` False
    it "rejects every forward when no secret is set" $
      verifyForward (ForwardSecrets Nothing Nothing) 1700000000 "AWS" "1.2.3.4" signedAt (signForward "current-secret" "AWS" "1.2.3.4" signedAt) `shouldBe` False
    it "puts the signed client where this cloud reads it, before this cloud's own hops" $ do
      let xff = xffWithClientIp 3 "1.2.3.4" (Just "9.9.9.9, 1.2.3.4, 10.0.0.1, 3.3.3.3, 10.1.0.1, 10.1.0.2")
      xff `shouldBe` "1.2.3.4, 10.1.0.1, 10.1.0.2"
      clientIpFromXff 3 [] xff `shouldBe` Just "1.2.3.4"
    it "rewrites X-Forwarded-For for a validly signed forward and drops the signing headers" $ do
      now :: Int <- floor <$> getPOSIXTime
      let forwardedAt = show now :: Text
          req =
            defaultRequest
              { requestHeaders =
                  [ ("x-forwarded-for", "9.9.9.9, 1.2.3.4, 3.3.3.3, 10.1.0.1, 10.1.0.2"),
                    ("x-ny-forwarded-from", "AWS"),
                    ("x-ny-client-ip", "1.2.3.4"),
                    ("x-ny-forwarded-at", encodeUtf8 forwardedAt),
                    ("x-ny-forward-signature", encodeUtf8 (signForward "current-secret" "AWS" "1.2.3.4" forwardedAt))
                  ]
              }
      seen <- headersSeenBehind (forwardedClientIpMiddleware (ForwardSigning secrets 3) (\_ -> pure ())) req
      lookup "x-forwarded-for" seen `shouldBe` Just "1.2.3.4, 10.1.0.1, 10.1.0.2"
      lookup "x-ny-client-ip" seen `shouldBe` Nothing
      lookup "x-ny-forward-signature" seen `shouldBe` Nothing
      lookup "x-ny-forwarded-from" seen `shouldBe` Just "AWS"
    it "leaves X-Forwarded-For alone and logs when the signature is wrong" $ do
      logged <- newIORef []
      let req =
            defaultRequest
              { requestHeaders =
                  [ ("x-forwarded-for", "1.1.1.1, 3.3.3.3, 10.1.0.1, 10.1.0.2"),
                    ("x-ny-forwarded-from", "AWS"),
                    ("x-ny-client-ip", "6.6.6.6"),
                    ("x-ny-forwarded-at", "1"),
                    ("x-ny-forward-signature", "forged")
                  ]
              }
      seen <- headersSeenBehind (forwardedClientIpMiddleware (ForwardSigning secrets 3) (\msg -> modifyIORef' logged (msg :))) req
      lookup "x-forwarded-for" seen `shouldBe` Just "1.1.1.1, 3.3.3.3, 10.1.0.1, 10.1.0.2"
      lookup "x-ny-client-ip" seen `shouldBe` Nothing
      failures <- readIORef logged
      length failures `shouldBe` 1
    it "refuses a login forwarded with a wrong signature instead of serving it with the forwarding cloud's IP" $ do
      appCalled <- newIORef False
      status <- newIORef Nothing
      let req =
            defaultRequest
              { requestMethod = "POST",
                pathInfo = ["v2", "auth"],
                requestHeaders =
                  [ ("x-forwarded-for", "1.1.1.1, 3.3.3.3, 10.1.0.1, 10.1.0.2"),
                    ("x-ny-forwarded-from", "AWS"),
                    ("x-ny-client-ip", "6.6.6.6"),
                    ("x-ny-forwarded-at", "1"),
                    ("x-ny-forward-signature", "forged")
                  ]
              }
          inner _ respond = writeIORef appCalled True >> respond (responseLBS status200 [] "")
      _ <- forwardedClientIpMiddleware (ForwardSigning secrets 3) (\_ -> pure ()) inner req (\res -> writeIORef status (Just (responseStatus res)) >> pure ResponseReceived)
      readIORef appCalled >>= (`shouldBe` False)
      readIORef status >>= (`shouldBe` Just status502)
    it "a throttled logger writes the first failure and holds back the rest" $ do
      logged <- newIORef []
      logFailure <- throttledLogger (\msg -> modifyIORef' logged (msg :))
      mapM_ logFailure ["first", "second", "third"]
      readIORef logged >>= (`shouldBe` ["first"])
    it "passes a request without signing headers through untouched" $ do
      let req = mkRequest "/v2/auth" (Just "1.1.1.1, 10.1.0.1, 10.1.0.2") Nothing
      seen <- headersSeenBehind (forwardedClientIpMiddleware (ForwardSigning secrets 3) (\_ -> pure ())) req
      seen `shouldBe` requestHeaders req

-- | The request headers the app behind a middleware sees.
headersSeenBehind :: (Application -> Application) -> Request -> IO RequestHeaders
headersSeenBehind middleware req = do
  seen <- newIORef []
  let inner innerReq respond = modifyIORef' seen (const (requestHeaders innerReq)) >> respond (responseLBS status200 [] "")
  _ <- middleware inner req (\_ -> pure ResponseReceived)
  readIORef seen

-- | The cross-cloud proxy's login path, on an AWS pod with the rider UI prefix @v2@.
loginProxySpec :: Spec
loginProxySpec = describe "crossCloudProxyMiddleware, logins without a token" $ do
  let routingOn = "{\"enabled\": true}"
      secret = Just "current-secret"
      clientXff = Just "1.1.1.1, 10.0.0.1, 10.0.0.2"
      -- Two chunks, so a buffered body must keep both.
      loginBody = LBS.fromChunks ["{\"mobileNumber\":", "\"<mobile-number>\"}"]
      otpBody = "{\"otp\":\"<otp>\"}"
      gcpTaggedId = "8b26296a-19ee-4c7a-9f21-7d4e5f6a8b91"
      awsTaggedId = "8b26296a-19ee-4c7a-9f21-7d4e5f6a8b90"
  it "serves a login here, without looking up its city, while routing is off" $ do
    outcome <- throughLoginProxy "{\"enabled\": false}" secret =<< postWithBody ["v2", "auth"] clientXff loginBody
    outcome.servedHere `shouldBe` Just loginBody
    outcome.cityLookups `shouldBe` []
    outcome.reachedGcp `shouldBe` Nothing
  it "serves a login here while this cloud has no signing secret" $ do
    outcome <- throughLoginProxy routingOn Nothing =<< postWithBody ["v2", "auth"] clientXff loginBody
    outcome.servedHere `shouldBe` Just loginBody
    outcome.cityLookups `shouldBe` []
    outcome.reachedGcp `shouldBe` Nothing
  it "forwards a login for a city on another cloud, with its body and a signed client IP" $ do
    outcome <- throughLoginProxy routingOn secret =<< postWithBody ["v2", "auth"] clientXff loginBody
    outcome.cityLookups `shouldBe` [loginBody]
    outcome.servedHere `shouldBe` Nothing
    case outcome.reachedGcp of
      Nothing -> expectationFailure "the login did not reach GCP"
      Just (gcpPath, gcpHeaders, gcpBody) -> do
        gcpPath `shouldBe` "/v2/auth"
        gcpBody `shouldBe` loginBody
        lookup "x-ny-forwarded-from" gcpHeaders `shouldBe` Just "AWS"
        lookup "x-ny-client-ip" gcpHeaders `shouldBe` Just "1.1.1.1"
        now :: Int <- floor <$> getPOSIXTime
        let headerText headerName = maybe "" decodeUtf8 (lookup headerName gcpHeaders)
        verifyForward (ForwardSecrets secret Nothing) now "AWS" "1.1.1.1" (headerText "x-ny-forwarded-at") (headerText "x-ny-forward-signature") `shouldBe` True
  it "serves a login here, with its body intact after the city lookup, when its city isn't routed" $ do
    outcome <- throughLoginProxy "{\"enabled\": true, \"merchantOperatingCityIds\": [\"moc-2\"]}" secret =<< postWithBody ["v2", "auth"] clientXff loginBody
    outcome.cityLookups `shouldBe` [loginBody]
    outcome.servedHere `shouldBe` Just loginBody
    outcome.reachedGcp `shouldBe` Nothing
  it "serves a login here when the client IP can't be read, rather than forward it unsigned" $ do
    outcome <- throughLoginProxy routingOn secret =<< postWithBody ["v2", "auth"] Nothing loginBody
    outcome.servedHere `shouldBe` Just loginBody
    outcome.reachedGcp `shouldBe` Nothing
  it "forwards verify to the cloud tagged on its auth id" $ do
    outcome <- throughLoginProxy routingOn secret =<< postWithBody ["v2", "auth", gcpTaggedId, "verify"] clientXff otpBody
    outcome.cityLookups `shouldBe` []
    outcome.servedHere `shouldBe` Nothing
    case outcome.reachedGcp of
      Nothing -> expectationFailure "verify did not reach GCP"
      Just (gcpPath, _, gcpBody) -> do
        gcpPath `shouldBe` encodeUtf8 ("/v2/auth/" <> gcpTaggedId <> "/verify")
        gcpBody `shouldBe` otpBody
  it "serves verify here when its auth id was created on this cloud" $ do
    outcome <- throughLoginProxy routingOn secret =<< postWithBody ["v2", "auth", awsTaggedId, "verify"] clientXff otpBody
    outcome.servedHere `shouldBe` Just otpBody
    outcome.reachedGcp `shouldBe` Nothing
  it "forwards nothing while the forwarder is off" $ do
    outcome <- throughLoginProxyWith (Just "{\"enabled\": false}") routingOn secret =<< postWithBody ["v2", "auth", gcpTaggedId, "verify"] clientXff otpBody
    outcome.servedHere `shouldBe` Just otpBody
    outcome.reachedGcp `shouldBe` Nothing
  it "reads the forwarder switch, and rejects a row without enabled" $ do
    parseForwarderEnabled "{\"enabled\": false}" `shouldBe` Right False
    parseForwarderEnabled "{\"enabled\": true}" `shouldBe` Right True
    parseForwarderEnabled "{\"enable\": false}" `shouldSatisfy` either (const True) (const False)
  it "never forwards a login another cloud already forwarded" $ do
    req <- postWithBody ["v2", "auth"] clientXff loginBody
    outcome <- throughLoginProxy routingOn secret req {requestHeaders = ("x-ny-forwarded-from", "GCP") : requestHeaders req}
    outcome.cityLookups `shouldBe` []
    outcome.servedHere `shouldBe` Just loginBody
    outcome.reachedGcp `shouldBe` Nothing

-- | What a request did behind 'throughLoginProxy'.
data LoginProxyOutcome = LoginProxyOutcome
  { -- | The body this cloud's handler read, if the request was served here
    servedHere :: Maybe LBS.ByteString,
    -- | The path, headers and body GCP received, if the request was forwarded
    reachedGcp :: Maybe (ByteString, RequestHeaders, LBS.ByteString),
    -- | The bodies the login's city lookup was given
    cityLookups :: [LBS.ByteString]
  }

-- | The env the proxy runs its lookups in: logging only.
data ProxyTestEnv = ProxyTestEnv
  { loggerEnv :: LoggerEnv,
    requestId :: Maybe Text,
    sessionId :: Maybe Text
  }
  deriving (Generic)

-- | Runs a request through the cross-cloud proxy on an AWS pod (UI prefix @v2@), with
-- the routing switch and signing secret given. Every login belongs to city @moc-1@ on
-- GCP, a local server that records what reaches it.
throughLoginProxy :: Text -> Maybe ByteString -> Request -> IO LoginProxyOutcome
throughLoginProxy = throughLoginProxyWith Nothing

throughLoginProxyWith :: Maybe Text -> Text -> Maybe ByteString -> Request -> IO LoginProxyOutcome
throughLoginProxyWith forwarderSwitch routingSwitch mbSecret req = do
  servedRef <- newIORef Nothing
  gcpRef <- newIORef Nothing
  lookupsRef <- newIORef []
  let gcpApp gcpReq respond = do
        gcpBody <- strictRequestBody gcpReq
        writeIORef gcpRef (Just (rawPathInfo gcpReq, requestHeaders gcpReq, gcpBody))
        respond (responseLBS status200 [] "")
      localApp localReq respond = do
        localBody <- strictRequestBody localReq
        writeIORef servedRef (Just localBody)
        respond (responseLBS status200 [] "")
  testWithApplication (pure gcpApp) $ \gcpPort -> do
    gcpUrl <- parseBaseUrl ("http://127.0.0.1:" <> show gcpPort)
    testLoggerEnv <- prepareLoggerEnv defaultLoggerConfig Nothing
    manager <- Http.newManager (Http.managerSetProxy Http.noProxy Http.defaultManagerSettings)
    let authRouting =
          AuthRouting
            { loadLoginRoutingConfig = pure (Just routingSwitch),
              resolveAuthOwner = \_ lookupBody -> do
                liftIO $ modifyIORef' lookupsRef (lookupBody :)
                pure (Just ("moc-1", (GCP, gcpUrl))),
              resolveCloudOwner = \cloud -> pure (if cloud == GCP then Just (GCP, gcpUrl) else Nothing),
              loadForwarderConfig = pure forwarderSwitch,
              loadWebhookForwarderConfig = pure Nothing,
              webhookRuleOf = const Nothing,
              resolveEntityCloud = \_ _ -> pure Nothing
            }
        signing = ForwardSigning (ForwardSecrets mbSecret Nothing) 3
    R.withFlowRuntime Nothing $ \flowRt -> do
      let proxy = crossCloudProxyMiddleware flowRt (ProxyTestEnv testLoggerEnv Nothing Nothing) AWS ["v2"] manager signing (\_ -> pure Nothing) authRouting
      void (proxy localApp req (\_ -> pure ResponseReceived))
  LoginProxyOutcome <$> readIORef servedRef <*> readIORef gcpRef <*> readIORef lookupsRef

-- | A rider UI POST with a body, handed over chunk by chunk as Warp does, and the
-- client's @X-Forwarded-For@.
postWithBody :: [Text] -> Maybe ByteString -> LBS.ByteString -> IO Request
postWithBody segments mbXff body = do
  remainingChunks <- newIORef (LBS.toChunks body)
  let nextChunk = atomicModifyIORef' remainingChunks $ \case
        [] -> ([], "")
        (chunk : laterChunks) -> (laterChunks, chunk)
  pure $
    setRequestBodyChunks nextChunk $
      defaultRequest
        { requestMethod = "POST",
          pathInfo = segments,
          rawPathInfo = encodeUtf8 ("/" <> T.intercalate "/" segments),
          requestHeaders = maybe [] (\xff -> [("x-forwarded-for", xff)]) mbXff
        }
