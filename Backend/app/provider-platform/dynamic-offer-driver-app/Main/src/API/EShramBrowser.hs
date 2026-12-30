-- | The eShram routes, opened by the driver's browser. They are kept out of the app's OpenAPI spec.
module API.EShramBrowser
  ( API,
    handler,
  )
where

import Data.ByteString (ByteString)
import qualified Data.Text.Encoding as TE
import qualified Domain.Action.UI.EShramBrowser as Domain
import Environment
import Kernel.Prelude
import Kernel.Utils.Common
import Kernel.Utils.Servant.HTML (HTML)
import Servant hiding (throwError)
import qualified Tools.ActorInfo as ActorInfo

type Page = Headers '[Header "Cache-Control" Text, Header "Referrer-Policy" Text] ByteString

-- 303, so that the browser follows it with a GET after a POST too.
type RedirectToApp (method :: StdMethod) = Verb method 303 '[HTML] AppRedirect

type AppRedirect = Headers '[Header "Location" Text, Header "Cache-Control" Text] NoContent

-- The path of the callback is registered with eShram as our redirectUri.
type API =
  ( "eshram"
      :> "launch"
      :> Capture "token" Text
      :> Get '[HTML] Page
  )
    :<|> ( "verify"
             :> "callback"
             :> "eshram"
             :> ( QueryParam "state" Text
                    :> QueryParam "response_jwe" Text
                    :> RedirectToApp 'GET
                    :<|> ReqBody '[FormUrlEncoded] [(Text, Text)]
                    :> RedirectToApp 'POST
                )
         )

handler :: FlowServer API
handler = launch :<|> (callbackGet :<|> callbackPost)

-- The url carries a one-time token, so the page is not cached and eShram sees only our origin.
launch :: Text -> FlowHandler Page
launch token =
  withFlowHandlerAPI . ActorInfo.withRequestIdActorInfo $
    addHeader "no-store" . addHeader "strict-origin" . TE.encodeUtf8 <$> Domain.launchPage token

callbackGet :: Maybe Text -> Maybe Text -> FlowHandler AppRedirect
callbackGet mbState mbResponseJwe =
  withFlowHandlerAPI . ActorInfo.withRequestIdActorInfo $
    (\appUrl -> addHeader appUrl $ addHeader "no-store" NoContent) <$> Domain.saveCallbackResult mbState mbResponseJwe

callbackPost :: [(Text, Text)] -> FlowHandler AppRedirect
callbackPost form = callbackGet (lookup "state" form) (lookup "response_jwe" form)
