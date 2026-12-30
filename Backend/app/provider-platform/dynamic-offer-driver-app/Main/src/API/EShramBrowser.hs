-- | The eShram pages, opened by the driver's browser. They are kept out of the app's OpenAPI spec.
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
                    :> Get '[HTML] Page
                    :<|> ReqBody '[FormUrlEncoded] [(Text, Text)]
                    :> Post '[HTML] Page
                )
         )

handler :: FlowServer API
handler = launch :<|> (callbackGet :<|> callbackPost)

launch :: Text -> FlowHandler Page
launch = servePage . Domain.launchPage

callbackGet :: Maybe Text -> Maybe Text -> FlowHandler Page
callbackGet mbState mbResponseJwe = servePage $ Domain.resultPage mbState mbResponseJwe

callbackPost :: [(Text, Text)] -> FlowHandler Page
callbackPost form = servePage $ Domain.resultPage (lookup "state" form) (lookup "response_jwe" form)

-- The urls carry one-time values, so the pages are not cached and other sites see only our origin.
servePage :: Flow Text -> FlowHandler Page
servePage mkPage =
  withFlowHandlerAPI . ActorInfo.withRequestIdActorInfo $
    addHeader "no-store" . addHeader "strict-origin" . TE.encodeUtf8 <$> mkPage
