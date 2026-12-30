-- | The web page that takes a driver to eShram, and what it shows when its link has expired. Every value placed in them is escaped.
module SharedLogic.EShram.Page
  ( PageButton (..),
    formPostPage,
    messagePage,
  )
where

import qualified Data.Text as T
import Kernel.Prelude

data PageButton = PageButton
  { text :: Text,
    url :: Text
  }

-- | Posts the fields to the button's url as soon as it opens. The button is for a browser that runs no scripts.
formPostPage :: Text -> Text -> PageButton -> [(Text, Text)] -> Text
formPostPage title body button fields =
  page title body $
    "<form method=\"post\" action=\"" <> escape button.url <> "\">"
      <> T.concat [hiddenField name value | (name, value) <- fields]
      <> "<button type=\"submit\">"
      <> escape button.text
      <> "</button></form><script>document.forms[0].submit();</script>"
  where
    hiddenField name value = "<input type=\"hidden\" name=\"" <> escape name <> "\" value=\"" <> escape value <> "\">"

messagePage :: Text -> Text -> Maybe PageButton -> Text
messagePage title body mbButton =
  page title body $ maybe "" (\button -> "<a href=\"" <> escape button.url <> "\">" <> escape button.text <> "</a>") mbButton

page :: Text -> Text -> Text -> Text
page title body action =
  "<!DOCTYPE html><html><head><meta charset=\"utf-8\"><meta name=\"viewport\" content=\"width=device-width, initial-scale=1\"><title>"
    <> escape title
    <> "</title><style>body{font-family:sans-serif;max-width:24rem;margin:20vh auto 0;padding:0 1.5rem;text-align:center}"
    <> "a,button{display:block;box-sizing:border-box;width:100%;margin-top:2rem;padding:1rem;border:0;border-radius:.5rem;background:#1a1a1a;color:#fff;font-size:1rem;text-decoration:none}</style></head><body><h1>"
    <> escape title
    <> "</h1><p>"
    <> escape body
    <> "</p>"
    <> action
    <> "</body></html>"

escape :: Text -> Text
escape = T.concatMap $ \case
  '&' -> "&amp;"
  '<' -> "&lt;"
  '>' -> "&gt;"
  '"' -> "&quot;"
  '\'' -> "&#39;"
  c -> T.singleton c
