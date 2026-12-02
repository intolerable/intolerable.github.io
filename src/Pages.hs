module Pages where

import Control.Monad.IO.Class
import Data.Text (Text)
import Lucid
import Lucid.Servant
import Network.Wai.Handler.Warp
import Servant
import Servant.Links
import Servant.Server.StaticFiles

import Pages.CSS
import Pages.Layout

generatePages :: IO ()
generatePages = do
  generate (Proxy :: Proxy API) EmptyContext static >>= print 
  writeStaticDirectory (Proxy :: Proxy API) EmptyContext static "docs"
  putStrLn "running on port 8080"
  run 8080 $ serve (Proxy :: Proxy API) server 

static :: MonadIO m => StaticT API m
static = indexHandler :<|> styleHandler

server :: MonadIO m => ServerT API m
server = static

styleLink :: Link
_ :<|> styleLink = allLinks (Proxy :: Proxy API)

indexHandler :: Monad m => m (Html ())
indexHandler = pure do
  doctype_ 
  html_ do
    head_ do
      title_ "intolerable.github.io"
      link_ [rel_ "stylesheet", linkAbsHref_ styleLink]
      meta_ [name_ "viewport", content_ "width=device-width; initial-scale=1;"]
    body_ do
      main_ do
        h1_ [id_ "title"] "intolerable"
        h2_ [id_ "name"] "fraser murray"
        h3_ [id_ "email"] "fraser (dot) m (dot) murray (at) gmail (dot) com"
        div_ [id_ "links"] do
          div_ [id_ "github"] do
            linkTo "GitHub" "https://github.com/intolerable"
          div_ [id_ "liars-dice"] do
            linkTo "Liar's Dice" "/liars-dice"
            p_ do
              "A prototype online multi-player "
              a_ [href_ "https://en.wikipedia.org/wiki/Liar%27s_dice"] "Liar's Dice"
              " game with roguelike elements, built using the Godot game engine. Players compete to make bids on the count of die faces around the table and call eachothers' bluffs to win points. Unlike a traditional liar's dice game, the prototype features unusual dice with special abilities, including dice that can reveal other players' hands, can be re-rolled mid-round, or can add / remove dice from players' hands."
            p_ do
              "The game can be played in-browser against CPU opponents or against other players using room codes."
          div_ [id_ "attunement"] do
            linkTo "Attunement" "#"
            p_ do
              "Attunement was a card database and advanced search engine I built for the Riot Games' Legends of Runeterra online collectible card game. It\8217s written in Haskell using "
              a_ [href_ "https://github.com/haskell-servant/servant"] "Servant"
              " and "
              a_ [href_ "https://hackage.haskell.org/package/warp"] "Warp"
              ". It\8217s backed by a "
              a_ [href_ "https://www.postgresql.org/"] "PostgreSQL"
              " database and uses DigitalOcean\8217s S3-like "
              a_ [href_ "https://www.digitalocean.com/products/spaces"] "Spaces"
              " for image storage. The front-end is almost entirely server-rendered HTML, with some SPA-like features in the admin console using "
              a_ [href_ "https://htmx.org"] "HTMX"
              "."
            p_ do
              "The project is no longer hosted, as Riot has since ceased development of the Legends of Runeterra game."

linkTo :: Text -> Text -> Html ()
linkTo l u =
  a_ [class_ "link", href_ u] do
    toHtml l
    span_ [class_ "url"] do
      "("
      toHtml u
      ")"
