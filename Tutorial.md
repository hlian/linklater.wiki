```Haskell
import Network.Linklater
```

With this we are ready to create our prize-winning robot. In this tutorial we will build out a real-time messaging robot on Slack, a computer program masquerading as a regular Slack user that people will be able to invite and talk to. First we will need to authenticate with Slack:

```haskell
import Data.Aeson
import Network.Wreq
import URI.ByteString

u :: String -> String
u = ("https://slack.com" ++)

data World = World { _wss :: !URI } deriving (Show)

instance FromJSON World where
  parseJSON (Object o) = do
    ok <- o .: "ok"
    url <- o .: "url"
    guard ok
    either (fail . show) (return . World) (parseURI strictURIParserOptions (url ^. re utf8))

authIO :: Text -> IO World
authIO apiToken = do
  -- (1)
  let opts = defaults & param "token" .~ [apiToken]
                      & param "simple_latest" .~ ["1"]
                      & param "no_unreads" .~ ["1"]
  -- (2)
  resp <- getWith opts (u "/api/rtm.start")
  -- (3)
  case eitherDecode (resp ^. responseBody) of
    Right world ->
      return (_wss world)
    Left err ->
      error err
```

> (1) Here we construct a Wreq request with `token=$token&simple_latest=1&no_unreads=1` as our querystring.
> 
> (2) A request is made. Bytes zip along aging American infrastructure.
>
> (3) We use Aeson to decode the JSON response, grabbing the WebSocket URL out of the `wss` field