# warpy

JSON web APIs on [Warp](https://hackage.haskell.org/package/warp) whose
endpoints are plain Haskell values. One description of an endpoint is read
three ways: the server makes a route of it, the client a typed call, and the
documentation an operation of an OpenAPI 3.1 file, shown by a Swagger UI page
that the server serves by default, offline.

```haskell
getBlock :: Endpoint GetBlock Block
getBlock =
  get "A block by its hash" request (json blockJson)
  where
    request =
      GetBlock
        <$ segment "block"
        <*> capture "hash" hashCodec (.hash)
        <*> flag "notx" "Leave the transactions out" (.notx)

-- the server
routes st = [serve getBlock (\() q -> blockHandler st q)]

-- the client
block <- call client getBlock (GetBlock hash False)
```

No type-level lists, no type classes to write, no monad transformers: an
endpoint is a record, a request is an applicative, handlers are `IO`
functions, and failures of a call are values. `DESIGN.md` says why, and what
was rejected.

## Packages

The repository holds two packages, released together under one version:

- **`warpy`**: the descriptions (`Warpy.Endpoint`, `Warpy.Request`,
  `Warpy.Response`), the codecs of parameters (`Warpy.Codec`) and of JSON
  (`Warpy.Json`), schemas and their validator (`Warpy.Schema`), the OpenAPI
  generator (`Warpy.OpenApi`), and the client on http-client
  (`Warpy.Client`), with JSON-RPC (`Warpy.Rpc`). This is what a program
  that only calls an API needs, and it does not compile Warp.
- **`warpy-server`**: the server (`Warpy.Server`), its router, responses
  streamed in pieces (`Warpy.Server.Pieces`), WebSocket endpoints, the
  documentation site with a vendored Swagger UI (`Warpy.Docs`), and
  cross-origin middlewares (`Warpy.Cors`).

`import Warpy` brings the whole of the first package.

## A complete example

A server with two endpoints and its documentation at `/docs/`, and a client
that calls it:

```haskell
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NoFieldSelectors #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

import Control.Concurrent (forkIO, newEmptyMVar, putMVar, takeMVar)
import Control.Exception (Exception, fromException, throwIO)
import Data.Aeson ((.:))
import Data.Aeson qualified as A
import Data.Aeson.Encoding qualified as E
import Data.Text (Text)
import Data.Word (Word32)
import Network.HTTP.Types (status400, status404, status500)
import Network.Wai.Handler.Warp qualified as Warp
import Warpy
import Warpy.Server

-- | A greeting, in JSON.
data Greeting = Greeting {name :: Text, times :: Word32}
  deriving (Eq, Show)

greetingJson :: Json Greeting
greetingJson =
  jsonOf
    "Greeting"
    (object [field "name" string, field "times" (integerBetween (Just 0) (Just 4294967295))])
    (\g -> E.pairs (E.pair "name" (E.text g.name) <> E.pair "times" (E.word32 g.times)))
    (A.withObject "Greeting" (\o -> Greeting <$> o .: "name" <*> o .: "times"))

-- | The input of the endpoint: a capture and a parameter with a default.
data Greet = Greet {name :: Text, times :: Word32}
  deriving (Eq, Show)

-- | @GET /greet/{name}?times=3@
greet :: Endpoint Greet Greeting
greet = errorsAt [status400, status404] (get "Greet someone" request (json greetingJson))
  where
    request =
      Greet
        <$ segment "greet"
        <*> capture "name" textCodec (.name)
        <*> defaulted "times" 1 (bounded "Word32") (.times)

-- | @GET /health@: an endpoint without input.
health :: Endpoint () Text
health = get "Health" (segment "health") (text textCodec)

-- | The errors of the API: one type, one JSON form.
data ApiError = NotFound | BadParam Text | Internal
  deriving (Eq, Show)

instance Exception ApiError

apiErrors :: Errors ApiError
apiErrors =
  Errors
    { encode = \e -> case e of
        NotFound -> (status404, [], message "not found")
        BadParam m -> (status400, [], message m)
        Internal -> (status500, [], message "server error"),
      decode = \_ v -> case A.fromJSON v of
        A.Success m | m == ("not found" :: Text) -> Just NotFound
        A.Success m | m == ("server error" :: Text) -> Just Internal
        A.Success m -> Just (BadParam m)
        A.Error _ -> Nothing,
      caught = fromException,
      param = BadParam . describeParamError,
      notFound = NotFound,
      methodNotAllowed = Nothing,
      internal = \_ -> return Internal,
      documented = [(status400, "Bad request", string), (status404, "Not found", string)]
    }
  where
    message = E.text

main :: IO ()
main = do
  let routes =
        [ serve greet (\() g -> if g.name == "nobody" then throwIO NotFound else return (Greeting g.name g.times)),
          serve health (\() () -> return "ok")
        ]
  case application (defaultSettings (info "Greetings" "1.0") apiErrors) routes of
    Left problems -> mapM_ print problems
    Right app -> do
      ready <- newEmptyMVar
      let settings = Warp.setPort 8080 (Warp.setBeforeMainLoop (putMVar ready ()) Warp.defaultSettings)
      _ <- forkIO (Warp.runSettings settings app)
      takeMVar ready
      Right client <- newClient apiErrors defaultTransportSettings "http://127.0.0.1:8080/"
      call client greet (Greet "world" 3) >>= print
      -- => Right (Greeting {name = "world", times = 3})
      call client greet (Greet "nobody" 1) >>= print
      -- => Left (Refused (Status {statusCode = 404, statusMessage = "Not Found"}) NotFound)
```

Warp needs the threaded runtime: compile with `-threaded`. While it runs,
`http://127.0.0.1:8080/docs/` shows the API, and
`/docs/openapi.json` and `/docs/openapi.yaml` are its OpenAPI file.

## What it does

- **Requests** of path segments, captures, query parameters (required,
  optional, with a default that the documentation shows, repeated, a list in
  one parameter split on any of a set of characters), headers, and a body of
  JSON, text or bytes, with a limit. Strict codecs: a number too large for its
  type is refused, never wrapped.
- **Responses** encoded from aeson's `Encoding`, never through a `Value`;
  statuses and headers chosen by the value (a health report answered 503 with
  its body); text; bytes; two forms that a parameter chooses; long lists sent
  in pieces as they are read, in constant memory, read one item at a time by
  the client (`callEach`).
- **Errors** of one type for the API, with its exact JSON, thrown by handlers
  and given to the client as values.
- **A router** over a trie: a fixed segment before a capture, a capture that
  does not parse is no match, a trailing slash ignored, `HEAD` as `GET`, a
  wrong method answered 404 or 405 with `Allow`, as the API chooses.
- **Application hooks**: metadata of the application on each route, and a
  function around every request that runs after routing and before parsing
  (admission, timing, logging), in plain `IO`.
- **WebSocket endpoints** with typed messages each way, on the same router.
- **The OpenAPI file**, checked against the official schemas of OpenAPI 3.1 in
  the tests, and the property `conforms` that holds a hand-written schema to
  its encoder.
- **The client** over TCP, TLS or a Unix socket, with a bound on each call and
  credentials that never show in a log or a failure.
- **JSON-RPC methods as values** (`Warpy.Rpc`), with typed parameters and
  results, batches whose calls each have their own answer, and failures that
  tell a server's error from a refusal, an answer cut short and no answer,
  over the same transports.

## Status

Young: version 0.1.0, not on Hackage yet. It is being built for
[haskoin-store](https://github.com/haskoin/haskoin-store), whose HTTP API must
stay the same on the wire when it moves onto warpy: that API is the list of
requirements, and `DESIGN.md` follows it. Expect the API to change until
haskoin-store runs on it. Not done yet: authentication (designed in
`DESIGN.md`), OpenRPC and a JSON-RPC server (designed), WebSocket over TLS in
the client.

## Building

With [Stack](https://haskellstack.org), on the snapshot of `stack.yaml` (GHC
9.12):

```sh
stack build
stack test
```

The tests need nothing outside the package, but check the OpenAPI file against
the official schemas only where Python 3 has the package `jsonschema`; they
report that check as pending otherwise.

## Licence

MIT, in `LICENSE`. The Swagger UI in `data/swagger-ui` is Apache-2.0, with its
licence and notice beside it.
