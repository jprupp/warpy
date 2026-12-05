# warpy

JSON web APIs whose endpoints are plain Haskell values. One description of an
endpoint is read three ways: a server makes a route of it, the client a typed
call, and the documentation an operation of an OpenAPI 3.1 file.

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

-- the client
block <- call client getBlock (GetBlock hash False)

-- the server, in warpy-server
routes st = [serve getBlock (blockHandler st)]
```

No type-level lists, no type classes to write, no monad transformers: an
endpoint is a record, a request is an applicative, handlers are `IO`
functions, and failures of a call are values. `DESIGN.md` says why, and what
was rejected.

## Two packages

- **`warpy`**, this repository: the descriptions (`Warpy.Endpoint`,
  `Warpy.Request`, `Warpy.Response`, `Warpy.Socket`), the codecs of
  parameters (`Warpy.Codec`) and of JSON (`Warpy.Json`), schemas and their
  validator (`Warpy.Schema`), the OpenAPI generator (`Warpy.OpenApi`, JSON
  and YAML), and the client on http-client (`Warpy.Client`), with JSON-RPC
  (`Warpy.Rpc`). This is what a program that only calls an API needs, and it
  does not compile Warp. `import Warpy` brings all of it but `Warpy.Rpc`.
- **[`warpy-server`](https://github.com/jprupp/warpy-server)**: the server
  on Warp that serves the same values, its router, responses streamed in
  pieces, WebSocket endpoints, the documentation site with a vendored
  Swagger UI, and cross-origin middlewares. Its README has a complete
  example of a server and its client.

The two are released together, under one version.

## An example

An API of one endpoint, its errors, the request the client sends, the
OpenAPI file, and a call:

```haskell
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NoFieldSelectors #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

import Data.Aeson ((.:))
import Data.Aeson qualified as A
import Data.Aeson.Encoding qualified as E
import Data.ByteString.Lazy qualified as L
import Data.Text (Text)
import Data.Word (Word32)
import Network.HTTP.Types (status400, status404, status405, status500)
import Warpy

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

-- | The errors of the API: one type, one JSON form.
data ApiError = NotFound | BadParam Text | NotAllowed | Internal
  deriving (Eq, Show)

apiErrors :: Errors ApiError
apiErrors =
  Errors
    { encode = \e -> case e of
        NotFound -> (status404, [], E.text "not found")
        BadParam m -> (status400, [], E.text m)
        NotAllowed -> (status405, [], E.text "method not allowed")
        Internal -> (status500, [], E.text "server error"),
      decode = \st v -> case (st, A.fromJSON v) of
        (_, A.Error _) -> Nothing
        (s, A.Success m)
          | s == status404 -> Just NotFound
          | s == status405 -> Just NotAllowed
          | s == status500 -> Just Internal
          | otherwise -> Just (BadParam m),
      caught = const Nothing,
      param = BadParam . describeParamError,
      notFound = NotFound,
      methodNotAllowed = const NotAllowed,
      internal = \_ -> return Internal,
      documented = [(status400, "Bad request", string), (status404, "Not found", string)]
    }

main :: IO ()
main = do
  print (renderRequest greet.request (Greet "world" 3))
  -- => Rendered {segments = ["greet","world"], query = [("times","3")], headers = [], bodyOut = Nothing}
  case openApi (info "Greetings" "1.0") apiErrors.documented [document greet] of
    Left problems -> mapM_ print problems
    Right file -> L.writeFile "openapi.json" (openApiJson file)
  Right client <- newClient apiErrors defaultTransportSettings "http://127.0.0.1:8080/"
  call client greet (Greet "world" 3) >>= print
  -- => Right (Greeting {name = "world", times = 3}), with the server of
  -- warpy-server's README running; Left (Unreachable "...") without it
```

A call never throws for what the network or the server did: it answers
`Left` with a `Failure`, which tells an error of the API (`Refused`, with
the status and the decoded error) from a status the endpoint does not know
(`Unexpected`), a success whose body does not decode (`Undecodable`), and no
answer at all (`Unreachable`).

## What it does

- **Requests** of path segments, captures, query parameters (required,
  optional, with a default that the documentation shows, repeated, a list in
  one parameter split on any of a set of characters), headers, and a body of
  JSON, text or bytes, with a limit. Strict codecs: a number too large for its
  type is refused, never wrapped.
- **Responses** encoded from aeson's `Encoding`, never through a `Value`;
  statuses and headers chosen by the value (a health report answered 503 with
  its body); text; bytes; two forms that a parameter chooses; long lists read
  one item at a time by the client (`callEach`), in constant memory.
- **Errors** of one type for the API, with its exact JSON, given to the
  client as values.
- **A law** for every request: what the server parses is what the client
  rendered (`requestRoundTrips`), to run as a property test.
- **WebSocket endpoints** with typed messages each way.
- **The OpenAPI file**, as JSON and as YAML, checked against the official
  schemas of OpenAPI 3.1 in the tests, and the property `conforms` that holds
  a hand-written schema to its encoder.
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

The tests need no server package: the client talks over real sockets to a
few lines of HTTP in `test/TestServer.hs`, on the package network. They
check the OpenAPI file against the official schemas only where Python 3 has
the package `jsonschema`, and report that check as pending otherwise.

## Licence

MIT, in `LICENSE`.
