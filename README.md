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
  on Warp that serves the same values, its router, streams sent in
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
      documented = [(status400, "Bad request", string), (status404, "Not found", string)],
      headers = []
    }

main :: IO ()
main = do
  print (renderRequest greet.request (Greet "world" 3))
  -- => Right (Rendered {segments = ["greet","world"], query = [("times","3")], headers = [], bodyOut = Nothing})
  case openApi (info "Greetings" "1.0") apiErrors [document greet] of
    Left problems -> mapM_ print problems
    Right file -> L.writeFile "openapi.json" (openApiJson file)
  Right client <- newClient apiErrors defaultTransportSettings "http://127.0.0.1:8080/"
  call client greet (Greet "world" 3) >>= print
  -- => Right (Greeting {name = "world", times = 3}), with the server of
  -- warpy-server's README running; Left (Unreachable "...") without it
  callWith defaultRecovery {maxRequests = 3, onStep = print} client greet (Greet "world" 3) >>= print
  -- => the same, after up to two more tries when nothing was sent, each
  -- step printed first: Repeating "..." 1000000
```

A call never throws for what the network or the server did: it answers
`Left` with a `Failure`, which tells an error of the API (`Refused`, with
the status and the decoded error) from a status the endpoint does not know
(`Unexpected`), a success whose body does not decode (`Undecodable`), a
server that was never reached, so that nothing was sent (`Unreachable`), a
request that was sent and got no answer, so that the server may have done
it (`Unanswered`), and a value that a codec cannot write, found before
anything is sent (`Unwritable`, with the name of the parameter and why: an
address that the network has no text for), and a redirect, which `call`
does not follow (`Redirected`, with its status and its `Location`). `call`
sends one request, never two: whether a call may be made again is the
caller's to know.

## Calls that recover

Some answers say what to do next for a call to succeed: wait and ask again
(429, 503 with `Retry-After`), ask at another address (a redirect), ask
again because nothing was sent. `callWith` takes those steps, by the rules
of HTTP, within bounds that the caller sets, and gives what `call` gives:

```haskell
-- the defaults: at most 10 requests, 5 redirects and a minute of waiting
r <- callWith defaultRecovery client greet (Greet "world" 3)

-- a call that may be sent twice whatever its method (a POST that only
-- reads), each step printed before it is taken
r' <- callWith defaultRecovery {repeatable = True, onStep = print} client greet (Greet "world" 3)
```

It waits the `Retry-After` of a 429 or a 503 (a number of seconds or a
date), or a backoff of 1, 2, 4 ... seconds when the server names none;
follows 307 and 308 with the same request, 303 with a `GET`, and 301 and
302 for the safe methods only (`GET`, `HEAD`, `OPTIONS`, `TRACE`); sends again a request that was never sent,
and one that got no answer when sending it twice is harmless (`GET`, `PUT`,
`DELETE` ..., or `repeatable`); and reads a cookie file again once after a
401. Nothing that the endpoint or the transport wrote goes to another
origin but `Accept` and the `Content-Type` of a body (no credential, no
header parameter, which may be a key), and nothing goes from `https` to
`http`. A wait that the bounds do not leave room for is not waited: the
call ends at once. When it gives up, the failure is the last request's, of
the same type as `call`'s; the hook `onStep` is told each step and why it
gave up. `withCallWith`, `callEachWith`, `callStrictWith`,
`callStrictChoiceWith`, `connectWith` and, for JSON-RPC, `rpcWith`,
`withRpcWith` and `runBatchWith` do the same,
and a stream or a channel is recovered only before its first item. Every rule,
with its section of RFC 9110, and what was rejected, is in `DESIGN.md`,
section 6.

## Streams

A long list, a block of hundreds of megabytes in hexadecimal and the events
of a node are too large to hold whole. An endpoint whose response is a
`Stream` is sent and read in parts, and its description says so:

```haskell
transactions :: Endpoint GetTransactions (Stream Transaction)
transactions =
  get "The transactions of a block" request (jsonList transactionJson)

-- the server: pages of items, each read by an action, a few read ahead
serve transactions $ \q -> pure (stream (pages q))

-- the client: items as they come, in the memory of one item
r <- callEach client transactions q (\tx -> print tx >> pure True)
```

The wire does not change: a stream's bytes are those of the same answer
sent whole, and the OpenAPI file documents it as its array or its string.
The forms are a JSON array (`jsonList`), JSON values one a line
(`jsonLines`), a string of hexadecimal (`jsonStream` with `HexString`), a
value under the first field of an object (`InField`), an object of fixed
fields whose last field is streamed (`Headed`), a list of those
(`ArrayOfParts`), nested to any depth, bytes as they are (`octets`), and
bytes as hexadecimal text (`hexText`).

`call` does not compile on a stream: the compiler says which calls to use.
`withCall` gives an action `IO (Maybe a)` that pulls the next item,
`withSource` a Conduit source, `callEach` hands each item to a callback, and
`callStrict` reads the whole answer, as its name says, within `maxAnswer`;
`callStrictChoice` does the same for a `choice` of two streams.
A response that is small by nature is described whole (`jsonListStrict`,
`jsonLinesStrict`) and read with `call`. JSON-RPC has the same: a method
made by `streamMethod` is read with `withRpc` or `rpcEach`, and with
`rpcStrict` whole. `DESIGN.md`, section 2, has the design.

## Documenting an API

The plain case needs nothing more than the example above: a summary, the
schemas of the codecs and the errors of the API. An API that wants its
file to say more adds it to the values, and every addition is a value of
the endpoint's own types, written by its own codecs, so that the file
cannot disagree with what the server sends:

```haskell
getItem :: Endpoint ItemId Item
getItem =
  exampleAnswers [Item 7 "lamp"]                                  -- as the response writes them, at their status
    . documentError apiErrors "No item has this number." NotFound  -- an error in this endpoint's words
    . describedAs "An item, by the number on its label."
    $ get "An item" (segment "item" *> capture "id" (withCodecExamples [7] itemId) id) (json itemJson)

postNote :: Endpoint Note NoteId
postNote =
  exampleRequests [Note "Buy milk"]                               -- the body of this input, as the client writes it
    $ post "Keep a note" (segment "notes" *> body (jsonBody 1000 noteJson) id) (json noteIdJson)
```

- A parameter's example is given where it is used, to its codec
  (`withCodecExamples`), and rendered by it; the codecs of warpy have none.
  Swagger UI's "Try it out" fills the field with it and sends it, even
  over a default, so give only values that the server answers, or none:
  the reader then types one. One example is written in the parameter's
  schema, and the page shows the field filled and nothing more; several are
  a choice, each named by its value.
- `trialRequests` gives, for each operation, the request that the page of
  the reference sends when a reader tries it without typing, or the names
  of its blank parts. A server's test sends each to its own handlers and
  demands success, which proves every example of its file:

  ```haskell
  forM_ [r | t <- trialRequests api, Right r <- [t.request]] $ \r ->
    -- trialTarget r is the path and query, encoded; r.body the body
    send r >>= (`shouldSatisfy` statusIsSuccessful)
  ```

  `DESIGN.md`, section 7, has what Swagger UI fills, as observed by
  `scripts/swagger-trials.js` in the page.
- A header that some errors carry, as `Retry-After` on a 503, is an
  `ErrorHeader` of the API's `Errors`: the server sends the value that it
  gives for an error, and the documentation shows it at its statuses.
- Integers whose bounds are exactly those of a format, as a `Word32` or an
  `Int64`, are written with that format (`uint32`, `int64`) beside their
  bounds.
- `examplesConform` lists every JSON example of an API that its schema
  refuses: for a test, which wants it empty. Since an example is written by
  the codec that writes the answers, it proves the schema.
- The API as a whole, its description, contact, licence, servers and tags,
  is in `Info`.

## What it does

- **Requests** of path segments, captures, query parameters (required,
  optional, with a default that the documentation shows, repeated, a list in
  one parameter split on any of a set of characters), headers, and a body of
  JSON, text or bytes, with a limit. Strict codecs: a number too large for its
  type is refused, never wrapped. A codec may refuse to write a value
  (`refusing`), and the client then fails the call before sending it.
  The refusals of a parameter may be worded by the endpoint (`refusedWith`).
- **Responses** encoded from aeson's `Encoding`, never through a `Value`;
  statuses and headers chosen by the value (a health report answered 503 with
  its body); text; bytes; two forms that a parameter chooses; streams (`Stream`:
  `jsonList`, `jsonLines`, `jsonStream`, `octets`, `hexText`) that the server sends in
  pieces and the client reads one item at a time, in constant memory; JSON
  values one a line (`application/x-ndjson`) for streams without end.
- **Errors** of one type for the API, with its exact JSON, given to the
  client as values.
- **A law** for every request: what the server parses is what the client
  rendered (`requestRoundTrips`), to run as a property test.
- **WebSocket endpoints** with typed messages each way.
- **The OpenAPI file**, as JSON and as YAML, checked against the official
  schemas of OpenAPI 3.1 in the tests, and the property `conforms` that holds
  a hand-written schema to its encoder. Schemas of strings by pattern
  (`Warpy.Pattern`, checked by the validator), objects extended with fields
  (`withFields`), and the JSON codecs `nullableJson` and `booleanJson`.
- **The client** over TCP with keepalive, TLS or a Unix socket (a listener
  that is busy makes a connection wait for room, as a blocking socket does,
  until the call's bound or its cancellation; `openUnix` gives such a
  connection to a client of another protocol), WebSocket over TLS included,
  trusting the system's certificate authorities or a private one, with a
  bound on a call that the caller gives (none unless given), a bound on the
  size of an answer (64 GiB unless the settings say otherwise: each answer,
  each item of a stream and each WebSocket message; the failure is
  `AnswerTooLarge`), and credentials
  that never show in a log or a failure and may be read again before each
  request (a node's cookie file). A transport goes straight to its server:
  it ignores the proxies that `http_proxy` and `https_proxy` name in the
  environment, so that its credential never goes to one. A call sends one
  request; `callWith`
  recovers what HTTP says can be recovered: "not now" with `Retry-After`,
  redirects under safe rules, a server not reached, a request that may be
  sent twice and got no answer, a cookie that changed.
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
`DESIGN.md`), OpenRPC and a JSON-RPC server (designed).

## Building and testing

Nix is the builder for everyday work, chosen in `haskell-dev.toml`. Stack and Cabal work too, and are tested before a
release.

**With Nix.**

```sh
nix build             # warpy: builds the library and runs its tests
nix flake check       # the same, as the flake's check
nix develop           # a shell: GHC with every dependency, cabal-install, hpack
nix develop -c cabal test      # build and test with Cabal in it, offline
nix develop -c cabal haddock   # the Haddock pages
```

`nix build` builds the library and runs its test suite in Nix's sandbox (nixpkgs' default `doCheck`): a failing test fails the build. To use the package from another flake, add `inputs.warpy.url = "github:jprupp/warpy";` and take `warpy.packages.${system}.default`. `flake.nix` names the project's binary cache, `https://packages.haskoin.com/nix`; Nix uses it only for a user it trusts, or with `--accept-flake-config`. Nix sees only the files that git knows: `git add -N` a new file before a build.

**With Stack.** `stack build` and `stack test`, on the snapshot of `stack.yaml`.

**With Cabal.** `cabal build` and `cabal test`: the `.cabal` file is in the repository (generated from `package.yaml`
by hpack).

**The project's own checks** run on Nix, because `haskell-dev.toml` says `builder = "nix"`: `haskell-dev test` and
`haskell-dev docs` of [haskell-dev](https://github.com/jprupp/tools) build with Cabal in the flake's development shell
(`nix develop`), compiling only what changed, run the tests and check the comments. `--stack` or `--cabal` on the
command line runs them with Stack or Cabal instead.

The tests need no server package: the client talks over real sockets to a
few lines of HTTP in `test/TestServer.hs`, on the package network. They
check the OpenAPI file against the official schemas only where Python 3 has
the package `jsonschema`, and report that check as pending otherwise.
A property runs 10 cases (`test/SpecHook.hs`), and the edges are examples
of their own: `stack test --test-arguments=--qc-max-success=1000` searches
longer.

## Licence

MIT, in `LICENSE`.
