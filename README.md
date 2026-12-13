# warpy

JSON web APIs whose endpoints are plain Haskell values. You describe an
endpoint once. A server turns the description into a route, the client into
a typed call, and the documentation generator into an operation of an
OpenAPI 3.1 file. All three read the same value, so they cannot disagree.

There are no type-level lists, no type classes to write and no monad
transformers: an endpoint is a record, a request is an applicative, a
handler is an `IO` function, and the failures of a call are values.

[`DESIGN.md`](DESIGN.md) explains how warpy works and why. This file shows
how to get started.

## Two packages

- **`warpy`** (this repository) holds everything a program that only calls
  an API needs: the endpoint descriptions, the codecs, the schemas, the
  OpenAPI generator, the client on http-client, and JSON-RPC. It does not
  compile Warp. `import Warpy` brings in all of it but `Warpy.Rpc`,
  `Warpy.Pattern` and `Warpy.Tree`.
- **[`warpy-server`](https://github.com/jprupp/warpy-server)** serves the
  same values on Warp. Its README has a complete server and its client.

Both are released together, under one version.

## An example

One endpoint, the errors of its API, the request the client sends, the
OpenAPI file, a call, and a call that recovers:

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

## Where to read next

[`DESIGN.md`](DESIGN.md) has the rules:

| To learn about | Read |
| --- | --- |
| a call, its failures (`Refused`, `Unreachable`, `Unanswered` ...) | [Calls and failures](DESIGN.md#calls-and-failures) |
| waiting, retrying and following redirects (`callWith`) | [Calls that recover](DESIGN.md#calls-that-recover) |
| long answers read item by item | [Streams](DESIGN.md#streams) |
| examples in the OpenAPI file, and trying them | [Examples](DESIGN.md#examples) |
| the transports, timeouts, credentials and size limits | [Transports](DESIGN.md#transports) |
| JSON-RPC methods | [JSON-RPC client](DESIGN.md#json-rpc-client) |
| the modules, and what the two packages depend on | [Packaging](DESIGN.md#6-packaging) |

The exact types and functions are in the Haddock of each module.

## Status

Young: version 0.1.0, not on Hackage yet. It was built for
[haskoin-store](https://github.com/haskoin/haskoin-store), which runs on it.
Not built: authentication, OpenRPC, a JSON-RPC server.

## Building and testing

Nix builds the package by default (`haskell-dev.toml`). Stack and Cabal
work too: CI builds with Stack on every push.

**With Nix.**

```sh
nix build                      # builds the library and runs its tests
nix develop                    # a shell with GHC, every dependency, cabal-install and hpack
nix develop -c cabal test      # build and test with Cabal in it, offline
nix develop -c cabal haddock   # the Haddock pages
```

To use warpy from another flake, add `inputs.warpy.url = "github:jprupp/warpy";`
and take `warpy.packages.${system}.default`. `flake.nix` names the project's
binary cache, `https://packages.haskoin.com/nix`; Nix uses it only for a user
it trusts, or with `--accept-flake-config`. Nix sees only the files that git
knows: `git add -N` a new file before a build.

**With Stack or Cabal.** `stack build` and `stack test` use the snapshot of
`stack.yaml`; `cabal build` and `cabal test` use `warpy.cabal`, which hpack
generates from `package.yaml`.

**The checks of the project** are `haskell-dev test` (the tests) and
`haskell-dev docs` (the comments), from
[haskell-dev](https://github.com/jprupp/tools). They run in the flake's
development shell; `--stack` or `--cabal` on the command line uses Stack or
Cabal instead.

The tests need no server package: the client talks over real sockets to a
few lines of HTTP in `test/TestServer.hs`. They check the OpenAPI file
against the official schemas only where Python 3 has the package
`jsonschema`, and report that check as pending otherwise. A property runs
10 cases (`test/SpecHook.hs`); for a longer search, run
`stack test --test-arguments=--qc-max-success=1000`.

## Licence

MIT, in `LICENSE`.
