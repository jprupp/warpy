# Changelog

All notable changes to warpy are documented in this file. The server,
[warpy-server](https://github.com/jprupp/warpy-server), has its own, and is
released with the same version.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.0.0/),
and this project adheres to [Semantic Versioning](https://semver.org/spec/v2.0.0.html).

## [Unreleased]

## 0.2.0 - 2026-12-31

### Added

- `streamOfEncoded`: a list in hand whose items are already written as JSON. It
  is answered as `streamOf` answers its list, and no item is encoded again.
- `Warpy.Json.builtBytes`: the bytes of an answer that is sent whole, built in
  chunks of 2, 4 and 8 kB, then of 32 kB. Its first 14 kB go out in one send
  with the head, and a short answer takes no large buffer.

### Removed

- `stack.yaml` and `flake.nix`: those of [jprupp/haskoin](https://github.com/jprupp/haskoin)
  build the package.
- YAML: `openApiYaml` and `toYaml`. An OpenAPI file is JSON only.
- `Warpy.Tree.toValue`, the second way to write a tree as JSON, next to
  `toEncoding`. A tree that a caller needs as a `Value` is
  `decode (toJsonBytes tree)`. warpy has no `ToJSON` instance of its own and
  writes every JSON body with an `Encoding`, so nothing else changes.

### Changed

- JSON is written and read by `Data.Bytewise.Json` of bytewise, and warpy no
  longer depends on aeson, scientific or vector. `Encoding`, `Value`,
  `Parser`, `ToJSON` and `FromJSON` in its types are those of that module. The
  codec `aeson` keeps its name: it is made of the two instances. `TNumber` of
  `Warpy.Tree` holds the exact `Number` of that module.
- `separated` and `separatedOrEmpty` cut a long list several times faster.
- A stream of parts that has one page is one piece: its closing bytes no longer
  go out on their own.
- A call with an idempotent method (`GET`, `HEAD`, `PUT`, `DELETE`, `OPTIONS`,
  `TRACE`) is sent again on a new connection when the kept connection it was
  written on fails before any answer, as one that the server closed while it
  was idle does. It failed with `Unanswered` before. Any other call is still
  sent once. A transport keeps the connections of the two kinds apart.
- The example names of an OpenAPI file's list of examples are written from the
  tree's JSON with its keys in the order written, not sorted.
- The toy JSON-RPC node of the tests answers with `Encoding`s.
- The tests find the programs in Python that they run, or get them with Podman,
  through [testbed](https://github.com/jprupp/testbed). `scripts/validate-openapi.py`
  is now the program in `test/openapi-validator`.

## [0.1.0] - 2026-12-15

### Added

- Upper bounds on every dependency (the next major version above what the
  Stack snapshot and the Nix pin build with).
- Endpoints as values (`Endpoint i o`), described with an applicative request
  (`Request i a`) of path segments, captures, query parameters, headers and a
  body, each read with a codec (`Codec a`) that the server parses with, the
  client renders with and the documentation shows. A codec may refuse to write
  a value (`refusing`); the client then fails the call with `Unwritable`
  before sending anything. `requestRoundTrips` is the law that what the server
  parses is what the client rendered.
- Responses (`Response o`) from aeson `Encoding`s, with statuses and headers
  chosen by the value, text, bytes and a choice of two forms. Items whose
  bytes are at hand (`Encoded`) are sent as they are.
- Streams (`Warpy.Stream`): `Stream a`, the items of an answer sent and read
  in parts, by pages that the server reads ahead, so that a long list, the
  events of a node or a raw block costs a few pages, not its length. Forms:
  JSON array, JSON lines (`jsonLines`, `application/x-ndjson`), bytes,
  hexadecimal text (`hexText`), and streams inside objects (`Headed`,
  `ArrayOfParts`). The type family `Whole` makes `call` a compile error on a
  stream.
- The errors of an API (`Errors e`), with the error of a wrong method (405
  with `Allow`), headers of errors (`ErrorHeader`), parameter refusals worded
  by the endpoint (`refusedWith`) and `documentError`.
- Schemas (`Schema`) and their validator, string patterns (`Warpy.Pattern`),
  `withFields`, `nullableJson`, `booleanJson`, the property `conforms` that
  holds a hand-written schema to its encoder, and the OpenAPI 3.1 generator,
  as JSON and YAML.
- Examples as typed values: `exampleAnswers`, `exampleRequests`,
  `withCodecExamples`, `examplesConform`, and `trialRequests` with
  `trialTarget`, the request that the reference page sends when a reader tries
  an operation (`scripts/swagger-trials.js` observes Swagger UI). The format
  of an integer whose bounds are a format's (`int64`, `uint32`, ...) is
  written beside its bounds.
- Aliases: `aliasAt`, `summarised`, `renamedSegments`, and `alsoPostAs`, the
  `POST` of an endpoint answered under both methods, with its own operation.
- A client on http-client over TCP (with keepalive), TLS or a Unix socket
  (`openUnix`; a busy listener makes a connection wait for room), whose
  failures are values (`Failure e`): `call`, `withCall` (a pull reader),
  `withSource` (a Conduit source), `callEach`, `callStrict`,
  `callStrictChoice`, `connect` for WebSocket endpoints, also over TLS, and
  `exchange`. Calls send one request and follow no redirect; a redirect is
  the failure `Redirected`. No proxy of the environment is used. `authorities`
  sets a private certificate authority; no setting turns the check of a
  certificate off. Credentials may be read before each request (`EachRequest`,
  `basicFile`).
- `maxAnswer` of `TransportSettings`, the most bytes of one answer, item of a
  stream or WebSocket message that a client reads: 64 GiB by default
  (`defaultMaxAnswer`), `Nothing` for none. The failures are `AnswerTooLarge`,
  `OversizedAnswer` and `RpcTooLarge`.
- Recovery by the rules of HTTP (`callWith`, `withCallWith`, `callEachWith`,
  `callStrictWith`, `connectWith`, `exchangeWith`, `withExchangeWith`, and
  `rpcWith`, `withRpcWith`, `runBatchWith` in `Warpy.Rpc`), with a policy
  (`Recovery`, `defaultRecovery`) that bounds the requests, the redirects and
  the waiting, and a hook told each `Step`. A server never reached
  (`Unreachable`) is told from a request that got no answer (`Unanswered`).
- JSON-RPC methods as values (`Warpy.Rpc`): typed parameters by position,
  results, batches, the envelopes of JSON-RPC 1.0, 1.1 and 2.0, `streamMethod`
  for a large result, and failures as values, over the client's transports.
- Tests that need no server package: the client talks over real sockets to a
  small HTTP server of the tests. A property runs 10 cases, set in
  `test/SpecHook.hs` (`--qc-max-success` sets more).
