# Changelog

All notable changes to warpy are documented in this file. The server,
[warpy-server](https://github.com/jprupp/warpy-server), has its own, and is
released with the same version.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.0.0/),
and this project adheres to [Semantic Versioning](https://semver.org/spec/v2.0.0.html).

## [Unreleased]

### Removed

- The field `tags` of `SocketEndpoint`: nothing read it, and no function
  could set it.

### Fixed

- `Warpy.Pattern.patternText` groups top-level alternatives, so that the
  anchors bind all of them: `^(?:a|b)$`, no longer `^a|b$`.
- A body read in pieces by a client, over the bound on answers, reports the
  bound that was set, not 0 when none was.

## [0.1.0]

### Changed

- Long answers are streams, and this breaks the API of the first versions.
  `jsonList` and `jsonLines` now give `Response (Stream a)`, no longer
  `Response [a]`; the whole forms are `jsonListStrict` and
  `jsonLinesStrict`. `call`, `callWith`, `rpc`, `rpcWith` and `one` require
  `Whole`, and do not compile on an endpoint or a method whose answer is a
  `Stream`: read it with `withCall`, `withSource`, `callEach` or `rpcEach`,
  or whole with `callStrict` or `rpcStrict`. `callEach` and `callEachWith`
  take a `Stream`, not a list. `maxAnswer` bounds one item or chunk of a
  stream, not its sum. `Outgoing`'s `body` is a `Payload` (`Bytes` or
  `InPieces`), and `Pieces` is in `Warpy.Response`, not in warpy-server,
  which lost `servePieces`, `arrayPieces`, `linePieces`, `rawPieces` and the
  rest (see its changelog). The wire does not change: a stream's bytes are
  those of the same answer sent whole. New dependencies: conduit,
  base16-bytestring and stm.
- Streams inside objects: `Headed` (an object of a head's fields and a last
  field streamed) and `ArrayOfParts` (a list of such values), whose items
  are `Part h a` (`Opens h`, `Inside a`), nest to any depth; `writerOf`
  writes them, and their pages are still encoded in parallel. `Payload` has
  `Prepared`, an action that the server runs before the status, which sets
  up such a stream. `Whole (Either a b)` requires both.
- Items whose bytes are at hand (`Encoded`, `streamEncoded`): a list or
  lines of JSON sends them as they are, with no decoding and encoding
  again; the stream keeps its type, and the item, lazy, is decoded only if
  read. The store's serialized transactions are sent this way.
- Bytes as hexadecimal text, without quotes (`hexText`, `FormHex`), sent
  and read in parts: the raw blocks of Blockchain.info.
- `callStrictChoice` (and `callStrictChoiceWith`) reads whole an answer
  that is one of two streams, as a parameter chooses (`choice` of two
  streams).
- An example of a parameter is shown only if its codec writes it and reads
  it back, and only as the parameter's own example: the schema of a
  parameter has no examples, and `withCodecExamples` no longer adds them
  there. The codecs of warpy (`natural`, `bounded`, `bool`, `hex`,
  `enumCodec`, and so `flag`) have no examples, which Swagger UI sent when
  a reader tried an operation (`limit=0`, `brief=true`).
- The file writes what Swagger UI needs to send valid requests: one example
  as `example`, in the schema of a parameter, which Swagger UI shows as the
  field filled and nothing more, and sends even over a default, where a map
  of one example named `example1` showed a list to choose from beside the
  field (several examples are still a map, named by their values,
  shortened); the example of a list in one parameter as an array of its
  items (Swagger UI left the field empty), no empty default (it says no
  more than leaving the parameter out), a default above 2^53 as a string, the example `""` for a
  body of text without one (Swagger UI sent the word `string`), and, for
  the form of an endpoint answered under `POST` too, only the required
  fields and those with an example, each with it, and the others named in
  its description (Swagger UI filled and sent every field).

- `call`, `withCall`, `callEach`, `callStrict`, `connect`, `exchange` and
  `withExchange` send one request and follow no redirect. Before,
  http-client followed up to ten by itself: it sent the request again,
  turned a `POST` into a `GET` after a 302 or a 303, and sent the
  `Authorization` header to whatever host the `Location` named. A
  redirect that the endpoint does not list is now the failure `Redirected`,
  with its status and its `Location` (`exchange` gives it as `Answered`).
- `connect` lets an asynchronous exception (a `cancel`) through instead of
  making it an `Unanswered` failure.
- A transport no longer uses a proxy named in the environment (`http_proxy`,
  `https_proxy`, `no_proxy`, in either case): every request goes straight
  to the host of its URL, or to its Unix socket. Before, it did on plain
  `http`, sending its credential there in clear; it failed every `https`
  call as `Unreachable` ("TLS is not supported"); and it broke requests
  over a Unix socket, written for a proxy with the whole URL as their
  target.

### Added

- Streams (`Warpy.Stream`): `Stream a`, the items of an answer sent and read
  in parts, by pages that the server reads ahead (`stream`, `streamUntil`,
  `streamOf`, `readingAhead`, `drain`), so that a long list, the events of a
  node or a raw block of hundreds of megabytes costs a few pages, not its
  length, on either side. The description alone says how a stream is sent
  and read: its `Form` (`ArrayOf`, `HexString`, `InField`, JSON lines, bytes)
  writes it (`framing`) and reads it (`readerOf`), and the type family
  `Whole` makes `call` a compile error on it. Responses: `jsonStream`,
  `octets`, `streamed`, with `jsonList` and `jsonLines`. Client: `withCall`
  (a pull reader), `withSource` (a Conduit source), `callEach` (a callback),
  `callStrict` (the whole, within `maxAnswer`), their `...With` forms,
  `Exchange` with `withExchange` and `withExchangeWith`. JSON-RPC:
  `streamMethod` for a large result, read with `withRpc`, `rpcEach` or
  `rpcStrict`. The OpenAPI file documents a stream as its array or string.
- `maxAnswer` of `TransportSettings`, the most bytes of one answer that a
  client reads, 64 GiB in `defaultTransportSettings` (`defaultMaxAnswer`),
  `Nothing` for no bound. The default is 64 GiB, at least twice the most
  detailed answer about the largest block that Bitcoin Cash can ever have,
  2,000 MB (the ceiling of its adaptive limit). Measured on a block of the
  smallest standard transactions (85 bytes, every output spent), the
  store's `/blockchain/rawblock/:block` gives 10.31 bytes of JSON for each
  byte of block and the node's `getblock` at verbosity 3 gives 12.90; with
  room for mainnet's longer addresses and amounts, 11 and 13.5. Twice
  2,000 MB at 13.5 is 54 GB, and the next power of two is 64 GiB. The
  bound is a ceiling, not memory set aside, but `call` holds the whole
  answer: read whole blocks as a stream (`withCall`, `callEach`), and set a
  lower bound on a small machine. (A first version took 512 MiB, for a block
  of 32 MiB.) It bounds the body of `call`, `callStrict` and `exchange`,
  each item of a stream and the bytes of an item not ended yet, and each
  message and frame of a WebSocket (which ends with `Closed 1009`). A
  `Content-Length` over it fails before the body is read. The new failures
  are `AnswerTooLarge` (`Failure`), `OversizedAnswer` (`Exchanged`) and
  `RpcTooLarge` (`RpcFailure`); `callWith` does not repeat them. Before, a
  server that sent without end filled the client's memory. Code that builds
  `TransportSettings` by position needs the new last field.
- `trialRequests` and `trialTarget`: the request that the page of the
  reference sends for each operation when a reader tries it without typing,
  or its blank parts, for a server's test that every example of its file
  is answered. `scripts/swagger-trials.js` observes what Swagger UI sends.
- `callWith`, `withCallWith`, `callEachWith`, `callStrictWith`,
  `connectWith`, `exchangeWith`, `withExchangeWith`, and in `Warpy.Rpc`
  `rpcWith`, `withRpcWith` and `runBatchWith`: calls that recover by the rules
  of HTTP, with a policy (`Recovery`, `defaultRecovery`) that bounds the
  requests, the redirects and the waiting, and a hook told each `Step`.
  They wait the `Retry-After` of a 429 or a 503 (seconds or a date) or a
  backoff, send again after a 408, a 413 with `Retry-After`, a connection not
  made, and, for a request that may be sent twice, a 502, a 504, a 503
  without `Retry-After` or no answer; follow 301, 302 (safe methods), 303
  and 307/308, sending to another origin no credential and no header that
  the endpoint wrote but `Accept` and the `Content-Type` of a body, and
  never going from `https` to `http`; and read a credential of
  `EachRequest` again once after a 401. A stream is recovered only before its
  first item. `DESIGN.md`, section 6, has the rules and what was rejected.

- Endpoints as values (`Endpoint i o`), described with an applicative
  request (`Request i a`) of path segments, captures, query parameters,
  headers and a body, each read with a codec (`Codec a`) that the server
  parses with, the client renders with and the documentation shows.
- Responses (`Response o`) from aeson `Encoding`s, with statuses and headers
  chosen by the value, text, bytes and a choice of two forms.
- The errors of an API (`Errors e`), with the error of a wrong method,
  which a server answers 405 with `Allow`.
- Schemas (`Schema`) and their validator, the property `conforms` that holds
  a hand-written schema to its encoder, and the OpenAPI 3.1 generator, as
  JSON and YAML.
- A client on http-client (`call`, `withCall` and `callEach` for streams read
  one item at a time, `connect` for WebSocket endpoints), over TCP, TLS or a
  Unix socket, whose failures are values (`Failure e`).
- JSON-RPC methods as values (`Warpy.Rpc`): typed parameters by position,
  results with their codecs, batches, the envelopes of JSON-RPC 1.0, 1.1 and
  2.0, and failures as values, over the client's transports.
- Examples as typed values: `exampleAnswers` (shown as the response writes
  them, at their status), `exampleRequests` (the bodies the client renders),
  and parameter examples through the codec at its use (`withCodecExamples`).
- `documentError`: an error of the API in one endpoint's words, with its
  description and an example encoded by the API's errors.
- `ErrorHeader`, in the field `headers` of `Errors`: a header of some errors,
  as `Retry-After`, that the server sends (`errorAnswer`) and the
  documentation shows, from one description; `undocumentedHeaders` for a
  property test.
- The format of an integer whose bounds are exactly a format's (`int64`,
  `uint32`, ...), written beside its bounds (`integerFormat`).
- `examplesConform`: every JSON example of an API that its schema refuses.
- `openApi` takes the API's `Errors`, for the headers of errors.
- A codec may refuse to write a value (the field `refuse` of `Codec` and of
  `BodyCodec`, and `refusing`): the client then fails the call with
  `Unwritable`, naming the parameter and the reason, before it sends
  anything. `renderRequest` and `incomingOf` answer `Either Refusal`, and
  `requestRoundTrips` counts a refused input as a failure.
- Patterns of strings (`Warpy.Pattern`): built from combinators, checked by
  the validator, written as the `pattern` of JSON Schema (field `textPattern`
  of `Str`, and `matching`).
- `withFields`: an object schema extended with fields.
- `nullableJson` and `booleanJson` in `Warpy.Json`.
- `refusedWith`: a part of a request whose refusals are worded by the
  endpoint, given to `Errors.param` as `ParamError`'s `Worded`, with the
  refusal (place, name, text refused and the codec's reason) inside.
- `jsonLines`: a response of JSON values one a line
  (`application/x-ndjson`), a stream that may have no end, read one value at
  a time and documented with the schema of one line.
- `alsoPostAs`: the `POST` of an endpoint answered under both methods, with
  its own operation name, summary and description in the documentation.
  `Endpoint`'s `alsoPosted` is now a `Maybe Posted`.
- A test that `openApi` refuses two different schemas of one name.
- The client tells a server that was never reached (`Unreachable`: nothing
  was sent) from a request that got no answer (`Unanswered`: it may have
  run), and so do `exchange` (`NotConnected`) and the JSON-RPC client
  (`RpcUnreachable`). A request is never sent twice.
- `RpcRefused` keeps the status and the first 1000 bytes of the body.
- Every connection has TCP keepalive, with the system's timing
  (`connectTcp`); `withTimeout` bounds one call on the same connections.
- A connection to a Unix socket whose listener is busy (its queue of waiting
  connections is full) waits for room, as a blocking socket does, until the
  listener accepts, the bound on the call (`withTimeout`) passes or the
  caller cancels the call. The `network` package makes sockets non-blocking,
  and on Linux such a socket fails at once with EAGAIN in that case. On the
  non-threaded runtime, and off Linux, the connection is made as before and
  fails (`unixTransport` says why).
- `openUnix`, beside `connectTcp`: a socket connected to a Unix path, with
  the wait for room that `unixTransport` has when the listener's queue is
  full, for a client of another protocol (a ZeroMQ subscriber) that would
  otherwise fail at once with EAGAIN. Fails with `CannotConnect`.
- `EachRequest` credentials, read before each request, and `basicFile`
  for a file of `user:password` such as a node's cookie file.
- WebSocket over TLS (`wss`) in `connect`, for a base URL of `https`.
- crypton-connection and tls in place of http-client-tls.
- `authorities` of `TransportSettings`: the certificate authorities of a
  server, as a file of PEM, in place of the system's, for a private
  authority. There is no setting that turns the check of a certificate off.
- Tests that need no server package: the client and the JSON-RPC client
  talk over real sockets to a small HTTP server of the tests.
  A property runs 10 cases, set once in `test/SpecHook.hs`
  (`--qc-max-success` sets a longer run), and the edges that random cases
  meet by chance only are examples: the largest number and the empty text
  of each codec, a list or stream of no item and one cut in pieces of one
  byte, the four pairs of networks of a codec of addresses. A call over a
  socket is tested once for each thing that only a socket shows.
- `aliasAt`: an endpoint at another path, its fixed segments renamed by a
  function, under its own operation name (and its `POST`'s, for an endpoint
  also posted under a name of its own), without a record update;
  `summarised` gives it its own summary, and `renamedSegments` renames the
  segments of a request.
- `ParamError`'s `Unknown` carries the parameters that the route takes
  beside those it refused, for an application that names both.
