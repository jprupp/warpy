# The design of warpy

How warpy works and the rules it follows. The exact types and functions
are in the Haddock of each module; this file names the modules.

1. [Overview](#1-overview)
2. [Describing an API](#2-describing-an-api)
3. [Serving](#3-serving)
4. [Calling](#4-calling)
5. [OpenAPI](#5-openapi)
6. [Packaging](#6-packaging)

## 1. Overview

warpy is a library for JSON web APIs on Warp. Its one idea: **an endpoint
is a plain Haskell value** that says everything about it: method, path,
parameters, body, responses, errors and documentation. Three readers use
the same value:

```text
                 Endpoint i o
              (one plain value)
                      |
      +---------------+----------------+
      |               |                |
    serve            call           openApi
 (warpy-server)     (warpy)         (warpy)
 a route with a   a typed call    an entry of the
 typed handler    over HTTP       OpenAPI file
```

What the server reads is what the client writes and what the
documentation says, because there is nothing else to read.

```haskell
data GetBlock = GetBlock {hash :: BlockHash, notx :: Bool}

-- GET /block/{hash}?notx=true
getBlock :: Endpoint GetBlock BlockData
getBlock =
  tagged ["Blocks"] (get "Block by hash" request (json blockJson))
  where
    request =
      GetBlock
        <$ segment "block"
        <*> capture "hash" blockHash (.hash)
        <*> flag "notx" "Leave the transaction hashes out" (.notx)
```

In `Endpoint i o`, `i` is what the client sends (one ordinary type: a
record, a tuple or a single value) and `o` what it gets back. A handler is
a function `i -> IO o`; a call takes an `i` and gives an `o` or a failure.

Two packages, each in its own repository: **`warpy`** (descriptions,
OpenAPI generator, client) and **`warpy-server`** (the server on Warp and
the documentation site). warpy knows nothing of Bitcoin; its first user is
haskoin-store, and some examples come from it.

**Words used here:**

- **piece**: one part of a request description: a path segment, a query
  parameter, a header or the body.
- **selector**: the function that takes a piece's value out of the input
  `i`, such as `(.hash)`. The client uses it to write the request.
- **codec**: a value that reads and writes a parameter type as text
  (`Codec`), or a body type as JSON (`Json`).
- **form**: a body of type `application/x-www-form-urlencoded`, whose
  fields are read as query parameters.
- **stream**: an answer sent and read item by item in constant memory
  (`Stream`). A **page** is one batch of its items, made by one action of
  the handler. Its **stream form** is how the items are laid out in the
  body (a JSON array, one value a line, ...).
- **route**: an endpoint joined with its handler on the server.
- **recovery**: what the client does after an answer that HTTP says can be
  retried or redirected (`callWith`).

## 2. Describing an API

### Requests

A request is described by `Request i a` (`Warpy.Request`), an applicative
functor. Each piece that carries a value takes its selector last.

| Piece | Reads |
| --- | --- |
| `segment "block"`, `path "block/best"` | fixed path segments |
| `capture "hash" codec sel` | a path segment, with a codec |
| `required "txids" codec sel` | a query parameter that must be there |
| `optional "limit" codec sel` | a query parameter that may be missing (`Maybe`) |
| `defaulted "offset" 0 codec sel` | missing means the default, which the documentation shows |
| `flag "notx" doc sel` | `true` or `false`; missing means `false` |
| `repeated "a" codec sel` | `?a=1&a=2`, a list |
| `header "X-Thing" codec sel` | a header (`optionalHeader` if it may be missing) |
| `body bodyCodec sel` | the body (below) |
| `doc "text" piece` | a parameter's description in the documentation |

The server runs the applicative to parse: each piece reads its value, and
the constructor builds the input. The client runs the selectors to render:
each value is taken out of the input and written where its piece says.
The documentation lists the pieces, which an applicative shows without
running anything (a monadic parser could not be documented or rendered).
Order matters only for the path; query parameters, headers and the body
may come in any order. `within` reuses the description of a part of an
input, such as paging parameters shared by many endpoints.

**The round-trip law**: parsing what the client rendered gives back the
same input. `requestRoundTrips` (`Warpy.Endpoint`) checks one endpoint
and one input; an application runs it as a property test for every
endpoint, which catches a selector pointing at the wrong field. A refused
input (below) counts as a failure, so tests generate writable inputs and
test refusals apart.

### Codecs

A `Codec a` (`Warpy.Codec`) is a record: a name and a schema for the
documentation, `parse` (text to a value or a reason) for the server,
`render` (value to text) for the client, `refuse`, and examples.

`render` is total. A value that cannot be written (an address of a kind
the network does not have) is caught by `refuse`, which gives the reason;
it is `const Nothing` for most codecs, and `refusing` adds a check. The
client asks `refuse` before it sends anything, and the call fails with
`Unwritable`, nothing sent. The server never asks: what it parsed is
valid.

Shipped codecs: `textCodec`; `natural` (decimal digits only, no sign, no
spaces, no other base, at most 40 digits); `bounded`, which refuses what
does not fit instead of wrapping; `bool` (`true`, `false`); `hex`;
`enumCodec`; and `separated`/`separatedOrEmpty` for a list in one
parameter, which split on any of a set of separators and join with the
first (`separated "|," address` reads `a|b,c`). `spaced` makes a codec
ignore white space. An application writes its own codecs as records.

### Values known at run time are arguments

What is known only at start, such as the network a store serves, is a
function argument: `getBalance :: Network -> Endpoint Address Balance`.
The server routes `getBalance net`, the client calls `getBalance net`, and
the documentation of a Bitcoin Cash store shows CashAddr in its examples.
An endpoint is a value, and a value may be computed; there is no context
type parameter and no global setting, so two networks in one program just
work. The server's limits (the largest page) are the handler's to enforce.

### Bodies and forms

A body piece takes a `BodyCodec`: `jsonBody most json`, `textBody
contentType most codec` (text read with a parameter codec, such as the
hexadecimal of a transaction) or `rawBody contentType most schema`. `most`
is the largest body in bytes; past it the server stops reading and answers
`BodyTooLarge`. An endpoint has at most one body; the server refuses two
at start.

**Forms.** Query parameters are looked up in the query string, then in a
form in the body, so that long lists fit in a `POST`. By default a body is
a form when, as RFC 9110 has it, its content type is
`application/x-www-form-urlencoded` (parameters such as `charset` aside)
and its method is not `GET`, `HEAD` or `DELETE`, whose content has no
meaning: a `GET` with a body is answered as if it had none. A form-shaped
body sent as `text/plain` is text. A form posted to a route that takes a
body of its own gives parameters, and the route's body is missing: a
form's bytes are never read as the body. The server setting `readsForm`
changes the rule.

**`alsoPost`** makes a `GET` endpoint answer `POST` with its parameters in
a form; the documentation shows it as its own operation, named after the
`GET`'s with `_post` added (`alsoPostAs` gives it its own name and words).

**`aliasAt name rename e`** serves `e` at a second path: its fixed
segments renamed, under its own operation name, since an OpenAPI file
with one name twice is refused. `summarised` gives it its own summary.

The rest of what can be said of an endpoint (`tagged`, `operation`,
`describedAs`, `deprecate`, `errorsAt`, examples) is in `Warpy.Endpoint`.

### Responses

A `Response o` (`Warpy.Response`):

| Builder | Answer |
| --- | --- |
| `json` | one JSON value, 200 |
| `jsonList` | a JSON array, as a stream |
| `jsonLines` | one JSON value a line, `application/x-ndjson`, as a stream |
| `jsonListStrict`, `jsonLinesStrict` | the same bytes, read whole into a list: for lists small by nature |
| `jsonStream` | a JSON value made of streamed items, in a stream form |
| `octets`, `hexText` | bytes, or the same bytes as hexadecimal text, as a stream |
| `text` | a value written by a parameter codec, `text/plain` |
| `bytes` | raw bytes, whole |

`statuses` lists the success statuses and maps the value to its status (a
health check answers 200 or 503 with one type, and the client reads both).
`withHeaders` adds headers computed from the value; `withContentType`
replaces the content type.

**JSON is written from an aeson `Encoding`.** A `Json a` (`Warpy.Json`)
holds an encoder, a decoder from `Value`, a schema, a name and examples.
The server writes the encoding straight to the body, chunk by chunk; it
never builds a `Value`.

**A parameter chooses the form of an answer, not `Accept`.** An endpoint
that answers JSON or, with `format=hex`, hexadecimal text, has the
response `choice a b`, of type `Either`: the handler's value chooses, the
client reads by the answer's `Content-Type`, the documentation lists both.
There is no negotiation on `Accept`, which would make answers harder to
document and to cache.

### Streams

An answer whose type is `Stream a` (`Warpy.Stream`) is sent while it is
read and read the same way, in constant memory.

**Making one.** A handler gives pages, each read by an `IO` action:
`stream` (a list of actions), `streamUntil` (an action may give `Nothing`,
which ends the stream: later actions are not run, those running ahead are
cancelled, and the closing bytes are written; the list may be infinite),
`streamOf` (items in hand, sent as one body), and the same two of items
whose bytes are at hand, `streamEncoded` and `streamOfEncoded` (below).

**Reading ahead.** The server runs the first action before it sends the
status, so an error there is still answered with its status. It then reads
and encodes up to n pages at once, each in its own thread, and writes them
in order; n is 4 unless `readingAhead` says otherwise. A one-page answer
starts no thread. A first action that gives no items sends the status at
once, for a stream of events whose first item may be long in coming. An
end by `Nothing` is normal; a cut connection is a failure, which the
client sees as one, never as a short list.

**Stream forms** (`Form`, `JsonForm`). One value says how items are both
written (`framing`, `writerOf`) and read (`readerOf`, fed the chunks of
the body as they come). The bytes are those of the same answer sent whole:

| Form | Bytes |
| --- | --- |
| `ArrayOf j` | `[`, items between commas, `]` |
| lines | each item, then a newline; blank lines skipped when read |
| `HexString` | a JSON string of the hexadecimal of the byte items |
| `InField "result" f` | `f` as the first field of an object |
| `Headed h "tx" f` | an object: fixed fields first, then the long field `tx` in form `f`, last |
| `ArrayOfParts f` | an array of `Headed` objects |
| octets, hex text | the bytes as they are, or as hexadecimal text |

For `Headed`, the stream holds `Opens` items (an object's fixed fields)
and `Inside` items (entries of its long field). Forms nest:
`InField "blocks" (ArrayOfParts (Headed blockHead "tx" (ArrayOf tx)))` is
a list of blocks with every transaction streamed. A stream that breaks its
form (an item before its head) is an error: answered as one before the
status, a cut connection after.

**Bytes at hand.** When a handler holds the bytes the codec would write
(a transaction stored serialized, whose JSON is their hexadecimal),
`streamEncoded` takes pages of `Encoded` items, and `streamOfEncoded` a list
of them in hand: those bytes and the item, lazy.
Arrays and lines send the bytes; other forms, and `drain`, use the item.
The stream's type is unchanged. That the bytes match the codec is the
handler's promise, for the application's tests to check.

**`Whole`.** `call`, `callWith`, `rpc`, `rpcWith` and `one` require
`Whole o`, a type family that is a type error, naming the calls to use,
when `o` is a `Stream`. A streaming endpoint cannot be read whole by
mistake.

The documentation shows a stream as the whole value it makes; lines as
the schema of one line with `x-warpy-sequence: true`, since OpenAPI 3.1
has no schema for the items of a sequence.

### Errors

An API has one error type of its choosing, and one `Errors e`
(`Warpy.Error`) shared by server, client and documentation. It says how to
write an error (status, headers, JSON) and read one back; which exceptions
thrown by a handler are errors of the API (`caught`); the errors for a
request that does not parse (`param`), no route (`notFound`) and a wrong
method (`methodNotAllowed`); what to do with any other exception
(`internal`: log it, answer a 500); and what the documentation lists.

A handler stops early by throwing (`throwIO`) an error of the API, and
stays in plain `IO`. An asynchronous exception (a timeout) is never
answered: it goes on to Warp.

`ParamError` says what was wrong with a request, with what a message
needs:

| Constructor | When |
| --- | --- |
| `Missing place name` | a required parameter is not there |
| `Invalid place name text reason` | a value does not parse |
| `Unknown names taken` | parameters the endpoint does not take, and those it does |
| `BodyTooLarge most` | the body is over the limit |
| `BadBody reason` | the body does not parse |
| `Worded words refusal` | a refusal in the endpoint's own words |

The place is `InPath`, `InQuery`, `InHeader` or `InBody`. The API's
`param` turns each into its own error and sentence. `refusedWith words
piece` gives a part of one endpoint's request its own words; the nearest
words win.

Unknown parameters are refused by default: `limt=10` is an error, not a
silent default. Every parameter is parsed in the order of the pieces
before the handler runs, and the first error is answered, so list pieces
in the order their checks should come. Checks that span parameters or
need the server's state stay in the handler.

## 3. Serving

`warpy-server` (`Warpy.Server`) makes a WAI application from settings and
routes:

```haskell
routes st = [serve getBlock (blockHandler st), serve health (\() -> healthHandler st)]

main = case application (defaultSettings (info "Blocks" "1.0") apiErrors) (routes st) of
  Left problems -> mapM_ print problems
  Right app -> Warp.run 3000 app
```

`application` refuses, at start, two routes with the same method and path
pattern, a request with two bodies, and an OpenAPI file that cannot be
written.

### Routes, context and metadata

`serve` takes a handler `i -> IO o`; `serveWith` one that also gets the
per-request context `r`; `serveSocket(With)` serves a WebSocket;
`serveReply(With)` takes a handler that builds its own status, headers and
body (`Outgoing`): its input is still parsed, but the compiler no longer
holds its answer to the response, so use it only where a typed response
cannot say what is needed.

A `Route r m` carries two things warpy never looks into: **metadata** `m`,
set with `withMeta` (a cost class for admission, a metrics name), and the
**context** `r` that `around` makes for each request (a database snapshot,
a logger).

**`around`** wraps every request that matched a route. It gets the
metadata, the `RouteInfo` (method, path template, summary, a metrics
name), the raw request and the function that answers. It may answer
itself (a full server answers 429), or run the rest with a context. The
answer is sent inside `around`, so a streamed answer stays inside what
`around` set up. `observing record respond` tells `record` the status,
the byte count and whether the body went out whole; it costs a copy of the
answer, so it is used only on routes that are measured. That is all warpy
offers for cross-cutting work: plain functions, no monad stack.

### What happens to a request

1. The documentation site answers its own paths.
2. The router finds the route. None: the `fallback` error if set, else
   `notFound`, or 405 if the path has other methods.
3. With `readBodyFirst` (default on), the body is read within the route's
   limit (`maxFormBytes` for a form); a longer one is refused.
4. With `refuseUnknown` (default on), parameters the route does not take
   are refused. With `readBodyFirst` off, a form's fields are checked
   after step 5, once the body is read.
5. `around` runs.
6. The request is parsed; an error goes to the API's `param`.
7. The handler runs; what it throws is answered by the error codec.

So a full server answers 429 to a request with bad parameters, but an
over-long body or an unknown parameter is refused before `around`.

### The router

A trie over path segments (`Warpy.Server.Router`), built at start: one map
lookup per segment and one codec test per capture tried.

- **A fixed segment wins over a capture**: `/block/best` never reads
  `best` as a hash.
- **Captures at one place are tried in route order**; if the rest of the
  path then fails, the next is tried.
- **A capture that does not parse is no match**: `/block/zzz` is
  `notFound`. With `badCapture = RefusedByRoute`, when no route takes the
  path with its captures parsed, the first route of its shape and method
  takes it, refuses its unknown parameters, then the segment as `Invalid
  InPath`, which `param` may answer as a 400 or a 404.
- **Empty segments are ignored**: `/block/best/` is `/block/best`.
- **`HEAD` is answered as `GET`**, without the body.
- **A wrong method gets 405** (RFC 9110, 15.5.6: the resource exists) with
  `methodNotAllowed` and an `Allow` header: the path's methods, `HEAD`
  where `GET` is, `POST` where `alsoPost` is, and `alsoAllowed` (`OPTIONS`
  with `Warpy.Cors.preflight`). `wrongMethod = NotFound404` gives a 404.
- **Unknown parameters** are those the matched route does not take.
- **`fallback`** answers whatever no route takes: a server that answers
  503 to everything while it prepares is its few live routes and a
  fallback. It is not in the OpenAPI file; an error from it that clients
  must know goes in each endpoint's errors.

### Settings

`defaultSettings info errors`, changed by record update:

| Setting | Default | What it changes |
| --- | --- | --- |
| `around` | runs the rest with `()` | the wrapper of matched requests |
| `readBodyFirst` | `True` | read the body before `around` |
| `refuseUnknown` | `True` | refuse parameters the route does not take |
| `readsForm` | `formsAsHttpSays` | which bodies are forms (`formsInAnyMethod`: any method) |
| `maxFormBytes` | 1 MiB | the largest form |
| `badCapture` | `NoMatch` | `RefusedByRoute` (above) |
| `fallback` | `Nothing` | the error for what no route takes |
| `apiInfo` | given | the API as a whole, for the OpenAPI file |
| `docs` | `Just (docsUnder ["docs"])` | the documentation paths; `Nothing` for none |
| `wrongMethod` | `NotAllowed405` | `NotFound404` |
| `alsoAllowed` | `[]` | methods a middleware answers everywhere |

### The documentation site

By default: the Swagger UI page at `/docs/`, the OpenAPI file (made once
at start) at `/docs/openapi.json` and `/docs/openapi.yaml`, and the page's
files under `/docs/swagger-ui-VERSION/`, cached for ever since the path
holds the version. `DocsPaths` places each (`docsUnder` puts all under one
prefix; the YAML is optional). The page uses relative paths, so it works
under a proxy prefix; for the same reason a file whose `Info` names no
servers is served with a relative one (`./` at the root, `../` under
`/docs/`).

`Info` holds what concerns the whole API: title, version, description
(CommonMark), contact, licence, servers, and tags in display order.
Everything about one endpoint is in its value.

Swagger UI is vendored and embedded (`Warpy.Docs`; licence in
`data/swagger-ui/`), so the page works offline;
`scripts/update-swagger-ui.sh VERSION` updates it.

### WebSocket

`websocket` (`Warpy.Socket`) has a path and query parameters like any
endpoint, and a JSON codec for messages each way. It shares the router:
an upgrade request goes to the WebSocket route of its path, others to the
HTTP routes, so one path can serve both. The handler has two steps: before
the upgrade it gets the parsed input and may refuse by throwing an error
of the API, answered like any other; then what it returned gets a
`Channel` (`send`, `receive`, `close` with a code), where `receive` gives
a message, an undecodable message (the handler decides, say close with
1008), or the other end's close. OpenAPI has no WebSocket: the path gets
the extension `x-warpy-websocket` with the parameters and message schemas.

### CORS and compression

WAI middleware the application wraps around its app. `Warpy.Cors`:
`anyOrigin` adds `Access-Control-Allow-Origin: *`; `preflight` answers
every `OPTIONS` with 204. `Warpy.Compression`: zstd or gzip as
`Accept-Encoding` asks, compressed as a stream so a long answer still
leaves piece by piece; a level out of range is refused; `exempt` leaves
out the requests the application names.

## 4. Calling

`Warpy.Client`. A `Transport` is where and how requests go; a `Client e`
is a transport plus the API's error codec. The JSON-RPC client shares
transports.

### Transports

`newTransport` (`http`, `https`) and `unixTransport` take
`TransportSettings` and a base URL (`unixTransport` a socket path too).
`defaultTransportSettings`: no time bound, kept connections, no
credential, the system's authorities, answers up to 64 GiB.

- **Connections**: warpy opens its own (TCP, TLS over it, or a Unix socket;
  a busy Unix listener makes the connection wait, not fail). `connectTcp`
  and `openUnix` offer them to other protocols.
- **Keepalive** on every TCP connection, with the system's timing, so a
  call to a vanished machine ends. warpy invents no timer.
- **Kept connections**: a connection stays open after a call, for the
  next one, for about 30 seconds. A transport keeps two sets of them, one
  for the calls that may be sent again when a kept connection fails and
  one for those that may not ([Calls and failures](#calls-and-failures)):
  a `GET` and a `POST` never share a connection.
- **`timeout`**: `Nothing` waits as long as the server takes; a protocol
  that has a bound gives it. `withTimeout` changes it for some calls.
- **`connectionPerCall`**: `Connection: close`, a connection per call, for
  a server that holds idle connections open when it stops.
- **`credential`**: `Basic`, `Bearer`, or `EachRequest`, read before each
  request, for a node's cookie file rewritten at each start (`basicFile`).
  One that cannot be read fails the call as `Unreachable`. A credential
  shows as `<hidden>`, and no failure holds the request.
- **`authorities`**: a PEM file that replaces the system's authorities,
  for a server signed by a private one. The certificate and its name are
  always checked; nothing turns that off.
- **No proxy**: `http_proxy`, `https_proxy` and `no_proxy` are ignored;
  a request goes to the host of its URL or to its socket, so an
  environment variable cannot send a program's credentials elsewhere.
- **`maxAnswer`** bounds the body of `call`, `callStrict` and `exchange`,
  each item of a stream, and each WebSocket message; not a stream's total.
  A `Content-Length` over it fails before reading. The failure is
  `AnswerTooLarge`, never a part of the answer.

### Calls and failures

`call` renders the request, sends it, and reads the answer with the
response codec, or with the error codec for a status the response does
not list. Every failure is a value (`Failure e`, `Warpy.Error`):

| Failure | Meaning |
| --- | --- |
| `Refused status e` | an error of the API |
| `Unexpected status bytes` | neither a success nor an API error (bytes truncated) |
| `Undecodable status reason` | a success whose body does not decode |
| `Unreachable reason` | nothing sent: no connection, TLS failed, no credential |
| `Unanswered reason` | sent, or maybe, and no whole answer: it may have run |
| `Redirected status location` | a redirect the endpoint does not list |
| `Unwritable parameter reason` | nothing sent: a codec refused a value |
| `AnswerTooLarge bound` | the answer, or one item, is over `maxAnswer` |

`Unreachable` means the call may safely be made again; `Unanswered` that
it may have run. To keep that true, `call` follows no redirect (which could
turn a `POST` into a `GET` or carry `Authorization` to another host) and
sends its request once, but for the one case below. Retries and redirects
are `callWith`'s, asked for by name.

**A kept connection that the server closed.** The client keeps an idle
connection for 30 to 35 seconds, and a server closes one that was idle
about as long (Warp, Bitcoin Core and Bitcoin Cash Node: 30 seconds). A
client that pauses that long between two calls writes its next request on
a connection that the server has closed, and the request fails before any
answer. The rule, which RFC 9112 (section 9.3.1) allows a client:

- A call with an idempotent method (`GET`, `HEAD`, `PUT`, `DELETE`,
  `OPTIONS`, `TRACE`: twice does what once does) may be sent again on a
  new connection when a kept one fails before any answer. The caller sees
  only the answer.
- Any other call is sent once. It fails with `Unanswered`: the failure
  looks the same when the server ran the call and died, and only the
  caller knows whether a `POST` may run twice.

Never sent again: a call whose bound passed (`timeout`), since the server
may be at work on it; a call that failed on a connection it opened
itself; a call whose answer began. `connectionPerCall` keeps no
connection, so the rule never acts there, and a WebSocket opens its own.

This is not a step of `callWith`: there is no wait, the hook is not told,
and the bounds do not count it. `callWith` could not do it: it cannot tell
a kept connection from a new one, so it would wait its backoff after each
pause of the caller, and it repeats a call whose bound passed. The retry
is http-client's, which decides it for a whole set of kept connections,
not for one request: hence the two sets of a transport.

One cost: when the new connection cannot be made, the failure is
`Unreachable`, though the first sending may have reached a server that
then died. The call is idempotent, so making it again, as `Unreachable`
allows, is still safe.

**Streams.** `withCall` gives an action a pull reader (`Nothing` after the
last item); the connection closes when the action ends, read to the end
or not. `withSource` gives a Conduit source, `callEach` a callback that
stops by giving `False`, and `callStrict` (and `callStrictChoice`) the
whole list within `maxAnswer`, for answers known to be short. A failure
mid-stream ends the items and makes the call `Left`, whatever the action
returned. An answer not of the stream's form before its first item (an
error) is read whole and decoded as an answer.

**WebSocket.** `connect` opens `wss` over the same TLS as `https`, `ws`
otherwise. A refused handshake gives the status but no API error.

### Calls that recover

`callWith recovery` (likewise `withCallWith`, `callEachWith`,
`callStrictWith`, `connectWith`, `exchangeWith`, and `rpcWith` and
`runBatchWith` in `Warpy.Rpc`) takes the steps an answer says lead to
success, within the caller's bounds, and gives what the plain call gives:
the value, or the last failure, same type.

```haskell
r <- callWith defaultRecovery client endpoint input
```

A method is **safe** when it changes nothing (`GET`, `HEAD`, `OPTIONS`,
`TRACE`) and **idempotent** when twice does what once does (the safe ones,
`PUT`, `DELETE`). A request is **repeatable** when idempotent, or when the
caller sets `repeatable` for a `POST` that only reads. The **origin** of a
URL is its scheme, host and port. Rules act only on statuses the endpoint
does not list (a documented 503 of a health check is returned).

| What came back | What `callWith` does |
| --- | --- |
| 429; 408; 503 or 413 with `Retry-After` | not done: wait, send again, any method |
| 503 without `Retry-After`; 502; 504 | a proxy may have passed it on: again, if repeatable |
| `Unreachable` | again after the backoff, any method |
| `Unanswered` | again after the backoff, if repeatable |
| 307, 308 | the same method and body at the location |
| 303 | a `GET` of the location (`HEAD` stays), no body, read as the endpoint's answer |
| 301, 302 | followed for a safe method; otherwise `Redirected` |
| 401, with an `EachRequest` credential | re-read it and send again at once, once a call |
| anything else | returned |

A wait is the `Retry-After` (seconds or a date), else the `backoff`. A
301 or 302 of a `POST` is not followed: sending it again might run it
twice, and turning it into a `GET` changes what the call means.

**Bounds** (`Recovery`; `defaultRecovery` in brackets): `maxRequests`
(10), `maxRedirects` (5), `maxWaiting` in all (60 s), and a `backoff` of
1 s doubled up to 32 s. A wait that would pass the bound is not waited:
the call ends at once with its failure. Waits go through `sleep`, so tests
record them and a caller may add randomness.

**Redirects, safely.** To the transport's own origin go every header and
the credential; to another origin only `Accept` and a 307/308 body's
`Content-Type`, since warpy cannot tell a header holding a key from a
harmless one. Never followed: `https` to `http`, `https` on an `http`
transport, another origin on a Unix socket, a location with a user and
password, another scheme, a loop.

Stream calls recover only before the first item, `connectWith` only the
handshake. The caller does not learn which request failed; the hook
`onStep` is told each `Step` before it is taken, and `GivingUp` when a
bound or rule stops a call that could have gone on.

### JSON-RPC client

`Warpy.Rpc` calls JSON-RPC servers, such as Bitcoin Core and Bitcoin Cash
Node, over a `Transport`. A `Method p r` is a value like an endpoint: a
name, a summary, parameters as an applicative with selectors (`param`,
`optionalParam`; `paramsRoundTrip` is their law), a result codec, and its
error codes. Parameters are positional; only trailing optional ones may
be left out. The `RpcClient` chooses the envelope: JSON-RPC 1.0, 1.1 or
2.0.

`rpc` reads a whole result. A method made with `streamMethod` has a
`Stream` result, read from the field `result` (which must come first, as
both nodes write it) with `withRpc`, `rpcEach` or `rpcStrict`. `one` makes
a call of a batch, batches combine as an applicative, and `runBatch` sends
them; each call gets its own typed answer, matched by id. `RpcFailure`
tells apart: the server's error object, read whatever the HTTP status
(`RpcFailed`); a refusal without JSON-RPC, such as a 401, with the start
of the body (`RpcRefused`); an answer cut short (`RpcCutShort`) or too
large (`RpcTooLarge`); not JSON-RPC (`RpcMalformed`); no answer
(`RpcNoAnswer`); nothing sent (`RpcUnreachable`). Which error codes mean
"not now" (a node's -28) is the application's to say.

## 5. OpenAPI

`Warpy.OpenApi` writes an OpenAPI 3.1.1 file, with JSON Schema 2020-12,
from the endpoints and `Info`. It is one ordered tree (`Warpy.Tree`), so
keys keep the order written, written as JSON and as YAML (by warpy's own
small emitter). YAML is for this file only; bodies are JSON. Named schemas
go in `components`; two different schemas with one name are refused, and
the same schema twice is one.

### Schemas

A `Json a` holds a schema written by hand beside its encoder
(`Warpy.Schema`), which leaves encoders as fast as they are and lets an API
move one type at a time. A property test keeps it true: `conforms json x`
encodes `x`, validates it with warpy's own validator, decodes it back, and
lists problems with the path of each field. A precise schema is checked
precisely, so write schemas precisely. `undocumentedTypes` lists types
whose schema is still `anything`.

- **Objects refuse fields they do not list** (except `openObject`). An
  object with another's fields plus more is written whole with
  `withFields`, not as `allOf`, whose parts JSON Schema checks one by one.
- **Nullable**: `nullable` and `nullableJson`. An unknown number is
  `null`, never `0`.
- **Integer formats are derived** from exact bounds (`integerFormat`): an
  `Int64` gets `int64`, a `Word64` `uint64`. Never set by hand.
- **Patterns** (`Warpy.Pattern`) are built from combinators (`literal`,
  `charIn`, `digit`, `<>`, `alternatives`, `times`, `perhaps`,
  `anyNumberOf`, `oneOrMore`), matched by warpy's own matcher, and written
  anchored in the syntax that ECMA-262, Python and PCRE read alike; a test
  compares the matcher with Python's `re`. Beyond that, use a `format`,
  shown and not checked.

### Examples

**An example is a Haskell value written by the codec that writes the real
thing**, so it cannot disagree with the wire; never text.

| Example of | How |
| --- | --- |
| a type | the examples of its `Json a` |
| one endpoint's answer | `exampleAnswers`, shown under the status and content type it is sent with |
| a request body | `exampleRequests`, rendered by the client |
| a parameter | `withCodecExamples` on its codec where it is used |
| an error, in one endpoint's words | `documentError errors "description" value` |

**Parameter examples are sent**: Swagger UI's "Try it out" fills fields
from the file, so an example must be valid on the server or absent.
Parameter examples come only from the codec at the parameter's use, shown
only if `refuse` allows and `parse` reads them back; a codec schema's
examples are dropped from parameters. warpy's codecs carry none (a library
cannot know what a server answers well). `trialRequests` gives, for each
operation, what the page sends on "Execute" without typing, by the rules
Swagger UI follows; a server's test fires each at its handlers and
demands success. `test/data/toy-trials.jsonl` holds what Swagger UI was
seen to send (`scripts/swagger-trials.js` observes it again). The
generator writes examples, defaults and forms in the shapes that the
page fills as meant (the comments of `Warpy.OpenApi` give each case).

`examplesConform` validates every JSON example against its schema: a
failure is a schema that refuses what the server sends.

**Error headers.** A header some errors carry (`Retry-After` on a 503) is
an `ErrorHeader e` in `Errors`: name, description, schema, the statuses
that show it, and its value for an error. The server sends it
(`errorAnswer`) and the file documents it; `undocumentedHeaders` finds an
error carrying one at a status that does not show it. The client's error
decoder sees status and body, not headers.

**Checking the file.** The tests check that every `$ref` resolves, path
parameters are declared once, operation ids are unique and every
operation has a response. `scripts/validate-openapi.py` validates the file
against the official schema of OpenAPI 3.1; the tests run it where Python
3 has `jsonschema`, and report it pending otherwise.

## 6. Packaging

Two packages, each at the root of its own repository, released together
at one version: **`warpy`** (github jprupp/warpy) and **`warpy-server`**
(github jprupp/warpy-server), which depends on it.

**The rule:** a program that only calls an API must not compile Warp,
WAI, http2 or the server side of websockets, nor carry Swagger UI.
Everything else is in `warpy`, the OpenAPI generator included (a client
may publish the file of the API it calls), and the WebSocket client,
which needs little beyond what http-client brings.

| Package | Module | Holds |
| --- | --- | --- |
| warpy | `Warpy` | the package in one import, except `Warpy.Rpc`, `Warpy.Pattern`, `Warpy.Tree` |
| warpy | `Warpy.Endpoint` | `Endpoint`, what can be said of one, `requestRoundTrips` |
| warpy | `Warpy.Request`, `Warpy.Response` | request and response descriptions |
| warpy | `Warpy.Codec`, `Warpy.Json` | parameter codecs; JSON codecs, `conforms` |
| warpy | `Warpy.Schema`, `Warpy.Pattern` | schemas and their validator; string patterns |
| warpy | `Warpy.Stream` | `Stream`, its forms and readers, `Whole` |
| warpy | `Warpy.Error` | `Errors`, `ParamError`, `Failure` |
| warpy | `Warpy.Socket` | WebSocket endpoints and channels |
| warpy | `Warpy.OpenApi`, `Warpy.Tree` | the generator; ordered JSON and YAML |
| warpy | `Warpy.Client`, `Warpy.Rpc` | transports, calls, recovery; JSON-RPC |
| warpy-server | `Warpy.Server` | routes, settings, `application` |
| warpy-server | `Warpy.Server.Router`, `Warpy.Server.Pieces` | the trie; sending a stream's pages |
| warpy-server | `Warpy.Server.Query` | reading a long query string |
| warpy-server | `Warpy.Docs`, `Warpy.Cors`, `Warpy.Compression` | the documentation site; CORS; compression |

**Dependencies** (exact lists in each `package.yaml`, every one with an upper bound: the next major
version above what the Stack snapshot and the Nix pin build with): `warpy` stands on
aeson, http-client, conduit, websockets and the TLS stack, opening its TLS
connections itself (for keepalive and `wss`) rather than through
http-client-tls. `warpy-server` adds warp, wai, wai-websockets, file-embed
and zstd (which compiles the sources it carries). No lens; `yaml` for
tests only; no warp-tls, as TLS on the server is the application's.

**Tests.** Each package has its own suite around a toy API, `test/Toy.hs`.
warpy's needs no server package: the client talks over real sockets to a
small HTTP server, `test/TestServer.hs`, which answers the toy endpoints
with warpy's own `parseRequest`. warpy-server tests what needs a real
server: the router, body and form limits, unknown parameters, `around`,
the documentation site, WebSocket, and a long stream in constant memory.
