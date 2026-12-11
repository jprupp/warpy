# The design of warpy

warpy is a library for JSON web APIs on Warp in which an endpoint is a
plain Haskell value. One description says everything about an endpoint:
its method, its path, its parameters, its body, its responses, its errors
and its documentation. Three interpreters read the same value: the server
turns it into a route with a typed handler, the client turns it into a
typed call, and the documentation generator turns it into an entry of an
OpenAPI file. What the server parses is what the client renders and what
the documentation says, because there is nothing else to read.

Its first user is haskoin-store, whose HTTP API must stay identical on the
wire when it moves onto warpy, the Blockchain.info endpoints included. That
API is the requirements document of this design: each awkward corner of it
is named below where the design meets it. warpy itself knows nothing of
Bitcoin.

This file decides; each decision says why, and what it rejected. The
"Open questions" at the end are the ones that need the owner. It describes
both packages, each in a repository of its own: `warpy` (this one: the
descriptions, the OpenAPI generator, the client) and
[`warpy-server`](https://github.com/jprupp/warpy-server) (the server on
Warp and the documentation site). A toy API in the store's shapes,
`test/Toy.hs`, is in both: here the client's tests call it on a few lines
of HTTP of the tests, there the server serves it over a real socket. They
implement sections 1 to 9, 11 and 15; section 10 is designed and not built
yet.

Contents:

1. [The endpoint value](#1-the-endpoint-value)
2. [Responses](#2-responses)
3. [Errors](#3-errors)
4. [The router](#4-the-router)
5. [Handlers and the application](#5-handlers-and-the-application)
6. [The client](#6-the-client)
7. [OpenAPI and schemas](#7-openapi-and-schemas)
8. [The documentation site](#8-the-documentation-site)
9. [WebSocket](#9-websocket)
10. [Authentication](#10-authentication)
11. [Packaging](#11-packaging)
12. [Prior art](#12-prior-art)
13. [The migration of Haskoin](#13-the-migration-of-haskoin)
14. [/dbstats](#14-dbstats)
15. [JSON-RPC clients](#15-json-rpc-clients)
16. [Open questions](#16-open-questions)

## 1. The endpoint value

```haskell
data Endpoint i o            -- i: what the client sends, o: what it gets back

getBlock :: Network -> Endpoint GetBlock BlockData
getBlock net =
  tagged ["Blocks"] (get "Block by hash" request (json (blockJson net)))
  where
    request =
      GetBlock
        <$ segment "block"
        <*> capture "hash" blockHash (.hash)
        <*> flag "notx" "Leave the transaction hashes out" (.notx)

-- one input: the selector is id, and the input type is the value itself
rawBlock :: Endpoint BlockHash RawBlock
rawBlock = get "A block, serialized" (segment "block" *> capture "hash" blockHash id <* segment "raw") rawJson

-- no input: a request of fixed segments has the type Request () ()
health :: Endpoint () HealthCheck
health = get "Health of the store" (segment "health") healthResponse

-- several fixed segments at once
bestBlock :: Endpoint NoTx BlockData
bestBlock = get "The best block" (path "block/best" *> flag "notx" "..." id) blockResponse
```

`Endpoint i o` has two type parameters and no more: the input `i`, one
ordinary Haskell type (a record, a tuple, or a single value), and the
output `o`. The record holds the method, the request description
(`Request i i`), the response description (`Response o`), the
documentation (summary, description, tags, the errors it may answer,
deprecation) and nothing about the server that answers it.

### One input type, built with an applicative

The request is described by `Request i a`, an applicative functor whose
pieces each say where a value is in an HTTP request and how to read it.
Each piece that carries a value takes, as its last argument, the selector
that finds that value in the input `i`:

| Piece | What it is |
| --- | --- |
| `segment "block"` | a fixed segment of the path |
| `capture "hash" codec sel` | a segment of the path read with a codec |
| `required "txids" codec sel` | a query parameter that must be there |
| `optional "limit" codec sel` | a query parameter that may be missing (`Maybe`) |
| `defaulted "offset" 0 codec sel` | missing means the default, which the documentation shows |
| `flag "notx" doc sel` | `true` or `false`, missing means `false` |
| `repeated "a" codec sel` | `?a=1&a=2`, a list |
| `required "active" (separatedOrEmpty "\|," codec) sel` | one parameter holding a list |
| `header "X-Thing" codec sel` | a request header |
| `body (textBody "text/plain" most (spaced hex)) sel` | the body, read with a body codec, at most `most` bytes |
| `doc "what it is for" piece` | the description of a parameter in the documentation |

Parsing runs the applicative forwards: each piece reads its value from the
request, and the constructor (`GetBlock <$ ... <*> ...`) builds the input.
Rendering runs the selectors: the client takes each value out of the input
with its selector and writes it where the piece says. Documentation reads
the list of pieces, which an applicative exposes without running anything.
Order matters only for the path: the path is the subsequence of path
pieces in the order written. Query parameters, headers and the body may
come in any order.

Lists such as Blockchain.info's `active=a|b` are a codec, `separated`,
which splits on a set of separators when it reads and joins on the first
one when it writes: `separated "|," address` reads `a|b,c` as the store
does today (`parseBinfoAddr` splits on both). A parameter whose list is
comma-separated, as every list parameter of the store's native API, is
`separated ","`.

**Why selectors.** A description that both parses and renders must be
covariant (to build `i`) and contravariant (to take `i` apart). The
selector is the smallest thing that gives both: the applicative carries the
parse, the selector the render. The law that holds them together, parse
after render is the identity, is checked by a property test for every
endpoint (section 7) and catches a selector that points at the wrong field.
`within :: (i -> j) -> Request j a -> Request i a` reuses a description of
part of an input, such as the paging parameters that thirty endpoints of
the store share.

**Rejected: type-level lists** (Servant's `Capture "hash" BlockHash :>
QueryFlag "notx" :> Get '[JSON] BlockData`): the owner chose values over
types, and the errors that type-level APIs produce are their known cost.
**Rejected: nested tuples** (`capture /: flag` giving `(a, (b, c))`, as
tapir does with implicit tuple flattening): Haskell has no such flattening,
and nested tuples would leak into every handler. **Rejected: an
invertible-syntax "Iso" per constructor**: it needs a partial isomorphism
for every input type, which is the selector list written in a harder form.
**Rejected: a monadic request parser** (okapi): a monad cannot be inspected
without running it, so it cannot be documented or rendered.

The sketch of the owner, `get "Block by hash" (path "block" /: capture
"hash" blockHash) (flag ...) (json blockData)`, becomes the code above. It
keeps the summary first and the request and response as arguments; the
differences are the constructor, which builds a named input instead of a
tuple, and the selectors.

### Codecs: one value read three ways

A parameter's type is described by a `Codec a`:

```haskell
data Codec a = Codec
  { name :: Text,                    -- for the documentation: "BlockHash"
    schema :: Schema,                -- the schema of its text form
    parse :: Text -> Either Text a,  -- the server, with a reason
    render :: a -> Text,             -- the client
    refuse :: a -> Maybe Text,       -- the client: why a value cannot be written
    examples :: [a]                  -- the documentation
  }
```

The server parses with it, the client renders with it, and the
documentation shows its schema. The library ships codecs for text, whole
numbers (decimal digits only: `natural` refuses `+1`, `0x10` and spaces, as
the store's `natural` does), bounded numbers that refuse what does not fit
instead of wrapping, booleans as `true`/`false`, hexadecimal, enumerations,
and `separated`. An application writes its own as a record.

**Some values cannot be written.** An address of a kind that the network
has none of, a start of a page that would read back as another kind of
start, a SegWit derivation on a network without SegWit: the store's present
client returns an error for those. A codec therefore says why it will not
write a value (`refuse`, `const Nothing` for most codecs, `refusing` to add
a check to one), and the client asks it before it writes anything: `call`,
`callEach`, `withCall` and `connect` answer
`Left (Unwritable parameter reason)` and send nothing. The server never
asks, since what it parsed it has; and the
law `requestRoundTrips` counts a refused input as a failure, so that a
property test generates inputs the client writes and tests refusals apart.

**Rejected: `render :: a -> Either Text Text`.** Every codec would answer
`Right` for every value, and every combinator would thread an `Either` that
is `Right` almost always; and a `render` that may fail is no longer a plain
function to show an example with. A field beside a total `render` keeps the
plain case plain and leaves the refusal one place to look. **Rejected: a
second codec type for refusing codecs**: each piece (`capture`, `required`,
`optional`, `defaulted`, `repeated`, `header`, `textBody`) would need two
forms. **Rejected: `error` in `render`**, which the first migration had to
use: it ends the program where warpy promises a value.

### Context known at run time is a function argument

The store parses addresses for the network that it was started with. An
endpoint that reads an address is therefore a function of the network:
`getAddrBalance :: Network -> Endpoint Address Balance`. The server builds
its routes with `getAddrBalance net`, the client calls `getAddrBalance
net`, and the documentation of a store for Bitcoin Cash shows CashAddr in
its examples. Nothing in warpy knows of networks: an endpoint is a value,
and a value may be computed.

The same holds for the limits of the server. A page's `limit` is a natural
number to the client; the maximum is the server's, and cutting a limit down
to it is the handler's work (the store's `Haskoin.Store.Web.Paging` stays as
it is, with its error messages). The documentation can still state the
maximum: the endpoint functions take the limits as an argument too, and a
client passes `Nothing` for what it does not know. The wire does not
change with it.

**Rejected: a context type parameter** (`Endpoint ctx i o` with codecs of
type `ctx -> Codec a`): every endpoint, route and call would carry a type
for what is, in each program, one value known at start. **Rejected: a
reader monad**: no transformers. **Rejected: a global setting**: two
networks in one program (a test) would be impossible.

### Bodies

A body piece takes a body codec: `jsonBody (json c)` for JSON, `rawBody
contentType` for bytes, and `textBody contentType codec` for text read with
a parameter codec, which is how the store's `POST /transactions` reads the
hexadecimal of a transaction, white space ignored, refusing trailing bytes.
A body codec has a maximum size: the server stops reading past it and
answers the application's error for a body too large (the store answers
413 `request-too-large`, today in its middleware `cappedBody`). An endpoint
has one body at most; two is a mistake that the server refuses when it
starts (`application` returns the problems, section 5).

The store also reads the parameters of a form in the body of a `POST`
(`application/x-www-form-urlencoded`) as query parameters, so that long
lists of addresses fit. warpy does the same: query parameters are looked up
in the query string, then in the form. A route that also answers `POST`
with its parameters in a form is declared with `alsoPost`.

**When a body is a form** is the content type's to say, as HTTP has it
(RFC 9110, section 8.3): a body is a form when its content type is
`application/x-www-form-urlencoded`, parameters such as `charset` aside,
and only then; a form-shaped body sent as `text/plain` is text, and its
fields are not parameters. A form is a form in any route: posted to a
route that takes a body of its own (the store's `POST /transactions`), its
fields are parameters, refused as unknown, and the route's body is
missing, never the form's bytes read as a transaction. **A `GET` with a
body** is answered as if it had none: the body is not read. RFC 9110 gives
the content of a `GET`, a `HEAD` and a `DELETE` no meaning (sections 9.3.1,
9.3.2, 9.3.5: it "cannot alter the meaning or target of the request"), and
the server that honours that ignores it. **Rejected: refusing a `GET` with a
body** (400), which the RFC allows: a client whose library sends a body by
mistake would be refused for what cannot change its answer. **Rejected: a
form in the `POST` of an endpoint also posted, whatever its content type**:
warpy-server's first rule, which read text as a form.

The store's router read a form wherever the content type said so, `GET`s
included, and compared the content type whole: a `GET` with a form body was
answered with its fields, and a form whose content type had a `charset` was
not read. The rule is therefore warpy-server's setting `readsForm`, a
function of the method and the content type: `formsAsHttpSays` by default,
`formsInAnyMethod` for the forms of every method, and the store's own as a
one-line function, `\_ ct -> ct == Just "application/x-www-form-urlencoded"`,
which keeps its answers to the byte.
The documentation shows that `POST` as an operation of its own, named after
the `GET`'s with `_post` added and with its words; `alsoPostAs` gives it its
own name, summary and description, as the store's file names
`postBinfoBalance`.

**An endpoint at two paths.** The store answers Blockchain.info's
`/blockchain/rawaddr/{address}` at `/blockchain/address/{address}` too.
`aliasAt name rename e` is `e` with its fixed segments renamed by a
function, under its own operation name (and its `POST`'s, if it has a name
of its own), and `summarised` gives it its summary. **Rejected: record
updates of the endpoint and of its request**, which the store wrote first:
with `DuplicateRecordFields` the fields of `Endpoint` (`summary`,
`request`) are shared with other records of the application, and an update
of them is ambiguous; and an alias that kept the original's operation name
would make a file with one name twice, which `openApi` refuses.

## 2. Responses

```haskell
data Response o
json      :: Json o -> Response o                 -- 200, application/json
jsonList  :: Json a -> Response (Stream a)        -- 200, an array, sent and read in parts
jsonLines :: Json a -> Response (Stream a)        -- 200, application/x-ndjson, one value a line
jsonListStrict  :: Json a -> Response [a]         -- the same bytes, whole: a list small by nature
jsonLinesStrict :: Json a -> Response [a]
jsonStream :: Json w -> JsonForm a -> Response (Stream a)   -- a JSON value made of items
octets    :: ByteString -> Schema -> Response (Stream ByteString)   -- bytes of a content type
hexText   :: ByteString -> Schema -> Response (Stream ByteString)   -- bytes as hexadecimal text
text      :: Codec o -> Response o                -- 200, text/plain; charset=utf-8
bytes     :: ByteString -> Schema -> Response LazyByteString   -- 200, raw bytes
statuses  :: [(Status, Text)] -> (o -> Status) -> Response o -> Response o
withHeaders :: [(Text, Text)] -> (o -> ResponseHeaders) -> Response o -> Response o
withContentType :: ByteString -> Response o -> Response o   -- application/json; charset=utf-8
choice    :: Response a -> Response b -> Response (Either a b)
```

### JSON from an Encoding

A `Json a` is a JSON codec: an aeson `Encoding` to write, a `Value` parser
to read, a schema, a name for the components of the OpenAPI file, and
examples. The server writes `encodingToLazyByteString (encode x)` as
the body; Warp sends a lazy byte string chunk by chunk as the encoding
makes it, which is what the store's `lazyResponse` does today. No `Value`
is ever made on the server. The store's types with an encoder that takes
the network (`MarshalJSON Network`) become `Json` values that are functions
of the network, as above.

### Streams

A long list is answered while it is read, in constant memory, as the
store's `Haskoin.Store.Web.Pieces` does, and read the same way by the
client. An answer that is long by nature has its own type, `Stream a`
(`Warpy.Stream`), and the response that makes one says so:

```haskell
data Stream a
  = InHand [a]                       -- items in hand, sent as one body
  | Paged !Int [IO (Maybe [a])]      -- pages, each read by an action; n read ahead
stream      :: [IO [a]] -> Stream a                 -- n is 4 (defaultReadAhead)
streamUntil :: [IO (Maybe [a])] -> Stream a         -- Nothing ends the stream
streamOf    :: [a] -> Stream a                      -- InHand
readingAhead :: Int -> Stream a -> Stream a
drain       :: Stream a -> IO [a]                   -- every item, in order

data Form a                          -- how the items are written and read
  = FormJson (JsonForm a) | FormLines (Json a) | FormOctets   -- ByteString items
data JsonForm a where
  ArrayOf      :: Json a -> JsonForm a
  HexString    :: JsonForm ByteString
  InField      :: Text -> JsonForm a -> JsonForm a
  Headed       :: Json h -> Text -> JsonForm a -> JsonForm (Part h a)  -- {head's fields, "k": items}
  ArrayOfParts :: JsonForm (Part h a) -> JsonForm (Part h a)          -- [value, value, ...]
data Part h a = Opens h | Inside a
```

**The description alone says how to send and read a stream.** The first
design kept the type `[a]` and let the handler choose to answer with pieces.
Nothing in the description then said that an answer was long, so the server
and the client each had to remember to use the form that does not hold it
whole, and `call` on such an endpoint compiled and held it all. Now the
description says it: a plain `serve` of an endpoint whose response is a
`Stream` sends it in pieces, and `call` on it is an error of the compiler.
The type family `Whole` makes it so: `Whole o` is `()` for every `o` but a
`Stream`, where it is a `TypeError` that names the calls to use (`callEach`,
`withCall`, `withSource`, `callStrict`). `call`, `callWith`, `rpc`,
`rpcWith` and `one` require it. A response that is small by nature is
described whole, with `jsonListStrict`, and read with `call`. **Rejected
earlier, and reversed: no separate stream type beside `Response`.** The
objection was that a stream is an answer of a `GET` with a status, errors
and parameters like any other. It still is: a stream is a response, and
`Response (Stream a)` is built, documented and checked as every `Response`;
only its type says what the value is.

**The form.** A `Form` says how the items are written and read, and one
value does both: the server writes with `framing`, which gives what comes
before the first page, between two, after the last, and each page; the
client reads with `readerOf`, a pull reader that is fed the chunks of the
body as they come and gives the items that each completes (`Reader`,
`Next`, `Cut`). The bytes of a stream are those of the same answer sent
whole, so the wire does not change: an array is `[`, items between commas,
`]`; `jsonLines` is one value and a newline for each; `HexString` is a JSON
string of the hexadecimal of the bytes, the store's raw blocks; `InField`
puts any of them under the first field of an object, `{"result": ...}`; and
`octets` is bytes as they are, `hexText` the same bytes as hexadecimal text.

**Streams inside objects.** A block of Blockchain.info is an object of
fixed fields and one long field, its transactions; a list of blocks is a
list of such objects. `Headed h "tx" f` is one such object: its stream is
an `Opens` item with the head (the fixed fields, written by `h`, an object
codec that leaves out `tx`), then `Inside` items, written in the form `f`
under the field `tx`, which comes last. `ArrayOfParts` is a JSON array of
such values, each begun by its `Opens`. The forms nest: `InField "blocks"
(ArrayOfParts (Headed blockHead "tx" (ArrayOf tx)))` is Blockchain.info's
blocks at a height, every transaction streamed. Their separators depend on
the items before them (a `]}` and a comma before a second head), so they
are written by `writerOf`, a small machine of state, not by `framing`:
each page still reads and encodes its items in its own thread, then waits
its turn for the state the page before left, puts in its separators and
passes the state on (a `TVar` of the response, which the payload
`Prepared` sets up before the status). A stream not of its form, an item
before its head or a second head in one object, is an error: before the
status, answered as one; after it, a cut connection. Readers read the head
whole, under the bound of an item, then stream the items of its field.
**Bytes at hand.** A stored transaction is serialized; its JSON is the
hexadecimal of those bytes. Decoding it into a `Tx` only for the codec to
serialize it again tripled the CPU time of the store's serialized
transactions of a block (3.0 ms a request on master, 9.7 to 10.6 ms on the
branch, a block of 3,017). `streamEncoded` takes `Encoded` items: the bytes
that the codec writes for the item, and the item itself, lazy. Lists and
lines of JSON send the bytes as they are; the other forms, and `drain`,
use the item. The type of the stream does not change, so the client and
the documentation are those of `Stream Tx`; that the bytes are the codec's
is the handler's promise, which a test of the application checks.
**Rejected: a way out to `Outgoing` for such answers**, the way the store
first sent them: JP, "It shouldn't be a unicorn". `wholeItems` and `jsonItems` read a form from
a body already whole: the `receive` of a stream's response, and a JSON-RPC
result read whole. A test of the application checks that its pages decode as
the value would. The documentation shows a stream as its array or its
string (its schema is that of the whole value), and `jsonLines` as the
schema of one line with `x-warpy-sequence: true` (section 7).

**The server.** The handler gives pages of items, each read by an action.
The server runs the first, in the request's thread, before it sends the
status line, so an error there is still answered as an error (the store's
rule); then it reads and encodes the next pages up to n at once (4 unless
`readingAhead` says another: the store uses one a core, at most eight),
each in the thread that read it, and writes them in order, with the commas
between the items of an array settled as they are written. The read ahead
starts once the first page is read: an answer of one page, the most common,
starts no thread, and the first page, which the status waits for anyway,
loses nothing. Nothing is held between pages but the pages being made: the
test of the slice reads 100,000 items while it measures the live memory of
both ends, and found, before it passed, that the server kept the head of
the list of actions, and with it every page already sent. The raw blocks of
the store are `jsonStream` of `InField "result" HexString`: a stream of
pieces of bytes, which the handler cuts as large as it likes (the store used
256 KiB), written in hexadecimal between `{"result":"` and `"}`. The client
and the documentation see an ordinary string.

**The end of the stream.** A paged read learns that it is done when a page
comes back short, and a stream of events when its source closes: neither
knows its length when the handler returns. An action of `streamUntil` gives
`Nothing` to end the stream there; the actions after it are not run, those
run ahead are cancelled, and what closes the body (the `]`) is written, so
it is whole. The list of actions may have no end. **Rejected: an exception
to end the list**, which the store's `/events` throws today to cut a client
that fell behind: a cut connection is a failure, which the client must see
as one, and an end is not. **Rejected: one form whose actions all give a
`Maybe`**: the common case, a list whose pages are known, would wrap every
action; `stream` is that case and `streamUntil` the other.

**Headers that the request decides.** A stream's status and headers are the
response's, which are one for most. Where the request chooses between
content types (the store's block of Blockchain.info, hexadecimal text or
JSON), the response is a `choice` of both, typed. `serveReply`'s handler
gives an `Outgoing`: status, headers and body, the body being `Bytes`,
`InPieces` (the `Pieces` record, which `Stream`'s pages are made into) or
`Prepared` (an action that sets up either). Its input is still typed and
parsed by the description; what it sends is not held to the response by
the compiler, which is why no answer of the store uses it.

**Why not Conduit as the handler's answer.** A conduit is sequential, and
most of the time of a long answer is spent encoding JSON: the store measured
77 ms against 176 ms for 5,000 transactions when eight pages are encoded at
once. A list of actions can be run ahead in parallel; a conduit cannot
without becoming this. It also leaves the server no way to answer an error
with its status before the first byte. **Why not lazy I/O**: an error would
come out of pure code, which the store rejected already. A list of actions
is the plainest thing that a paged query gives. The client does use Conduit,
where it helps the caller: `withSource` gives the items as a source.

**The client.** One item at a time, in the memory of one item and one chunk
of the body:

```haskell
withCall   :: Client e -> Endpoint i (Stream a) -> i -> (IO (Maybe a) -> IO r) -> IO (Either (Failure e) r)
withSource :: Client e -> Endpoint i (Stream a) -> i -> (ConduitT () a IO () -> IO r) -> IO (Either (Failure e) r)
callEach   :: Client e -> Endpoint i (Stream a) -> i -> (a -> IO Bool) -> IO (Either (Failure e) ())
callStrict :: Client e -> Endpoint i (Stream a) -> i -> IO (Either (Failure e) [a])
callStrictChoice :: Client e -> Endpoint i (Either (Stream a) (Stream b)) -> i
                 -> IO (Either (Failure e) (Either [a] [b]))
```

`withCall` is the base. It gives the action a pull reader, `next`, which
gives the next item as it comes and `Nothing` after the last; the connection
is open while the action runs, and closed when it ends, read to the end or
not (a reader of events stops when it likes). `withSource` and `callEach`
are made of it. A failure in the middle (a connection cut, an item that
does not decode, an item over the bound) makes `next` give `Nothing` and the
call `Left` with the failure, whatever the action returned: the end of the
items is the end of the stream only when the call says so. An answer that is
not of the stream's form before its first item, such as the error of
JSON-RPC in its envelope, is read whole and decoded as an answer. `callStrict`
reads the stream whole, within `maxAnswer`, as `call` reads a value, and its
name says what it costs: it is for the answer known to be short, and for the
caller that needs all of it at once. The array is split at the commas of its
top level as the chunks come (a scanner of strings and nesting, no parser
library), and each item decoded alone.

**A stream without end** cannot be an array: the client would wait for its
`]`. The store's `/events` sends one JSON value a line, and `jsonLines` is
that response: `application/x-ndjson`, a value of the item's codec followed
by a newline (aeson never writes a newline inside a value), lines of white
space skipped when read, as NDJSON allows. The server sends each action's
lines as they come, and the client reads them as the chunks come, ending
when the callback gives `False` or the server ends. A stream that may wait
long for its first line must still send its status at once: the server runs
only the first action before the status line, and a first action that gives
no items sends the status without a page.

### Status codes and headers

The status of a successful response is a function of the value, and the
statuses it may take are listed beside it for the documentation and for
the client:

```haskell
health :: Endpoint () HealthCheck
health =
  get "Health of the store" (pure ())
    (json healthJson
       & statuses [(status200, "Healthy"), (status503, "Not healthy")] statusOf
       & withHeaders [("Retry-After", "Seconds to wait, when not healthy")] retryOf)
```

The client reads a 503 of `/health` as a `HealthCheck`, because the
response says so; the present client has a special case that looks for
`/health` in the path. `POST /transactions` answers 202 for a transaction
that it handed over and 200 otherwise: its output type says which.

### Content types and negotiation

The store does not negotiate on `Accept`: it ignores the header. Where it
answers in two forms, a parameter chooses: `GET /blockchain/rawtx/:txid`
gives JSON, or the hexadecimal as text with `format=hex`. That is
`choice (json binfoTx) (text hex)`: the handler's value chooses, the client
reads by the `Content-Type` of the answer, and the documentation lists both
types. warpy does not add `Accept` negotiation, because no client of the
store needs it, and an endpoint whose answer depended on a header would be
harder to document and to cache. It can be added as another combinator.

### HEAD, OPTIONS, CORS, compression

A `GET` route answers `HEAD`: the router routes `HEAD` to it, and Warp sends
no body for a `HEAD`, as `autohead` does for the store today. `OPTIONS` and
the CORS headers stay WAI middleware, as they are in the store (`preflight`,
`anyOrigin`): warpy ships `Warpy.Cors` with the store's policy (any origin,
`204` to any `OPTIONS`) because every public JSON API needs one, and the
application composes it. Compression is WAI middleware too, and
warpy-server ships it as `Warpy.Compression`: zstd or gzip, as the client's
`Accept-Encoding` asks (RFC 9110, section 12.5.3), compressed as a stream
so that a long answer still leaves piece by piece. The application
composes it like `Warpy.Cors` and may exempt requests (the store exempts
`/events`). The client package does not depend on it.

## 3. Errors

An API has one error type, chosen by the application, with one codec that
the server, the client and the documentation share:

```haskell
data Errors e = Errors
  { encode :: e -> (Status, ResponseHeaders, Encoding),
    decode :: Status -> Value -> Maybe e,       -- the client
    caught :: SomeException -> Maybe e,         -- what a handler threw
    param :: ParamError -> e,                   -- a request that does not parse
    notFound :: e,                              -- no route
    methodNotAllowed :: [Method] -> e,          -- a path without this method: 405
    internal :: SomeException -> IO e,          -- anything else: log it, answer 500
    documented :: [(Status, Text, Schema)]      -- the documentation
  }
```

A handler stops early by throwing (`throwIO`) a value that `caught`
recognises; the server answers it with `encode`. That is how the store's
handlers work today (`raise st ThingNotFound`), and it keeps handlers in
plain `IO`. The store's `Except` keeps its hand-written `ToJSON`, so the
bodies are the same bytes: `{"error":"not-found-or-invalid-arg","message":
"Item not found or argument invalid"}`, with its status.

`ParamError` says what was wrong with a request, with the names and values
that the store puts in its messages: a missing parameter, a value that does
not parse, unknown parameters (the store refuses `limt=10` rather than
ignore it, and so does warpy, by default, for every endpoint), a body too
large, a body that does not parse. The application maps each to its error:
the store's `"Invalid value for parameter limit: x"` and `"Unknown
parameter: limt"` come out the same.

A refusal carries all that a sentence needs: where the parameter is (path,
query, header, body), its name, the text refused, and the codec's reason.
Some sentences are an endpoint's, not the API's: the store says `"invalid
address"` of Blockchain.info's `active`, and `"Could not read parameter
addresses"` on `/events`, where its other endpoints say `"Invalid value for
parameter addresses: ..."`. `refusedWith words piece` gives a part of a
request its words; its refusals reach `param` as `Worded words refusal`,
the refusal still inside, and the nearest words win. The store's bodies
come out so:

| The store's body today | How warpy reproduces it |
|---|---|
| 400 `Missing parameter n` | `Missing _ n` |
| 400 `Invalid value for parameter n: t` | `Invalid _ n t _` |
| 400 `Unknown parameter: a, b` | `Unknown names taken` (`taken`: the route's), before any parameter |
| 400 `Failed to parse request body` | `BadBody _` |
| 413 `request-too-large` | `BodyTooLarge _` |
| 404 for a path segment that does not parse | no match, `notFound`; or `Invalid InPath`, section 4 |
| 400 `invalid address` (Blockchain.info) | `refusedWith` on the parameter, `Worded w _` |
| 400 `Could not read parameter n`, `The parameter after is not a hash` (`/events`) | `refusedWith` on each parameter |
| `Parameter derive needs xpub`, `offset exceeded`, an unknown currency | the handler throws them, as today |

**What may still differ: the order.** warpy parses every parameter, in the
order of the request's pieces, before the handler runs. Where several are
wrong, it answers the first in that order, so an endpoint's pieces are
listed in the order its old handler read them. And where an old handler did
work that could answer (a lookup answering 404) before it read a later
parameter, the old server answered that, and warpy answers the parameter's
400. The checks of the last row span several parameters or need the
server's state (the ticker's currencies), so they stay in the handlers.
The comparison of old and new answers (section 13) is what finds such
a case; the fix is the endpoint's, by moving the parameter's check into the
handler with the same words.

**What the store's router did that nothing reproduces.** It refused the
unknown parameters of the first route of its list whose method and path
matched, captures unparsed, even when a later route took the request: so
`/block/heights?heights=1&foo=1` was refused naming `heights, foo`, though
the endpoint that answers it takes `heights`, because `/block/:block` came
first in its list. warpy-server names the parameters that the route that
takes the request does not take: `foo`. Doing otherwise would mean routing
by the order of a list, which section 4 rejects, to keep a message that is
wrong; the main session is told.

**Rejected: words in the codec.** A codec is the type's (an address), and
the store reads the same address codec with three sentences on three
endpoints; the words belong to the use of the codec in one endpoint, as its
description does (`doc`). The codec's own words are its reason, which
`Invalid` carries. **Rejected: giving `param` the endpoint**, to look its
sentences up by operation name: a table of strings apart from the endpoints,
which the compiler cannot tie to them.

**Rejected: handlers of type `i -> IO (Either e o)`.** It is total on its
face, but the store's handlers stop deep inside helpers; without ExceptT
(no transformers) every helper would thread an `Either` by hand. An `Either`
helper exists (`orThrow`) for code that has one. **Rejected: an error type
per endpoint** (`Endpoint e i o`): the store has one error format for the
whole API, and the client needs one decoder for it.

On the client, a failure is a value:

```haskell
data Failure e
  = Refused Status e               -- the server answered an error of the API
  | Unexpected Status ByteString   -- an answer that is not one (truncated)
  | Undecodable Status Text        -- a success whose body does not decode
  | Unreachable Text               -- nothing sent: no connection, TLS, no credentials
  | Unanswered Text                -- sent, or may have been, and no answer: it may have run
  | Redirected Status Text         -- a 3xx that the endpoint does not list, and its Location
  | Unwritable Text Text           -- nothing sent: a parameter its codec cannot write, and why
```

## 4. The router

A trie over path segments, built once when the application starts. A node
has a map from fixed segments to children, a list of captures (each with
the test of its codec) in the order the routes were given, and the routes
that end there, by method.

- **Cost.** One map lookup per segment, and a codec test for each capture
  tried. The store's router today tries its 90 routes one after another.
- **Overlap.** A fixed segment wins over a capture: `/block/best` is never
  read as a block hash. Among captures, a segment goes to the first whose
  codec accepts it; if the rest of the path then fails to match, the next
  capture is tried. This keeps the store's behaviour, where a capture that
  does not parse passes the request to the next route (`next`): `/block/zzz`
  is a 404, not a 400.
- **A capture that does not parse** is no match by default: the path names
  no resource, and the answer is the API's `notFound`. An application may
  say instead that it is a parameter of the route whose path has the shape
  of the request (`badCapture = RefusedByRoute`): when no route takes the
  path with its captures parsed, the first route of its shape (fixed
  segments before captures, as above) takes it, refuses its unknown
  parameters first like any route, and then the segment, as `Invalid
  InPath name text reason`, which the API's `param` answers: a 400 that
  names the parameter, or a 404. The store's router did the first half:
  `/block/zzz?foo=1` was refused for `foo`, and `/block/zzz` was a 404; the
  store gets both with this setting and a `param` that answers `Invalid
  InPath` with its not-found error. A wrong method on such a path is still
  a 404: only the routes of the request's method are looked at.
- **What no route takes** is answered with `notFound` or, when the path has
  other methods, the 405 below; or, if the application gives a `fallback`,
  with the error that it gives, on every path and method. The store answers
  503 on everything while it prepares its database, but `/health`: its
  preparing server is then an `application` of one route and a fallback.
  The fallback is not in the OpenAPI file, which documents operations, and
  it answers what is not one; an error that it gives which is part of the
  contract (the store's 503) is in the errors of each endpoint, where a
  client reads it. **Rejected: a route that takes every path**: it would
  need a path and a method in the file, and would shadow the 404 and 405
  of every other route.
- **Trailing slash.** Empty segments are ignored, as in the store
  (`filter (not . T.null) (pathInfo request)`): `/block/best/` and
  `//block/best` answer as `/block/best`.
- **Wrong method.** A path that matches with another method is answered 405
  with the API's `methodNotAllowed` and the header `Allow`, which lists the
  methods of the path: `HEAD` wherever `GET` is, `POST` where an endpoint
  is also posted, and the methods of the setting `alsoAllowed`, which names
  what a middleware answers on every path (`OPTIONS` beside
  `Warpy.Cors.preflight`). It is the sounder answer, and the owner chose it
  as the default (2026-12-05): RFC 9110, section 15.5.6, says that 405
  means the target resource exists and does not support the method, and
  that the server must send `Allow`; a 404 says that the resource does not
  exist, which is false. The setting `wrongMethod = NotFound404` keeps the
  404 for an API that must (the store answers 404 today, `notFound _
  NoRoute`, and takes the 405 as an approved change, section 13). The body
  of a 405 is an error of the API like any other, which is why its error
  is in the error codec, and why that field is not optional: every API can
  answer it.
- **Unknown parameters.** Refused after the match, with all their names in
  one error (`refuseUnknown`, on by default), which carries the names that
  the route takes too, for a message that lists them. The store's rule also
  accepts a parameter that another route of the same path and method takes;
  with two such routes refused at start, the matched route is the only one.
- **Two routes with the same method and the same pattern** of fixed
  segments and codecs are a mistake that `application` reports at start.

**Rejected: the store's list of routes**: correct and simple, but the cost
grows with the routes, and overlap is decided by the order of a list that
nobody reads as a whole.

## 5. Handlers and the application

```haskell
data Route r m                                  -- r: per-request context, m: the app's own data
serve           :: Endpoint i o -> (i -> IO o) -> Route r ()
serveWith       :: Endpoint i o -> (r -> i -> IO o) -> Route r ()
serveReply      :: Endpoint i o -> (i -> IO Outgoing) -> Route r ()   -- status, headers, body its own
serveReplyWith  :: Endpoint i o -> (r -> i -> IO Outgoing) -> Route r ()
serveSocket     :: SocketEndpoint i up down -> (i -> IO (Channel down up -> IO ())) -> Route r ()
serveSocketWith :: SocketEndpoint i up down -> (r -> i -> IO (Channel down up -> IO ())) -> Route r ()
withMeta        :: m -> Route r a -> Route r m

type Respond = Wai.Response -> IO ResponseReceived
type Around r m = m -> RouteInfo -> Wai.Request -> Respond -> (r -> Respond -> IO ResponseReceived)
  -> IO ResponseReceived
observing :: (Sent -> IO ()) -> Respond -> Respond   -- Sent: status, bytes, whole

data Settings e r m = Settings
  { errors :: Errors e,
    around :: Around r m,
    readBodyFirst :: Bool,       -- the store: True
    refuseUnknown :: Bool,       -- the store: True
    readsForm :: Method -> Maybe ByteString -> Bool,  -- formsAsHttpSays by default
    maxFormBytes :: Int,
    badCapture :: BadCapture,    -- NoMatch by default; RefusedByRoute
    fallback :: Maybe (Wai.Request -> IO e),  -- what no route takes; Nothing by default
    apiInfo :: Info,
    docs :: Maybe DocsPaths,     -- Just (docsUnder ["docs"]) by default
    wrongMethod :: WrongMethod,  -- NotAllowed405 by default; NotFound404
    alsoAllowed :: [Method]      -- what a middleware answers on every path
  }

application :: Settings e r m -> [Route r m] -> Either [Text] Application
```

A handler is a function in `IO`. Two type parameters let an application
attach its own data and wrap every handler without warpy knowing what they
are:

- **`m`, metadata.** Each route carries a value of the application's type:
  the store's `Cost` (`Light`, `Short`, `Long`) that decides admission, a
  metrics name, anything. warpy never looks at it.
- **`around`, the wrapper.** Every request that matched a route goes through
  `around`, with the route's metadata, its `RouteInfo` (method, path
  template, summary, and a name made of its fixed segments for metrics),
  the raw WAI request and the function that answers it. It either answers
  itself (a full server answers 429) or runs the rest with the handler's
  context `r`: parsing, the handler, and the response, which is sent inside
  `around`, so that a streamed answer is still inside whatever `around` set
  up. The store puts admission there (`Haskoin.Store.Web.Admission`), the
  view of the database that one request reads from (made per request today
  by `routerScoped`), timing, logging and the retries of a fleet member. `r`
  is that per-request state. The rest of the work takes, besides `r`, the
  function that the server answers with: `around` passes its own `respond`,
  or `observing record respond`, which tells `record` the status, the bytes
  of the body and whether all of it went out, once it is sent (counted as it
  is written, for pieces). The store's metrics and log of a request need
  both. It costs a copy of the answer, made into bytes to be counted, which
  is why it is the application's choice for the routes it measures.
  **Rejected: a hook of its own in the settings** (`answered :: Sent ->
  IO ()`): it would be told apart from the `around` that started the timer,
  and would need the request's context threaded to it. A handler that needs it is served with
  `serveWith`; the others with `serve`, whose handler is just `i -> IO o`,
  so that an application without a context writes no `\() ->` (the first
  draft had one function, and every handler of the toy API began with
  that ceremony).

**The order of the work, as the store's.** The owner decided that the store
must stay identical on the wire, and the store admits before it parses: a
full store answers 429 to a request whose parameters are wrong. So the
order is: the documentation site; the router (404, or 405); the body, read
whole within the route's limit when `readBodyFirst` is set, as the store's
router does with `strictRequestBody` (a body too long is refused before
admission, as the store's `cappedBody` middleware does); the refusal of
unknown parameters, form parameters included, also before admission as in
the store; then `around`; then the parsing of the request (400) and the
handler. With `readBodyFirst` off, the body is read after `around`, which
can then refuse a request before reading what it sends. The slice tests
both corners: a busy `around` answers 429 to `?limit=notanumber`, and an
unknown parameter is still 400.

**Rejected: parsing before `around`** (cheaper refusals of bad requests):
the first draft did it; it changes the store's answers under load.
**Rejected: a handler monad** (`Handler`, `ReaderT Env IO`): no
transformers, and the store's own module header says why it left
frameworks. **Rejected: middleware only** (WAI `Middleware` around the whole
application): a middleware does not know which route matched, and so
cannot admit by route, which is what the store needs.

## 6. The client

```haskell
data Transport                         -- where and how requests go; shared with JSON-RPC
data TransportSettings = TransportSettings
  { timeout :: Maybe Int,              -- microseconds; Nothing waits as long as the server
    connectionPerCall :: Bool,         -- Connection: close, a connection of its own
    credential :: Maybe Credential     -- Basic | Bearer | EachRequest (IO ...); shows as <hidden>
  }
newTransport  :: TransportSettings -> Text -> IO (Either Text Transport)            -- http or https
unixTransport :: TransportSettings -> FilePath -> Text -> IO (Either Text Transport)
withTimeout   :: Maybe Int -> Transport -> Transport     -- another bound, same connections
basicFile     :: FilePath -> Credential                  -- user:password, read at each request

data Client e = Client { transport :: Transport, apiErrors :: Errors e }
newClient :: Errors e -> TransportSettings -> Text -> IO (Either Text (Client e))
call      :: (Whole o) => Client e -> Endpoint i o -> i -> IO (Either (Failure e) o)   -- not a Stream
withCall  :: Client e -> Endpoint i (Stream a) -> i -> (IO (Maybe a) -> IO r) -> IO (Either (Failure e) r)
withSource :: Client e -> Endpoint i (Stream a) -> i -> (ConduitT () a IO () -> IO r) -> IO (Either (Failure e) r)
callEach  :: Client e -> Endpoint i (Stream a) -> i -> (a -> IO Bool) -> IO (Either (Failure e) ())
callStrict :: Client e -> Endpoint i (Stream a) -> i -> IO (Either (Failure e) [a])   -- whole, in maxAnswer
connect   :: Client e -> SocketEndpoint i up down -> i -> (Channel up down -> IO a)
          -> IO (Either (Failure e) a)
callWith  :: (Whole o) => Recovery -> Client e -> Endpoint i o -> i -> IO (Either (Failure e) o)  -- below
```

On http-client, with connections that warpy opens itself: TCP with
keepalive, TLS (crypton-connection, over that socket, checked against the
certificates of the system, loaded for `https` only: megabytes that a
client of a local node does not need), or a Unix socket (a busy listener makes
the connection wait for room, not fail; `openUnix` exports that
connection, beside `connectTcp`, for clients of other protocols). A call renders the request from the
endpoint and the input, sends it, and reads the answer with the response
codec, or with the error codec when the status is not one that the response
lists. Every failure is a value; no exception leaves `call` for anything the
network or the server does, and no failure holds the request, whose headers
hold the credentials.

The transport is apart from the API so that the JSON-RPC client of section
15 shares it: the base URL, the Unix socket, TLS, the bound on a call, a
connection per call, and the credentials.

**What a failure says happened.** A caller must tell "nothing was sent" (the
server is not there: the call may be made again) from "sent, and no
answer" (the call may have run). `Unreachable` is the first: no connection
(refused, no route, no address, the TLS handshake), or credentials that
could not be read. `Unanswered` is the second: the connection ended, or the
caller's bound passed, after the request went. An answer cut short is
`Unanswered` too. To keep that true, `call` never sends a request twice:
http-client sends one again on a new connection when a kept connection
fails before any answer, whatever its method, and a call that ran on a
server that then died would come back as a connection refused, "nothing
sent". RFC 9110 (9.2.2) leaves a retry of a non-idempotent request to a
client that knows; the caller is that client. **Rejected: retrying `GET`
and the other idempotent methods once, inside `call`**: it would hide which
attempt failed, for a gain (a kept connection that the server closed while
idle) that `connectionPerCall` removes where it matters. The caller who
wants retries asks for them: `callWith`, below.

**A redirect is an answer.** http-client follows redirects by itself unless
told not to: up to ten, a `POST` turned into a `GET` after a 302 or a 303,
and the `Authorization` header sent along to whatever host the `Location`
names. So `call` used to send a request again without saying so, and a
store's password could go to another server. warpy turns that off
(`redirectCount` 0): `call` sends one request, and a redirect that the
endpoint does not list comes back as the failure `Redirected`, with its
status and its `Location`. `callWith` follows redirects, under the rules
below.

**A peer that vanishes.** http-client sets no TCP keepalive, and a call to
a machine that went off the network waits for ever: no read fails. Every
connection of warpy has keepalive on, with the system's timing (two hours
of silence, then nine probes 75 s apart, on Linux): that is the peer's and
the operator's bound, not one that warpy invents, and an operator who wants
it shorter sets it for every program. **Rejected: stated times of warpy's
own**: they would be a timer invented for every user. The other bound is
the caller's: `timeout`, `Nothing` by default (wait as long as the server
takes, which `gettxoutsetinfo` needs), set for the transport or for one
call with `withTimeout` on the same connections. A protocol that has a
bound gives it: Bitcoin Core's own client waits `-rpcclienttimeout`, 900 s
unless set.

**Credentials read at each request.** A node writes a new cookie at each
start, and a client that lives longer than the node must use the new one,
on the same manager of connections. A credential may be `EachRequest`, an
action read before every request (`basicFile` reads `user:password` from a
file); one that cannot be read fails the call as `Unreachable`, with
nothing sent. **Rejected: a transport made from a function per call**: a
manager of http-client per call is a new pool of connections each time,
and the transport's other settings would be repeated. **Rejected: reading
again only after a 401**: it saves a read of a small file and costs a
request refused at every start of the node.

**No proxy.** A *proxy* is a server that takes a request meant for another
and passes it on; many programs send their requests through the one that
the environment variables `http_proxy` and `https_proxy` name (`no_proxy`
lists the hosts to reach directly). A warpy transport ignores them all, in
lower and upper case, for `http`, `https` and a Unix socket alike: every
request goes to the host of its URL, or to its socket, and is written for
that server, its target a path. The tests (`ClientSpec`, "proxies of the
environment") set every variable to a listener that plays a proxy, and show
that it receives nothing.

**Rejected: honouring `http_proxy` and `https_proxy`, as http-client and
curl do.** http-client's managers do it unless told not to, and warpy's did
until this was found, with three results. On plain `http` the request went
to the proxy with the transport's credential in clear: for a node reached on
127.0.0.1, its RPC password went to whatever host the variable named. On
`https` every call failed as `Unreachable` ("TLS is not supported"), since a
proxy for `https` needs a tunnel (the method `CONNECT`, RFC 9110, section
9.3.6) that warpy's managers cannot open. Over a Unix socket the requests
were written for a proxy, the whole URL as their target, which the server
of the socket may not accept (the test server answered 404). A variable set
for a browser or a package manager should not move a program's
credentials. To offer a proxy on purpose later: a field of
`TransportSettings` naming it, so that it is chosen in code and not by the
environment, and, for `https`, a tunnel through it with `CONNECT` and TLS
inside, as `managerTlsProxyConnection` lets http-client do.

**Certificate authorities.** A server whose certificate a private
authority signed is reached with `authorities`, a file of PEM read when the
transport is made, which replaces the system's authorities for that
transport: adding to them would widen the trust of every server it calls
to the private authority. The certificate is checked whatever the
authorities, its name included. **Rejected: a setting that turns the check
off**: it ends in production as often as it is offered; a test makes its
own authority (warpy-server's tests do).

`withCall`, `withSource` and `callEach` read a stream one item at a time
(section 2); `callEach` stops when the callback says so. `connect` opens
a WebSocket, `wss` over the same TLS as `https` when the base URL is
`https`, and `ws` over TCP or the Unix socket otherwise. The websockets
package reads the head of an answer that refuses the handshake but not its
body: such a failure has the status and no error of the API. The store's
`apiBatch`, which cuts a long list of addresses into several calls, is a
function of the store's client over `call`, not of warpy.

**Rejected: wreq** (the present client): it brings lens and a second
HTTP layer over http-client for what is a few calls of http-client.

### Calls that recover

`call` sends one request and says what came of it. Some answers say what
to do next for the call to succeed: wait and ask again, ask at another
address, or ask again with a credential read afresh. `callWith` takes those
steps for the caller, by fixed rules taken from HTTP, within bounds that the
caller sets, and gives what `call` gives: the value, or the failure of the
last request, of the same type.

```haskell
data Recovery = Recovery
  { maxRequests :: Int,        -- the most requests a call sends, redirects included: 10
    maxRedirects :: Int,       -- the most redirects it follows: 5
    maxWaiting :: Int,         -- the most microseconds it waits, all waits together: 60 s
    backoff :: Int -> Int,     -- the wait before the nth repeat when the server names none:
                               --   1 s, doubled at each repeat, up to 32 s
    repeatable :: Bool,        -- the call may be sent twice whatever its method: False
    sleep :: Int -> IO (),     -- how to wait: threadDelay
    clock :: IO UTCTime,       -- the time now, for a Retry-After that is a date
    onStep :: Step -> IO ()    -- told each step before it is taken, for a log: nothing
  }
data Step
  = Waiting Status Int              -- "not now": the next request after so many microseconds
  | Repeating Text Int              -- nothing sent, or no answer to a repeatable request
  | Following Status Method Text    -- a redirect: the next request, its method and URL
  | RereadingCredential             -- a 401: the credential read again, once
  | GivingUp Int Text               -- the call ends after so many requests, and why
defaultRecovery :: Recovery
callWith     :: (Whole o) => Recovery -> Client e -> Endpoint i o -> i -> IO (Either (Failure e) o)
withCallWith :: Recovery -> Client e -> Endpoint i (Stream a) -> i -> (IO (Maybe a) -> IO r) -> IO (Either (Failure e) r)
callEachWith :: Recovery -> Client e -> Endpoint i (Stream a) -> i -> (a -> IO Bool) -> IO (Either (Failure e) ())
callStrictWith :: Recovery -> Client e -> Endpoint i (Stream a) -> i -> IO (Either (Failure e) [a])
callStrictChoiceWith :: Recovery -> Client e -> Endpoint i (Either (Stream a) (Stream b)) -> i
                     -> IO (Either (Failure e) (Either [a] [b]))
connectWith  :: Recovery -> Client e -> SocketEndpoint i up down -> i -> (Channel up down -> IO a)
             -> IO (Either (Failure e) a)
exchangeWith :: Recovery -> Transport -> ByteString -> ByteString -> L.ByteString -> IO Exchanged
rpcWith      :: (Whole r) => Recovery -> RpcClient -> Method p r -> p -> IO (Either RpcFailure r)   -- Warpy.Rpc
runBatchWith :: Recovery -> RpcClient -> Batch a -> IO (Either RpcFailure a)           -- Warpy.Rpc
```

The easy case is one line: `callWith defaultRecovery client endpoint input`.
A `POST` that only reads, and a log of each step:
`callWith defaultRecovery {repeatable = True, onStep = logStep} client search query`.

**The words.** A method is *safe* when a request of it changes nothing on
the server: `GET`, `HEAD`, `OPTIONS`, `TRACE` (RFC 9110, section 9.2.1). It
is *idempotent* when sending it twice does what sending it once does: the
safe ones, and `PUT` and `DELETE` (9.2.2). `POST` is neither: a `POST` sent
twice may make two payments. The *origin* of a URL is its scheme, host and
port (4.3.1): `https://a.example` and `https://a.example:8443` are two
origins, and so are `http://localhost` and `http://127.0.0.1`. A
*redirect* is an answer of status 3xx whose `Location` header names where
to ask instead (15.4, 10.2.2). `Retry-After` is a header that says how long
to wait before asking again: a number of seconds, or a date (10.2.3). A
*proxy* or *gateway* is a server that passes requests on to another.

**The rules.** Every rule acts only on an answer whose status the endpoint
does not list as its own: the 503 of a health report that the endpoint
describes is its answer, and is returned.

| What came back | What `callWith` does | Why |
|---|---|---|
| 429 Too Many Requests (RFC 6585, section 4) | waits `Retry-After`, or the backoff, and sends again, whatever the method | the server refused to work on the request: it did nothing |
| 503 Service Unavailable with `Retry-After` (9110, 15.6.4) | waits that long and sends again, whatever the method | the server says that it did not handle the request, and when to come back |
| 503 without `Retry-After` | the backoff, then again, for an idempotent or repeatable request only | a proxy answers 503 when its connection to the server broke after it passed the request on (Envoy's "upstream connect error or disconnect/reset before headers"): the server may have run it. A node's "Work queue depth exceeded" is such a 503 |
| 408 Request Timeout (15.5.9) | the backoff, then again, whatever the method | the server did not get the whole request, so did nothing; the section lets the client repeat it, on a new connection if the old one is no longer usable |
| 413 Content Too Large with `Retry-After` (15.5.14) | waits that long and sends again | the section: the header says that the condition is temporary. Without it, 413 is the answer |
| 502 Bad Gateway, 504 Gateway Timeout (15.6.3, 15.6.5) | `Retry-After` or the backoff, then again, for an idempotent or repeatable request only | the gateway may have passed the request on before it failed |
| 301 Moved Permanently, 302 Found (15.4.2, 15.4.3) | followed for a safe method, which is kept; for another, the failure `Redirected`, with the location | below |
| 303 See Other (15.4.4) | a `GET` of the location (a `HEAD` stays a `HEAD`), without a body, its answer read as the endpoint's | the section: the answer to the request is at the location, to be read with `GET` |
| 307 Temporary Redirect, 308 Permanent Redirect (15.4.8, 15.4.9) | the same method and the same body at the location | these codes exist so that the method does not change |
| any redirect with `Retry-After` | waits that long before it follows | 10.2.3: the least time to wait before the redirected request |
| 401 Unauthorized (15.5.2) to a credential read at each request (`EachRequest`) | the credential read again and the request sent again, at once, once a call | a node writes a new cookie at each start, and one written between the read and the send is refused; the second read gets the new one. A fixed credential would be refused again |
| no connection made, or no credential read (`Unreachable`) | the backoff, then again, whatever the method | nothing was sent |
| sent, and no whole answer (`Unanswered`) | the backoff, then again, for an idempotent or repeatable request only | the server may have run it; RFC 9110 (9.2.2): a client "SHOULD NOT automatically retry a request with a non-idempotent method unless it has some means to know" that it is in fact idempotent. A kept connection that the server closed while idle ends so |
| anything else | returned | a 404, a 500, an error of the API, a body that does not decode |

A *repeatable* request is one of an idempotent method, or one of a call
whose policy says `repeatable = True`: the caller knows that its `POST`
only reads, as most methods of JSON-RPC do. warpy cannot know it: HTTP
gives `POST` no such promise.

**The bounds.** At most `maxRequests` requests (the first is always sent),
`maxRedirects` redirects, and `maxWaiting` microseconds of waiting, all the
waits of the call together. A wait that would go over what is left is not
waited: the call ends at once with the failure that asked for it, so that a
server that says "come back in an hour" gets an answer to the caller now,
not an hour of silence. The time of each request is bounded apart, by the
transport's `timeout`: the longest a call can take is `maxRequests` times
that bound, plus `maxWaiting`. A date of `Retry-After` is read in the three
forms that 5.6.7 makes a recipient read; a date past is no wait, a year of
two digits is the latest that is no more than 50 years ahead, as that
section says, and a value that is neither a number nor a date counts as
none. The default figures: Google asks the clients of its APIs for an
exponential backoff of 1, 2, 4, 8 ... seconds up to 32 or 64, with a random
part; warpy's default is that without the random part, which a caller adds
in `sleep` (upwards only, so that a wait a server asked is kept). Five
redirects is the limit that RFC 2068 (10.3) set, and that RFC 9110 (15.4)
notes some clients still keep. Ten requests leave room for five redirects and
the repeats of a few "not now".

**Waits.** A wait goes through `sleep`, `threadDelay` unless set: a test
records the waits instead of sleeping, and an asynchronous exception thrown
to the calling thread during a wait (`cancel`, `timeout`) ends the call at
once, as it ends `threadDelay`. The wrapper catches no exception of its own:
those of a request are already values.

**Redirects, safely.** The location is resolved against the URL of the
request, as RFC 3986 (section 5) resolves a reference, so `Location:
../up` works. A request that a redirect sends to the transport's own
origin carries every header of the first request, and the credential of
the transport (`Authorization`), read again if it is read at each request.
A request to another origin carries only what says what is sent and what
is wanted back: `Accept`, and `Content-Type` with the body of a 307 or a
308; the transport's `Connection` goes along, and http-client writes `Host`
for the new origin. No other header that the endpoint or the caller wrote
goes there, and no credential: in a typed API a header parameter is as
likely to be a key or a token (`X-Api-Key`) as anything else, and warpy
cannot tell. An API that redirects to another origin and needs its own
headers there is rare; its caller makes that call itself, from
`Redirected`. A redirect back to the transport's origin carries them all
again. Refused, the call ending with `Redirected`: `https` to
`http`, which would send the request in clear; `https` on a transport made
for `http`, which holds no TLS settings, so that the caller who meant
`https` gives its URL (and its authorities, if a private one signs the
server); on a transport of a Unix socket, any other origin, since its
connections go to the socket whatever the URL; a location with a user and
password, which 4.2.4 tells a recipient to treat as an error (it hides the
real host from a reader); a scheme other than `http` and `https`; a loop
(a redirect to a URL that the call already asked with the same method);
and a redirect past the bound. A hop to another host over `https` is
checked against the same authorities as the first: a transport that trusts
a private authority reaches another host only if that authority signed it.
The hook is told why, in `GivingUp`.

**Why a 301 or a 302 of a `POST` is not followed.** RFC 9110 keeps the
method on a 301 or a 302, and lets a user agent change a `POST` into a
`GET` "for historical reasons" (15.4.2, 15.4.3): browsers do, and servers
that answer a form with a 302 rely on it (the form ran, and its result is
at the location). Sending the `POST` again there might run it twice;
sending a `GET` instead changes what the typed call means, and its answer
is not the endpoint's. Neither is safe, so neither is done: the call gives
`Redirected` with the location, and the caller decides. A server that
means "the same request there" answers 307 or 308, and one that means "the
result is there" answers 303, and both are followed. A safe method is
followed, keeping its method: it changes nothing wherever it lands.

**Streams and WebSockets.** `withCallWith` (and `callEachWith`, which is
made of it) recovers only what comes before the first item of the stream:
a redirect or a 503 before any item is the case of `callWith`; once an item
has been handed over, a failure ends the call,
since the callback cannot be told to forget what it got. `connectWith`
recovers only the handshake of the WebSocket: a refusal of the handshake
(a 503, a redirect, a 401) or a connection not made; once the action has
started, a failure ends the call. A redirect of the handshake is followed
as a redirect of a `GET` (RFC 6455, section 4.1, leaves that to the
client), on an `http` or `https` location.

**JSON-RPC.** `rpcWith` and `runBatchWith` send their `POST` through
`exchangeWith`, with the same rules: a 429, a 503 with `Retry-After`, a
server not reached, a 401 to a cookie read at each request, and a 307 or a
308 are recovered; a 503 without `Retry-After`, and a call that got no whole
answer, only if the policy says `repeatable`. An error object of the server
is its answer, never recovered: which codes mean "not now", as the -28 of a
node that warms up, is the application's.

**Bodies.** Every request body of warpy is in memory (a lazy `ByteString`
that the endpoint's codec wrote), so a repeat or a 307 sends it again
whole. No path of warpy streams a request body; one that did could not be
sent twice, and would have to be refused a repeat.

**What the caller gives up.** A caller of `callWith` does not know which
request a failure came from, nor how many were sent: it gets the failure
of the last one, of the same type as `call`'s, so that code that matches
on `Failure` works unchanged. The hook says the rest: each step before it
is taken, and, when the wrapper stops on something that it could have
acted on (a bound, a redirect it may not follow, a request that may not be
sent twice), a `GivingUp` with the number of requests and why. A failure
that no rule acts on (a 404) ends the call without that step.

**Built, or rejected, of what else HTTP offers.**

- 202 Accepted with a status monitor (15.3.3): rejected. The request was
  accepted; asking a monitor until the work is done is a protocol of the
  API, with its own resource, not a recovery of this request.
- Range requests to resume a body cut short (section 14, 206): rejected.
  Resuming needs a representation pinned by a validator (an `ETag` with
  `If-Range`) and a server that serves ranges, and an API computes its
  answers per request. An answer cut short is asked again whole when the
  request is repeatable.
- `Expect: 100-continue` (10.1.1): rejected. It spares sending a large body
  to a server that would refuse it; warpy's bodies are small and in memory,
  and it would add a wait for an interim answer that some servers never
  send.
- Conditional requests (section 13; 304, 412): rejected. They serve caches
  and guard against lost updates; warpy keeps no cache, and a 412 is the
  API's answer to a precondition that the caller wrote.
- 426 Upgrade Required (15.5.22, 7.8): rejected. It asks for another
  protocol on the connection (TLS by RFC 2817, or a later HTTP);
  http-client speaks HTTP/1.1 only, and the way to TLS is an `https` URL.
- 407 Proxy Authentication Required (15.5.8): rejected. warpy holds no
  credential for a proxy, and goes through none ("No proxy", above).
- The `RateLimit` and `RateLimit-Policy` header fields (the IETF draft
  draft-ietf-httpapi-ratelimit-headers): rejected. A draft, and they tell
  the quota left for later requests, not when to send this one, which
  `Retry-After` tells and is acted on.
- 421 Misdirected Request (15.5.20): rejected. It answers a request sent on
  a connection made for another origin; http-client keeps connections by
  host, port and scheme, so a repeat would get the same answer.
- 425 Too Early (RFC 8470, section 5.2): rejected. A server answers it only
  to a request sent in the early data of TLS 1.3, which warpy's TLS never
  sends; it is returned as any other status.
- 300 Multiple Choices (15.4.1): rejected. Choosing among representations
  is the API's; `call` gives `Redirected` when it names a `Location`.
- 305 Use Proxy and 306 (15.4.6, 15.4.7): deprecated, and unused. Not
  followed.
- 500 Internal Server Error (15.6.1): rejected. A fault of the server, not
  a passing state that HTTP names; and the nodes answer every error of
  JSON-RPC 1.0 under 500, so a repeat would repeat every error.
- Other schemes of authentication on a 401 (`WWW-Authenticate`, 11.6.1,
  as Digest): rejected. The credential is the transport's (Basic, Bearer,
  read at each request), and no server of warpy's users asks for another.
- Cookies kept along a chain of redirects, as http-client keeps them:
  rejected. A session is the API's; the wrapper sends what the endpoint
  wrote.
- `Alt-Svc` (RFC 7838): rejected. A way to reach the same server faster,
  not a recovery.

**Rejected: stripping only `Authorization`, `Proxy-Authorization` and
`Cookie` on a redirect to another origin**, as curl and the browsers do:
they know those are the credentials of a request, and know no others;
warpy's endpoints carry keys in header parameters of their own names, and
warpy cannot tell them from harmless ones. When in doubt, nothing goes.
**Rejected: retries inside `call`.** `call` would no longer say what came
of one request: `Unreachable` and `Unanswered` would describe the last of
several, and a caller that must not send twice could not say so. The
wrapper is beside `call`, asked for by name. **Rejected: changing a `POST`
into a `GET` on a 301 or a 302**, as browsers and http-client do: above.
**Rejected: following a 301 or a 302 for `PUT` and `DELETE`**, which are
idempotent: the server may mean "the result is there", and a `PUT` at that
address would write where it was not meant to; only a safe method changes
nothing wherever it lands. **Rejected: a failure "gave up after n
requests"**, a new constructor wrapping the last failure: it would change
the type that callers match on, for what the hook says. **Rejected: a
random part in the default backoff**: it needs a source of randomness that
warpy does not otherwise use, and its users are few clients of one server
each, where a herd of clients waking at once does not arise; `sleep` takes
one. **Rejected: a bound on the whole time of a call** in place of
`maxWaiting`: it needs the clock in the loop, and its tests would time real
requests; each request is bounded by the transport's `timeout`, and the
waits by `maxWaiting`. **Rejected: following `http` to `https` on a
transport made for `http`**: it would need TLS settings that the caller did
not give (which authorities to trust); the location comes back, and the
caller fixes its URL. **Rejected: the application's own "not now"** (an
error object -28, an error of the API that means busy) in the rules: they
are HTTP's; an application wraps `callWith` or `rpcWith` for its own
codes. **Rejected: a type class or a monad for the policy**: a record of
plain values, changed with a record update.

## 7. OpenAPI and schemas

### Version 3.1

warpy writes OpenAPI 3.1.1. Its schemas are JSON Schema 2020-12, a standard
with validators in every language, where 3.0 has its own dialect (with
`nullable`). 3.2.0 (September 2025) adds what fits `/events` exactly
(`itemSchema` for sequential media types such as `application/x-ndjson`)
and tag hierarchies, and Swagger UI reads it since 5.32; but the code
generators that users of an API run are still on 3.0 and 3.1. 3.1 is the
version that a reader and a generator both take today; the version is one
constant of the generator, and moving to 3.2 when the tools follow is a
change of a few lines (`/events` then gets its `itemSchema`; until then it
is documented with the schema of one line and `x-warpy-sequence: true`).

Two different schemas of one name (an answer's schema reused under
`described`, which keeps the name) cannot both be
`#/components/schemas/Name`: `openApi`, and with it warpy-server's
`application`, refuses the API with `two schemas are named Name`, rather
than keep one and document the other wrongly. The same schema used twice is
one schema.

The file is produced as JSON and as YAML from one ordered tree, so that the
keys come out in the order written (aeson's `Value` sorts them). The YAML is
written by warpy's own small emitter (block style, every string quoted as
JSON quotes it, which YAML reads): the `yaml` package would bring libyaml,
in C, for a few dozen lines. **YAML is for this file only.** The bodies of
requests and responses are JSON, and warpy has no YAML body (the owner,
2026-12-05: "We keep to JSON."). He first chose JSON for the OpenAPI file
too, then kept the YAML form when he learned that it existed already: the
store has served its file at `/swagger.yaml` for years, and links to it
keep working (section 13).

### Where schemas of body types come from

The hard question: the store's types have hand-written, fast encoders
(`toEncoding`, `marshalEncoding net`) that must not be slowed or rewritten
wholesale. Three ways were weighed.

**(a) A schema written beside each type, held to its encoder by a property
test.** Each `Json a` has a `schema :: Schema`, written by hand next to the
encoder. warpy ships a validator for its own `Schema` type, and a property:
for random values of `a` (the store already has `Arbitrary` instances for
its data in `Haskoin.Util.Arbitrary` and its own), the encoding validates
against the schema, and decodes back to the value. A schema that drifts
from its encoder fails the test, with the path of the field.

- Speed: none lost; the encoder is untouched.
- Migration: one type at a time, each a schema and a test; the store's
  `swagger.yaml` already holds most of these schemas in YAML, to copy.
- Weakness: a schema can be looser than the encoder and still pass (it says
  `string` where the encoder always writes 64 hex digits). The validator
  checks what the schema says, so a precise schema is checked precisely.

**(b) One bidirectional codec per type** (autodocodec's `JSONCodec`), from
which the encoder, the decoder and the schema all come. It cannot drift.
But its encoder interprets a codec tree at run time, where the store's
writes pairs directly; its context is fixed (the store's encoders take the
network, and some fields exist only on some networks, as `weight` on
networks with SegWit); and it means rewriting 4,500 lines of `Data.hs` at
once, with the risk of changing a byte of the JSON of an API that must not
change.

**(c) Generic derivation** (`Generic` to schema, as the `openapi3` package
does): the store's JSON is not the generic JSON of its types (field names
are chosen, fields depend on the network, numbers are written as the
protocol writes them), so the derived schema would describe JSON that the
server never sends.

**Decision: (a).** It is the only one that keeps every encoder as it is,
and it migrates type by type; the property test turns the risk of (a),
drift, into a failing test. A type whose schema is not written yet is
documented as `{}` (any JSON) with its name, loudly: the generator lists the
types without a schema, and a test of the application can require the list
to be empty. (b) remains open for new types that have no encoder yet:
nothing stops a `Json a` from being built from an autodocodec codec.

### Extending an object, and nullable values

The store's health checks write the fields of a result and a `text` beside
them. `withFields fields schema` is the schema of an object with the fields
of another and these: written out whole, without a name, since it is not
the schema it extends. **Rejected: `allOf`.** An object schema of warpy
refuses fields that it does not list (all but `openObject`), and JSON
Schema reads each schema of an `allOf` on its own: `allOf [Check, {text}]`
would refuse every value, since `Check` refuses `text`. Saying it right
needs `unevaluatedProperties`, which the validators of OpenAPI 3.0 do not
read and warpy's would have to: a whole object says the same to every
reader. The cost is a larger file, which `components` keeps in one place
per named schema.

`nullableJson` (a value or `null`, as aeson writes a `Maybe`) and
`booleanJson` are in `Warpy.Json`, where the migration of haskoin-core had
written them locally.

### Patterns of strings

A Base58 address, a derivation path and a time are strings of a known form.
JSON Schema's `pattern` is a regular expression of ECMA-262; warpy's
validator must check it, and must agree with the validators of others.
`Warpy.Pattern` builds patterns from combinators (`literal`, `charIn`,
sequence by `<>`, `alternatives`, `times` and its short forms), matches them
with a small matcher of its own that tries every way to match, and writes
them anchored with `^` and `$` in the syntax that ECMA-262, Python and PCRE
read alike. A test generates patterns and texts and checks the matcher
against Python's `re`.

**Rejected: a regular expression in a string, matched by a library**
(regex-tdfa, regex-pcre): its dialect is not ECMA-262 (POSIX classes and
leftmost-longest matching in one, a C library in the other), so warpy would
accept what another validator refuses; and it is a dependency for what a
hundred lines do. **Rejected: a parser of ECMA-262 of warpy's own**: the
whole language (lookaheads, back-references, Unicode classes) for schemas
that need ranges, repetitions and choices. A form that needs more stays a
`format`, shown and not checked. Two edges are documented rather than
hidden: Python's `$` also matches before a final newline, and ECMA-262
without its `u` flag reads a character above U+FFFF as two, so a range of
such characters means something else there.

### Examples

An example is a Haskell value, never a text written by hand, and the codec
that writes the real thing writes it, so that it cannot disagree with the
wire:

- **Of a type.** A `Json a` carries example values, which every endpoint
  that answers the type shows. A parameter codec may carry examples too,
  rendered by it, but those of warpy carry none: see below.
- **Of one endpoint's answer**: `exampleAnswers :: [o] -> Endpoint i o ->
  Endpoint i o`. The generator runs the response's own `send` on each, and
  shows the body under the status and content type it is sent with: the
  store's bad health report appears under 503, its good one under 200.
  They take the place of the type's examples at that status.
- **Of a request body**: `exampleRequests :: [i] -> ...`, the bodies that
  the client renders for those inputs.
- **Of a parameter, at its use**: `capture "id" (withCodecExamples [7]
  itemId) (.id)`, rendered by the codec.
- **Of an error, in one endpoint's words**: `documentError apiErrors
  "Invalid address." NotFound`. The value is of the API's error type,
  encoded by the API's `Errors`, whose encoding also gives the status; the
  description takes the place of the API-wide one for that endpoint.

**Rejected: examples as JSON or text in the description** (what the
hand-written file holds): nothing checks them against the encoder, and
they drift from it as the code changes.

**Examples of parameters are tried.** Swagger UI's "Try it out" fills the
fields of an operation from its file, and "Execute" sends them: an example
of a parameter is not an illustration but the request that a reader sends
first. So an example of a parameter, or of a request body, is valid on the
server that serves the file, or absent; a required part without one is a
blank field that the reader fills. warpy holds its side of that rule:

- The example of a parameter is a value given to its codec where the
  parameter is used (`withCodecExamples`), rendered by the codec, and shown
  only if the codec writes it (`refuse`) and reads the text back (`parse`).
  It is the only way in: the documentation of a parameter drops the
  examples of its codec's schema, at any depth, so that no text reaches it
  without passing through the parser.
- The codecs of warpy (`natural`, `bounded`, `bool`, `hex`, `enumCodec`)
  carry no example. A library cannot know which value a server answers: a
  limit of `0` may ask for every item, and `true` for a flag asks for
  another answer than the plain call.
- `trialRequests` gives, for each operation of the file, what the page
  sends when a reader presses "Try it out" and "Execute" without typing:
  the method, the path, the query, the headers and the body, or the names
  of the blank parts. It reads the values that the generator writes, by the
  rules that Swagger UI follows, so the two cannot drift; `trialTarget`
  encodes its path and query. A server's test fires each at its own
  handlers and demands success: that proves every example of its file.

What Swagger UI 5.36.0 fills, observed in the page by
`scripts/swagger-trials.js` (headless Chrome, puppeteer) on files made for
it, and on the toy API's (`test/data/toy-trials.jsonl`, which the tests
hold `trialRequests` to):

| In the file | What the page sends |
| --- | --- |
| `example` of the schema of a parameter | the example, even over a default or an `enum`'s first word (1) |
| `example` of a parameter | the same, with a line "Example : value" under the description |
| `examples` of a parameter (named) | a list of their names to choose from, and the field (2) |
| `examples` of the schema of a parameter | nothing: ignored |
| `default` of the schema of a parameter without an example | the default, required or not; `""` is not sent |
| a required parameter of an `enum` without a default nor an example | its first word |
| a list (`style: form`) whose example is a string | nothing: the field stays empty |
| a list whose example is an array | the items, joined with commas |
| a required parameter with none of these | nothing: the operation is not sent |
| a field of a form | always a value: its schema's first example, else its default, else a sample (below) |
| an example of the media type of a form | nothing: ignored |
| (a sample of a schema) | `string`, `0`, the first word of an enum, a random text of its pattern |
| `examples` of a body or an answer (a map) | the same list to choose from, above the example |
| `example` of a body or an answer | the example alone |
| a body of text without an example | a sample of its schema: `string` |
| a body of text whose example is `""` | nothing: the operation is not sent |
| a body of JSON without an example | a sample of its schema; `""` or `null` are sent as JSON |
| a body that is a file (`application/octet-stream`) | nothing until a file is chosen |
| an integer above 2^53 | the number as JavaScript rounds it |

(1) Required or not; a list sends its items joined with commas; the page
shows the field filled, and neither a list of examples nor a line that
repeats the value. Observed for a text, a number, a list, a path, a
header, an `enum` with and without a default, and a schema beside `$ref`
or `anyOf`. (2) The list shows the names (`example1`); the default wins
over the first example, and so does the first word of a required `enum`.

The generator writes the file to match: one example, of a parameter, a
body or an answer, is written as `example` (in the schema of a parameter),
which the page shows alone, and several as a map whose names are their
values, shortened, since the page shows them as a list to choose from; the
example of a list is an array of its items; an empty default is not
written, since it says no more than leaving the parameter out; a
default above 2^53 is a string; a body of text without an
example has the example `""`, which the page leaves blank. A form, whose
fields Swagger UI always sends and fills with samples, lists only the
required fields and those with an example, and its description names the
others, which a reader may add; a required field without an example has
the example `""`, which the page leaves blank. One difference is left: a
body of JSON without an example is filled by the page with a sample of its
schema, which `trialRequests` calls blank, since no value of the API is
there.

**Rejected: a form that lists every parameter.** Swagger UI would send each
one with a sample of its schema (`limit=0`, `height=0`, `derive=legacy`), and
no file can leave an optional field out. **Rejected: trying the operations
in a browser in the tests**: the tests would need Node.js and Chrome; the
rules observed once are checked against the file of the toy API at every
run instead, and the script observes them again when Swagger UI moves.
`examplesConform` validates every JSON example of an API against its
schema. Since the examples come from the encoders, a failure there is a
schema that refuses what the server sends: the helper proves the schemas,
for a test of the application that wants the list empty.

**Headers of errors.** A header that some errors carry (the store's
`Retry-After` on a 503 when a wallet is not ready) is an `ErrorHeader e` in
the `headers` of the API's `Errors`: name, description, schema, the
statuses whose documentation shows it, and `value :: e -> Maybe
ByteString`. The server sends what `value` gives (`errorAnswer`), and the
generator documents the rest: the header is written once.
`undocumentedHeaders` finds an error that carries one at a status that does
not show it, for a property test over the errors. The client's `decode`
sees the status and the body, not the headers: an error that carries a
varying value in a header (seconds to wait) does not get it back on the
client yet. The store's not-ready answers are a fixed body with the wait
in the header; reading it on the client would need a `decode` that takes
the headers, which is a change of `Errors` left for when a client needs it.

**Formats of integers.** An integer schema whose bounds are exactly those
of a format of the OpenAPI format registry gets that format beside them
(`integerFormat`): the bounds of an `Int64` are `int64`, of a `Word32`
`uint32`. The format is derived and never set by hand, so it cannot
disagree with the bounds, which the validator checks. **Rejected: a format
set by the codec**: a `Word64` labelled `int64`, as the store's file does
for its amounts, claims negative numbers and loses the top half; warpy
writes `uint64` for it.

### Validation of the file

The tests check the file in Haskell (every `$ref` resolves, every path
parameter is declared once, operation ids are unique, every operation has a
response), and `scripts/validate-openapi.py` validates it against the
official JSON Schema of OpenAPI 3.1 with Python's `jsonschema`, in CI.

## 8. The documentation site

By default the server answers, beside the API, under `/docs/`:

- the page that shows the API with Swagger UI, at `/docs/`;
- the file, generated once when the application starts, as JSON at
  `/docs/openapi.json` and as YAML at `/docs/openapi.yaml`;
- the assets of the page, under `/docs/swagger-ui-5.36.0/`, a path that
  holds the version of Swagger UI, answered with a cache header that never
  expires.

Each of these paths is the application's to choose, so that the site can
take the place of a hand-written one at the paths that readers and links
already know:

```haskell
data DocsPaths = DocsPaths
  { page :: [Text],          -- [] for the root; answered with a slash at its end
    json :: [Text],
    yaml :: Maybe [Text],    -- Nothing: no YAML
    assets :: [Text]         -- the folder of the folder swagger-ui-VERSION
  }
docsUnder :: [Text] -> DocsPaths   -- all under one path; ["docs"] by default

-- haskoin-store: its page at /, its YAML where it has always been
DocsPaths {page = [], json = ["openapi.json"], yaml = Just ["swagger.yaml"], assets = []}
```

The page reads the JSON by a relative address computed from the two paths,
and loads its assets the same way, so that it works behind a proxy that
mounts the API under a prefix. For the same reason, a file whose `Info`
names no servers is served with one: the root of the API relative to the
folder of that file (`./` at the root, `../` under `/docs/`), which a reader
resolves against the address it read the file from. The store's
hand-written file does this by hand with `servers: [{url: './'}]`.

Everything of the API as a whole that a hand-written file says has its
home in `Info`: the title, the version, the description (CommonMark, as
long as it needs), the contact, the licence, the servers, and the tags
with their descriptions in the order the page shows them. What belongs to
one endpoint is in its value: the summary, the description, the tags, the
operation id, the description of each parameter (`doc`), the examples of
each parameter (section 7), the statuses of its errors, examples of
its answers and request bodies, and its own words for an error (section
7); section 13 says where each part of the store's file goes.

**Which viewer: Swagger UI, vendored.** The owner asked for a Swagger-style
page by default. Swagger UI is the reference viewer, reads 3.0, 3.1 and 3.2,
and has "try it out", which a JSON API's readers use most. It is Apache-2.0,
which allows redistribution beside warpy's MIT code with its licence and
notice kept (`data/swagger-ui/LICENSE`, `NOTICE`). Version 5.36.0 needs two
files, `swagger-ui-bundle.js` (1.8 MB, 473 KB gzipped) and `swagger-ui.css`
(206 KB, 30 KB gzipped): the program grows by 2 MB, embedded with
`file-embed`, and the page works without the Internet, where the store's
page today is empty without access to its CDN. `scripts/update-swagger-ui.sh
VERSION` takes a release from the npm registry, checks its integrity hash
from the registry's metadata, and replaces the two files and the licence;
the version is a constant of `Warpy.Docs`, in the asset paths.

**Rejected: a CDN** (the store today): the owner wants it to work offline,
and a page that loads code from a third party at each visit is a
dependency of every reader on that party. **Rejected: Redoc** (MIT): no "try
it out". **Rejected: Scalar** (MIT): 55 MB unpacked on npm, and a younger
project. **Rejected: RapiDoc** (MIT, 2.3 MB): smaller, but less known, and
its development has slowed. **Rejected: a viewer of warpy's own**: a few
hundred lines of JavaScript would list the endpoints, but "try it out",
schemas with references and examples are years of Swagger UI's work. An
application that wants no page sets the docs to `Nothing`.

## 9. WebSocket

```haskell
data SocketEndpoint i up down    -- up: client to server, down: server to client
websocket :: Text -> Request i i -> Json up -> Json down -> SocketEndpoint i up down
```

A WebSocket endpoint has a path and query parameters like any endpoint
(the store's `/events` reads `after`, `addresses`, `xpub` and others when it
opens), and the JSON codecs of the messages each way. On the `websockets`
library through `wai-websockets`, which the store uses today. It shares the
router: a request that asks to upgrade goes to the WebSocket route of its
path, others to the HTTP routes, so `/events` keeps both its stream of lines
over plain HTTP and its WebSocket at one path. The handler runs in two steps: first, before the upgrade, it gets the
parsed input and may refuse it by throwing an error of the API, answered
with its status and body like any other answer (the store refuses an
`/events` socket whose `xpub` is unknown before it opens, as its router
did); then what that step returned gets a
`Channel down up` (the client a `Channel up down`) with `receive`, whose
`Received` is a message, a message that does not decode (the handler
decides: the store closes with 1008), or the close of the other end;
`send`; and `close` with a code. The slice tests both, over a socket.

OpenAPI has no WebSocket. The path item gets an extension,
`x-warpy-websocket`, with the summary, the parameters, and the schemas of
the messages each way (in the components, so they are shown with the
others), and the page shows its description. **Rejected: AsyncAPI**: a
second file in a second format for one endpoint; it can be generated from
the same values later if the owner wants it. **Rejected: the handler given
the channel at once**, the first form: the server accepted every upgrade
whose parameters parsed, and the handler could say no only with a close
code, after the connection was open.

## 10. Authentication

Designed now, implemented later. Sources read on 2026-12-05:

- **People in browsers: passkeys**, which are WebAuthn credentials. Web
  Authentication Level 3 became a W3C Recommendation on 25 August 2026
  ([W3C news](https://www.w3.org/news/2026/web-authentication-an-api-for-accessing-public-key-credentials-level-3-is-now-a-w3c-recommendation/),
  [FIDO Alliance](https://fidoalliance.org/webauthn-level-3-is-now-a-w3c-recommendation/)).
  A passkey signs in; it does not authorise each request. After the
  ceremony the server issues a session cookie or a token, and the API sees
  that. The ceremonies (options, then verification of the signed response)
  are two ordinary JSON endpoints plus a relying-party library, such as
  [webauthn](https://hackage.haskell.org/package/webauthn) on Hackage
  (relying party of WebAuthn Level 2, 0.12.0.0 of September 2026).
- **Machine clients of JSON-RPC over HTTP: bearer tokens.** The Model
  Context Protocol, the newest widely deployed JSON-RPC-over-HTTP protocol,
  specifies OAuth 2.1 for its HTTP transport
  ([MCP authorization, 2025-11-25](https://modelcontextprotocol.io/specification/2025-11-25/basic/authorization)):
  the server is an OAuth resource server, a client sends `Authorization:
  Bearer <token>` on every request and never in the query string, the
  server checks that the token was issued for it (audience, RFC 8707),
  answers 401 with `WWW-Authenticate: Bearer resource_metadata="..."` and
  serves its Protected Resource Metadata (RFC 9728) so that a client finds
  the authorization server; 403 with `error="insufficient_scope"` for a
  token with too little scope. OAuth 2.1 is still an Internet-Draft
  ([draft-ietf-oauth-v2-1](https://datatracker.ietf.org/doc/draft-ietf-oauth-v2-1/),
  revision 17, October 2026, submitted to the IESG); the current RFC
  practice is RFC 6749/6750 with the Security BCP, RFC 9700 (January 2025),
  which recommends sender-constrained tokens (mutual TLS, RFC 8705, or DPoP,
  RFC 9449). Node software takes simpler forms: Ethereum's Engine API
  authenticates JSON-RPC with a JWT signed with a shared 256-bit secret
  (HS256, `iat` within 60 seconds), on each HTTP request and once at a
  WebSocket's upgrade
  ([execution-apis](https://github.com/ethereum/execution-apis/blob/main/src/engine/authentication.md));
  Bitcoin Core uses HTTP Basic with a cookie file or `rpcauth`. API keys in
  a header remain common for public APIs.
- **OpenAPI** describes these as security schemes: `http` (`basic`,
  `bearer` with a `bearerFormat`), `apiKey` (header, query or cookie),
  `mutualTLS`, `oauth2` and `openIdConnect`; 3.2 adds `oauth2MetadataUrl`
  and the device flow ([OpenAPI 3.2.0](https://spec.openapis.org/oas/v3.2.0.html)).

**What warpy will ship.** A security requirement is a piece of the request,
like a header, so the input type holds the credential and the client sends
it:

```haskell
bearer   :: Text -> Request i Token       -- Authorization: Bearer, as scheme "name"
apiKey   :: Text -> HeaderName -> Request i Key
basic    :: Text -> Request i (User, Password)
```

The documentation maps each to its `securitySchemes` entry and the
operation's `security`. On the server, a verifier turns the credential into
the identity, in `IO` (a database, a JWT check), and the handler receives
the identity, typed:

```haskell
authenticated :: (i -> cred) -> (cred -> IO (Either Denied ident))
              -> Endpoint i o -> (r -> ident -> i -> IO o) -> Route r ()
```

`Denied` is answered 401 with `WWW-Authenticate` (`Bearer`, with
`resource_metadata` and `scope` when the application gives them), or 403
`insufficient_scope`, as RFC 6750 and MCP say; warpy can serve the
Protected Resource Metadata document at its well-known path from a record.
WebSocket endpoints are authenticated at the upgrade, as the Engine API
does.

**What it leaves to the application or to other libraries:** running an
authorization server, issuing and checking tokens (JWT with `jose`, opaque
tokens in a database), the WebAuthn ceremonies (two endpoints over a
relying-party library), mutual TLS (the TLS server is the application's:
the verifier reads the client certificate when the application passes it
in `r`), DPoP proofs (a verifier that reads the `DPoP` header: possible
with the same slot), sessions and cookies.

## 11. Packaging

Two packages, each at the root of a repository of its own (the owner's
decision, 2026-12-05), released together with the same version:
**`warpy`** (github jprupp/warpy), everything that a program that describes
or calls an API needs, and **`warpy-server`** (github jprupp/warpy-server),
which serves it on Warp and depends on `warpy` at the same version.
haskoin-core depends on `warpy` only; haskoin-store on both. Until both are
on Hackage, warpy-server's `stack.yaml` pins warpy by a commit of its
repository; the release replaces the pin with the version.

**The rule for what goes where:** a program that only calls an API must not
compile Warp, http2, WAI, the server side of websockets, or carry the 2 MB
of Swagger UI. Everything else, the descriptions, the codecs, the schemas,
the validator, the OpenAPI generator (pure, and useful to a client that
publishes the file of the API it calls) and the client, is in `warpy`.

| Package | Module | What it holds |
| --- | --- | --- |
| warpy | `Warpy` | the whole package, re-exported |
| warpy | `Warpy.Codec` | parameter codecs |
| warpy | `Warpy.Schema` | the schema type, its JSON Schema, its validator |
| warpy | `Warpy.Json` | JSON codecs, `conforms` |
| warpy | `Warpy.Request` | the request description: path, query, headers, body |
| warpy | `Warpy.Response` | the response description |
| warpy | `Warpy.Endpoint` | `Endpoint`, its options, the law `requestRoundTrips` |
| warpy | `Warpy.Socket` | `SocketEndpoint`, `Channel`, `Received` |
| warpy | `Warpy.Error` | `Errors`, `ParamError`, `Failure` |
| warpy | `Warpy.OpenApi` | the generator, JSON and YAML |
| warpy | `Warpy.Tree` | ordered JSON for the file, and its YAML writer |
| warpy | `Warpy.Stream` | `Stream`, its forms and their readers, `Whole` |
| warpy | `Warpy.Client` | transports, `call`, `withCall`, `callEach`, `connect` |
| warpy | `Warpy.Rpc` | JSON-RPC methods, `rpc`, large results, batches |
| warpy-server | `Warpy.Server` | routes, settings, `application` |
| warpy-server | `Warpy.Server.Router` | the trie |
| warpy-server | `Warpy.Server.Pieces` | sends a stream's pieces, read ahead |
| warpy-server | `Warpy.Docs` | the page and its vendored assets |
| warpy-server | `Warpy.Cors` | the preflight and the header of any origin |

**The WebSocket client is in `warpy`.** The websockets package is one
package for both ends; its client needs only `network`, which http-client
brings already, and SHA, base64 and a few small packages: about six
packages for a client, against Warp's thirty. A flag or a third package
for it would cost more to explain than it saves.

**Dependencies.** `warpy`: aeson, base64-bytestring, bytestring,
case-insensitive, containers, crypton-connection, http-client, http-types,
network, scientific, text, tls, vector, websockets (and base16-bytestring and
conduit, for streams): about 124 packages in
all, the boot packages of GHC counted, most of them the TLS stack (tls,
crypton and its x509 packages). warpy opens its TLS connections itself, for
keepalive and for `wss`, and so depends on crypton-connection and tls
directly instead of through http-client-tls, which brings the same. `warpy-server` adds async,
file-embed, streaming-commons, wai, wai-websockets, warp, zstd: 32 more
packages, among them http2, wai-extra and wai-app-static, which
wai-websockets brings, and zstd, which compiles the C sources of zstd that
it carries and so needs no library of the system. Not wreq,
not lens, not the `yaml` package (tests only), not warp-tls (TLS is the
application's, as it is in the store).

**The tools.** `haskell-dev` of jprupp/tools works on one package at the
root of a repository, which each repository now has: no change to the tool.
Each package has its own test suite. warpy's tests need no server: the
client and the JSON-RPC client talk over real sockets to an HTTP server of
some hundred lines in `test/TestServer.hs`, on the package `network`, which
the client brings already, and which answers the toy endpoints with
warpy's own `parseRequest` and the `send` of their responses. What only a
real server shows is tested in warpy-server: the router, the limits of
bodies and forms, the refusal of unknown parameters, `around`, the
documentation site, and the list of 100,000 items in constant memory,
which needs a server that streams.

**Snapshot:** `nightly-2026-11-07`, haskoin-store's, with GHC 9.12.4; every
dependency is in it. haskoin-store pins `time-manager-0.4.2` for Warp's
streaming under load: an application that streams pieces wants it too, and
the README says so.

## 12. Prior art

- **Servant.** The API as a type; server, client and documentation derived
  from it. warpy takes the three interpreters of one description. It is not
  Servant because the owner chose values: no type-level lists, errors that
  name a value, endpoints that are functions of a network. Servant's
  handlers run in `Handler` (ExceptT over IO); warpy's in `IO`.
- **tapir** (Scala). Endpoints as values with inputs, outputs and error
  outputs, read by server, client and documentation interpreters: the model
  that warpy follows most closely, down to the security inputs (section
  10). tapir composes inputs into tuples with implicit flattening, which
  Haskell does not have: warpy composes with an applicative and selectors.
- **webgear.** Arrows and type-level traits for what a request must have,
  with OpenAPI generation. Strong guarantees, heavy types: what warpy avoids.
- **okapi.** Requests parsed by a monadic parser; simple and flexible. A
  monad cannot be documented or rendered: warpy is applicative for that.
- **autodocodec.** One codec for encoder, decoder and schema, built with
  `.=` and field selectors. warpy borrows the selector style for requests,
  and leaves body codecs to the application's own encoders (section 7).
- **openapi3.** The data model of OpenAPI 3.0.3, with lens and generics.
  warpy writes 3.1 and needs a small part of the model, so it writes its
  own and depends on neither lens nor generics-sop.

## 13. The migration of Haskoin

**What goes where.** haskoin-core (branch `haskoin-lite`, which already
holds `Haskoin.Store.Data`, `WebCommon` and `WebClient`) gets the endpoint
values, as functions of the network: `Haskoin.Store.Api`, one value for
each of the store's endpoints, Blockchain.info and `/events` included; the
`Json` codecs and schemas of the data types, next to them; and the client,
over `Warpy.Client`. The request types of `WebCommon` (`GetBlock`,
`GetAddrTxs`, ...) stay: they are the input types. The class `ApiResource`
and `WebClient`'s `apiCall` go, after a release in which `apiCall` is
`call` underneath. haskoin-store keeps the handlers, admission
(`around`, with `Cost` as its metadata), fleets, health checks, and the
middleware (compression through `Warpy.Compression`, logging, date). Its `Web/Router.hs`, `Web/Pieces.hs` and
`Web/Docs.hs` go, replaced by warpy-server; `swagger.yaml` goes, replaced by
the generated file (the owner, 2026-12-05: "we move to the warpy version").

**Order.**

1. warpy and warpy-server 0.1, used by commit as Stack extra-deps until
   they are on Hackage.
2. haskoin-core: codecs of the parameters (`WebCommon`'s `Param` instances
   become `Codec`s), JSON codecs of the data types (schemas copied from
   `swagger.yaml`, one property test each), then the native endpoints, then
   Blockchain.info, then `/events`. The old client stays until the new one
   passes the same tests.
3. haskoin-store: routes moved group by group onto warpy behind one
   `application`; Pieces onto `Stream`; admission onto `around`.
4. The prose of `swagger.yaml` moved into `Info` and the endpoint values,
   section by section; then the site of warpy-server takes the place of
   `Web/Docs.hs`, with the page at `/`, the generated JSON at
   `/openapi.json` (a new path) and the generated YAML at `/swagger.yaml`,
   where the store serves its file today, so that existing links keep
   working: that path keeps its type, and only its content changes, from
   hand-written to generated.

**What of `swagger.yaml` has a home.** All of it but its layout. The top
level is in `Info`: the title, version, description, contact, licence, the
relative server, and the six tags with their descriptions in their order.
Each of its 76 operations has its summary, description, tags and operation
id in the endpoint value; each parameter its description (`doc`) and
examples (its codec's, or its own at its use, `withCodecExamples`); each
field the description of its schema; `nullable` is written as `anyOf` with
`null`. The 57 endpoint-specific 404s are `documentError`s; the some 90
examples of answers are `exampleAnswers`; the shared not-ready and failed
answers, 503 with `Retry-After`, are errors of the API with an
`ErrorHeader`; the 38 `format: int64` become the format of exact bounds,
`uint64` for the amounts, which are `Word64`. Left, and accepted: shared
parameters (`components/parameters`) are written inline, the same content
in another layout, and the comments of the YAML go, which no reader of the
page ever saw.

**The JSON-RPC clients** of `Haskoin.Bitcoind.Rpc` move onto warpy's
method values (section 15) in the same release of haskoin-core: typed
values for the methods that Haskoin calls (the store's lists in
`Haskoin.Store.Node.Rpc`, `followMethods` and `bootstrapMethods`, and what
`Haskoin.Bitcoind.Local` and `Zmq.Discover` call), and the constructor
exported so that a caller describes any other method with its own decoder
(the owner's decision). Typed: the 17 methods of `Rpc.Methods` today, some
twenty with the store's; left out, and reached that way: some 80 of Bitcoin
Core's 100 methods outside the wallet and the hidden ones (179 in all), and
some 65 of Bitcoin Cash Node's 85 (151 in all). The public API changes little: `Method`, `Batch` and
`one` keep their roles; `RpcError` becomes warpy's failure with the
node's error object.

**How "identical on the wire" is proved.**

- The store's own tests (`WebSpec`, `Web/RouterSpec`, `PagingSpec`,
  `PiecesSpec`, the integration and end-to-end specs, which call the API
  over a socket) run unchanged.
- A differential test: the old server and the new one over the same
  database, side by side, and a corpus of requests replayed to both:
  every endpoint with inputs rendered from generated values (the endpoint
  values give the corpus), each parameter missing, invalid, unknown and
  doubled, every method on every path (`GET`, `POST`, `HEAD`, `OPTIONS`,
  `DELETE`, `PUT`), trailing slashes and empty segments, bodies too large.
  Compared: the status, the headers but `Date`, and the body byte for byte.
  A difference is a failure unless it is listed, with its reason, in the
  test.

**The changes of the wire that the owner approved**, listed in that test
and nowhere else accepted:

1. **A wrong method answers 405 with `Allow`** (the owner, 2026-12-05,
   "move to 405 if it is sounder"; section 4), where the store answers
   404: `DELETE /block/best` was a 404 with the store's not-found body, and
   is a 405 with `Allow: GET, HEAD, OPTIONS` (OPTIONS since the store
   answers it on every path, `alsoAllowed = [methodOptions]`) and the
   store's error JSON for it. warpy-server's test "answers a wrong method
   405 with the methods of the path in Allow" pins the default, and "keeps
   a 404 for a wrong method when the settings say so" the other.

The documentation is not among them: `/` and `/swagger.yaml` keep their
paths and types; their content is generated, which the comparison of the
documentation leaves out on purpose.

**What the store sets to keep the rest.** The first comparison of the
store's router against its routes on warpy, over 2,600 requests on each
chain, found differences that needed the library; each is now a setting
or a function, and the store chooses its old answer:

- forms: `readsForm = \_ ct -> ct == Just "application/x-www-form-urlencoded"`,
  its router's rule (section 1);
- a capture that does not parse, with unknown parameters: `badCapture =
  RefusedByRoute`, and a `param` that answers `Invalid InPath` with the
  not-found error (section 4);
- the server that prepares the database: one route, `/health`, and a
  `fallback` of `BehindFleet` (section 4);
- the block of Blockchain.info, whose form the request chooses: `serveReply`
  (section 2); the stream of `/events`: `jsonLines` and a plain `serve`; the WebSocket refused before it opens: `serveSocket`'s first
  step (section 9);
- the metrics and log of a request, with its status and size: `observing`
  in `around` (section 5);
- the aliases of `rawaddr`: `aliasAt` (section 1).

Left: the unknown parameters of a route that the router's list put before
the one that answers (section 3).

## 14. /dbstats

Today `GET /dbstats` answers text: a table of the memory of the memtables
and table readers of each column family, the block cache, and RocksDB's own
multi-line `rocksdb.stats`. The README cites it for the memory of the
indexes and filters (table readers), which is how the store's operators
sized `--block-cache-mb` and the limit on open files. Text cannot be read by
a program, and `rocksdb.stats` is written to RocksDB's own `LOG` every ten
minutes anyway.

**Decided: keep it, typed, in JSON** (the owner, through the main session),
because what it measures, where the memory of a store goes and whether
RocksDB keeps up, has no other place in the API, and `/health` should stay a
yes or no. The type lives in haskoin-core with the other data types; the
slice has a toy of the same shape, with its nulls:

```haskell
data DbStats = DbStats
  { time :: Word64,                 -- Unix time of the reading
    cache :: Cache,                 -- the shared block cache
    families :: [Family],           -- one per column family, default first
    totals :: Totals,               -- the sums of the families
    background :: Background        -- flushes, compactions, stalls
  }
data Cache = Cache { capacity, usage, pinned :: Maybe Word64 }
data Family = Family
  { name :: Text,
    memtables :: Maybe Word64,          -- cur-size-all-mem-tables
    immutableMemtables :: Maybe Word64, -- num-immutable-mem-table
    tableReaders :: Maybe Word64,       -- estimate-table-readers-mem: indexes, filters
    liveFiles :: Maybe Word64,          -- live-sst-files-size, bytes on disk
    allFiles :: Maybe Word64,           -- total-sst-files-size, old versions included
    filesByLevel :: [Maybe Word64],     -- num-files-at-level0..6
    keys :: Maybe Word64,               -- estimate-num-keys
    liveData :: Maybe Word64,           -- estimate-live-data-size
    pendingCompaction :: Maybe Word64,  -- estimate-pending-compaction-bytes
    flushPending :: Maybe Bool,         -- mem-table-flush-pending
    compactionPending :: Maybe Bool     -- compaction-pending
  }
data Background = Background
  { runningFlushes, runningCompactions :: Maybe Word64,
    delayedWriteRate :: Maybe Word64,   -- actual-delayed-write-rate, 0 when not delayed
    writesStopped :: Maybe Bool,        -- is-write-stopped
    errors :: Maybe Word64              -- background-errors
  }
```

Every number is a RocksDB property of `include/rocksdb/db.h`, read with
`getPropertyCF` (rocksdb-haskell's `PropertyName` reaches any of them); a
property that RocksDB does not give is `null`, never `0`. The JSON is the
record with these field names, in bytes and counts. The schema is
documented like every other, and the endpoint is a warpy value in
haskoin-core like the others. It answers an operator's questions directly:
memory by kind (memtables, table readers, cache) and by family, size on
disk, files per level, pending compaction, whether writes are slowed or
stopped. It changes the answer of `/dbstats` from text to JSON, which is a
change on the wire that the owner asked for. The settled files of the
store (`docs/settled-api.md`) could get a section later.

**The alternative, removal**, rejected, would have left the sizing of the
cache and of open files, which the README explains with these numbers, to
reading the `LOG` of RocksDB on the server.

## 15. JSON-RPC clients

haskoin-core calls the JSON-RPC of Bitcoin Core and of Bitcoin Cash Node
(`Haskoin.Bitcoind.Rpc`), today over its own HTTP on a raw socket. The
owner asked that these calls be warpy values too, read by the same client.
The client below is built (`Warpy.Rpc`, tested against a toy server in the
manners of the nodes); OpenRPC and the server are not.

```haskell
data Method p r = Method
  { name :: Text,
    summary :: Text,
    params :: Params p p,          -- an applicative, as Request: one input type
    result :: Value -> Either Text r,   -- reads the result whole, from its codec
    resultForm :: ResultForm r,    -- whole (OneValue), or one item at a time (StreamOf)
    errorCodes :: [(Int, Text)]    -- the codes it may answer, documented
  }
param         :: Text -> Json a -> (p -> a) -> Params p a
optionalParam :: Text -> Json a -> (p -> Maybe a) -> Params p (Maybe a)  -- left out when trailing
method        :: Text -> Text -> Params p p -> Json r -> Method p r
streamMethod  :: Text -> Text -> Params p p -> JsonForm a -> Method p (Stream a)

data RpcClient = RpcClient { transport :: Transport, envelope :: Envelope }
data Envelope = JsonRpc10 | JsonRpc11 | JsonRpc20
rpc      :: (Whole r) => RpcClient -> Method p r -> p -> IO (Either RpcFailure r)
withRpc  :: RpcClient -> Method p (Stream a) -> p -> (IO (Maybe a) -> IO x) -> IO (Either RpcFailure x)
rpcEach  :: RpcClient -> Method p (Stream a) -> p -> (a -> IO Bool) -> IO (Either RpcFailure ())
rpcStrict :: RpcClient -> Method p (Stream a) -> p -> IO (Either RpcFailure [a])
one      :: (Whole r) => Method p r -> p -> Batch (Either RpcError r)    -- Batch is an Applicative
runBatch :: RpcClient -> Batch a -> IO (Either RpcFailure a)
data RpcFailure
  = RpcFailed RpcError             -- the node's error object: code, message, data
  | RpcRefused Status ByteString   -- 401, 403, no JSON-RPC: the status and the body's first 1000 bytes
  | RpcCutShort                    -- the answer ended before its length: the call may have run
  | RpcMalformed Text              -- an answer that is not JSON-RPC
  | RpcNoAnswer Text               -- sent, or may have been, and no answer: the call may have run
  | RpcUnreachable Text            -- nothing sent: no connection, no credentials
```

A method is a value like an endpoint: one description that the client
renders (the request object), decodes (the result with its `Json`) and
documents. The parameters are an applicative with selectors, as requests
are, so a method with three parameters has one input type and the law
"what the client writes, a server reads back" is checked the same way.
Parameters are positional when the method says so (both nodes take
positional parameters everywhere, and named ones only in newer versions of
Core), and then only trailing ones may be left out. A batch is a value of
an applicative: each call in it has its own typed answer or error, matched
by its id, as `Batch` and `one` of `Rpc.Protocol` do today.

**Large results.** The result of a node's `getblock` at verbosity 0 is the
hexadecimal of a block, which may be hundreds of megabytes, and `getrawmempool`
lists every id of a mempool. Such a method is made with `streamMethod` and a
`JsonForm` (`HexString`, `ArrayOf hashJson`), and its result is a `Stream`,
read from the field `result` of the answer (`InField "result"`) with the
readers of section 2: `withRpc` pulls the items, `rpcEach` hands them to a
callback, `rpcStrict` reads the result whole and says so. `rpc` and `one`
require `Whole`, so that a method of a stream does not compile there, as
`call` refuses an endpoint of one. Under the hood the client uses
`withExchange`, which is `exchange` with an answer of 200 read one item at a
time (`Exchange` says the form of the answer, and how to fail). The field
`result` must come first in the answer, as Bitcoin Core and Bitcoin Cash Node
write it; an answer with an error instead, or of another status, is read
whole (within `maxAnswer`) and gives the failure that `rpc` would give. A
batch holds whole results only.

**What each need of the nodes is, and where it lives:**

- **The envelope: Bitcoin Core speaks 1.0 and, asked with `"jsonrpc":
  "2.0"`, 2.0; Bitcoin Cash Node 1.0**: client setting (`envelope`).
- **Positional parameters, optional trailing ones**: method property (its
  `Params`).
- **The error object read under HTTP 500 and 404 (and 200 for 2.0)**: the
  client: a body of JSON-RPC is read whatever the status.
- **401 and 403 without JSON-RPC**: the client: `RpcRefused`, never an
  error object made up, with the body's first 1000 bytes, in which a node
  may say why.
- **A batch refused whole, 403 with an empty body, when one of its methods
  is not allowed (`-rpcwhitelist`)**: the client gives `RpcRefused 403` for
  the batch; trying the calls one by one is the application's choice.
- **HTTP/1.1, `Connection: close`, the answer read by its `Content-Length`
  (HTTP/1.0 has no length, and Core closes up to 50 ms late)**: client
  setting `connectionPerCall`; http-client speaks HTTP/1.1 and reads by
  length.
- **One connection for each call (Bitcoin Cash Node waits 30 s at `stop` for
  idle kept-alive connections)**: the same setting.
- **An answer cut short (the node died during the call) told apart from no
  answer**: the client: `RpcCutShort` from http-client's
  `ResponseBodyTooShort`.
- **"Warming up" (code -28) told apart from a refusal and from no answer**:
  the values above keep them apart; naming -28 is the application's
  (haskoin-core's `warmingUp`).
- **A node that is not there told apart from one that got the call and did
  not answer**: the client: `RpcUnreachable` (nothing sent: the call may be
  made again) against `RpcNoAnswer` (it may have run), and no request is
  ever sent twice (section 6).
- **A node on another machine that vanishes**: TCP keepalive on every
  connection, with the system's timing (section 6).
- **A bound on a call, when the caller has one**: the caller's `timeout`,
  for the transport or one call (`withTimeout`); none unless given, since
  a call of `gettxoutsetinfo` takes minutes.
- **The cookie file, written again at each start of the node**: a
  credential read at each request (`basicFile`), on the same connections.
- **Credentials in no log and no failure**: the client: `Credential` shows
  as `<hidden>`, failures are built from what went wrong, never from the
  request.

Nothing of Bitcoin is in warpy: the envelopes are JSON-RPC's, the settings
are HTTP's, and the methods are haskoin-core's values. The present client
refuses an answer in chunks, which neither node sends; http-client reads
it, which changes nothing for the nodes.

**OpenRPC.** warpy will write an OpenRPC 1.4 document of a list of methods,
as it writes an OpenAPI file of endpoints: each method with its parameters
as Content Descriptors, `paramStructure` (`by-position`), its result and
its errors. OpenRPC takes JSON Schema draft-07, and the schemas of warpy
use only what draft-07 and 2020-12 share (no `prefixItems`, no `$defs`;
`$ref` into `components/schemas` works in both), so `Schema` is reused
unchanged. Useful for haskoin-core to publish what it expects of a node,
and cheap; not in the first version.

**A JSON-RPC server**, later: methods served by handlers `r -> p -> IO r`
on one route (`POST /`), with the same `around`, the envelope chosen by the
request, batches answered in order, and the errors of JSON-RPC (-32700,
-32600, -32601, -32602) as an `Errors` value of the application. The router
is a map of method names; nothing of the HTTP router is needed but its one
route.

**The cost of typing all the methods of both nodes**, which the owner
weighed and declined for now ("used plus escape hatch is fine for now"):
some 100 methods of Core and 85 of Cash Node outside the wallet, which
differ between the nodes and between their versions (fields added,
renamed, removed), and which only differential tests against the nodes in
Podman would keep true, as the specs of `Rpc` keep the 17 of today.

## 16. Open questions

Answered by the owner on 2026-12-05: the server is in a repository of its
own (section 11); the store moves to the generated documentation (sections
8 and 13); a wrong method answers 405 by default (section 4). He then chose
JSON only for bodies, and kept the YAML of the OpenAPI file (section 7).
The homes of what the store's file says are added before the migration of
the documentation, which never says less than before (section 13). Open:

1. **Upper bounds** of dependencies: the packages have lower bounds only,
   as haskoin-core; `stack sdist` warns about it. Keep the house style, or
   add upper bounds before the first upload?
