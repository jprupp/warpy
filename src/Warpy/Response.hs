{-# LANGUAGE GADTs #-}

-- |
-- Module      : Warpy.Response
-- Copyright   : (c) 2026 JP Rupp
-- License     : MIT
-- Maintainer  : jprupp@protonmail.ch
-- Stability   : experimental
-- Portability : POSIX
--
-- What an endpoint answers when it succeeds: the statuses, headers,
-- content types and bodies that the server sends, that the client reads,
-- and that the documentation lists.
--
-- = The status is a function of the value
--
-- @\/health@ answers 200 or 503 with the same body; @POST \/transactions@
-- answers 202 or 200. Rather than give such handlers another type, a
-- response says which statuses it may take, for the documentation and for
-- the client, and how the value decides ('statuses'). The client reads a
-- 503 of @\/health@ as a health report, because the response lists it,
-- with no special case for the path. Headers are the same ('withHeaders').
--
-- = Content types
--
-- A response has the content type that its codec writes. Where an endpoint
-- answers in two forms that a parameter chooses, as Blockchain.info's
-- @rawtx@ answers JSON or, with @format=hex@, text, 'choice' joins two
-- responses: the server writes the one that the value is, the client reads
-- by the content type of the answer, and the documentation lists both.
-- There is no negotiation on @Accept@: no client of the store needs it, and
-- an answer that depended on a header would be harder to document and to
-- cache.
--
-- = Streams
--
-- A response made by 'jsonList', 'jsonLines', 'jsonStream' or 'octets' is a
-- t'Warpy.Stream.Stream': the server sends it page by page as its handler
-- reads it (@Warpy.Server@ of warpy-server), and the client reads it one
-- item at a time ('Warpy.Client.callEach', 'Warpy.Client.withCall'). Its
-- body is then t'Pieces', not bytes. 'Streaming' keeps the t'Form' of the
-- items for the client, in the type of the stream. A list that is small by
-- nature is described whole: 'jsonListStrict'.
--
-- = JSON lines
--
-- A stream that has no end, as haskoin-store's @\/events@, cannot be a JSON
-- array: a client would wait for its @]@. 'jsonLines' answers one JSON
-- value a line, as @application\/x-ndjson@ (the
-- <https://github.com/ndjson/ndjson-spec NDJSON specification>): the client
-- reads each line as it comes ('Warpy.Client.callEach'), the server sends
-- each as it happens, and the documentation
-- shows the schema of one line under that media type, with its examples
-- written as lines. An encoder of aeson never writes a newline inside a
-- value (it escapes those in strings), so a line is a value.
--
-- OpenAPI 3.1 has no word for a schema of the items of a stream: 3.2 adds
-- @itemSchema@ for it. Until warpy writes 3.2, the schema under the media
-- type is that of one line, and the description says so.
module Warpy.Response
  ( -- * Responses
    Response (..),
    Outcome (..),
    Outgoing (..),
    Payload (..),
    Pieces (..),
    bodyBytes,
    Streaming (..),

    -- * Building
    json,
    jsonList,
    jsonLines,
    jsonStream,
    octets,
    streamed,
    jsonListStrict,
    jsonLinesStrict,
    text,
    bytes,
    statuses,
    withHeaders,
    withContentType,
    choice,

    -- * Content types
    mediaType,
    sameType,
  )
where

import Control.Exception (evaluate)
import Data.Aeson (Value (..))
import Data.Aeson qualified as A
import Data.ByteString (ByteString)
import Data.ByteString.Builder (Builder)
import Data.ByteString.Builder qualified as B
import Data.ByteString.Char8 qualified as C
import Data.ByteString.Lazy qualified as L
import Data.Char (isSpace, toLower)
import Data.Text (Text)
import Data.Text.Encoding qualified as TE
import Network.HTTP.Types (ResponseHeaders, Status, hContentType, status200)
import Warpy.Codec (Codec (..))
import Warpy.Json (Json (..), decodeJson, encodeJson, list)
import Warpy.Schema (Schema)
import Warpy.Stream (Form (..), Framing (..), JsonForm (..), Stream (..), framing, wholeItems)

-- | What an endpoint answers when it succeeds.
data Response o = Response
  { -- | each status that it may answer, with its content type and schema,
    -- for the documentation and the client
    outcomes :: [Outcome],
    -- | the headers that it may add, and what they mean
    headerDocs :: [(Text, Text)],
    -- | the status, headers and body of a value
    send :: o -> Outgoing,
    -- | a value from a status, a content type and a body: 'Nothing' if
    -- the status or the content type is not one of this response, which
    -- is then read as an error of the API; a 'Left' if the body does not
    -- decode
    receive :: Status -> Maybe ByteString -> L.ByteString -> Maybe (Either Text o),
    -- | whether it is a stream, and the form of its items
    streaming :: Streaming o
  }

-- | A status that a response may take.
data Outcome = Outcome
  { status :: !Status,
    description :: !Text,
    contentType :: !ByteString,
    schema :: !Schema,
    -- | examples of bodies, as JSON values; text is a JSON string
    exampleValues :: ![Value]
  }

-- | What the server sends for a value.
data Outgoing = Outgoing
  { status :: !Status,
    headers :: !ResponseHeaders,
    body :: !Payload
  }

-- | The body of an answer: bytes, or pieces that the server reads as it
-- sends them.
data Payload
  = Bytes !L.ByteString
  | InPieces !Pieces

-- | The bytes of a body that is bytes: what the documentation shows of an
-- example, and what a test reads.
bodyBytes :: Payload -> Maybe L.ByteString
bodyBytes = \case
  Bytes b -> Just b
  InPieces _ -> Nothing

-- | A body made of pieces, each read by an action. The server runs the
-- first before it sends the status line, so that an error there is
-- answered as an error, then reads so many of the others ahead while it
-- sends (@Warpy.Server.Pieces@ of warpy-server).
data Pieces = Pieces
  { -- | what comes before the first piece, between two, and after the last
    before :: !Builder,
    between :: !Builder,
    after :: !Builder,
    -- | how many pieces to read ahead of the network
    readAhead :: !Int,
    -- | the actions that read the pieces, in order; a piece that is empty is
    -- skipped, and no separator is written for it; 'Nothing' ends the body
    -- there
    actions :: [IO (Maybe L.ByteString)]
  }

-- | Whether a response is a stream, with the form of its items: what the
-- client needs to read it one item at a time.
data Streaming o where
  NotAStream :: Streaming o
  AStream :: Form a -> Streaming (Stream a)

-- | A body of one content type, answered 200.
single ::
  ByteString -> Schema -> [Value] -> (o -> L.ByteString) -> (L.ByteString -> Either Text o) -> Response o
single ct s xs write readBody =
  Response
    { outcomes = [Outcome status200 "Success" ct s xs],
      headerDocs = [],
      send = \x -> Outgoing status200 [(hContentType, ct)] (Bytes (write x)),
      receive = \st got bs ->
        if st == status200 && maybe True (sameType ct) got then Just (readBody bs) else Nothing,
      streaming = NotAStream
    }

-- | JSON, as @application\/json@.
json :: Json o -> Response o
json j = single "application/json" j.schema (examplesOf j) (encodeJson j) (decodeJson j)

-- | A JSON array, sent and read one item at a time: a t'Stream'.
jsonList :: Json a -> Response (Stream a)
jsonList j = jsonStream (list j) (ArrayOf j)

-- | A JSON array, read and sent whole: for a list that is small by nature.
jsonListStrict :: Json a -> Response [a]
jsonListStrict = json . list

-- | JSON values, one a line, as @application\/x-ndjson@: a stream that
-- may have no end, which the client reads one value at a time
-- ('Warpy.Client.callEach') and the server sends as each comes. Lines that
-- hold only white space are skipped when read, as NDJSON allows; none is
-- written.
jsonLines :: Json a -> Response (Stream a)
jsonLines j =
  streamed "application/x-ndjson" "Success: one JSON value a line, each as the schema says" j.schema (examplesOf j) (FormLines j)

-- | 'jsonLines' read and sent whole.
jsonLinesStrict :: Json a -> Response [a]
jsonLinesStrict j =
  Response
    { outcomes = [Outcome status200 "Success: one JSON value a line, each as the schema says" ct j.schema (examplesOf j)],
      headerDocs = [],
      send = \xs -> Outgoing status200 [(hContentType, ct)] (Bytes (foldMap (\x -> encodeJson j x <> "\n") xs)),
      receive = \st got bs ->
        if st == status200 && maybe True (sameType ct) got then Just (wholeItems (FormLines j) bs) else Nothing,
      streaming = NotAStream
    }
  where
    ct = "application/x-ndjson"

-- | A JSON value made of a stream of items, as @application\/json@,
-- documented with the schema and examples of the codec of the whole
-- value: @jsonStream (rawResultJson \"RawBlock\") (InField \"result\"
-- HexString)@ answers @{\"result\":\"00ff…\"}@, sent and read in parts.
jsonStream :: Json w -> JsonForm a -> Response (Stream a)
jsonStream w f = streamed "application/json" "Success" w.schema (examplesOf w) (FormJson f)

-- | Bytes of a content type, sent and read in parts.
octets :: ByteString -> Schema -> Response (Stream ByteString)
octets ct s = streamed ct "Success" s [] FormOctets

-- | A stream of a form, answered 200 with the content type, description,
-- schema and examples given.
streamed :: ByteString -> Text -> Schema -> [Value] -> Form a -> Response (Stream a)
streamed ct d s xs f =
  Response
    { outcomes = [Outcome status200 d ct s xs],
      headerDocs = [],
      send = \x -> Outgoing status200 [(hContentType, ct)] (bodyOf x),
      receive = \st got bs ->
        if st == status200 && maybe True (sameType ct) got then Just (InHand <$> wholeItems f bs) else Nothing,
      streaming = AStream f
    }
  where
    fr = framing f
    bodyOf = \case
      InHand ys -> Bytes (B.toLazyByteString (fr.before <> fr.page ys <> fr.after))
      -- each page is encoded by its action, to its last byte, in the thread
      -- that reads it: pages read ahead are encoded on as many cores
      Paged n ps -> InPieces (Pieces fr.before fr.between fr.after n (map (>>= traverse encoded) ps))
    encoded ys = do
      let page = B.toLazyByteString (fr.page ys)
      _ <- evaluate (L.length page)
      return page

-- | The examples of a codec as its encoder writes them, so that none
-- disagrees with the server.
examplesOf :: Json a -> [Value]
examplesOf j = [v | x <- j.examples, Just v <- [A.decode (encodeJson j x)]]

-- | Text written with a codec, as @text\/plain; charset=utf-8@: the answers
-- of Blockchain.info's @\/q\/@ endpoints.
text :: Codec o -> Response o
text c =
  single
    "text/plain; charset=utf-8"
    c.schema
    (map (String . c.render) c.examples)
    (L.fromStrict . TE.encodeUtf8 . c.render)
    ( \bs -> case TE.decodeUtf8' (L.toStrict bs) of
        Left _ -> Left "not UTF-8"
        Right t -> c.parse t
    )

-- | Bytes as they are, of a content type.
bytes :: ByteString -> Schema -> Response L.ByteString
bytes ct s = single ct s [] id Right

-- | The statuses that a response may take, what each means, and how the
-- value decides. The content type and schema are those of the response.
statuses :: [(Status, Text)] -> (o -> Status) -> Response o -> Response o
statuses docs pick r =
  r
    { outcomes = [Outcome st d o.contentType o.schema o.exampleValues | o <- take 1 r.outcomes, (st, d) <- docs],
      send = \x -> let out = r.send x in Outgoing (pick x) out.headers out.body,
      receive = \st got bs ->
        if st `elem` map fst docs then r.receive status200 got bs else Nothing
    }

-- | Headers that a response may add, what each means, and how the value
-- decides them.
withHeaders :: [(Text, Text)] -> (o -> ResponseHeaders) -> Response o -> Response o
withHeaders docs pick r =
  r
    { headerDocs = r.headerDocs <> docs,
      send = \x -> let out = r.send x in Outgoing out.status (out.headers <> pick x) out.body
    }

-- | The content type that a response writes and documents, in place of its
-- codec's: haskoin-store answers some JSON as @application\/json@ and some
-- as @application\/json; charset=utf-8@, and a client may see the
-- difference.
withContentType :: ByteString -> Response o -> Response o
withContentType ct r =
  r
    { outcomes = [Outcome o.status o.description ct o.schema o.exampleValues | o <- r.outcomes],
      send = \x ->
        let out = r.send x
         in Outgoing out.status ((hContentType, ct) : filter ((/= hContentType) . fst) out.headers) out.body,
      -- an answer of the new type is read as one of the codec's own type
      receive = \st got bs -> case r.outcomes of
        o : _ -> r.receive st (fmap (\g -> if sameType g ct then o.contentType else g) got) bs
        [] -> Nothing
    }

-- | One of two responses, as the value is: the client reads by the content
-- type of the answer.
choice :: Response a -> Response b -> Response (Either a b)
choice ra rb =
  Response
    { outcomes = ra.outcomes <> rb.outcomes,
      headerDocs = ra.headerDocs <> rb.headerDocs,
      send = either ra.send rb.send,
      receive = \st got bs -> case ra.receive st got bs of
        Just r -> Just (Left <$> r)
        Nothing -> fmap Right <$> rb.receive st got bs,
      streaming = NotAStream
    }

-- | The media type of a content type, without its parameters, in lower
-- case: @application\/json@ for @Application\/JSON; charset=utf-8@.
mediaType :: ByteString -> ByteString
mediaType = C.map toLower . C.takeWhile (\c -> c /= ';' && not (isSpace c)) . C.dropWhile isSpace

-- | Whether two content types have the same media type.
sameType :: ByteString -> ByteString -> Bool
sameType a b = mediaType a == mediaType b
