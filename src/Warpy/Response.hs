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
-- = Lists
--
-- A response made by 'jsonList' is a JSON array, which the client can read
-- one item at a time ('Warpy.Client.callEach'), and which a server may send
-- while it is read (@Warpy.Server@ of warpy-server, and its pieces). 'Listing' keeps the
-- codec of the items for that, in the type of the list.
--
-- = JSON lines
--
-- A stream that has no end, as haskoin-store's @\/events@, cannot be a JSON
-- array: a client would wait for its @]@. 'jsonLines' answers one JSON
-- value a line, as @application\/x-ndjson@ (the
-- <https://github.com/ndjson/ndjson-spec NDJSON specification>): the client
-- reads each line as it comes ('Warpy.Client.callEach'), the server sends
-- each as it happens (@linePieces@ of warpy-server), and the documentation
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
    Listing (..),

    -- * Building
    json,
    jsonList,
    jsonLines,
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

import Data.Aeson (Value (..))
import Data.Aeson qualified as A
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as C
import Data.ByteString.Lazy qualified as L
import Data.Char (isSpace, toLower)
import Data.Text (Text)
import Data.Text.Encoding qualified as TE
import Network.HTTP.Types (ResponseHeaders, Status, hContentType, status200)
import Warpy.Codec (Codec (..))
import Warpy.Json (Json (..), decodeJson, encodeJson, list)
import Warpy.Schema (Schema)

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
    -- | whether it is a list, and the codec of its items
    listing :: Listing o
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
    body :: !L.ByteString
  }

-- | Whether a response is a JSON array, with the codec of its items: what
-- the client needs to read it one item at a time.
data Listing o where
  NotAList :: Listing o
  AList :: Json a -> Listing [a]
  -- | one JSON value a line ('jsonLines')
  ALines :: Json a -> Listing [a]

-- | A body of one content type, answered 200.
single ::
  ByteString -> Schema -> [Value] -> (o -> L.ByteString) -> (L.ByteString -> Either Text o) -> Response o
single ct s xs write readBody =
  Response
    { outcomes = [Outcome status200 "Success" ct s xs],
      headerDocs = [],
      send = \x -> Outgoing status200 [(hContentType, ct)] (write x),
      receive = \st got bs ->
        if st == status200 && maybe True (sameType ct) got then Just (readBody bs) else Nothing,
      listing = NotAList
    }

-- | JSON, as @application\/json@.
json :: Json o -> Response o
json j = single "application/json" j.schema examples (encodeJson j) (decodeJson j)
  where
    -- the examples as the encoder writes them, so that none disagrees with
    -- the server
    examples = [v | x <- j.examples, Just v <- [A.decode (encodeJson j x)]]

-- | A JSON array, which may be read and sent one item at a time.
jsonList :: Json a -> Response [a]
jsonList j = (json (list j)) {listing = AList j}

-- | JSON values, one a line, as @application\/x-ndjson@: a stream that
-- may have no end, which the client reads one value at a time
-- ('Warpy.Client.callEach') and the server sends as each comes. Lines that
-- hold only white space are skipped when read, as NDJSON allows; none is
-- written.
jsonLines :: Json a -> Response [a]
jsonLines j =
  Response
    { outcomes = [Outcome status200 "Success: one JSON value a line, each as the schema says" ct j.schema examples],
      headerDocs = [],
      send = \xs -> Outgoing status200 [(hContentType, ct)] (foldMap (\x -> encodeJson j x <> "\n") xs),
      receive = \st got bs ->
        if st == status200 && maybe True (sameType ct) got then Just (readLines bs) else Nothing,
      listing = ALines j
    }
  where
    ct = "application/x-ndjson"
    examples = [v | x <- j.examples, Just v <- [A.decode (encodeJson j x)]]
    readLines = mapM (decodeJson j) . filter (not . L.all isSpace') . L.split 10
    isSpace' b = b == 32 || b == 9 || b == 13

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
      listing = NotAList
    }

-- | The media type of a content type, without its parameters, in lower
-- case: @application\/json@ for @Application\/JSON; charset=utf-8@.
mediaType :: ByteString -> ByteString
mediaType = C.map toLower . C.takeWhile (\c -> c /= ';' && not (isSpace c)) . C.dropWhile isSpace

-- | Whether two content types have the same media type.
sameType :: ByteString -> ByteString -> Bool
sameType a b = mediaType a == mediaType b
