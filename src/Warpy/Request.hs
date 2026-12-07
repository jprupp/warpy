-- |
-- Module      : Warpy.Request
-- Copyright   : (c) 2026 JP Rupp
-- License     : MIT
-- Maintainer  : jprupp@protonmail.ch
-- Stability   : experimental
-- Portability : POSIX
--
-- What a request of an endpoint holds, and where: the description that the
-- server parses, the client renders and the documentation shows.
--
-- = One input type, built with an applicative
--
-- A t'Request' @i a@ is a list of pieces, each of which says where a value
-- is in an HTTP request and how to read it, and a parser that builds an @a@
-- from them. It is an 'Applicative', so the input of an endpoint is built
-- with its constructor:
--
-- @
-- getBlock :: Request GetBlock GetBlock
-- getBlock =
--   GetBlock
--     \<$ segment "block"
--     \<*> capture "hash" blockHash (.hash)
--     \<*> flag "notx" "Leave the transaction hashes out" (.notx)
-- @
--
-- Every piece that carries a value takes, last, the selector that finds
-- the value in the input: the server runs the parsers, the client runs the
-- selectors, and the documentation reads the list of pieces, which an
-- applicative shows without running anything. An endpoint with one input
-- has 'id' for a selector; an endpoint with none has a request of type
-- @Request () ()@, made of 'segment's.
--
-- The order of the pieces matters for the path only: the path is the
-- segments and captures in the order written. A parameter error is the
-- first that the pieces meet, in the order written, which is how an
-- application keeps the error that it answers today for a request with two
-- wrong parameters.
--
-- = Why selectors
--
-- A description that parses and renders must build its input and take it
-- apart. The selector is the least that takes it apart, and the law that
-- holds the two together, that parsing what was rendered gives the input
-- back, is checked by a property test of every endpoint
-- ('Warpy.Endpoint.requestRoundTrips'). A selector that points at the wrong
-- field of the same type fails it. Type-level lists, nested tuples and
-- partial isomorphisms were rejected: DESIGN.md, section 1, says why.
module Warpy.Request
  ( -- * Requests
    Request (..),
    Piece (..),
    ParamDoc (..),
    BodyDoc (..),
    Incoming (..),

    -- * The path
    segment,
    path,
    capture,

    -- * The query string
    required,
    optional,
    defaulted,
    flag,
    repeated,

    -- * Headers
    header,
    optionalHeader,

    -- * The body
    BodyCodec (..),
    body,
    jsonBody,
    textBody,
    rawBody,

    -- * Changing a description
    doc,
    refusedWith,
    within,
    renamedSegments,

    -- * Reading a description
    Rendered (..),
    Refusal (..),
    renderRequest,
    parseRequest,
    PathPiece (..),
    pathPieces,
    pathTemplate,
    queryNames,
    bodyOf,
  )
where

import Data.ByteString (ByteString)
import Data.ByteString.Lazy qualified as L
import Data.CaseInsensitive qualified as CI
import Data.Either (isRight)
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.Encoding.Error (lenientDecode)
import Network.HTTP.Types (HeaderName, RequestHeaders)
import Warpy.Codec (Codec (..), bool)
import Warpy.Error (ParamError (..), Place (..))
import Warpy.Json (Json (..), decodeJson, encodeJson)
import Warpy.Schema (Field (Field), Schema (Schema), Shape (..))

-- | The description of a request, which builds an @a@ out of a request of
-- an endpoint whose input is @i@.
data Request i a = Request
  { -- | where the values are, and how the client writes them
    pieces :: [Piece i],
    -- | build the value out of a request that the server got
    run :: Incoming -> Either ParamError a
  }

instance Functor (Request i) where
  fmap f r = r {run = fmap f . r.run}

instance Applicative (Request i) where
  pure x = Request [] (const (Right x))
  rf <*> rx = Request (rf.pieces <> rx.pieces) (\inc -> rf.run inc <*> rx.run inc)

-- | A piece of a request.
data Piece i
  = -- | a fixed segment of the path
    PSegment !Text
  | -- | a segment that holds a value: its documentation, whether a text is
    -- one, and how to write it
    PCapture !ParamDoc (Text -> Bool) (i -> Either Text Text)
  | -- | a parameter of the query string, with the texts it is written as:
    -- none when it is left out, several when it is repeated
    PQuery !ParamDoc (i -> Either Text [Text])
  | -- | a header, left out when it has no value
    PHeader !ParamDoc !HeaderName (i -> Either Text (Maybe Text))
  | -- | the body: its content type, documentation, most bytes, and writer
    PBody !BodyDoc (i -> Either Text L.ByteString)

-- | What the documentation says of a parameter.
data ParamDoc = ParamDoc
  { name :: !Text,
    -- | what it is for, if the description says
    description :: !(Maybe Text),
    -- | the name of the codec's type
    codecName :: !Text,
    schema :: !Schema,
    isRequired :: !Bool,
    -- | the text of its default, when a missing one has one
    defaultText :: !(Maybe Text),
    -- | whether it may come several times
    isRepeated :: !Bool,
    -- | examples, rendered by the codec: only those that it writes and
    -- reads back, in the order given. The schema has none: an example of a
    -- parameter is in this list or nowhere ('Warpy.OpenApi.trialRequests')
    exampleTexts :: ![Text]
  }

-- | What the documentation says of a body.
data BodyDoc = BodyDoc
  { contentType :: !ByteString,
    schema :: !Schema,
    -- | the most bytes it may have
    maxBytes :: !Int
  }

-- | What the server read of a request, for the parsers.
data Incoming = Incoming
  { -- | the values of the captures, by name
    captures :: ![(Text, Text)],
    -- | the parameters of the query string, then those of a form in the
    -- body, in order; the first of a name is the one a single parameter
    -- reads
    query :: ![(Text, Text)],
    headers :: !RequestHeaders,
    -- | the body, read whole and within its limit, if the endpoint takes
    -- one
    bodyBytes :: !(Maybe L.ByteString)
  }

-- | The documentation of a parameter of a codec. Its examples are those of
-- the codec that it writes and reads back, rendered; the examples of its
-- schema are dropped, so that no text reaches the documentation of a
-- parameter without passing through the codec's own parser.
paramDoc :: Text -> Codec a -> Bool -> ParamDoc
paramDoc n c req =
  ParamDoc
    { name = n,
      description = Nothing,
      codecName = c.name,
      schema = withoutExamples c.schema,
      isRequired = req,
      defaultText = Nothing,
      isRepeated = False,
      exampleTexts = [t | x <- c.examples, Nothing <- [c.refuse x], let t = c.render x, isRight (c.parse t)]
    }

-- | A schema without examples, at any depth.
withoutExamples :: Schema -> Schema
withoutExamples (Schema n d _ sh) = Schema n d [] (inner sh)
  where
    inner = \case
      SArray i -> SArray (withoutExamples i)
      SObject fs extra -> SObject [Field k (withoutExamples f) r | Field k f r <- fs] extra
      SMap i -> SMap (withoutExamples i)
      SAnyOf ss -> SAnyOf (map withoutExamples ss)
      other -> other

-- | The text of a value, or why the codec cannot write it.
written :: Codec a -> a -> Either Text Text
written c x = maybe (Right (c.render x)) Left (c.refuse x)

-- | A fixed segment of the path.
segment :: Text -> Request i ()
segment t = Request [PSegment t] (const (Right ()))

-- | Fixed segments, written as a path: @path "block\/best"@. Empty segments
-- are dropped.
path :: Text -> Request i ()
path t = traverse_' segment (filter (not . T.null) (T.splitOn "/" t))
  where
    traverse_' f = foldr (\x acc -> f x *> acc) (pure ())

-- | A segment of the path that holds a value. By default a segment that
-- does not parse is no match for the route: the router tries the next one
-- that may take the path, and answers the API's "not found" if none does,
-- as haskoin-store answers @\/block\/zzz@. A server may instead take the
-- route whose path has the shape of the request, and refuse the segment as
-- a parameter of that route ('Invalid' 'InPath'), which the API's
-- 'Warpy.Error.param' answers as it likes (warpy-server's setting
-- @badCapture@).
capture :: Text -> Codec a -> (i -> a) -> Request i a
capture n c sel =
  Request
    [PCapture (paramDoc n c True) (isRight . c.parse) (written c . sel)]
    ( \inc -> case lookup n inc.captures of
        Nothing -> Left (Missing InPath n)
        Just t -> either (Left . Invalid InPath n t) Right (c.parse t)
    )

-- | A parameter of the query string that must be there.
required :: Text -> Codec a -> (i -> a) -> Request i a
required n c sel =
  Request
    [PQuery (paramDoc n c True) (fmap pure . written c . sel)]
    ( \inc -> case lookup n inc.query of
        Nothing -> Left (Missing InQuery n)
        Just t -> either (Left . Invalid InQuery n t) Right (c.parse t)
    )

-- | A parameter of the query string that may be left out.
optional :: Text -> Codec a -> (i -> Maybe a) -> Request i (Maybe a)
optional n c sel =
  Request
    [PQuery (paramDoc n c False) (maybe (Right []) (fmap pure . written c) . sel)]
    ( \inc -> case lookup n inc.query of
        Nothing -> Right Nothing
        Just t -> either (Left . Invalid InQuery n t) (Right . Just) (c.parse t)
    )

-- | A parameter of the query string whose absence means a default, which
-- the documentation shows. The client leaves it out when the value is the
-- default.
defaulted :: (Eq a) => Text -> a -> Codec a -> (i -> a) -> Request i a
defaulted n d c sel =
  Request
    [PQuery (paramDoc n c False) {defaultText = Just (c.render d)} write]
    ( \inc -> case lookup n inc.query of
        Nothing -> Right d
        Just t -> either (Left . Invalid InQuery n t) Right (c.parse t)
    )
  where
    write i = let x = sel i in if x == d then Right [] else pure <$> written c x

-- | A parameter that is @true@ or @false@, @false@ when left out.
flag :: Text -> Text -> (i -> Bool) -> Request i Bool
flag n d sel = doc d (defaulted n False bool sel)

-- | A parameter that may come several times: @?a=1&a=2@. None is the empty
-- list.
repeated :: Text -> Codec a -> (i -> [a]) -> Request i [a]
repeated n c sel =
  Request
    [PQuery (paramDoc n c False) {isRepeated = True} (mapM (written c) . sel)]
    (\inc -> mapM (\t -> either (Left . Invalid InQuery n t) Right (c.parse t)) [v | (k, v) <- inc.query, k == n])

-- | A header that must be there.
header :: Text -> Codec a -> (i -> a) -> Request i a
header n c sel =
  Request
    [PHeader (paramDoc n c True) hn (fmap Just . written c . sel)]
    ( \inc -> case lookup hn inc.headers of
        Nothing -> Left (Missing InHeader n)
        Just v -> let t = utf8 v in either (Left . Invalid InHeader n t) Right (c.parse t)
    )
  where
    hn = CI.mk (TE.encodeUtf8 n)

-- | A header that may be left out.
optionalHeader :: Text -> Codec a -> (i -> Maybe a) -> Request i (Maybe a)
optionalHeader n c sel =
  Request
    [PHeader (paramDoc n c False) hn (traverse (written c) . sel)]
    ( \inc -> case lookup hn inc.headers of
        Nothing -> Right Nothing
        Just v -> let t = utf8 v in either (Left . Invalid InHeader n t) (Right . Just) (c.parse t)
    )
  where
    hn = CI.mk (TE.encodeUtf8 n)

-- | How a body is read and written.
data BodyCodec a = BodyCodec
  { -- | the content type that the client sends; the server does not
    -- require it, as haskoin-store does not
    contentType :: !ByteString,
    schema :: !Schema,
    -- | the most bytes that the server reads: past them it answers the
    -- API's error for 'BodyTooLarge'
    maxBytes :: !Int,
    parse :: L.ByteString -> Either Text a,
    -- | write a value that the next field does not refuse
    render :: a -> L.ByteString,
    -- | why a value cannot be written, if it cannot, as the codec of a
    -- parameter says ('Warpy.Codec.refuse')
    refuse :: !(a -> Maybe Text)
  }

-- | The body of a request.
body :: BodyCodec a -> (i -> a) -> Request i a
body c sel =
  Request
    [PBody (BodyDoc c.contentType c.schema c.maxBytes) (write . sel)]
    ( \inc -> case inc.bodyBytes of
        Nothing -> Left (BadBody "no body")
        Just bytes -> either (Left . BadBody) Right (c.parse bytes)
    )
  where
    write x = maybe (Right (c.render x)) Left (c.refuse x)

-- | A body of JSON, of at most so many bytes.
jsonBody :: Int -> Json a -> BodyCodec a
jsonBody most j = BodyCodec "application/json" j.schema most (decodeJson j) (encodeJson j) (const Nothing)

-- | A body of text read with a codec, of at most so many bytes: the
-- hexadecimal of a transaction, sent as @text\/plain@.
textBody :: ByteString -> Int -> Codec a -> BodyCodec a
textBody ct most c =
  BodyCodec
    { contentType = ct,
      schema = c.schema,
      maxBytes = most,
      parse = \bytes -> case TE.decodeUtf8' (L.toStrict bytes) of
        Left _ -> Left "not UTF-8"
        Right t -> c.parse t,
      render = L.fromStrict . TE.encodeUtf8 . c.render,
      refuse = c.refuse
    }

-- | A body of bytes, as they are.
rawBody :: ByteString -> Int -> Schema -> BodyCodec L.ByteString
rawBody ct most s = BodyCodec ct s most Right id (const Nothing)

-- | Say what the parameters of a description are for: the description of
-- each parameter in it, which is usually one.
doc :: Text -> Request i a -> Request i a
doc d r = r {pieces = map describe r.pieces}
  where
    describe = \case
      PCapture p t w -> PCapture p {description = Just d} t w
      PQuery p w -> PQuery p {description = Just d} w
      PHeader p h w -> PHeader p {description = Just d} h w
      other -> other

-- | Give the refusals of a part of a request the endpoint's own words:
-- what the server said of that parameter before it moved to warpy, when
-- the sentence is the endpoint's and not the API's. haskoin-store says
-- "invalid address" of Blockchain.info's @active@ and "Could not read
-- parameter addresses" on @\/events@, where its other endpoints say
-- "Invalid value for parameter addresses: ...".
--
-- The refusal reaches the API's 'Warpy.Error.param' as
-- 'Warpy.Error.Worded', with the refusal itself, so that the API decides
-- what to do with the words (the status, the error). Words given to a part
-- that has some already do not replace them: the nearest words win.
--
-- A capture that does not parse is, by default, no match for its route,
-- and is answered "not found" ('capture'); where a server refuses it as a
-- parameter of its route instead, these words are its words too.
refusedWith :: Text -> Request i a -> Request i a
refusedWith w r = r {run = either (Left . worded) Right . r.run}
  where
    worded = \case
      e@(Worded _ _) -> e
      e -> Worded w e

-- | Use the description of a part of an input in the description of the
-- whole: @within (.page) pageParams@.
within :: (i -> j) -> Request j a -> Request i a
within f r = r {pieces = map (contra f) r.pieces}
  where
    contra g = \case
      PSegment t -> PSegment t
      PCapture p t w -> PCapture p t (w . g)
      PQuery p w -> PQuery p (w . g)
      PHeader p h w -> PHeader p h (w . g)
      PBody b w -> PBody b (w . g)

-- | The same description with its fixed segments renamed, captures and
-- parameters as they were: for an endpoint that a server answers at two
-- paths ('Warpy.Endpoint.aliasAt').
renamedSegments :: (Text -> Text) -> Request i a -> Request i a
renamedSegments f r = r {pieces = map rename r.pieces}
  where
    rename = \case
      PSegment t -> PSegment (f t)
      other -> other

-- | What the client sends for an input.
data Rendered = Rendered
  { segments :: ![Text],
    query :: ![(Text, Text)],
    headers :: !RequestHeaders,
    -- | the content type and the bytes of the body, if there is one
    bodyOut :: !(Maybe (ByteString, L.ByteString))
  }
  deriving stock (Eq, Show)

-- | A value that the client cannot write in a request: the name of the
-- parameter (@body@ for the body) and why ('Warpy.Codec.refuse').
data Refusal = Refusal
  { parameter :: !Text,
    reason :: !Text
  }
  deriving stock (Eq, Show)

-- | The request that the client sends for an input, or the first value of
-- it that a codec refuses to write.
renderRequest :: Request i a -> i -> Either Refusal Rendered
renderRequest r i = do
  segs <- concat <$> mapM seg r.pieces
  qs <- concat <$> sequence [map (p.name,) <$> named p.name (w i) | PQuery p w <- r.pieces]
  hs <- sequence [fmap (h,) <$> named p.name (w i) | PHeader p h w <- r.pieces]
  bs <- sequence [(b.contentType,) <$> named "body" (w i) | PBody b w <- r.pieces]
  return
    Rendered
      { segments = segs,
        query = qs,
        headers = [(h, TE.encodeUtf8 v) | Just (h, v) <- hs],
        bodyOut = case bs of
          x : _ -> Just x
          [] -> Nothing
      }
  where
    named n = either (Left . Refusal n) Right
    seg = \case
      PSegment t -> Right [t]
      PCapture p _ w -> pure <$> named p.name (w i)
      _ -> Right []

-- | What the server builds out of a request.
parseRequest :: Request i a -> Incoming -> Either ParamError a
parseRequest r = r.run

-- | A piece of the path, for the router.
data PathPiece
  = -- | a fixed segment
    Fixed !Text
  | -- | a capture: its name, the name of its codec, and whether a text is
    -- one
    Variable !Text !Text (Text -> Bool)

-- | The path of a description, in order.
pathPieces :: Request i a -> [PathPiece]
pathPieces r = mapMaybe piece r.pieces
  where
    piece = \case
      PSegment t -> Just (Fixed t)
      PCapture p t _ -> Just (Variable p.name p.codecName t)
      _ -> Nothing

-- | The path as OpenAPI writes it: @\/block\/{hash}@.
pathTemplate :: Request i a -> Text
pathTemplate r = "/" <> T.intercalate "/" (map piece (pathPieces r))
  where
    piece = \case
      Fixed t -> t
      Variable n _ _ -> "{" <> n <> "}"

-- | The names of the parameters of the query string that a description
-- takes.
queryNames :: Request i a -> [Text]
queryNames r = [p.name | PQuery p _ <- r.pieces]

-- | The body that a description takes, if any, and how many it names: more
-- than one is a mistake that the server reports when it starts.
bodyOf :: Request i a -> [BodyDoc]
bodyOf r = [b | PBody b _ <- r.pieces]

-- | Text from the bytes of a header, invalid UTF-8 replaced.
utf8 :: ByteString -> Text
utf8 = TE.decodeUtf8With lenientDecode
