-- |
-- Module      : Warpy.Endpoint
-- Copyright   : (c) 2026 JP Rupp
-- License     : MIT
-- Maintainer  : jprupp@protonmail.ch
-- Stability   : experimental
-- Portability : POSIX
--
-- An endpoint of an API as a plain value: its method, the description of
-- its request, the description of its response, and what the documentation
-- says of it. The server makes a route of it (@Warpy.Server@ of
-- warpy-server), the client a call ("Warpy.Client"), and the generator an
-- operation of an OpenAPI file ("Warpy.OpenApi").
--
-- > getBlock :: Network -> Endpoint GetBlock BlockData
-- > getBlock net =
-- >   get "Block by hash" request (json (blockJson net))
-- >     & tagged ["Blocks"]
-- >   where
-- >     request =
-- >       GetBlock
-- >         <$ segment "block"
-- >         <*> capture "hash" blockHash (.hash)
-- >         <*> flag "notx" "Leave the transaction hashes out" (.notx)
-- >
-- > rawBlock :: Endpoint BlockHash RawBlock     -- one input: the selector is id
-- > rawBlock = get "A block, serialized" (segment "block" *> capture "hash" blockHash id <* segment "raw") rawJson
-- >
-- > health :: Endpoint () Health                -- no input at all
-- > health = get "Health" (segment "health") (json healthJson)
--
-- An endpoint has two type parameters, its input and its output, and no
-- more: nothing about the server that answers it, so that a program that
-- only calls the API holds the same values as the server.
--
-- = Context is a function argument
--
-- An endpoint whose codecs depend on something known at start, such as the
-- network that decides how an address is written, is a function that makes
-- the endpoint: @getAddrBalance :: Network -> Endpoint Address Balance@.
-- DESIGN.md, section 1, says why this and not a type parameter.
module Warpy.Endpoint
  ( -- * Endpoints
    Endpoint (..),
    get,
    post,
    put,
    delete,
    endpoint,

    -- * Documentation and options
    describedAs,
    summarised,
    tagged,
    operation,
    aliasAt,
    errorsAt,
    deprecate,

    -- * Examples
    exampleAnswers,
    exampleRequests,
    documentError,
    ErrorSample (..),
    alsoPost,
    alsoPostAs,
    Posted (..),

    -- * Laws
    requestRoundTrips,
    incomingOf,
  )
where

import Data.Aeson.Encoding qualified as E
import Data.ByteString.Lazy qualified as L
import Data.Text (Text)
import Data.Text qualified as T
import Network.HTTP.Types (Method, Status, methodDelete, methodGet, methodPost, methodPut)
import Warpy.Error (Errors (..))
import Warpy.Request
  ( Incoming (..),
    PathPiece (..),
    Refusal (..),
    Rendered (..),
    Request,
    parseRequest,
    pathPieces,
    renamedSegments,
    renderRequest,
  )
import Warpy.Response (Response)

-- | An endpoint whose input is @i@ and whose output is @o@.
data Endpoint i o = Endpoint
  { method :: !Method,
    -- | one line, for the documentation
    summary :: !Text,
    -- | more, for the documentation, in CommonMark
    description :: !(Maybe Text),
    tags :: ![Text],
    -- | the name of the operation in the OpenAPI file; made of the method
    -- and the path when not given
    operationId :: !(Maybe Text),
    request :: Request i i,
    response :: Response o,
    -- | the statuses of the API's errors that it may answer, for the
    -- documentation
    errorStatuses :: ![Status],
    deprecated :: !Bool,
    -- | whether the server also answers it under @POST@, with its query
    -- parameters in a form in the body, as haskoin-store answers its
    -- endpoints that take long lists; and how the documentation names that
    -- operation
    alsoPosted :: !(Maybe Posted),
    -- | examples of its answers, for the documentation: written by the
    -- response itself ('exampleAnswers')
    answerSamples :: [o],
    -- | examples of its input, whose bodies the documentation shows
    -- ('exampleRequests')
    requestSamples :: [i],
    -- | the errors that it describes in its own words ('documentError')
    errorSamples :: ![ErrorSample]
  }

-- | An error of the API as one endpoint describes it: its status, what it
-- means there, and its body as the API's errors write it.
data ErrorSample = ErrorSample
  { status :: !Status,
    -- | what it means for this endpoint
    meaning :: !Text,
    body :: !L.ByteString
  }

-- | An endpoint of a method.
endpoint :: Method -> Text -> Request i i -> Response o -> Endpoint i o
endpoint m s req res =
  Endpoint
    { method = m,
      summary = s,
      description = Nothing,
      tags = [],
      operationId = Nothing,
      request = req,
      response = res,
      errorStatuses = [],
      deprecated = False,
      alsoPosted = Nothing,
      answerSamples = [],
      requestSamples = [],
      errorSamples = []
    }

-- | A @GET@ endpoint: its summary, request and response.
get :: Text -> Request i i -> Response o -> Endpoint i o
get = endpoint methodGet

-- | A @POST@ endpoint.
post :: Text -> Request i i -> Response o -> Endpoint i o
post = endpoint methodPost

-- | A @PUT@ endpoint.
put :: Text -> Request i i -> Response o -> Endpoint i o
put = endpoint methodPut

-- | A @DELETE@ endpoint.
delete :: Text -> Request i i -> Response o -> Endpoint i o
delete = endpoint methodDelete

-- | Describe an endpoint at length, in CommonMark.
describedAs :: Text -> Endpoint i o -> Endpoint i o
describedAs d e = e {description = Just d}

-- | Give an endpoint another summary, the line of the documentation.
summarised :: Text -> Endpoint i o -> Endpoint i o
summarised s e = e {summary = s}

-- | Put an endpoint under tags, which the documentation groups by.
tagged :: [Text] -> Endpoint i o -> Endpoint i o
tagged ts e = e {tags = e.tags <> ts}

-- | Name the operation of an endpoint in the OpenAPI file.
operation :: Text -> Endpoint i o -> Endpoint i o
operation n e = e {operationId = Just n}

-- | The same endpoint at another path, under its own operation name: each
-- fixed segment of its path as the function gives it, its captures,
-- parameters, response and handler's types as they were. haskoin-store
-- answers @\/blockchain\/rawaddr\/{address}@ also at
-- @\/blockchain\/address\/{address}@:
--
-- @
-- getAddress = aliasAt \"getBinfoAddress\" (\\s -> if s == \"rawaddr\" then \"address\" else s) getRawAddr
-- @
--
-- A function and not a record update: the fields of t'Endpoint' and of its
-- request are shared with other records of an application that has
-- @DuplicateRecordFields@, where an update of them is ambiguous; and an
-- alias that kept the operation name of the original would make an
-- OpenAPI file with one name twice, which 'Warpy.OpenApi.openApi' refuses.
-- For the same reason the @POST@ of an endpoint also posted under a name of
-- its own ('alsoPostAs') is named after the alias, with @_post@ added, and
-- keeps its words.
aliasAt :: Text -> (Text -> Text) -> Endpoint i o -> Endpoint i o
aliasAt n f e =
  e
    { request = renamedSegments f e.request,
      operationId = Just n,
      alsoPosted = case e.alsoPosted of
        Just (PostedAs _ s d) -> Just (PostedAs (n <> "_post") s d)
        other -> other
    }

-- | The statuses of the API's errors that an endpoint may answer.
errorsAt :: [Status] -> Endpoint i o -> Endpoint i o
errorsAt ss e = e {errorStatuses = e.errorStatuses <> ss}

-- | Examples of the answers of an endpoint, as values of its output. The
-- documentation shows each as the response writes it, with the status and
-- the content type it is sent with: an example cannot disagree with the
-- wire, and a health report that is bad is shown under its 503. They take
-- the place of the examples of the type's codec for that status, which
-- every endpoint that answers the type shares.
exampleAnswers :: [o] -> Endpoint i o -> Endpoint i o
exampleAnswers xs e = e {answerSamples = e.answerSamples <> xs}

-- | Examples of the input of an endpoint. The documentation shows the body
-- that the client renders for each, for an endpoint that takes a body. The
-- examples of parameters are those of their codecs, given where the
-- parameter is used ('Warpy.Codec.withCodecExamples').
exampleRequests :: [i] -> Endpoint i o -> Endpoint i o
exampleRequests xs e = e {requestSamples = e.requestSamples <> xs}

-- | An error of the API in the words of one endpoint: what it means there,
-- and an example of it, a value of the API's error type that the API's
-- errors encode. Its status, which the encoding gives, is added to the
-- statuses of the endpoint's errors. haskoin-store says what each of its
-- 404s means: "Invalid address." for an address that does not parse.
documentError :: Errors e -> Text -> e -> Endpoint i o -> Endpoint i o
documentError errs d x e =
  e
    { errorStatuses = e.errorStatuses <> [st | st `notElem` e.errorStatuses],
      errorSamples = e.errorSamples <> [ErrorSample st d (E.encodingToLazyByteString body)]
    }
  where
    (st, _, body) = errs.encode x

-- | Mark an endpoint as deprecated.
deprecate :: Endpoint i o -> Endpoint i o
deprecate e = e {deprecated = True}

-- | Have the server answer a @GET@ endpoint under @POST@ too, with its query
-- parameters in a form in the body (@application\/x-www-form-urlencoded@):
-- a list of addresses too long for a URL fits there.
--
-- The documentation shows the @POST@ as an operation of its own, named
-- after the @GET@'s with @_post@ added, and with its words. 'alsoPostAs'
-- gives it its own.
alsoPost :: Endpoint i o -> Endpoint i o
alsoPost e = e {alsoPosted = Just PostedLikeGet}

-- | 'alsoPost', with the operation's own name, summary and description in
-- the documentation: haskoin-store's file names its @POST@ of
-- Blockchain.info's balances @postBinfoBalance@.
alsoPostAs :: Text -> Text -> Maybe Text -> Endpoint i o -> Endpoint i o
alsoPostAs n s d e = e {alsoPosted = Just (PostedAs n s d)}

-- | How the documentation names the @POST@ of an endpoint answered under
-- @POST@ too ('alsoPost').
data Posted
  = -- | the name of the @GET@ with @_post@ added, and its words
    PostedLikeGet
  | -- | its own operation name, summary, and description if it has one
    PostedAs !Text !Text !(Maybe Text)
  deriving stock (Eq, Show)

-- | What the server reads of the request that the client renders for an
-- input: the captures of its path by name, its query, its headers and its
-- body; or the value that a codec refuses to write.
incomingOf :: Request i a -> i -> Either Refusal Incoming
incomingOf r i = do
  rendered <- renderRequest r i
  return
    Incoming
      { captures = [(n, t) | (Variable n _ _, t) <- zip (pathPieces r) rendered.segments],
        query = rendered.query,
        headers = rendered.headers,
        bodyBytes = snd <$> rendered.bodyOut
      }

-- | Whether the server parses back what the client renders for an input,
-- and why not: the law of every endpoint, for a property test. It checks
-- that every capture is one for the router, too. An input that a codec
-- refuses to write is a failure of the law: a property test generates
-- inputs that the client writes, and tests the refusals apart.
requestRoundTrips :: (Eq i, Show i) => Endpoint i o -> i -> Either Text ()
requestRoundTrips e i = case (renderRequest e.request i, incomingOf e.request i) of
  (Left r, _) -> Left ("the client refuses to write " <> r.parameter <> ": " <> r.reason)
  (_, Left r) -> Left ("the client refuses to write " <> r.parameter <> ": " <> r.reason)
  (Right rendered, Right inc)
    | not (all capturable (zip (pathPieces e.request) rendered.segments)) ->
        Left ("a capture is written as a segment that its codec refuses: " <> T.intercalate "/" rendered.segments)
    | otherwise -> case parseRequest e.request inc of
        Left err -> Left ("what the client renders does not parse: " <> T.pack (show err))
        Right j
          | j == i -> Right ()
          | otherwise -> Left ("what the client renders parses as " <> T.pack (show j))
  where
    capturable = \case
      (Variable _ _ ok, t) -> ok t
      (Fixed f, t) -> f == t
