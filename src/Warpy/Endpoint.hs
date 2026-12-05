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
    tagged,
    operation,
    errorsAt,
    deprecate,
    alsoPost,

    -- * Laws
    requestRoundTrips,
    incomingOf,
  )
where

import Data.Text (Text)
import Data.Text qualified as T
import Network.HTTP.Types (Method, Status, methodDelete, methodGet, methodPost, methodPut)
import Warpy.Request (Incoming (..), PathPiece (..), Rendered (..), Request, parseRequest, pathPieces, renderRequest)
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
    -- endpoints that take long lists
    alsoPosted :: !Bool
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
      alsoPosted = False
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

-- | Put an endpoint under tags, which the documentation groups by.
tagged :: [Text] -> Endpoint i o -> Endpoint i o
tagged ts e = e {tags = e.tags <> ts}

-- | Name the operation of an endpoint in the OpenAPI file.
operation :: Text -> Endpoint i o -> Endpoint i o
operation n e = e {operationId = Just n}

-- | The statuses of the API's errors that an endpoint may answer.
errorsAt :: [Status] -> Endpoint i o -> Endpoint i o
errorsAt ss e = e {errorStatuses = e.errorStatuses <> ss}

-- | Mark an endpoint as deprecated.
deprecate :: Endpoint i o -> Endpoint i o
deprecate e = e {deprecated = True}

-- | Have the server answer a @GET@ endpoint under @POST@ too, with its query
-- parameters in a form in the body (@application\/x-www-form-urlencoded@):
-- a list of addresses too long for a URL fits there.
alsoPost :: Endpoint i o -> Endpoint i o
alsoPost e = e {alsoPosted = True}

-- | What the server reads of the request that the client renders for an
-- input: the captures of its path by name, its query, its headers and its
-- body.
incomingOf :: Request i a -> i -> Incoming
incomingOf r i =
  Incoming
    { captures = [(n, t) | (Variable n _ _, t) <- zip (pathPieces r) rendered.segments],
      query = rendered.query,
      headers = rendered.headers,
      bodyBytes = snd <$> rendered.bodyOut
    }
  where
    rendered = renderRequest r i

-- | Whether the server parses back what the client renders for an input,
-- and why not: the law of every endpoint, for a property test. It checks
-- that every capture is one for the router, too.
requestRoundTrips :: (Eq i, Show i) => Endpoint i o -> i -> Either Text ()
requestRoundTrips e i
  | not (all capturable (zip (pathPieces e.request) rendered.segments)) =
      Left ("a capture is written as a segment that its codec refuses: " <> T.intercalate "/" rendered.segments)
  | otherwise = case parseRequest e.request (incomingOf e.request i) of
      Left err -> Left ("what the client renders does not parse: " <> T.pack (show err))
      Right j
        | j == i -> Right ()
        | otherwise -> Left ("what the client renders parses as " <> T.pack (show j))
  where
    rendered = renderRequest e.request i
    capturable = \case
      (Variable _ _ ok, t) -> ok t
      (Fixed f, t) -> f == t
