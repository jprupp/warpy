-- |
-- Module      : Warpy.Error
-- Copyright   : (c) 2026 JP Rupp
-- License     : MIT
-- Maintainer  : jprupp@protonmail.ch
-- Stability   : experimental
-- Portability : POSIX
--
-- The errors of an API: one type, chosen by the application, with one
-- codec, t'Errors', that the server, the client and the documentation
-- share.
--
-- = One error type for an API
--
-- An API speaks one format of errors, which its clients read with one
-- decoder: haskoin-store answers every error as
-- @{"error": "...", "message": "..."}@ with a status that the error decides.
-- So the error type belongs to the API, not to each endpoint: an endpoint
-- has two type parameters, its input and its output.
--
-- = Handlers throw
--
-- A handler stops early by throwing a value that 'caught' recognises, and
-- the server answers it with 'encode'. Anything else that a handler throws
-- is given to 'internal', which logs it and gives the error to answer.
--
-- = Headers that the documentation shows
--
-- An error may carry a header that a client should read: haskoin-store
-- answers a wallet that is not ready yet with 503 and @Retry-After@. Such a
-- header is a t'ErrorHeader' of 'headers': its name, what it means, its
-- schema, the statuses whose documentation shows it, and the function that
-- gives its value for an error. The server sends what that function gives
-- ('errorAnswer'), and the documentation reads the rest, so the header is
-- written once. The headers that 'encode' gives are sent too, and shown
-- nowhere: a header that a reader should know of belongs in 'headers'.
-- 'undocumentedHeaders' finds an error whose header its status does not
-- show, for a property test over the errors of an API.
--
-- = The client gets values
--
-- What can go wrong with a call is a t'Failure', a value: an error that the
-- server answered, an answer that is none of the API's, a body that does
-- not decode, or no answer at all. No exception leaves a call.
module Warpy.Error
  ( -- * The errors of an API
    Errors (..),
    ErrorHeader (..),
    errorAnswer,
    undocumentedHeaders,
    ParamError (..),
    Place (..),
    describeParamError,

    -- * What a call can fail with
    Failure (..),
  )
where

import Control.Exception (SomeException)
import Data.Bytewise.Json (Encoding, Value)
import Data.ByteString (ByteString)
import Data.ByteString.Lazy qualified as L
import Data.Text (Text)
import Data.Text qualified as T
import Network.HTTP.Types (HeaderName, Method, ResponseHeaders, Status)
import Warpy.Schema (Schema)

-- | The codec of the errors of an API.
data Errors e = Errors
  { -- | the status, headers and body of an error
    encode :: e -> (Status, ResponseHeaders, Encoding),
    -- | an error from its status and body, on the client; 'Nothing' for an
    -- answer that is not an error of this API
    decode :: Status -> Value -> Maybe e,
    -- | the error that a handler threw, if it is one
    caught :: SomeException -> Maybe e,
    -- | the error of a request that does not parse
    param :: ParamError -> e,
    -- | the error of a request that no route has
    notFound :: e,
    -- | the error of a request whose path a route has with other methods,
    -- given those methods: encode it with the status 405, to which the
    -- server adds the header @Allow@ (RFC 9110, section 15.5.6). The
    -- server of warpy-server can be told to answer 'notFound' instead, for
    -- an API that must keep a 404.
    methodNotAllowed :: [Method] -> e,
    -- | the error to answer for anything else that a handler threw, after
    -- the application logged it
    internal :: SomeException -> IO e,
    -- | the errors for the documentation: each status, what it means, and
    -- the schema of its body
    documented :: [(Status, Text, Schema)],
    -- | headers that errors carry, which the server sends and the
    -- documentation shows; @[]@ for an API whose errors have none
    headers :: [ErrorHeader e]
  }

-- | A header of the answers of some errors, sent by the server and shown in
-- the documentation from this one description.
data ErrorHeader e = ErrorHeader
  { name :: !HeaderName,
    -- | what it means, for a reader
    description :: !Text,
    -- | what its values look like, as text
    schema :: !Schema,
    -- | the statuses whose answers have it, for the documentation
    statuses :: ![Status],
    -- | its value for an error, if the error has it
    value :: e -> Maybe ByteString
  }

-- | The answer of an error: its status, the headers of 'encode' and those of
-- 'headers' that it has, and its body. What the server sends.
errorAnswer :: Errors e -> e -> (Status, ResponseHeaders, Encoding)
errorAnswer errs e =
  let (st, hs, body) = errs.encode e
   in (st, hs <> [(h.name, v) | h <- errs.headers, Just v <- [h.value e]], body)

-- | The headers of 'headers' that an error has and the documentation of its
-- status does not show: none, for every error of an API whose documentation
-- is whole.
undocumentedHeaders :: Errors e -> e -> [HeaderName]
undocumentedHeaders errs e =
  let (st, _, _) = errs.encode e
   in [h.name | h <- errs.headers, Just _ <- [h.value e], st `notElem` h.statuses]

-- | Where a parameter is in a request.
data Place = InPath | InQuery | InHeader | InBody
  deriving stock (Eq, Show)

-- | What is wrong with a request, with what an error message needs: where
-- the parameter is, its name, the text refused, the codec's reason, and the
-- endpoint's own words for it if it has some ('Worded'). An application's
-- 'param' builds its sentences from these: @Invalid _ n t _@ is enough to
-- write "Invalid value for parameter n: t", and 'Worded' carries a sentence
-- that only one endpoint says.
data ParamError
  = -- | a parameter that must be there is not
    Missing !Place !Text
  | -- | the value of a parameter does not parse: where, its name, its value
    -- and why
    Invalid !Place !Text !Text !Text
  | -- | parameters that the endpoint does not take, in the order they came,
    -- and those that it takes, as its description names them: an
    -- application may name both in its message
    Unknown ![Text] ![Text]
  | -- | a body longer than the endpoint takes, which is given
    BodyTooLarge !Int
  | -- | a body that does not parse, and why
    BadBody !Text
  | -- | a refusal of a part of the request that the endpoint words itself
    -- ('Warpy.Request.refusedWith'): its words, and the refusal, which
    -- says where and what
    Worded !Text !ParamError
  deriving stock (Eq, Show)

-- | A message for a parameter error, for an application without its own.
describeParamError :: ParamError -> Text
describeParamError = \case
  Missing _ n -> "Missing parameter " <> n
  Invalid _ n v _ -> "Invalid value for parameter " <> n <> ": " <> v
  Unknown ns _ -> "Unknown parameter: " <> T.intercalate ", " ns
  BodyTooLarge n -> "Request body too large: more than " <> T.pack (show n) <> " bytes"
  BadBody why -> "Failed to parse request body: " <> why
  Worded w _ -> w

-- | Why a call gave no value.
data Failure e
  = -- | the server answered an error of the API
    Refused !Status !e
  | -- | the server answered with a status that is neither a success of the
    -- endpoint nor an error of the API: the status and the start of the
    -- body
    Unexpected !Status !L.ByteString
  | -- | the server answered a success whose body does not decode, and why
    Undecodable !Status !Text
  | -- | nothing was sent, and why: no connection was made (refused, no
    -- route, no address, TLS, a URL that is none), or the credential could
    -- not be read. The server did nothing: a call may be made again.
    --
    -- One case differs. A request of an idempotent method that a kept
    -- connection failed is sent again on a new connection
    -- ('Warpy.Client.call'); when that connection is not made, this is the
    -- failure, and the first sending may have reached the server. Such a
    -- call may still be made again: twice does what once does
    Unreachable !Text
  | -- | the request was sent, or may have been, and no whole answer came,
    -- and why: the connection ended, the bound on the call passed. The
    -- server may have done what was asked
    Unanswered !Text
  | -- | the server redirected the call (a status 3xx that the endpoint
    -- does not list, with a @Location@), and where to, as it wrote it: a
    -- URL, or a reference relative to the URL of the request. 'Warpy.Client.call' does
    -- not follow it; 'Warpy.Client.callWith' does, under its rules, and
    -- gives this when a rule or a bound stops it
    Redirected !Status !Text
  | -- | nothing sent: a value of the input that its codec cannot write
    -- ('Warpy.Codec.refuse'), the name of its parameter (@body@ for the
    -- body) and why
    Unwritable !Text !Text
  | -- | the answer, or one item of a list that streams, is longer than the
    -- bound of the transport ('Warpy.Client.maxAnswer'), which is given, in
    -- bytes. The client stopped reading at the bound and keeps none of it,
    -- and it does not send the call again: the server answers the same. The
    -- server may have done what was asked
    AnswerTooLarge !Int
  deriving stock (Eq, Show)
