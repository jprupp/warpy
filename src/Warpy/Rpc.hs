-- 'rpc', 'rpcWith' and 'one' carry the constraint 'Whole', which their bodies
-- do not use: it is there to refuse a stream at compile time.
{-# OPTIONS_GHC -Wno-redundant-constraints #-}

-- |
-- Module      : Warpy.Rpc
-- Copyright   : (c) 2026 JP Rupp
-- License     : MIT
-- Maintainer  : jprupp@protonmail.ch
-- Stability   : experimental
-- Portability : POSIX
--
-- Typed calls of JSON-RPC over HTTP: a method is a value, as an endpoint
-- is, with its name, its parameters, the codec of its result and the codes
-- of its errors; the client of "Warpy.Client" carries it, over the same
-- transports.
--
-- @
-- getBlockHash :: Method Word32 Text
-- getBlockHash = method \"getblockhash\" \"The hash of a block at a height\" (param \"height\" heightJson id) hashJson
--
-- main = do
--   Right t <- newTransport settings \"http:\/\/127.0.0.1:8332\/\"
--   r <- rpc (RpcClient t JsonRpc10) getBlockHash 0
-- @
--
-- = Parameters
--
-- The parameters of a method are an applicative with selectors, as the
-- request of an endpoint: one input type, which the client writes by
-- position, and which a server reads back ('paramsRoundTrip', the law of a
-- method). An optional parameter that has no value is left out when no
-- parameter after it has one, and written @null@ otherwise, which is how
-- servers that take parameters by position read a parameter left to its
-- default.
--
-- = Failures
--
-- A call gives its result, or a t'RpcFailure': the error object of the
-- server, a refusal without one (a 401 or a 403 with an empty body), an
-- answer cut short (the server may have run the call), an answer that is
-- not JSON-RPC, or no answer. Which error codes mean what, such as the
-- -28 of a node that warms up, is the application's.
--
-- = Large results
--
-- A method whose result may be large, as the bytes of a block in
-- hexadecimal or the ids of a mempool, is a 'streamMethod': its result is
-- a t'Stream', read one item at a time from the field @result@ of the
-- answer ('withRpc', 'rpcEach'), with memory bounded by a chunk and an
-- item whatever the size of the answer. The field must come first in the
-- answer, as Bitcoin Core and Bitcoin Cash Node write it; an answer that
-- has an error instead is read whole. 'rpc' does not compile on such a
-- method: 'rpcStrict' reads it whole, and says so.
--
-- = Batches
--
-- A t'Batch' is an applicative of calls sent in one request: each call
-- has its own answer, its result or its error, matched by its id. A server
-- that refuses the batch whole, as a node that does not allow one of its
-- methods answers 403, gives one failure for the batch.
module Warpy.Rpc
  ( -- * Methods
    Method (..),
    ResultForm (..),
    method,
    streamMethod,
    Params (..),
    param,
    optionalParam,
    paramsRoundTrip,

    -- * Clients
    RpcClient (..),
    Envelope (..),
    RpcError (..),
    RpcFailure (..),
    rpc,
    rpcWith,

    -- * Large results
    withRpc,
    withRpcWith,
    rpcEach,
    rpcStrict,

    -- * Batches
    Batch,
    one,
    runBatch,
    runBatchWith,
  )
where

import Data.Aeson (Value (..), (.:), (.:?))
import Data.Aeson qualified as A
import Data.Aeson.Encoding qualified as E
import Data.Aeson.Types (parseEither)
import Data.ByteString.Lazy qualified as L
import Data.IORef (atomicModifyIORef', newIORef)
import Data.List (sortOn)
import Data.Maybe (fromMaybe, isNothing)
import Data.Text (Text)
import Data.Text qualified as T
import Network.HTTP.Types (Status (..), methodPost)
import Warpy.Client
  ( Exchange (..),
    Exchanged (..),
    Recovery,
    Transport,
    exchange,
    exchangeWith,
    withExchange,
    withExchangeWith,
  )
import Warpy.Json (Json (..), decodeJsonValue)
import Warpy.Schema (Schema)
import Warpy.Stream (Form (..), JsonForm (..), Stream (..), Whole, drain, jsonItems)

-- | The parameters of a method whose input is @p@, building an @a@.
data Params p a = Params
  { -- | each parameter: its name, schema, whether it must be there, and its
    -- value in the input, if any
    fields :: [(Text, Schema, Bool, p -> Maybe E.Encoding)],
    -- | read the parameters, by position, and give the rest
    run :: [Value] -> Either Text (a, [Value])
  }

instance Functor (Params p) where
  fmap f ps = ps {run = fmap (\(a, rest) -> (f a, rest)) . ps.run}

instance Applicative (Params p) where
  pure x = Params [] (\vs -> Right (x, vs))
  pf <*> px =
    Params (pf.fields <> px.fields) $ \vs -> do
      (f, rest) <- pf.run vs
      (x, rest') <- px.run rest
      return (f x, rest')

-- | A parameter that must be there.
param :: Text -> Json a -> (p -> a) -> Params p a
param n j sel =
  Params [(n, j.schema, True, Just . j.encode . sel)] $ \case
    v : rest -> (\x -> (x, rest)) <$> named (decodeJsonValue j v)
    [] -> Left ("missing parameter " <> n)
  where
    named = either (\why -> Left (n <> ": " <> why)) Right

-- | A parameter that may be left out; @null@ is no value.
optionalParam :: Text -> Json a -> (p -> Maybe a) -> Params p (Maybe a)
optionalParam n j sel =
  Params [(n, j.schema, False, fmap j.encode . sel)] $ \case
    Null : rest -> Right (Nothing, rest)
    v : rest -> either (\why -> Left (n <> ": " <> why)) (\x -> Right (Just x, rest)) (decodeJsonValue j v)
    [] -> Right (Nothing, [])

-- | A method of JSON-RPC.
data Method p r = Method
  { name :: !Text,
    summary :: !Text,
    params :: Params p p,
    -- | read the result whole
    result :: Value -> Either Text r,
    -- | how the result is read: whole, or one item at a time
    resultForm :: ResultForm r,
    -- | the codes of the errors that it may answer, and what they mean
    errorCodes :: ![(Int, Text)]
  }

-- | How the result of a method is read.
data ResultForm r where
  -- | whole, as one JSON value
  OneValue :: ResultForm r
  -- | one item at a time, from a JSON value of a form
  StreamOf :: JsonForm a -> ResultForm (Stream a)

-- | A method: its name, summary, parameters and the codec of its result.
method :: Text -> Text -> Params p p -> Json r -> Method p r
method n s ps r = Method n s ps (decodeJsonValue r) OneValue []

-- | A method whose result is a stream of the items of a JSON value of a
-- form: @streamMethod \"getblock\" s ps HexString@ for the bytes of a
-- block, @ArrayOf hashJson@ for a list of ids.
streamMethod :: Text -> Text -> Params p p -> JsonForm a -> Method p (Stream a)
streamMethod n s ps f = Method n s ps (fmap InHand . jsonItems f) (StreamOf f) []

-- | The parameters of an input, by position, trailing ones without a value
-- left out.
positional :: Params p a -> p -> [E.Encoding]
positional ps p =
  map (fromMaybe E.null_) . reverse . dropWhile isNothing . reverse $ [w p | (_, _, _, w) <- ps.fields]

-- | Whether the parameters that the client writes for an input read back
-- as the input: the law of a method, for a property test.
paramsRoundTrip :: (Eq p, Show p) => Method p r -> p -> Either Text ()
paramsRoundTrip m p = case mapM (A.decode . E.encodingToLazyByteString) (positional m.params p) of
  Nothing -> Left "a parameter is written as text that is not JSON"
  Just vs -> case m.params.run vs of
    Left why -> Left ("what the client writes does not read back: " <> why)
    Right (q, [])
      | q == p -> Right ()
      | otherwise -> Left ("what the client writes reads back as " <> T.pack (show q))
    Right (_, _ : _) -> Left "parameters are left over"

-- | The envelope of a request: which version of JSON-RPC it says it is.
data Envelope
  = -- | @"jsonrpc": "1.0"@, as the clients of Bitcoin Core and Bitcoin Cash
    -- Node write it
    JsonRpc10
  | -- | @"version": "1.1"@
    JsonRpc11
  | -- | @"jsonrpc": "2.0"@
    JsonRpc20
  deriving stock (Eq, Show)

-- | A client of JSON-RPC: a transport, and the envelope of its requests.
data RpcClient = RpcClient
  { transport :: !Transport,
    envelope :: !Envelope
  }

-- | The error object of an answer.
data RpcError = RpcError
  { code :: !Int,
    message :: !Text,
    errorData :: !(Maybe Value)
  }
  deriving stock (Eq, Show)

-- | Why a call or a batch gave no answer.
data RpcFailure
  = -- | the server's error object
    RpcFailed !RpcError
  | -- | a refusal without an answer of JSON-RPC, such as a 401 or a 403:
    -- its status and the first 1000 bytes of its body, in which a server
    -- may say why (Bitcoin Core names the method that its whitelist
    -- refused)
    RpcRefused !Status !L.ByteString
  | -- | the answer ended before its length: the call may have run
    RpcCutShort
  | -- | the answer is longer than the bound of the transport
    -- ('Warpy.Client.maxAnswer'), which is given, in bytes: none of it is
    -- kept. The call may have run
    RpcTooLarge !Int
  | -- | an answer that is not one of JSON-RPC, and why
    RpcMalformed !Text
  | -- | the request was sent, or may have been, and no answer came, and
    -- why: the connection ended, the bound on the call passed. The call may
    -- have run
    RpcNoAnswer !Text
  | -- | nothing was sent, and why: no connection was made (the server is
    -- not there), or the credential could not be read. The call did not
    -- run, and may be made again
    RpcUnreachable !Text
  deriving stock (Eq, Show)

-- | The request object of a call.
requestObject :: Envelope -> Int -> Text -> [E.Encoding] -> E.Encoding
requestObject env i n ps =
  E.pairs $
    version
      <> E.pair "id" (E.int i)
      <> E.pair "method" (E.text n)
      <> E.pair "params" (E.list id ps)
  where
    version = case env of
      JsonRpc10 -> E.pair "jsonrpc" (E.text "1.0")
      JsonRpc11 -> E.pair "version" (E.text "1.1")
      JsonRpc20 -> E.pair "jsonrpc" (E.text "2.0")

-- | An answer: its id, and its result or error.
data Answer = Answer
  { answerId :: !(Maybe Int),
    outcome :: !(Either RpcError Value)
  }

-- | An answer object.
readAnswer :: Value -> Either Text Answer
readAnswer = either (Left . T.pack) Right . parseEither (A.withObject "answer" p)
  where
    p o = do
      i <- o .:? "id"
      e <- o .:? "error"
      case e of
        Just err | err /= Null -> Answer i . Left <$> errorObject err
        _ -> Answer i . Right . fromMaybe Null <$> o .:? "result"
    errorObject = A.withObject "error" $ \o -> RpcError <$> o .: "code" <*> o .: "message" <*> o .:? "data"

-- | How a request goes: once ('exchange'), or with the wrapper of
-- 'Warpy.Client.callWith' ('exchangeWith').
type Sending = Transport -> L.ByteString -> IO Exchanged

-- | Send a request once.
sendOnce :: Sending
sendOnce t = exchange t methodPost "application/json"

-- | Send a request with the wrapper of 'Warpy.Client.callWith'.
sendWith :: Recovery -> Sending
sendWith p t = exchangeWith p t methodPost "application/json"

-- | Send a request object or a batch, and read the JSON of the answer.
send :: Sending -> RpcClient -> E.Encoding -> IO (Either RpcFailure Value)
send sending c object = answerOf <$> sending c.transport (E.encodingToLazyByteString object)

-- | The JSON of an answer, or why there is none.
answerOf :: Exchanged -> Either RpcFailure Value
answerOf = \case
  CutShort -> Left RpcCutShort
  OversizedAnswer n -> Left (RpcTooLarge n)
  NoAnswer why -> Left (RpcNoAnswer why)
  NotConnected why -> Left (RpcUnreachable why)
  Answered st _ body
    -- a node answers its errors with a body of JSON-RPC under 500 or 404,
    -- and refuses without one (401, 403)
    | L.null body -> Left (if st.statusCode == 200 then RpcMalformed "an empty answer" else RpcRefused st "")
    | otherwise -> case A.eitherDecode body of
        Right v -> Right v
        Left why
          | st.statusCode == 200 -> Left (RpcMalformed (T.pack why))
          | otherwise -> Left (RpcRefused st (L.take 1000 body))

-- | Call a method: one request, sent once, as 'Warpy.Client.call' sends
-- one.
rpc :: (Whole r) => RpcClient -> Method p r -> p -> IO (Either RpcFailure r)
rpc = rpcBy sendOnce

-- | Call a method with the wrapper of 'Warpy.Client.callWith': a 503 or a
-- 429 with @Retry-After@, a server not reached, a 401 to a credential read
-- at each request, and a 307 or 308, are recovered; a 503 without
-- @Retry-After@, and a call that got no whole answer, only if the policy
-- says that the call is 'Warpy.Client.repeatable', since a request of
-- JSON-RPC is a @POST@. An error object of the server is an answer, never
-- recovered: which codes mean "not now", as the -28 of a node that warms
-- up, is the application's.
rpcWith :: (Whole r) => Recovery -> RpcClient -> Method p r -> p -> IO (Either RpcFailure r)
rpcWith p = rpcBy (sendWith p)

-- | Call a method, its request sent by a function.
rpcBy :: Sending -> RpcClient -> Method p r -> p -> IO (Either RpcFailure r)
rpcBy sending c m p = (>>= resultOf m) <$> send sending c (request c m p)

-- | The request object of a call.
request :: RpcClient -> Method p r -> p -> E.Encoding
request c m p = requestObject c.envelope 0 m.name (positional m.params p)

-- | The result of a call, from the JSON of its answer.
resultOf :: Method p r -> Value -> Either RpcFailure r
resultOf m v = case readAnswer v of
  Left why -> Left (RpcMalformed why)
  Right a -> case a.outcome of
    Left err -> Left (RpcFailed err)
    Right r -> either (Left . RpcMalformed) Right (m.result r)

-- | Call a method whose result is a stream, and read it with an action
-- that pulls its items, as 'Warpy.Client.withCall' reads the stream of an
-- endpoint: the action is given @next@, which gives the next item, and
-- 'Nothing' after the last; the connection is open while it runs. What is
-- held is a chunk of the answer and an item.
--
-- A failure in the middle of the result (a connection cut, bytes that do
-- not decode, an item over the bound) makes @next@ give 'Nothing', and the
-- call 'Left' with the failure, whatever the action gave. An answer with an
-- error, or of a status other than 200, is read whole (in the bound on
-- answers), and the action does not run.
withRpc :: RpcClient -> Method p (Stream a) -> p -> (IO (Maybe a) -> IO x) -> IO (Either RpcFailure x)
withRpc = withRpcBy Nothing

-- | 'withRpc' with the wrapper of 'Warpy.Client.callWith', as 'rpcWith'
-- sends a call, which acts only on what comes before the action starts.
withRpcWith :: Recovery -> RpcClient -> Method p (Stream a) -> p -> (IO (Maybe a) -> IO x) -> IO (Either RpcFailure x)
withRpcWith p = withRpcBy (Just p)

-- | Hand the items of the result of a call to the callback one at a time,
-- as they come, until the result ends or the callback gives 'False' (the
-- connection is then closed).
rpcEach :: RpcClient -> Method p (Stream a) -> p -> (a -> IO Bool) -> IO (Either RpcFailure ())
rpcEach c m p each = withRpc c m p loop
  where
    loop next = next >>= maybe (return ()) (\x -> each x >>= \more -> if more then loop next else return ())

-- | Call a method whose result is a stream, and read it whole, in the
-- bound on answers, as 'rpc' reads a result. The name says the cost.
rpcStrict :: RpcClient -> Method p (Stream a) -> p -> IO (Either RpcFailure [a])
rpcStrict c m p = rpcBy sendOnce c m p >>= traverse drain

-- | A call of a method whose result is a stream, once or with the wrapper.
withRpcBy ::
  Maybe Recovery -> RpcClient -> Method p (Stream a) -> p -> (IO (Maybe a) -> IO x) -> IO (Either RpcFailure x)
withRpcBy recovery c m p act = case m.resultForm of
  -- a result read whole, then handed over
  OneValue ->
    rpcBy (maybe sendOnce sendWith recovery) c m p >>= \case
      Left failure -> return (Left failure)
      Right s -> do
        rest <- drain s >>= newIORef
        Right <$> act (atomicModifyIORef' rest (\case [] -> ([], Nothing); y : ys -> (ys, Just y)))
  StreamOf f ->
    let x =
          Exchange
            { form = FormJson (InField "result" f),
              failed = \ex -> either id (either id (const (RpcMalformed "a result that is not an error")) . resultOf m) (answerOf ex),
              malformed = RpcMalformed,
              -- an answer whose result is not first, or that has an error
              -- instead
              whole = \body -> either (const (Left Nothing)) (either (Left . Just) Right . resultOf m) (A.eitherDecode body)
            }
        bytes = E.encodingToLazyByteString (request c m p)
     in case recovery of
          Nothing -> withExchange c.transport methodPost "application/json" bytes x act
          Just policy -> withExchangeWith policy c.transport methodPost "application/json" bytes x act

-- | Calls sent in one request, each with its own answer.
data Batch a = Batch
  { -- | the method names and parameters of the calls, in order
    calls :: [(Text, [E.Encoding])],
    -- | read the answers of the calls, in order, and give the rest
    finish :: [Either RpcError Value] -> Either Text (a, [Either RpcError Value])
  }

instance Functor Batch where
  fmap f b = b {finish = fmap (\(a, rest) -> (f a, rest)) . b.finish}

instance Applicative Batch where
  pure x = Batch [] (\as -> Right (x, as))
  bf <*> bx =
    Batch (bf.calls <> bx.calls) $ \as -> do
      (f, rest) <- bf.finish as
      (x, rest') <- bx.finish rest
      return (f x, rest')

-- | One call in a batch: its result, or the server's error for it.
one :: (Whole r) => Method p r -> p -> Batch (Either RpcError r)
one m p = Batch [(m.name, positional m.params p)] $ \case
  Left err : rest -> Right (Left err, rest)
  Right v : rest -> (\r -> (Right r, rest)) <$> m.result v
  [] -> Left "fewer answers than calls"

-- | Send a batch. The answers are matched to the calls by their ids, in
-- whatever order they come.
runBatch :: RpcClient -> Batch a -> IO (Either RpcFailure a)
runBatch = runBatchBy sendOnce

-- | Send a batch with the wrapper of 'Warpy.Client.callWith', as 'rpcWith'
-- sends a call.
runBatchWith :: Recovery -> RpcClient -> Batch a -> IO (Either RpcFailure a)
runBatchWith p = runBatchBy (sendWith p)

-- | Send a batch by a function.
runBatchBy :: Sending -> RpcClient -> Batch a -> IO (Either RpcFailure a)
runBatchBy sending c b
  | null b.calls = either (return . Left . RpcMalformed) (return . Right . fst) (b.finish [])
  | otherwise =
      send sending c (E.list id [requestObject c.envelope i n ps | (i, (n, ps)) <- zip [0 ..] b.calls]) >>= \case
        Left failure -> return (Left failure)
        -- a server that refuses the batch whole may answer one error object
        Right v@(Object _) -> return $ case readAnswer v of
          Right Answer {outcome = Left err} -> Left (RpcFailed err)
          _ -> Left (RpcMalformed "one answer to a batch")
        Right (Array xs) -> return $ do
          answers <- either (Left . RpcMalformed) Right (mapM readAnswer (foldr (:) [] xs))
          let ordered = sortOn (.answerId) answers
          if map (.answerId) ordered /= map Just [0 .. length b.calls - 1]
            then Left (RpcMalformed "the ids of the answers are not those of the calls")
            else case b.finish (map (.outcome) ordered) of
              Left why -> Left (RpcMalformed why)
              Right (a, _) -> Right a
        Right _ -> return (Left (RpcMalformed "the answer to a batch is not an array"))
