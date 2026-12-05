-- |
-- Module      : Warpy.Client
-- Copyright   : (c) 2026 JP Rupp
-- License     : MIT
-- Maintainer  : jprupp@protonmail.ch
-- Stability   : experimental
-- Portability : POSIX
--
-- Typed calls of the endpoints of an API, on http-client, from the same
-- values that the server serves.
--
-- @
-- main = do
--   Right c <- newClient apiErrors defaultTransportSettings "https:\/\/api.example.com\/v1\/"
--   r <- call c getBlock (GetBlock hash False)
--   case r of
--     Right block -> print block
--     Left failure -> print failure
-- @
--
-- = Transport and API
--
-- A t'Transport' is where and how requests go: the base URL, a TCP or TLS
-- connection or a Unix socket, a bound on the time of a call, whether each
-- call has a connection of its own, and the credentials. A t'Client' is a
-- transport and the codec of the API's errors. The transport is apart so
-- that a client of JSON-RPC (DESIGN.md, section 15) can share it: the same
-- base URL, socket, TLS and credentials.
--
-- = Failures are values
--
-- 'call' gives the value or a t'Failure': an error that the server answered,
-- in the API's type; an answer that is no answer of the endpoint; a body
-- that does not decode; or no answer. No exception comes out of a call for
-- anything that the network or the server does. No failure holds the
-- credentials: the errors of http-client are described by what went wrong,
-- never by the request, whose headers hold them.
--
-- = Lists, one item at a time
--
-- 'callEach' reads a JSON array as it comes and hands each item over, in
-- the memory of one item, so that a list of a million entries costs no more
-- than one. It splits the array at the commas of its top level, skipping
-- those inside strings and nested values, and decodes each item with the
-- codec of the endpoint's 'Warpy.Response.jsonList'.
module Warpy.Client
  ( -- * Transport
    Transport,
    TransportSettings (..),
    Credential (..),
    defaultTransportSettings,
    newTransport,
    unixTransport,

    -- * Clients
    Client (..),
    newClient,

    -- * Calls
    call,
    callEach,
    connect,

    -- * WebSocket channels
    channelOf,

    -- * Other protocols over HTTP
    Exchanged (..),
    exchange,
  )
where

import Control.Exception (Exception, SomeException, catch, fromException, throwIO, try)
import Data.Aeson qualified as A
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Base64 qualified as B64
import Data.ByteString.Builder qualified as B
import Data.ByteString.Char8 qualified as C
import Data.ByteString.Lazy qualified as L
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Network.HTTP.Client qualified as H
import Network.HTTP.Client.Internal qualified as HI
import Network.HTTP.Client.TLS (newTlsManagerWith, tlsManagerSettings)
import Network.HTTP.Types
  ( Status (..),
    encodePathSegmentsRelative,
    hAuthorization,
    hConnection,
    hContentType,
    queryTextToQuery,
    renderQuery,
  )
import Network.Socket qualified as S
import Network.WebSockets qualified as WS
import Warpy.Endpoint (Endpoint (..))
import Warpy.Error (Errors (..), Failure (..))
import Warpy.Json (Json (..), decodeJson, encodeJson)
import Warpy.Request (Refusal (..), Rendered (..), renderRequest)
import Warpy.Response (Listing (..), Response (..))
import Warpy.Socket (Channel (..), Received (..), SocketEndpoint (..))

-- | Credentials that every request carries. They show as @\<hidden\>@, so
-- that settings can be logged.
data Credential
  = -- | HTTP Basic: a user and a password, as a node's RPC takes them
    Basic !Text !Text
  | -- | a bearer token: @Authorization: Bearer@
    Bearer !Text

instance Show Credential where
  show _ = "<hidden>"

-- | How requests go.
data TransportSettings = TransportSettings
  { -- | the longest that a call may wait for its answer, in microseconds;
    -- 'Nothing' waits as long as the server takes
    timeout :: !(Maybe Int),
    -- | whether each call has a connection of its own, closed after it
    -- (@Connection: close@): for a server that holds idle connections open
    -- when it stops, as Bitcoin Cash Node does for 30 seconds
    connectionPerCall :: !Bool,
    -- | the credentials of every request, if any
    credential :: !(Maybe Credential)
  }
  deriving stock (Show)

-- | No bound on a call, connections kept between calls, no credentials.
defaultTransportSettings :: TransportSettings
defaultTransportSettings = TransportSettings Nothing False Nothing

-- | Where and how requests go.
data Transport = Transport
  { manager :: !H.Manager,
    -- | the request of the base URL, which every call extends
    base :: !H.Request,
    settings :: !TransportSettings,
    -- | the Unix socket that requests go to, if any, for WebSocket
    unixPath :: !(Maybe FilePath)
  }

-- | A transport to a base URL, @http:\/\/@ or @https:\/\/@, or why the URL is
-- none.
newTransport :: TransportSettings -> Text -> IO (Either Text Transport)
newTransport s url = case H.parseRequest (T.unpack url) of
  Left e -> return (Left ("not a URL: " <> url <> ": " <> T.pack (show' e)))
  Right req -> do
    -- TLS only for https: its manager loads the certificates of the system,
    -- megabytes that a client of a node on the same machine does not need
    m <-
      if H.secure req
        then newTlsManagerWith tlsManagerSettings {H.managerResponseTimeout = timeoutOf s}
        else H.newManager H.defaultManagerSettings {H.managerResponseTimeout = timeoutOf s}
    return (Right (Transport m req s Nothing))
  where
    show' :: SomeException -> String
    show' = takeWhile (/= '\n') . show

-- | A transport over a Unix socket. The URL gives the path under which the
-- API is and the host of the requests: @http:\/\/localhost\/@.
unixTransport :: TransportSettings -> FilePath -> Text -> IO (Either Text Transport)
unixTransport s file url = case H.parseRequest (T.unpack url) of
  Left _ -> return (Left ("not a URL: " <> url))
  Right req -> do
    m <-
      H.newManager
        H.defaultManagerSettings
          { H.managerRawConnection = return (\_ _ _ -> openUnix file),
            H.managerResponseTimeout = timeoutOf s
          }
    return (Right (Transport m req s (Just file)))

-- | A connection to a Unix socket, for http-client.
openUnix :: FilePath -> IO HI.Connection
openUnix file = do
  sock <- S.socket S.AF_UNIX S.Stream S.defaultProtocol
  S.connect sock (S.SockAddrUnix file) `catch` \(e :: SomeException) -> S.close sock >> throwIO e
  HI.socketConnection sock 8192

-- | The timeout of http-client for settings.
timeoutOf :: TransportSettings -> H.ResponseTimeout
timeoutOf s = maybe H.responseTimeoutNone H.responseTimeoutMicro s.timeout

-- | A client of an API: a transport, and the codec of the API's errors.
data Client e = Client
  { transport :: !Transport,
    -- | the codec of the API's errors
    apiErrors :: !(Errors e)
  }

-- | A client of an API at a base URL.
newClient :: Errors e -> TransportSettings -> Text -> IO (Either Text (Client e))
newClient errs s url = fmap (`Client` errs) <$> newTransport s url

-- | The request of http-client for a rendered request of an endpoint.
httpRequest :: Transport -> ByteString -> Rendered -> H.Request
httpRequest t m r =
  t.base
    { H.method = m,
      H.path = basePath t <> L.toStrict (B.toLazyByteString (encodePathSegmentsRelative r.segments)),
      H.queryString = renderQuery True (queryTextToQuery [(k, Just v) | (k, v) <- r.query]),
      H.requestHeaders = r.headers <> contentType <> closing <> credentials,
      H.requestBody = maybe (H.RequestBodyBS "") (H.RequestBodyLBS . snd) r.bodyOut
    }
  where
    contentType = [(hContentType, ct) | Just (ct, _) <- [r.bodyOut]]
    closing = [(hConnection, "close") | t.settings.connectionPerCall]
    credentials = [(hAuthorization, authorization c) | Just c <- [t.settings.credential]]

-- | The path of the base URL, ending in a slash.
basePath :: Transport -> ByteString
basePath t = let p = H.path t.base in if "/" `BS.isSuffixOf` p then p else p <> "/"

-- | The value of @Authorization@ for a credential.
authorization :: Credential -> ByteString
authorization = \case
  Basic user pass -> "Basic " <> B64.encode (TE.encodeUtf8 (user <> ":" <> pass))
  Bearer token -> "Bearer " <> TE.encodeUtf8 token

-- | Call an endpoint.
call :: Client e -> Endpoint i o -> i -> IO (Either (Failure e) o)
call c e i = writing e i $ \rendered -> reaching $ do
  res <- H.httpLbs (httpRequest c.transport e.method rendered) c.transport.manager
  return (answer c e (H.responseStatus res) (lookup hContentType (H.responseHeaders res)) (H.responseBody res))

-- | The value or the failure of an answer.
answer :: Client e -> Endpoint i o -> Status -> Maybe ByteString -> L.ByteString -> Either (Failure e) o
answer c e st ct body = case e.response.receive st ct body of
  Just (Right o) -> Right o
  Just (Left why) -> Left (Undecodable st why)
  Nothing -> Left (refusal c st body)

-- | The failure of an answer that is not a success of the endpoint.
refusal :: Client e -> Status -> L.ByteString -> Failure e
refusal c st body = case A.decode body >>= c.apiErrors.decode st of
  Just err -> Refused st err
  Nothing -> Unexpected st (L.take 1000 body)

-- | Run an action with the request of an input, or fail with 'Unwritable'
-- before anything is sent if a codec refuses a value of it.
writing :: Endpoint i o -> i -> (Rendered -> IO (Either (Failure e) a)) -> IO (Either (Failure e) a)
writing e i act = case renderRequest e.request i of
  Left r -> return (Left (Unwritable r.parameter r.reason))
  Right rendered -> act rendered

-- | An action of http-client, its exceptions made failures. Only what the
-- exception says went wrong is kept, never the request: its headers hold
-- the credentials.
reaching :: IO (Either (Failure e) a) -> IO (Either (Failure e) a)
reaching act =
  act `catch` \(ex :: H.HttpException) -> return . Left . Unreachable $ case ex of
    H.HttpExceptionRequest _ content -> T.pack (show content)
    H.InvalidUrlException url why -> "not a URL: " <> T.pack url <> ": " <> T.pack why

-- | What 'callEach' throws to stop reading when the callback says so.
data Stop = Stop
  deriving stock (Show)

instance Exception Stop

-- | Call an endpoint whose response is a list made with
-- 'Warpy.Response.jsonList' or 'Warpy.Response.jsonLines', and hand its
-- items to the callback one at a time, as they come, until the list ends
-- or the callback gives 'False'. A stream of lines may have no end, as
-- haskoin-store's @\/events@: the callback ends it, and the connection is
-- closed. What the callback keeps between items is its own: a fold is an
-- 'Data.IORef.IORef' that it updates.
callEach :: Client e -> Endpoint i [a] -> i -> (a -> IO Bool) -> IO (Either (Failure e) ())
callEach c e i each = case e.response.listing of
  NotAList -> return (Left (Unreachable "the response of this endpoint is not a list of jsonList or jsonLines"))
  AList item -> streaming "[]" (streamItems item)
  ALines item -> streaming "" (streamLines item)
  where
    -- the empty list in the form of the response, to ask it whether an
    -- answer is its own without reading the body
    streaming empty stream = writing e i $ \rendered -> reaching $ do
      let req = httpRequest c.transport e.method rendered
      H.withResponse req c.transport.manager $ \res -> do
        let st = H.responseStatus res
            ct = lookup hContentType (H.responseHeaders res)
            readAll = L.fromChunks <$> H.brConsume (H.responseBody res)
        -- an answer that is not the list is read whole, as 'call' reads it
        case e.response.receive st ct empty of
          Nothing -> Left . refusal c st <$> readAll
          Just _ -> stream (H.responseBody res) each

-- | Read JSON values one a line from a body as it comes, and hand each
-- over. A last line without its newline is read too; lines of white space
-- are skipped.
streamLines :: Json a -> H.BodyReader -> (a -> IO Bool) -> IO (Either (Failure e) ())
streamLines item reader each = loop []
  where
    -- partial: the bytes of the line being read, from earlier chunks,
    -- newest first
    loop partial = do
      chunk <- H.brRead reader
      if BS.null chunk
        then lines' [L.fromChunks (reverse partial)] (return (Right ()))
        else case BS.split 10 chunk of
          [] -> loop partial
          first : rest -> case unsnoc rest of
            -- no newline in the chunk: the line goes on
            Nothing -> loop (first : partial)
            Just (middle, lastPart) ->
              lines' (L.fromChunks (reverse (first : partial)) : map L.fromStrict middle) (loop [lastPart])
    lines' [] next = next
    lines' (l : ls) next
      | L.all (`elem` [32, 9, 13]) l = lines' ls next
      | otherwise = case decodeJson item l of
          Left why -> return (Left (Undecodable (Status 200 "OK") why))
          Right x -> each x >>= \continue -> if continue then lines' ls next else return (Right ())
    unsnoc xs = case reverse xs of
      [] -> Nothing
      y : ys -> Just (reverse ys, y)

-- | Read a JSON array from a body as it comes, and hand each item over.
streamItems :: Json a -> H.BodyReader -> (a -> IO Bool) -> IO (Either (Failure e) ())
streamItems item reader each = do
  state <- newIORef startScan
  let loop = do
        chunk <- H.brRead reader
        s <- readIORef state
        if BS.null chunk
          then return $
            if s.finished then Right () else Left (Undecodable (Status 200 "OK") "the list ends before its end")
          else case scan s chunk of
            Left why -> return (Left (Undecodable (Status 200 "OK") why))
            Right (s', items) -> do
              writeIORef state s'
              go items (if s'.finished then return (Right ()) else loop)
      go [] next = next
      go (bytes : more) next = case decodeJson item bytes of
        Left why -> return (Left (Undecodable (Status 200 "OK") why))
        Right x -> each x >>= \continue -> if continue then go more next else return (Right ())
  r <- try loop
  return $ case r of
    Left Stop -> Right ()
    Right x -> x

-- | Where the reading of an array stands between two chunks.
data Scan = Scan
  { begun :: !Bool,
    finished :: !Bool,
    depth :: !Int,
    inString :: !Bool,
    escaped :: !Bool,
    -- | the bytes of the item being read, from earlier chunks, newest first
    partial :: ![ByteString]
  }

-- | Before the array.
startScan :: Scan
startScan = Scan False False 0 False False []

-- | Read a chunk: the items that it ends, and where the reading stands.
scan :: Scan -> ByteString -> Either Text (Scan, [L.ByteString])
scan s0 chunk = go s0 0 0 []
  where
    n = BS.length chunk
    -- i: the byte; from: where the bytes of the current item start in this
    -- chunk; done: the items read, newest first
    go s i from done
      | i >= n = Right (s {partial = BS.drop from chunk : s.partial}, reverse done)
      | not s.begun =
          if isSpace' w
            then go s (i + 1) (i + 1) done
            else
              if w == 91
                then go s {begun = True} (i + 1) (i + 1) done
                else Left "the answer is not a JSON array"
      | s.finished =
          if isSpace' w then go s (i + 1) (i + 1) done else Left "bytes after the end of the list"
      | s.inString =
          if s.escaped
            then go s {escaped = False} (i + 1) from done
            else case w of
              92 -> go s {escaped = True} (i + 1) from done
              34 -> go s {inString = False} (i + 1) from done
              _ -> go s (i + 1) from done
      | otherwise = case w of
          34 -> go s {inString = True} (i + 1) from done
          123 -> go s {depth = s.depth + 1} (i + 1) from done
          91 -> go s {depth = s.depth + 1} (i + 1) from done
          125 -> go s {depth = s.depth - 1} (i + 1) from done
          93
            | s.depth > 0 -> go s {depth = s.depth - 1} (i + 1) from done
            | otherwise -> go (ended s) {finished = True} (i + 1) (i + 1) (itemOf s i from done)
          44
            | s.depth == 0 -> go (ended s) (i + 1) (i + 1) (itemOf s i from done)
          _ -> go s (i + 1) from done
      where
        w = BS.index chunk i
    ended s = s {partial = []}
    -- the item that ends at byte i, if it is not blank (the end of an empty
    -- array)
    itemOf s i from done =
      let bytes = L.fromChunks (reverse (BS.take (i - from) (BS.drop from chunk) : s.partial))
       in if L.all isSpace' bytes then done else bytes : done
    isSpace' b = b == 32 || b == 10 || b == 13 || b == 9

-- | Connect to a WebSocket endpoint, and run an action with the channel.
-- The connection is closed when the action ends. Over @wss:\/\/@ it is not
-- possible yet.
connect :: Client e -> SocketEndpoint i up down -> i -> (Channel up down -> IO a) -> IO (Either (Failure e) a)
connect c e i act
  | H.secure t.base = return (Left (Unreachable "WebSocket over TLS is not supported yet"))
  | otherwise = case renderRequest e.request i of
      Left r -> return (Left (Unwritable r.parameter r.reason))
      Right rendered -> handshake rendered
  where
    handshake rendered = do
      r <- try $ case t.unixPath of
        Nothing -> WS.runClientWith host port (target rendered) WS.defaultConnectionOptions (headers rendered) app
        Just file -> do
          sock <- S.socket S.AF_UNIX S.Stream S.defaultProtocol
          S.connect sock (S.SockAddrUnix file)
          WS.runClientWithSocket sock host (target rendered) WS.defaultConnectionOptions (headers rendered) app
      return $ case r of
        Right x -> Right x
        Left ex
          -- the websockets package reads the head of an answer that refuses
          -- the handshake, never its body: only the status is known
          | Just (WS.RequestRejected _ rh) <- fromException ex -> Left (refusedHandshake rh)
          | Just (WS.MalformedResponse rh _) <- fromException ex, WS.responseCode rh /= 101 ->
              Left (refusedHandshake rh)
          | Just (he :: WS.HandshakeException) <- fromException ex -> Left (Unreachable (T.pack (show he)))
          | Just (ce :: WS.ConnectionException) <- fromException ex -> Left (Unreachable (T.pack (show ce)))
          | Just (ie :: IOError) <- fromException ex -> Left (Unreachable (T.pack (show ie)))
          | otherwise -> Left (Unreachable (T.pack (show ex)))
    t = c.transport
    host = C.unpack (H.host t.base)
    port = H.port t.base
    target rendered =
      C.unpack $
        basePath t
          <> L.toStrict (B.toLazyByteString (encodePathSegmentsRelative rendered.segments))
          <> renderQuery True (queryTextToQuery [(k, Just v) | (k, v) <- rendered.query])
    headers rendered = rendered.headers <> [(hAuthorization, authorization cr) | Just cr <- [t.settings.credential]]
    app conn = act (channelOf e.up e.down conn)
    refusedHandshake rh = Unexpected (Status (WS.responseCode rh) (WS.responseMessage rh)) ""

-- | The channel of a connection of the websockets package, with the codecs
-- of what it sends and what it receives.
channelOf :: Json out -> Json in' -> WS.Connection -> Channel out in'
channelOf out in' conn =
  Channel
    { send = WS.sendTextData conn . encodeJson out,
      receive =
        try (WS.receiveDataMessage conn) >>= \case
          Right (WS.Text bytes _) -> return (either Garbled Message (decodeJson in' bytes))
          Right (WS.Binary _) -> return (Garbled "a binary message")
          Left (WS.CloseRequest code reason) -> return (Closed code (TE.decodeUtf8Lenient (L.toStrict reason)))
          Left WS.ConnectionClosed -> return (Closed 1006 "the connection ended")
          Left (WS.ParseException why) -> return (Closed 1002 (T.pack why))
          Left (WS.UnicodeException why) -> return (Closed 1007 (T.pack why)),
      close = \code reason -> WS.sendCloseCode conn code reason
    }

-- | What came of a request of 'exchange'.
data Exchanged
  = -- | an answer, whole: its status, content type and body
    Answered !Status !(Maybe ByteString) !L.ByteString
  | -- | an answer that ended before the length it announced: the server may
    -- have done what was asked
    CutShort
  | -- | no answer, and why: the connection, TLS, a timeout
    NoAnswer !Text
  deriving stock (Eq, Show)

-- | Send bytes to the base URL of a transport with a method, a content
-- type and the transport's credentials, and read the whole answer: for a
-- protocol of the application over HTTP, such as JSON-RPC
-- ("Warpy.Rpc"). Exceptions of http-client are values, without the
-- request, whose headers hold the credentials.
exchange :: Transport -> ByteString -> ByteString -> L.ByteString -> IO Exchanged
exchange t m ct bytes =
  answer' `catch` \(ex :: H.HttpException) -> return $ case ex of
    H.HttpExceptionRequest _ (H.ResponseBodyTooShort _ _) -> CutShort
    H.HttpExceptionRequest _ content -> NoAnswer (T.pack (show content))
    H.InvalidUrlException url why -> NoAnswer ("not a URL: " <> T.pack url <> ": " <> T.pack why)
  where
    rendered = Rendered [] [] [] (Just (ct, bytes))
    answer' = do
      res <- H.httpLbs (httpRequest t m rendered) t.manager
      return (Answered (H.responseStatus res) (lookup hContentType (H.responseHeaders res)) (H.responseBody res))
