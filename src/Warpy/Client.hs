{-# LANGUAGE InterruptibleFFI #-}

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
-- that does not decode; a server never reached, so that nothing was sent;
-- a request sent that got no answer, so that the server may have done it;
-- or a redirect, with where it points. A call sends one request, never
-- two, and follows no redirect: whether a call may be made again is for
-- the caller to know. No exception comes out of a call for anything that
-- the network or the server does.
--
-- = Connections
--
-- Every connection has TCP keepalive, with the system's timing, so that a
-- call to a machine that vanished ends ('connectTcp'). A call has no other
-- bound unless the caller gives one ('timeout', 'withTimeout'): warpy
-- invents no timer. A Unix socket whose listener is busy, its queue of
-- waiting connections full, makes the connection wait until the listener
-- accepts, as a blocking socket does, and that bound or the cancellation of
-- the call ends the wait ('unixTransport'). A credential may be read again before each request
-- ('EachRequest'), as a node's cookie file must be. No failure holds the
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
    basicFile,
    defaultTransportSettings,
    newTransport,
    unixTransport,
    withTimeout,
    connectTcp,
    CannotConnect (..),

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

import Control.Concurrent (rtsSupportsBoundThreads)
import Control.Exception
  ( Exception,
    IOException,
    SomeAsyncException,
    SomeException,
    allowInterrupt,
    bracketOnError,
    catch,
    finally,
    fromException,
    onException,
    throwIO,
    try,
  )
import Control.Monad (when)
import Data.Aeson qualified as A
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Base64 qualified as B64
import Data.ByteString.Builder qualified as B
import Data.ByteString.Char8 qualified as C
import Data.ByteString.Lazy qualified as L
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.Word (Word16)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.X509.CertificateStore (CertificateStore, readCertificateStore)
import Foreign.C.Error (eINTR, getErrno, throwErrnoPath)
import Foreign.C.Types (CInt (..))
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Marshal.Utils (copyBytes, fillBytes)
import Foreign.Ptr (Ptr, plusPtr)
import Foreign.Storable (pokeByteOff)
import Network.HTTP.Client qualified as H
import Network.HTTP.Client.Internal qualified as HI
import Network.Connection qualified as NC
import Network.HTTP.Types
  ( ResponseHeaders,
    Status (..),
    encodePathSegmentsRelative,
    hAuthorization,
    hConnection,
    hContentType,
    hLocation,
    queryTextToQuery,
    renderQuery,
  )
import Network.Socket qualified as S
import Network.Socket.ByteString qualified as SB
import Network.TLS (defaultSupported)
import Network.TLS qualified as TLS
import Network.WebSockets qualified as WS
import Network.WebSockets.Stream qualified as WSS
import System.Info (os)
import System.Posix.Internals (setNonBlockingFD)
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
  | -- | a credential read again before each request, or why it cannot be:
    -- a node's cookie file, which the node writes again at each start, so
    -- that a client that lives longer than the node reaches the new node
    -- with the new cookie, on the same connections ('basicFile'). A request
    -- whose credential cannot be read is not sent ('Unreachable').
    EachRequest !(IO (Either Text Credential))

instance Show Credential where
  show _ = "<hidden>"

-- | HTTP Basic credentials read from a file before each request: its
-- first line, @user:password@, as Bitcoin Core and Bitcoin Cash Node write
-- their cookie file (@__cookie__:@ and a password, with no newline). A
-- newline that an editor added is not part of the password.
basicFile :: FilePath -> Credential
basicFile path = EachRequest $ do
  r <- try (BS.readFile path)
  return $ case r of
    Left (e :: IOException) -> Left ("cannot read " <> T.pack path <> ": " <> T.pack (show e))
    Right contents ->
      let line = C.takeWhile (\c -> c /= '\n' && c /= '\r') contents
          (user, rest) = C.break (== ':') line
       in case TE.decodeUtf8' user of
            Right u | not (BS.null rest) -> case TE.decodeUtf8' (BS.drop 1 rest) of
              Right p -> Right (Basic u p)
              Left _ -> Left ("the password of " <> T.pack path <> " is not UTF-8")
            _ -> Left (T.pack path <> " holds no user:password")

-- | How requests go.
data TransportSettings = TransportSettings
  { -- | the longest that a call waits for its answer to begin, in
    -- microseconds, once its request is sent; 'Nothing' waits as long as
    -- the server takes. warpy chooses no bound: a protocol that has one
    -- gives it (a client of Bitcoin Core's RPC takes its
    -- @-rpcclienttimeout@, 900 seconds unless set), and 'withTimeout'
    -- changes it for one call
    timeout :: !(Maybe Int),
    -- | whether each call has a connection of its own, closed after it
    -- (@Connection: close@): for a server that holds idle connections open
    -- when it stops, as Bitcoin Cash Node does for 30 seconds
    connectionPerCall :: !Bool,
    -- | the credentials of every request, if any
    credential :: !(Maybe Credential),
    -- | the certificate authorities that a server's certificate must chain
    -- to, as a file of PEM, in place of the system's; 'Nothing' for the
    -- system's. For a server whose certificate a private authority signed.
    -- Whatever the authorities, the certificate is checked, its name
    -- included: warpy has no setting that turns the check off
    authorities :: !(Maybe FilePath)
  }
  deriving stock (Show)

-- | No bound on a call, connections kept between calls, no credentials,
-- the system's certificate authorities.
defaultTransportSettings :: TransportSettings
defaultTransportSettings = TransportSettings Nothing False Nothing Nothing

-- | Where and how requests go.
data Transport = Transport
  { manager :: !H.Manager,
    -- | the request of the base URL, which every call extends
    base :: !H.Request,
    settings :: !TransportSettings,
    -- | the Unix socket that requests go to, if any, for WebSocket
    unixPath :: !(Maybe FilePath),
    -- | the certificates of the system, for a base URL of @https@, and for
    -- WebSocket over TLS
    tlsContext :: !(Maybe NC.ConnectionContext),
    -- | the authorities of 'authorities', read when the transport was made
    authorityStore :: !(Maybe CertificateStore)
  }

-- | The same transport, connections included, with another bound on the
-- time that a call waits for its answer: for one call that the protocol
-- bounds otherwise. 'Nothing' waits as long as the server takes.
withTimeout :: Maybe Int -> Transport -> Transport
withTimeout bound t = Transport t.manager t.base t.settings {timeout = bound} t.unixPath t.tlsContext t.authorityStore

-- | A transport to a base URL, @http:\/\/@ or @https:\/\/@, or why the URL is
-- none or the file of 'authorities' holds none. Connections are TCP with
-- keepalive ('connectTcp'), in TLS for @https@.
newTransport :: TransportSettings -> Text -> IO (Either Text Transport)
newTransport s url = case H.parseRequest (T.unpack url) of
  Left e -> return (Left ("not a URL: " <> url <> ": " <> T.pack (show' e)))
  Right req ->
    readAuthorities s >>= \case
      Left why -> return (Left why)
      Right store -> do
        -- TLS only for https: it loads the certificates of the system,
        -- megabytes that a client of a node on the same machine does not need
        ctx <- if H.secure req then Just <$> NC.initConnectionContext else return Nothing
        m <-
          H.newManager
            (managerSettings s)
              { H.managerRawConnection = return (\_ host port -> connectTcp host port >>= socketConnection),
                H.managerTlsConnection = return $ \_ host port -> case ctx of
                  Just c -> tlsConnection c store host port >>= fromTls
                  Nothing -> throwIO (CannotConnect "TLS for a base URL of http")
              }
        return (Right (Transport m req s Nothing ctx store))
  where
    show' :: SomeException -> String
    show' = takeWhile (/= '\n') . show

-- | A transport to a server on a Unix socket, which takes requests for the
-- base URL given (its host is only written in the requests).
--
-- A listener whose queue of waiting connections is full (its backlog) makes
-- a connection wait for room, as it would with any blocking socket: until
-- the server accepts, or the bound on the call ('withTimeout') passes (the
-- call then fails with 'Unreachable'), or the thread of the call is
-- cancelled. It does not fail at once: a non-blocking socket, which is what
-- the package network makes, does on Linux, with EAGAIN. Each connection
-- that waits holds an operating system thread, and only the threaded
-- runtime can wait: on the non-threaded one, and on systems other than
-- Linux, a busy listener fails the connection ('Unreachable'). Link
-- programs that talk to Unix sockets with @-threaded@.
unixTransport :: TransportSettings -> FilePath -> Text -> IO (Either Text Transport)
unixTransport s file url = case H.parseRequest (T.unpack url) of
  Left _ -> return (Left ("not a URL: " <> url))
  Right req -> do
    let raw _ _ _ = openUnix file >>= socketConnection
    m <- H.newManager (managerSettings s) {H.managerRawConnection = return raw}
    return (Right (Transport m req s (Just file) Nothing Nothing))

-- | The authorities of settings, if they name a file, or why it holds none.
readAuthorities :: TransportSettings -> IO (Either Text (Maybe CertificateStore))
readAuthorities s = case s.authorities of
  Nothing -> return (Right Nothing)
  Just file -> do
    r <- try (readCertificateStore file)
    return $ case r of
      Left (e :: IOException) -> Left ("cannot read " <> T.pack file <> ": " <> T.pack (show e))
      Right Nothing -> Left (T.pack file <> " holds no certificate")
      Right (Just store) -> Right (Just store)

-- | What the managers of every transport have: a request is never sent
-- twice ('H.managerRetryableException'), and the bound on a call is set on
-- each request ('httpRequest').
--
-- http-client sends a request again, on a new connection, when a
-- connection kept from an earlier call fails before any answer, whatever
-- its method. A server that closes an idle connection makes that safe; a
-- server that ran the call and died without answering does not, and the
-- second attempt would then fail to connect, and say that nothing was sent
-- of a call that may have run. warpy sends once, and says what happened:
-- the caller knows whether its call may be made twice (RFC 9110, section
-- 9.2.2, leaves it to a client that knows).
managerSettings :: TransportSettings -> H.ManagerSettings
managerSettings _ = H.defaultManagerSettings {H.managerRetryableException = const False}

-- | Why a connection was not made: nothing of the request was sent.
newtype CannotConnect = CannotConnect Text
  deriving stock (Show)

instance Exception CannotConnect

-- | Run the opening of a connection, its failures made t'CannotConnect',
-- but those that another thread throws to stop this one.
opening :: IO a -> IO a
opening act =
  act `catch` \(e :: SomeException) -> case fromException e of
    Just (_ :: SomeAsyncException) -> throwIO e
    Nothing -> case fromException e of
      Just (CannotConnect _) -> throwIO e
      Nothing -> throwIO (CannotConnect (T.pack (takeWhile (/= '\n') (show e))))

-- | A TCP connection to a host and port, the first of its addresses that
-- answers, with keepalive on: a peer that vanishes (its machine off, its
-- network gone) is found by the kernel's probes, as no read or write on
-- the connection would find it. The probes are timed by the system
-- (@net.ipv4.tcp_keepalive_time@ and the two after it on Linux: two hours
-- of silence, then nine probes 75 seconds apart), which its operator sets
-- for every program: warpy states no times of its own. A call that should
-- end sooner is bounded by 'timeout'. Fails with t'CannotConnect'.
connectTcp :: String -> Int -> IO S.Socket
connectTcp host port = opening $ do
  found <- S.getAddrInfo (Just S.defaultHints {S.addrSocketType = S.Stream}) (Just host) (Just (show port))
  tryEach found
  where
    tryEach = \case
      [] -> throwIO (CannotConnect ("no address for " <> T.pack host))
      [a] -> open a
      a : more -> try (open a) >>= either (\(_ :: IOException) -> tryEach more) return
    open a =
      bracketOnError (S.socket (S.addrFamily a) (S.addrSocketType a) (S.addrProtocol a)) S.close $ \sock -> do
        S.setSocketOption sock S.KeepAlive 1
        S.connect sock (S.addrAddress a)
        return sock

-- | A connection to a Unix socket. Fails with t'CannotConnect'.
--
-- A listener whose queue of waiting connections is full makes the client
-- wait for room, as it would with any blocking socket: until the server
-- accepts, or the caller's bound on the call passes ('timeout'), or the
-- calling thread is cancelled. It does not fail at once. See 'connectUnix'
-- for how, and for where it cannot (the non-threaded runtime, and systems
-- other than Linux: there a busy listener fails the connection).
openUnix :: FilePath -> IO S.Socket
openUnix file = opening $
  bracketOnError (S.socket S.AF_UNIX S.Stream S.defaultProtocol) S.close $ \sock -> do
    connectUnix sock file
    return sock

foreign import ccall interruptible "connect"
  c_connect :: CInt -> Ptr S.SockAddr -> CInt -> IO CInt

-- | Connect a socket to a Unix socket, and wait for room if the listener's
-- queue is full.
--
-- The package network makes its sockets non-blocking, and on Linux a
-- non-blocking @connect@ to a Unix stream socket whose listener has a full
-- queue (its backlog) does not wait: it fails at once with EAGAIN. A
-- blocking one sleeps in the kernel until the listener accepts. There is
-- no event to wait for instead: such a socket polls as writable (and as
-- hung up) from the start and after every accept, so 'S.threadWaitWrite'
-- would return at once and a loop would spin. And a retry on EAGAIN after
-- a pause would invent a timer for what the kernel does with none, and
-- would let the listener serve later arrivals first. So this makes the
-- call the blocking way: the socket is blocking for the one call of
-- @connect@, which is an interruptible foreign call, and non-blocking
-- again after it, as the IO manager of GHC needs it for the reads and the
-- writes.
--
-- An interruptible call is left by an asynchronous exception: the runtime
-- signals the operating system thread that sleeps in @connect@, which
-- returns EINTR, and the exception is raised in the Haskell thread. So
-- 'timeout' and 'Control.Concurrent.Async.cancel' end the wait, and so does
-- the bound of a call ('withTimeout'), the connection included, and the
-- socket is closed by the caller. Each waiting connection holds an
-- operating system thread, as every foreign call that blocks does. A
-- signal that is not an exception only makes the call start again, which
-- is safe for a Unix socket: an interrupted connection was never queued.
-- The caller may have asynchronous exceptions masked, as http-client has
-- them while it opens a connection: they are raised at the call itself, and
-- not again after it, so that the start again first lets any that waits be
-- raised ('allowInterrupt'), or it would wait for ever.
--
-- The package network does not export what packs the address, so this
-- packs the @sockaddr_un@ of Linux itself (its family, then the path), and
-- is made only on Linux, where the failure was seen. Elsewhere, and on the
-- non-threaded runtime, the connection is made as before, non-blocking,
-- and a busy listener fails it with the error of the system, not with a
-- wait: on the non-threaded runtime a foreign call that blocks stops every
-- Haskell thread, and no bound or cancellation could end it. Link programs
-- that talk to Unix sockets with @-threaded@.
connectUnix :: S.Socket -> FilePath -> IO ()
connectUnix sock file
  | os /= "linux" || not rtsSupportsBoundThreads = S.connect sock (S.SockAddrUnix file)
  | length file >= sunPathSize = throwIO (userError ("the path of a Unix socket is too long: " <> file))
  | otherwise = S.withFdSocket sock $ \fd -> allocaBytes sockaddrSize $ \p -> do
      fillBytes p 0 sockaddrSize
      pokeByteOff p 0 (fromIntegral (S.packFamily S.AF_UNIX) :: Word16)
      BS.useAsCStringLen (C.pack file) $ \(path, len) -> copyBytes (p `plusPtr` 2) path len
      let attempt = do
            r <- c_connect fd p (fromIntegral size)
            when (r == -1) $ do
              err <- getErrno
              if err == eINTR then allowInterrupt >> attempt else throwErrnoPath "connect" file
      (setNonBlockingFD fd False >> attempt) `finally` setNonBlockingFD fd True
  where
    -- the bytes of the path of a sockaddr_un on Linux, its end included
    sunPathSize = 108
    sockaddrSize = 2 + sunPathSize
    -- a name in the abstract namespace starts with a zero and has no end
    size = 2 + length file + (if take 1 file == "\0" then 0 else 1)

-- | A TLS connection to a host and port over 'connectTcp', its certificate
-- checked, name included, against the authorities given or those of the
-- system. Fails with t'CannotConnect', the handshake included: nothing of a
-- request is sent before it ends.
tlsConnection :: NC.ConnectionContext -> Maybe CertificateStore -> String -> Int -> IO NC.Connection
tlsConnection ctx store host port = do
  sock <- connectTcp host port
  opening (NC.connectFromSocket ctx sock params) `onException` S.close sock
  where
    params =
      NC.ConnectionParams
        { NC.connectionHostname = host,
          NC.connectionPort = fromIntegral port,
          NC.connectionUseSecure = Just settings,
          NC.connectionUseSocks = Nothing
        }
    settings = case store of
      Nothing -> NC.TLSSettingsSimple False False False defaultSupported
      Just authorities ->
        let client = TLS.defaultParamsClient host (C.pack (show port))
         in NC.TLSSettings
              client
                { TLS.clientSupported = defaultSupported,
                  TLS.clientShared = (TLS.clientShared client) {TLS.sharedCAStore = authorities}
                }

-- | A socket as a connection of http-client.
socketConnection :: S.Socket -> IO HI.Connection
socketConnection sock = HI.socketConnection sock 8192

-- | A connection of TLS as a connection of http-client.
fromTls :: NC.Connection -> IO HI.Connection
fromTls c = HI.makeConnection (NC.connectionGetChunk c) (NC.connectionPut c) (NC.connectionClose c)

-- | The bound of http-client for settings.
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

-- | The request of http-client for a rendered request of an endpoint, with
-- the value of @Authorization@ read for it ('authorizing'). http-client
-- follows no redirect of it ('H.redirectCount' is 0): it goes once, where
-- it was meant to go.
httpRequest :: Transport -> Maybe ByteString -> ByteString -> Rendered -> H.Request
httpRequest t auth m r =
  t.base
    { H.method = m,
      H.path = basePath t <> L.toStrict (B.toLazyByteString (encodePathSegmentsRelative r.segments)),
      H.queryString = renderQuery True (queryTextToQuery [(k, Just v) | (k, v) <- r.query]),
      H.requestHeaders = r.headers <> contentType <> closing <> [(hAuthorization, a) | Just a <- [auth]],
      H.requestBody = maybe (H.RequestBodyBS "") (H.RequestBodyLBS . snd) r.bodyOut,
      H.responseTimeout = timeoutOf t.settings,
      H.redirectCount = 0
    }
  where
    contentType = [(hContentType, ct) | Just (ct, _) <- [r.bodyOut]]
    closing = [(hConnection, "close") | t.settings.connectionPerCall]

-- | The path of the base URL, ending in a slash.
basePath :: Transport -> ByteString
basePath t = let p = H.path t.base in if "/" `BS.isSuffixOf` p then p else p <> "/"

-- | The value of @Authorization@ for the next request of a transport, read
-- now if its credential is read at each request; or why it cannot be.
authorizing :: Transport -> IO (Either Text (Maybe ByteString))
authorizing t = case t.settings.credential of
  Nothing -> return (Right Nothing)
  Just c -> fmap Just <$> value True c
  where
    value outer = \case
      Basic user pass -> return (Right ("Basic " <> B64.encode (TE.encodeUtf8 (user <> ":" <> pass))))
      Bearer token -> return (Right ("Bearer " <> TE.encodeUtf8 token))
      EachRequest act
        | outer -> act >>= either (return . Left) (value False)
        | otherwise -> return (Left "a credential read at each request gave another to read")

-- | Call an endpoint: send one request, and read its answer. A redirect is
-- not followed: it is the failure 'Redirected', with where it points.
call :: Client e -> Endpoint i o -> i -> IO (Either (Failure e) o)
call c e i = writing c e i $ \req -> reaching $ do
  res <- H.httpLbs req c.transport.manager
  return (answer c e (H.responseStatus res) (H.responseHeaders res) (H.responseBody res))

-- | The value or the failure of an answer.
answer :: Client e -> Endpoint i o -> Status -> ResponseHeaders -> L.ByteString -> Either (Failure e) o
answer c e st hs body = case e.response.receive st (lookup hContentType hs) body of
  Just (Right o) -> Right o
  Just (Left why) -> Left (Undecodable st why)
  Nothing -> Left (refusal c st hs body)

-- | The failure of an answer that is not a success of the endpoint: a
-- redirect, with where it points, an error of the API, or an answer that
-- is neither.
refusal :: Client e -> Status -> ResponseHeaders -> L.ByteString -> Failure e
refusal c st hs body
  | st.statusCode >= 300 && st.statusCode < 400, Just location <- lookup hLocation hs =
      Redirected st (TE.decodeLatin1 location)
  | otherwise = case A.decode body >>= c.apiErrors.decode st of
      Just err -> Refused st err
      Nothing -> Unexpected st (L.take 1000 body)

-- | Run an action with the request of http-client for an input, or fail
-- before anything is sent: with 'Unwritable' if a codec refuses a value of
-- it, with 'Unreachable' if the credential cannot be read.
writing :: Client e -> Endpoint i o -> i -> (H.Request -> IO (Either (Failure e) a)) -> IO (Either (Failure e) a)
writing c e i act = case renderRequest e.request i of
  Left r -> return (Left (Unwritable r.parameter r.reason))
  Right rendered ->
    authorizing c.transport >>= \case
      Left why -> return (Left (Unreachable ("no credentials: " <> why)))
      Right auth -> act (httpRequest c.transport auth e.method rendered)

-- | An action of http-client, its exceptions made failures: 'Unreachable'
-- when no connection was made, so that nothing was sent, and 'Unanswered'
-- when the request may have reached the server. Only what the exception
-- says went wrong is kept, never the request: its headers hold the
-- credentials.
reaching :: IO (Either (Failure e) a) -> IO (Either (Failure e) a)
reaching act =
  (act `catch` \(ex :: H.HttpException) -> return (Left (either Unreachable Unanswered (classify ex))))
    `catch` \(CannotConnect why) -> return (Left (Unreachable why))

-- | Whether an exception of http-client says that no connection was made
-- ('Left'), or that the request may have reached the server ('Right'),
-- and what went wrong.
classify :: H.HttpException -> Either Text Text
classify = \case
  H.InvalidUrlException url why -> Left ("not a URL: " <> T.pack url <> ": " <> T.pack why)
  H.HttpExceptionRequest _ content -> case content of
    H.ConnectionFailure e -> Left (unwrapped e)
    H.ConnectionTimeout -> Left "the connection took longer than the bound on the call"
    H.InvalidDestinationHost h -> Left ("not a host: " <> TE.decodeLatin1 h)
    H.TlsNotSupported -> Left "TLS is not supported"
    H.InternalException e
      | Just (CannotConnect why) <- fromException e -> Left why
    other -> Right (T.pack (show other))
  where
    unwrapped e = case fromException e of
      Just (CannotConnect why) -> why
      Nothing -> T.pack (takeWhile (/= '\n') (show e))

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
    streaming empty stream = writing c e i $ \req -> reaching $ do
      H.withResponse req c.transport.manager $ \res -> do
        let st = H.responseStatus res
            hs = H.responseHeaders res
            readAll = L.fromChunks <$> H.brConsume (H.responseBody res)
        -- an answer that is not the list is read whole, as 'call' reads it
        case e.response.receive st (lookup hContentType hs) empty of
          Nothing -> Left . refusal c st hs <$> readAll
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
-- The connection is closed when the action ends. It is @wss:\/\/@, over
-- TLS, when the base URL is @https:\/\/@, and @ws:\/\/@ otherwise, over TCP
-- with keepalive or the transport's Unix socket, whose busy listener makes
-- the connection wait ('unixTransport').
--
-- A connection that is not made, or credentials that cannot be read, fail
-- with 'Unreachable': the server heard nothing. A handshake that the server
-- refuses fails with 'Unexpected' and its status, or 'Redirected' and its
-- location for a redirect, which is not followed: the websockets package
-- reads the head of such an answer, never its body. A connection that ends
-- after the request of the handshake was sent fails with 'Unanswered'.
connect :: Client e -> SocketEndpoint i up down -> i -> (Channel up down -> IO a) -> IO (Either (Failure e) a)
connect c e i act = case renderRequest e.request i of
  Left r -> return (Left (Unwritable r.parameter r.reason))
  Right rendered ->
    authorizing t >>= \case
      Left why -> return (Left (Unreachable ("no credentials: " <> why)))
      Right auth -> do
        opened <- try open
        case opened of
          Left (CannotConnect why) -> return (Left (Unreachable why))
          Right stream -> handshake stream (target rendered) (headers rendered auth)
  where
    t = c.transport
    host = C.unpack (H.host t.base)
    port = H.port t.base
    -- the connection, as a stream of the websockets package
    open = case (t.unixPath, t.tlsContext) of
      (Just file, _) -> openUnix file >>= socketStream
      (Nothing, Just ctx) | H.secure t.base -> tlsConnection ctx t.authorityStore host port >>= tlsStream
      _ -> connectTcp host port >>= socketStream
    handshake stream path hs = do
      r <- try (WS.runClientWithStream stream host path WS.defaultConnectionOptions hs app) `finally` WSS.close stream
      -- another thread stops this one: the call ends, not as a failure
      mapM_ (\(e' :: SomeAsyncException) -> throwIO e') (either fromException (const Nothing) r)
      return $ case r of
        Right x -> Right x
        Left ex
          | Just (WS.RequestRejected _ rh) <- fromException ex -> Left (refusedHandshake rh)
          | Just (WS.MalformedResponse rh _) <- fromException ex, WS.responseCode rh /= 101 ->
              Left (refusedHandshake rh)
          | Just (he :: WS.HandshakeException) <- fromException ex -> Left (Unanswered (T.pack (show he)))
          | Just (ce :: WS.ConnectionException) <- fromException ex -> Left (Unanswered (T.pack (show ce)))
          | Just (ie :: IOError) <- fromException ex -> Left (Unanswered (T.pack (show ie)))
          | otherwise -> Left (Unanswered (T.pack (show ex)))
    target rendered =
      C.unpack $
        basePath t
          <> L.toStrict (B.toLazyByteString (encodePathSegmentsRelative rendered.segments))
          <> renderQuery True (queryTextToQuery [(k, Just v) | (k, v) <- rendered.query])
    headers rendered auth = rendered.headers <> [(hAuthorization, a) | Just a <- [auth]]
    app conn = act (channelOf e.up e.down conn)
    refusedHandshake rh =
      let st = Status (WS.responseCode rh) (WS.responseMessage rh)
       in case lookup hLocation (WS.responseHeaders rh) of
            Just location | st.statusCode >= 300 && st.statusCode < 400 -> Redirected st (TE.decodeLatin1 location)
            _ -> Unexpected st ""

-- | A socket as a stream of the websockets package, which closes it at the
-- end.
socketStream :: S.Socket -> IO WSS.Stream
socketStream sock =
  WSS.makeStream
    (SB.recv sock 8192 >>= \b -> return (if BS.null b then Nothing else Just b))
    (maybe (S.close sock) (SB.sendMany sock . L.toChunks))

-- | A connection of TLS as a stream of the websockets package, which
-- closes it at the end.
tlsStream :: NC.Connection -> IO WSS.Stream
tlsStream conn =
  WSS.makeStream
    (NC.connectionGetChunk conn >>= \b -> return (if BS.null b then Nothing else Just b))
    (maybe (NC.connectionClose conn) (mapM_ (NC.connectionPut conn) . L.toChunks))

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
  | -- | the request was sent, or may have been, and no answer came, and
    -- why: the connection ended, a timeout. The server may have done what
    -- was asked
    NoAnswer !Text
  | -- | nothing was sent, and why: no connection was made (refused, no
    -- route, no address, TLS), or the credential could not be read. The
    -- server did nothing
    NotConnected !Text
  deriving stock (Eq, Show)

-- | Send bytes to the base URL of a transport with a method, a content
-- type and the transport's credentials, and read the whole answer: for a
-- protocol of the application over HTTP, such as JSON-RPC
-- ("Warpy.Rpc"). Exceptions of http-client are values, without the
-- request, whose headers hold the credentials.
exchange :: Transport -> ByteString -> ByteString -> L.ByteString -> IO Exchanged
exchange t m ct bytes =
  authorizing t >>= \case
    Left why -> return (NotConnected ("no credentials: " <> why))
    Right auth ->
      (answer' auth `catch` \(ex :: H.HttpException) -> return (exchangeFailure ex))
        `catch` \(CannotConnect why) -> return (NotConnected why)
  where
    rendered = Rendered [] [] [] (Just (ct, bytes))
    answer' auth = do
      res <- H.httpLbs (httpRequest t auth m rendered) t.manager
      return (Answered (H.responseStatus res) (lookup hContentType (H.responseHeaders res)) (H.responseBody res))
    exchangeFailure = \case
      H.HttpExceptionRequest _ (H.ResponseBodyTooShort _ _) -> CutShort
      ex -> either NotConnected NoAnswer (classify ex)
