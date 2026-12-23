{-# LANGUAGE InterruptibleFFI #-}
-- 'call' and 'callWith' carry the constraint 'Whole', which their bodies do
-- not use: it is there to refuse a stream at compile time.
{-# OPTIONS_GHC -Wno-redundant-constraints #-}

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
-- that a client of JSON-RPC can share it: the same
-- base URL, socket, TLS and credentials.
--
-- = Failures are values
--
-- 'call' gives the value or a t'Failure': an error that the server answered,
-- in the API's type; an answer that is no answer of the endpoint; a body
-- that does not decode; a server never reached, so that nothing was sent;
-- a request sent that got no answer, so that the server may have done it;
-- or a redirect, with where it points. 'call' follows no redirect, and
-- sends its request once, but for a kept connection that the server closed
-- (\"Connections\", below): whether a call may be made again is for the
-- caller to know, or for 'callWith' to decide by the rules below. No
-- exception comes out of a call for anything that the network or the
-- server does.
--
-- = Connections
--
-- Every connection has TCP keepalive, with the system's timing, so that a
-- call to a machine that vanished ends ('connectTcp'). No connection goes
-- through a proxy that the environment names (@http_proxy@,
-- @https_proxy@): a request goes to the host of its URL ('newTransport'). A call has no other
-- bound unless the caller gives one ('timeout', 'withTimeout'): warpy
-- invents no timer. A Unix socket whose listener is busy, its queue of
-- waiting connections full, makes the connection wait until the listener
-- accepts, as a blocking socket does, and that bound or the cancellation of
-- the call ends the wait ('unixTransport'); 'openUnix' gives a client of
-- another protocol the same connection. A credential may be read again
-- before each request ('EachRequest'), as a node's cookie file must be. No failure holds the
-- credentials: the errors of http-client are described by what went wrong,
-- never by the request, whose headers hold them.
--
-- A connection is kept after a call, for the next one, for about 30
-- seconds, and a server closes a connection that was idle about as long
-- (Warp, Bitcoin Core and Bitcoin Cash Node: 30 seconds). So a client that
-- pauses that long writes its next request on a connection that the server
-- has closed, and the request fails before any answer. A request whose
-- method is idempotent (RFC 9110, section 9.2.2: @GET@, @HEAD@, @PUT@,
-- @DELETE@, @OPTIONS@, @TRACE@) is then sent again on a new connection, as
-- RFC 9112, section 9.3.1, allows, and the caller sees only the answer.
-- Any other request is sent once and fails with 'Unanswered': the failure
-- looks the same when the server ran the request and died, and only the
-- caller knows whether a @POST@ may run twice. Nothing is sent again after
-- the bound on a call passed, after a failure on a connection that the
-- call opened itself, or once an answer began. 'connectionPerCall' keeps
-- no connection, so that none of this applies.
--
-- = The size of an answer
--
-- A server that sends without end would fill the memory of the client, so
-- a transport reads at most 'maxAnswer' bytes of one answer, 64 GiB unless
-- the settings say otherwise ('defaultMaxAnswer'; 'Nothing' for no bound).
-- The bound is on the body of 'call', 'callStrict' and 'exchange', on each
-- item of a stream (and the bytes of an item not ended yet), and on each message
-- of 'connect'. A @Content-Length@ over it fails before the body is read.
-- The failure is 'AnswerTooLarge' (for 'exchange', 'OversizedAnswer'), never
-- a part of the answer, and 'callWith' does not send the call again: the
-- server would answer the same.
--
-- = Streams, one item at a time
--
-- An endpoint whose answer is a t'Warpy.Stream.Stream' (a list of
-- 'Warpy.Response.jsonList', lines of 'Warpy.Response.jsonLines', bytes of
-- 'Warpy.Response.octets' or 'Warpy.Response.hexText', or
-- 'Warpy.Response.jsonStream') is read as it
-- comes, in the memory of one item, so that a list of a million entries
-- costs no more than one: 'withCall' pulls the items, 'withSource' gives
-- them as a Conduit source, and 'callEach' hands them to a callback. The
-- reader of each form is in "Warpy.Stream". 'call' does not compile on
-- such an endpoint; 'callStrict' reads it whole, and its name says so.
--
-- = Calls that recover
--
-- 'call' sends its request and says what came of it. Some answers say what
-- to do next for the call to succeed: wait and ask again, ask at another
-- address, ask again with a credential read afresh. 'callWith' takes those
-- steps, by the rules of HTTP (RFC 9110), within the bounds of a
-- t'Recovery' ('defaultRecovery': at most 10 requests, 5 redirects and a
-- minute of waiting), and gives what 'call' gives: the value, or the
-- failure of the last request, of the same type. The easy case is one
-- line:
--
-- @
-- r <- callWith defaultRecovery client endpoint input
-- @
--
-- Use 'call' when the caller decides itself what to do after a failure, or
-- must know what came of each request; use 'callWith' to get an answer
-- where HTTP says one can be had. The trade-off: a caller of 'callWith'
-- does not know which request a failure came from, nor how many went. The
-- hook 'onStep' is told each t'Step' before it is taken, and 'GivingUp',
-- with the number of requests and why, when a bound or a rule stops a call
-- that could have gone on.
--
-- The rules act only on an answer whose status the endpoint does not list
-- as its own (a health report answered 503 is an answer). A request is
-- /repeatable/ when its method is idempotent (RFC 9110, section 9.2.2:
-- @GET@, @HEAD@, @PUT@, @DELETE@, @OPTIONS@, @TRACE@), or when the policy
-- says so ('repeatable'), for a @POST@ that only reads.
--
-- * 429 (RFC 6585, section 4), 503 with @Retry-After@ (15.6.4), 408
--   (15.5.9) and 413 with @Retry-After@ (15.5.14): the server did not do
--   the request. Wait the @Retry-After@ (seconds, or a date: 10.2.3), or
--   the backoff, and send it again.
-- * 503 without @Retry-After@, 502 and 504 (15.6.3, 15.6.5): a proxy or a
--   gateway may have passed the request on. Send it again after the wait
--   only if it is repeatable.
-- * A connection not made, or a credential not read ('Unreachable'):
--   nothing was sent; send it again after the backoff. No whole answer
--   ('Unanswered'): send it again only if it is repeatable.
-- * 307 and 308 (15.4.8, 15.4.9): the same request at the location. 303
--   (15.4.4): a @GET@ of the location, without a body (a @HEAD@ stays one),
--   its answer read as the endpoint's. 301 and 302 (15.4.2, 15.4.3): for a
--   safe method only (9.2.1), kept; for another, which a browser would
--   turn into a @GET@, the failure 'Redirected'. A @Retry-After@ of a
--   redirect is waited before it is followed.
-- * A 401 (15.5.2) to a credential read at each request ('EachRequest'):
--   read it again and send again, at once, once a call: a node that
--   started again between the read and the send has a new cookie.
--
-- The credential goes only to the transport's own origin (scheme, host and
-- port). A redirect elsewhere goes without it, and without any header that
-- the endpoint wrote but @Accept@ and the @Content-Type@ of its body: warpy
-- cannot tell a header that is a key from one that is not. Never followed: @https@ to
-- @http@, @https@ on a transport made for @http@, another origin on a
-- transport of a Unix socket, a location with a user and password, a
-- loop, a redirect past the bound. A wait that the bound on waiting does
-- not leave room for is not waited: the call ends at once with the failure
-- that asked for it. A wait goes through 'sleep', so that a test records
-- it and an asynchronous exception ends it. 'callEachWith' recovers only
-- what comes before the first item of a list, 'connectWith' only the
-- handshake of a WebSocket, and 'exchangeWith' (with "Warpy.Rpc"'s
-- @rpcWith@) a request of another protocol, as a @POST@. The section
-- "Calls that recover" of DESIGN.md gives the reason for each rule.
module Warpy.Client
  ( -- * Transport
    Transport,
    TransportSettings (..),
    Credential (..),
    basicFile,
    defaultTransportSettings,
    defaultMaxAnswer,
    newTransport,
    unixTransport,
    withTimeout,
    connectTcp,
    openUnix,
    CannotConnect (..),

    -- * Clients
    Client (..),
    newClient,

    -- * Calls
    call,
    withCall,
    withSource,
    callEach,
    callStrict,
    callStrictChoice,
    connect,

    -- * Calls that recover
    Recovery (..),
    Step (..),
    defaultRecovery,
    callWith,
    withCallWith,
    callEachWith,
    callStrictWith,
    callStrictChoiceWith,
    connectWith,

    -- * WebSocket channels
    channelOf,

    -- * Other protocols over HTTP
    Exchanged (..),
    exchange,
    exchangeWith,
    Exchange (..),
    withExchange,
    withExchangeWith,
  )
where

import Control.Applicative ((<|>))
import Control.Concurrent (rtsSupportsBoundThreads, threadDelay)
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
import Control.Monad.IO.Class (liftIO)
import Data.Bytewise.Json qualified as A
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Base64 qualified as B64
import Data.ByteString.Builder qualified as B
import Data.ByteString.Char8 qualified as C
import Data.ByteString.Lazy qualified as L
import Data.Char (isDigit, toLower)
import Data.Conduit (ConduitT, yield)
import Data.Functor ((<&>))
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.List (isInfixOf)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time (UTCTime (..), diffUTCTime, fromGregorianValid, getCurrentTime, toGregorian)
import Data.Time.Format (defaultTimeLocale, parseTimeM)
import Data.Word (Word16)
import Data.X509.CertificateStore (CertificateStore, readCertificateStore)
import Foreign.C.Error (eINTR, getErrno, throwErrnoPath)
import Foreign.C.Types (CInt (..))
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Marshal.Utils (copyBytes, fillBytes)
import Foreign.Ptr (Ptr, plusPtr)
import Foreign.Storable (pokeByteOff)
import Network.Connection qualified as NC
import Network.HTTP.Client qualified as H
import Network.HTTP.Client.Internal qualified as HI
import Network.HTTP.Types
  ( Method,
    RequestHeaders,
    ResponseHeaders,
    Status (..),
    encodePathSegmentsRelative,
    hAccept,
    hAuthorization,
    hConnection,
    hContentLength,
    hContentType,
    hLocation,
    hRetryAfter,
    methodDelete,
    methodGet,
    methodHead,
    methodOptions,
    methodPut,
    methodTrace,
    queryTextToQuery,
    renderQuery,
    status200,
  )
import Network.Socket qualified as S
import Network.Socket.ByteString qualified as SB
import Network.TLS (defaultSupported)
import Network.TLS qualified as TLS
import Network.URI (URI (..), URIAuth (..), escapeURIString, isAllowedInURI, parseURIReference, relativeTo)
import Network.WebSockets qualified as WS
import Network.WebSockets.Stream qualified as WSS
import System.Info (os)
import System.Posix.Internals (setNonBlockingFD)
import Warpy.Endpoint (Endpoint (..))
import Warpy.Error (Errors (..), Failure (..))
import Warpy.Json (Json (..), decodeJson, encodeJson)
import Warpy.Request (Refusal (..), Rendered (..), renderRequest)
import Warpy.Response (Response (..), Streaming (..))
import Warpy.Socket (Channel (..), Received (..), SocketEndpoint (..))
import Warpy.Stream (Cut (..), Form, Next (..), Reader (..), Stream, Whole, drain, readerOf)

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
    authorities :: !(Maybe FilePath),
    -- | the most bytes of one answer that a call reads, in bytes; 'Nothing'
    -- for no bound. A server that sends without end would otherwise fill
    -- the memory of the client. The bound is on the body of an answer
    -- ('call', 'exchange'), on each item of a list that streams and on the
    -- bytes held between two items ('callEach'), and on each message of a
    -- WebSocket ('connect'), not on the sum of a stream or a connection. A
    -- body that announces more in its @Content-Length@ fails before it is
    -- read. A call over the bound fails with 'AnswerTooLarge' and never
    -- gives a part of the answer. 'defaultTransportSettings' gives
    -- 'defaultMaxAnswer'
    maxAnswer :: !(Maybe Int)
  }
  deriving stock (Show)

-- | 64 GiB: the bound of 'defaultTransportSettings' on one answer. A block
-- of 2,000 MB, at most 13.5 bytes of JSON for each byte of block, twice, and
-- the next power of two. On a machine whose @Int@ has fewer than 37 bits,
-- the bound is the largest @Int@.
--
-- The bound is a ceiling, not memory set aside: an answer of a few kilobytes
-- costs what it did. But 'call' and 'exchange' hold the whole answer, so one
-- near the bound needs that much memory and more, and a server that sends
-- without end fills the memory of a smaller machine before it reaches the
-- bound. A client that asks for whole blocks reads lists with 'callEach',
-- whose bound is on one item; a client that wants the protection on a
-- small machine sets a lower 'maxAnswer'.
defaultMaxAnswer :: Int
defaultMaxAnswer = fromInteger (min (toInteger (maxBound :: Int)) (64 * 1024 ^ (3 :: Int)))

-- | No bound on the wait for a call, connections kept between calls, no
-- credentials, the system's certificate authorities, and answers of at
-- most 'defaultMaxAnswer' bytes ('maxAnswer'); change 'maxAnswer' to
-- @Nothing@ for no bound.
defaultTransportSettings :: TransportSettings
defaultTransportSettings = TransportSettings Nothing False Nothing Nothing (Just defaultMaxAnswer)

-- | Where and how requests go.
--
-- A transport keeps its connections between calls in two sets, one for
-- each rule of sending (\"Connections\", in the header of this module): a
-- request whose method is idempotent and one whose method is not never
-- share a connection. A program that sends both to one server holds a
-- connection of each set.
data Transport = Transport
  { -- | the connections of the requests that are sent once, whatever comes
    -- of them: those whose method is not idempotent
    sendingOnce :: !H.Manager,
    -- | the connections of the requests that are sent again, on a new
    -- connection, when a kept one fails them before any answer: those
    -- whose method is idempotent. Apart from those of 'sendingOnce': a
    -- manager of http-client has one rule for all its connections
    -- ('managerSettings')
    sendingAgain :: !H.Manager,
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
withTimeout bound t = t {settings = t.settings {timeout = bound}}

-- | A transport to a base URL, @http:\/\/@ or @https:\/\/@, or why the URL is
-- none or the file of 'authorities' holds none. Connections are TCP with
-- keepalive ('connectTcp'), in TLS for @https@.
--
-- No proxy: the variables @http_proxy@, @https_proxy@ and @no_proxy@ of the
-- environment, which http-client would read, are ignored, and every
-- request goes straight to the host of its URL. A proxy taken from the
-- environment would get the transport's credential in clear on @http@.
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
        let connecting ms =
              ms
                { H.managerRawConnection = return (\_ host port -> connectTcp host port >>= socketConnection),
                  H.managerTlsConnection = return $ \_ host port -> case ctx of
                    Just c -> tlsConnection c store host port >>= fromTls
                    Nothing -> throwIO (CannotConnect "TLS for a base URL of http")
                }
        (once', again) <- newManagers connecting
        return (Right (Transport once' again req s Nothing ctx store))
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
--
-- Every request goes to the socket, its target in the form of a path
-- (@GET \/path@), whatever proxy the environment names.
unixTransport :: TransportSettings -> FilePath -> Text -> IO (Either Text Transport)
unixTransport s file url = case H.parseRequest (T.unpack url) of
  Left _ -> return (Left ("not a URL: " <> url))
  Right req -> do
    let raw _ _ _ = openUnix file >>= socketConnection
    (once', again) <- newManagers (\ms -> ms {H.managerRawConnection = return raw})
    return (Right (Transport once' again req s (Just file) Nothing Nothing))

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

-- | The two managers of a transport: the one that sends a request once
-- ('sendingOnce'), then the one that sends it again when a kept connection
-- fails it ('sendingAgain'). They are alike but for that
-- ('managerSettings'), and open their connections as the function given
-- sets. A manager costs little: a table of idle connections, and a thread
-- that closes them, asleep while there are none.
newManagers :: (H.ManagerSettings -> H.ManagerSettings) -> IO (H.Manager, H.Manager)
newManagers connecting = (,) <$> made False <*> made True
  where
    made = H.newManager . connecting . managerSettings

-- | What the managers of every transport have: no proxy is taken from the
-- environment ('H.noProxy'), and the bound on a call is set on each
-- request ('httpRequest'). The argument says whether the manager sends a
-- request again when a kept connection fails it
-- ('H.managerRetryableException'), which is all that tells the two
-- managers of a transport apart.
--
-- http-client keeps an idle connection for 30 to 35 seconds. Warp closes
-- one that was idle for 30 seconds, and so do Bitcoin Core and Bitcoin Cash
-- Node. A client that pauses about that long between two calls writes its
-- next request on a connection that the server has closed, and the request
-- fails before any answer. For that, http-client sends a request again, on
-- a new connection, when a connection kept from an earlier call fails it
-- before the head of an answer came whole, whatever its method, and again
-- until the connection is one that the request opened. What it takes for a
-- closed connection is its own rule, kept as it is: an error of the system
-- on the connection, no byte of an answer, or an answer that ends inside
-- its head. A bound that passed is not one: the server may be at work.
--
-- The failure looks the same when the server ran the call and died without
-- answering, so that sending again may run a call twice. Only a request
-- that may run twice with the effect of once goes through the manager that
-- sends again: one of an idempotent method ('responding'), as RFC 9112,
-- section 9.3.1, allows a client. Every other request goes through the
-- manager that never sends twice, and its caller is told 'Unanswered': it
-- knows whether its call may be made twice (RFC 9110, section 9.2.2,
-- leaves it to a client that knows).
--
-- Sending every request once, as warpy did, failed a @GET@ after each
-- pause of the caller, and 'callWith' could not stand in: it cannot tell a
-- kept connection from a new one, so it waits its backoff, and it repeats
-- a bound that passed. One manager with a rule for each request is not
-- what http-client offers: the rule belongs to the manager. Hence two
-- managers, and connections that the two kinds of requests do not share.
--
-- One cost: a request that is sent again and then finds no connection is
-- reported as 'Unreachable', which says that nothing was sent, though its
-- first sending may have reached a server that died. It is an idempotent
-- request, so that making it again, as 'Unreachable' allows, is safe.
--
-- http-client's default managers send requests through the proxies that
-- @http_proxy@ and @https_proxy@ name in the environment. On plain @http@
-- that sends the transport's credential to the proxy, a node's password
-- included; on @https@ it fails every call, since these managers cannot
-- tunnel; and on a Unix socket it writes requests for a proxy that is not
-- there. warpy's transports take no proxy, for @http@ and @https@ alike.
managerSettings :: Bool -> H.ManagerSettings
managerSettings again =
  H.managerSetProxy H.noProxy H.defaultManagerSettings {H.managerRetryableException = closed}
  where
    closed
      | again = H.managerRetryableException H.defaultManagerSettings
      | otherwise = const False

-- | Send a request and run an action with its response, through the
-- manager of its method: the one that sends again on a new connection, when
-- a kept one fails the request before any answer, for an idempotent method
-- ('idempotent'), and the one that sends once for any other. The method is
-- read here, from the request that goes, since a redirect that 'callWith'
-- follows may change it (a 303 turns a @POST@ into a @GET@).
responding :: Transport -> H.Request -> (H.Response H.BodyReader -> IO a) -> IO a
responding t req = H.withResponse req (if H.method req `elem` idempotent then t.sendingAgain else t.sendingOnce)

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

-- | A connection to a Unix socket, the one that 'unixTransport' makes for
-- each of its connections. Fails with t'CannotConnect'; the caller closes
-- the socket.
--
-- It is exported for a client of another protocol over a Unix socket (a
-- subscriber of ZeroMQ, say), which would otherwise call @connect@ of the
-- package network and fail at once whenever the listener is busy. It makes
-- the socket itself rather than taking one, so that the caller cannot
-- hand it a socket of another family or type, and so that a failure closes
-- what it made.
--
-- A listener whose queue of waiting connections is full makes the client
-- wait for room, as it would with any blocking socket: until the server
-- accepts, or the caller's bound on the call passes ('timeout'), or the
-- calling thread is cancelled. It does not fail at once, as a socket of
-- the package network, non-blocking, does on Linux with EAGAIN: the one
-- call of @connect@ is made blocking, an interruptible foreign call that an
-- asynchronous exception ends. Where that cannot be done, on the
-- non-threaded runtime and on systems other than Linux, a busy listener
-- fails the connection; link with @-threaded@.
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
-- blocking one sleeps in the kernel until the listener accepts. So this
-- makes the call the blocking way: the socket is blocking for the one call of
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

-- | The request of http-client for a rendered request of an endpoint,
-- without the credential, which is added as it is sent ('authorized'), so
-- that a request that a redirect sends to another origin goes without it.
-- http-client follows no redirect of it ('H.redirectCount' is 0): it goes
-- where it was meant to go. Its body is in memory, so that it may be sent
-- again, by the wrapper of 'callWith' or on a new connection
-- ('responding').
httpRequest :: Transport -> ByteString -> Rendered -> H.Request
httpRequest t m r =
  t.base
    { H.method = m,
      H.path = basePath t <> L.toStrict (B.toLazyByteString (encodePathSegmentsRelative r.segments)),
      H.queryString = renderQuery True (queryTextToQuery [(k, Just v) | (k, v) <- r.query]),
      H.requestHeaders = r.headers <> contentType <> closing,
      H.requestBody = maybe (H.RequestBodyBS "") (H.RequestBodyLBS . snd) r.bodyOut,
      H.responseTimeout = timeoutOf t.settings,
      H.redirectCount = 0
    }
  where
    contentType = [(hContentType, ct) | Just (ct, _) <- [r.bodyOut]]
    closing = [(hConnection, "close") | t.settings.connectionPerCall]

-- | A request with the value of @Authorization@, if there is one.
authorized :: Maybe ByteString -> H.Request -> H.Request
authorized auth req = req {H.requestHeaders = H.requestHeaders req <> [(hAuthorization, a) | Just a <- [auth]]}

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

-- | Call an endpoint: send its request, and read its answer. A redirect is
-- not followed: it is the failure 'Redirected', with where it points.
-- 'callWith' follows redirects, and sends again what the server or the
-- network says may be sent again.
--
-- The request is sent once, with one exception: a request of an idempotent
-- method (@GET@, @HEAD@, @PUT@, @DELETE@, @OPTIONS@, @TRACE@) that was
-- written on a connection kept from an earlier call, and that the
-- connection failed before any answer, is sent again on a new connection.
-- That is what a server that closed the idle connection does to it; the
-- caller sees only the answer. A request of another method is never sent
-- twice: it fails with 'Unanswered'. The same holds for every call of this
-- module but 'connect', which opens a connection of its own.
call :: (Whole o) => Client e -> Endpoint i o -> i -> IO (Either (Failure e) o)
call c e i = either (return . Left) (once c.transport noCredential (attemptCall c e)) (requestOf c e i)

-- | The request of an input, without the credential, or the failure of a
-- value that a codec cannot write ('Unwritable'): nothing is sent.
requestOf :: Client e -> Endpoint i o -> i -> Either (Failure e) H.Request
requestOf c e i = case renderRequest e.request i of
  Left r -> Left (Unwritable r.parameter r.reason)
  Right rendered -> Right (httpRequest c.transport e.method rendered)

-- | The failure of a credential that cannot be read: nothing is sent.
noCredential :: Text -> Either (Failure e) a
noCredential why = Left (Unreachable ("no credentials: " <> why))

-- | Send the request of a call, and read the whole answer.
attemptCall :: Client e -> Endpoint i o -> H.Request -> IO (Either (Failure e) o, Seen)
attemptCall c e req =
  reaching (responding c.transport req whole) >>= \case
    Left failure -> return (Left failure, seenOf failure)
    Right (_, _, Left n) -> return (Left (AnswerTooLarge n), Final)
    Right (st, hs, Right body) ->
      return $ case answer c e st hs body of
        Right o -> (Right o, Final)
        -- an answer of the endpoint's own status, which does not decode
        Left failure@(Undecodable _ _) -> (Left failure, Final)
        Left failure -> (Left failure, AnswerOf st hs)
  where
    whole res =
      Right . (,,) (H.responseStatus res) (H.responseHeaders res) <$> readBody c.transport.settings.maxAnswer req res

-- | The body of a response, read to its end: or, when it is over the bound
-- on answers, the bound ('Left'), with the rest unread. A @Content-Length@
-- over the bound fails before any byte is read, but for the answer to a
-- @HEAD@, which has no body. The reading counts the bytes of each chunk
-- before it keeps it, so that what is held is at most the bound and one
-- chunk.
readBody :: Maybe Int -> H.Request -> H.Response H.BodyReader -> IO (Either Int L.ByteString)
readBody Nothing _ res = Right . L.fromChunks <$> H.brConsume (H.responseBody res)
readBody (Just bound) req res
  | H.method req /= methodHead,
    Just (n, rest) <- lookup hContentLength (H.responseHeaders res) >>= C.readInteger,
    BS.null rest,
    n > fromIntegral bound =
      return (Left bound)
  | otherwise = go 0 []
  where
    go :: Int -> [ByteString] -> IO (Either Int L.ByteString)
    go size chunks = do
      chunk <- H.brRead (H.responseBody res)
      if BS.null chunk
        then return (Right (L.fromChunks (reverse chunks)))
        else
          let size' = size + BS.length chunk
           in if size' > bound then return (Left bound) else go size' (chunk : chunks)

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
  | st.statusCode >= 300 && st.statusCode < 400,
    Just location <- lookup hLocation hs =
      Redirected st (TE.decodeLatin1 location)
  | otherwise = case A.decode body >>= c.apiErrors.decode st of
      Just err -> Refused st err
      Nothing -> Unexpected st (L.take 1000 body)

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

-- | Read the stream of an endpoint (a t'Warpy.Stream.Stream') with an
-- action that pulls its items: the action is given @next@, which gives the
-- next item as it comes, and 'Nothing' after the last. The connection is
-- open while the action runs, and closed when it ends, whether it read to
-- the end or not: an action may stop early, as a reader of an endless
-- stream of events does. What is held is one chunk of the body and the
-- bytes of one item.
--
-- A failure in the middle of the stream (a connection cut, an item that
-- does not decode, one over the bound) makes @next@ give 'Nothing', and
-- the call 'Left' with the failure, whatever the action gave: the end of
-- the items is the end of the stream only when the call says so. An answer
-- that is not of the stream's form before its first item, as an error of
-- JSON-RPC in its envelope, is read whole (in the bound on answers) and
-- decoded as 'callStrict' decodes it.
withCall :: Client e -> Endpoint i (Stream a) -> i -> (IO (Maybe a) -> IO r) -> IO (Either (Failure e) r)
withCall c e i act = streamCall c e i act (once c.transport noCredential)

-- | 'withCall' with the items as a Conduit source, which may be read only
-- while the action runs.
withSource :: Client e -> Endpoint i (Stream a) -> i -> (ConduitT () a IO () -> IO r) -> IO (Either (Failure e) r)
withSource c e i act = withCall c e i (act . sourceOf)

-- | Hand the items of a stream to the callback one at a time, as they
-- come, until the stream ends or the callback gives 'False' (the
-- connection is then closed). What the callback keeps between items is its
-- own: a fold is an 'Data.IORef.IORef' that it updates.
callEach :: Client e -> Endpoint i (Stream a) -> i -> (a -> IO Bool) -> IO (Either (Failure e) ())
callEach c e i each = withCall c e i (eachOf each)

-- | Read a stream whole: its items in memory, its body within the bound on
-- answers, as 'call' reads a value. The name says the cost: use it where
-- the answer is known to be short, or where the caller needs it all at
-- once anyway.
callStrict :: Client e -> Endpoint i (Stream a) -> i -> IO (Either (Failure e) [a])
callStrict c e i = either (return . Left) (once c.transport noCredential (strictAttempt c e)) (requestOf c e i)

-- | 'callStrict' of an answer that is one of two streams, as a parameter
-- chooses (a block of Blockchain.info in JSON or in hexadecimal): read
-- whole, in the bound on answers.
callStrictChoice ::
  Client e -> Endpoint i (Either (Stream a) (Stream b)) -> i -> IO (Either (Failure e) (Either [a] [b]))
callStrictChoice c e i = either (return . Left) (once c.transport noCredential (choiceAttempt c e)) (requestOf c e i)

-- | An attempt of 'callStrictChoice': either stream read whole.
choiceAttempt ::
  Client e -> Endpoint i (Either (Stream a) (Stream b)) -> H.Request -> IO (Either (Failure e) (Either [a] [b]), Seen)
choiceAttempt c e req = do
  (r, seen) <- attemptCall c e req
  items <- traverse (either (fmap Left . drain) (fmap Right . drain)) r
  return (items, seen)

-- | A source of the items that an action pulls.
sourceOf :: IO (Maybe a) -> ConduitT () a IO ()
sourceOf next = loop
  where
    loop = liftIO next >>= maybe (return ()) (\x -> yield x >> loop)

-- | Pull the items and hand each to a callback until it gives 'False'.
eachOf :: (a -> IO Bool) -> IO (Maybe a) -> IO ()
eachOf each next = loop
  where
    loop = next >>= maybe (return ()) (\x -> each x >>= \more -> when more loop)

-- | An attempt of 'callStrict': the stream read whole.
strictAttempt :: Client e -> Endpoint i (Stream a) -> H.Request -> IO (Either (Failure e) [a], Seen)
strictAttempt c e req = do
  (r, seen) <- attemptCall c e req
  items <- traverse drain r
  return (items, seen)

-- | A call of a stream, its request sent by a function: once ('withCall'),
-- or by the wrapper ('withCallWith'), which acts only on what comes before
-- the action starts.
streamCall ::
  Client e ->
  Endpoint i (Stream a) ->
  i ->
  (IO (Maybe a) -> IO r) ->
  ((H.Request -> IO (Either (Failure e) r, Seen)) -> H.Request -> IO (Either (Failure e) r)) ->
  IO (Either (Failure e) r)
streamCall c e i act sending = case requestOf c e i of
  Left failure -> return (Left failure)
  Right req -> case e.response.streaming of
    -- a response made by hand, with no form: read whole, then handed over
    NotAStream -> sending wholeThen req
    AStream form -> sending (attempt form) req
  where
    bound = c.transport.settings.maxAnswer
    wholeThen req' = do
      (r, seen) <- strictAttempt c e req'
      case r of
        Left failure -> return (Left failure, seen)
        Right xs -> do
          rest <- newIORef xs
          x <- act (readIORef rest >>= \case [] -> return Nothing; y : ys -> writeIORef rest ys >> return (Just y))
          return (Right x, seen)
    attempt form req = do
      begun <- newIORef False
      r <- reaching $ responding c.transport req $ \res -> do
        let st = H.responseStatus res
            hs = H.responseHeaders res
            got = lookup hContentType hs
        -- an answer that is not the stream's own is read whole, as 'call'
        -- reads it
        case e.response.receive st got "" of
          Nothing ->
            readBody bound req res >>= \case
              Left n -> return (Right (Left (AnswerTooLarge n), Final))
              Right body -> return (Right (Left (refusal c st hs body), AnswerOf st hs))
          Just _ -> do
            writeIORef begun True
            let whole bytes = case e.response.receive st got bytes of
                  Just (Right items) -> Right items
                  _ -> Left Nothing
            (next, failed) <- puller (endpointFailing st) bound whole form (H.responseBody res)
            x <- act next
            failed >>= \case
              Just failure -> return (Right (Left failure, Final))
              Nothing -> return (Right (Right x, Final))
      started <- readIORef begun
      return $ case r of
        Right outcome -> outcome
        -- items may have been handed over: the stream is not asked again
        Left failure -> (Left failure, if started then Final else seenOf failure)

-- | Where the pulling of a stream stands.
data Pull a
  = -- | reading with a reader, and the bytes read while no item has come
    -- yet, newest first, with how many ('Nothing' once one has): strict,
    -- lest a chain of thunks keep every chunk of the body
    Pulling !(Reader a) !(Maybe (Int, [ByteString]))
  | -- | the value ended: what is left of the body must be white space
    Ending
  | -- | the stream ended, or failed
    Over

-- | How the failures of a stream are told: an item or an answer over the
-- bound, bytes not of the form, and a connection that ended.
data Failing f = Failing
  { tooLarge :: Int -> f,
    undecodable :: Text -> f,
    unanswered :: Text -> f
  }

-- | The failures of the stream of an endpoint, answered with a status.
endpointFailing :: Status -> Failing (Failure e)
endpointFailing st = Failing AnswerTooLarge (Undecodable st) Unanswered

-- | The puller of a body: an action that gives the next item, and one that
-- says, at the end, whether the stream failed. Before its first item, an
-- answer that is not of the form is read whole and decoded by the function
-- given, which gives the items, a failure of its own, or 'Nothing' for the
-- reader's.
puller ::
  Failing f ->
  Maybe Int ->
  (L.ByteString -> Either (Maybe f) (Stream a)) ->
  Form a ->
  H.BodyReader ->
  IO (IO (Maybe a), IO (Maybe f))
puller failing bound whole form reader = do
  queue <- newIORef []
  state <- newIORef (Pulling (readerOf bound form) (Just (0, [])))
  failure <- newIORef Nothing
  let over n = maybe False (n >) bound
      fail' f = writeIORef failure (Just f) >> writeIORef state Over >> return Nothing
      cut = \case
        ItemTooLarge n -> fail' (failing.tooLarge n)
        NotOfForm why -> fail' (failing.undecodable why)
      handOver items s = writeIORef state s >> writeIORef queue items >> next
      -- before the first item: the whole body, decoded by the response
      wholeOr why (_, kept) =
        readRest (sum (map BS.length kept)) >>= \case
          Left n -> fail' (failing.tooLarge n)
          Right rest -> case whole (L.fromChunks (reverse kept) <> rest) of
            Right s -> drain s >>= \items -> handOver items Over
            Left (Just f) -> fail' f
            Left Nothing -> cut why
      -- the rest of the body, the bytes already kept counted against the bound
      readRest already = go already []
        where
          go size chunks = do
            chunk <- H.brRead reader
            if BS.null chunk
              then return (Right (L.fromChunks (reverse chunks)))
              else
                let size' = size + BS.length chunk
                 in case bound of
                      Just b | size' > b -> return (Left b)
                      _ -> go size' (chunk : chunks)
      next =
        readIORef queue >>= \case
          x : xs -> writeIORef queue xs >> return (Just x)
          [] ->
            readIORef state >>= \case
              Over -> return Nothing
              s ->
                try (H.brRead reader) >>= \case
                  Left (ex :: H.HttpException) -> fail' (failing.unanswered (either id id (classify ex)))
                  Right chunk -> step s chunk
      step s chunk = case s of
        Over -> return Nothing
        Ending
          | BS.null chunk -> writeIORef state Over >> return Nothing
          | BS.all blank chunk -> next
          | otherwise -> fail' (failing.undecodable "bytes after the end of the answer")
        Pulling r kept
          | BS.null chunk -> case r.ends of
              Right items -> handOver items Over
              Left why@(NotOfForm _) | Just k <- kept -> wholeOr why k
              Left why -> cut why
          | otherwise -> case r.feed chunk of
              Left why@(NotOfForm _) | Just (n, k) <- kept -> wholeOr why (n, chunk : k)
              Left why -> cut why
              Right (items, more) -> do
                let kept'
                      | not (null items) = Nothing
                      | otherwise = case kept of
                          Just (n, k) | not (over (n + BS.length chunk)) -> Just (n + BS.length chunk, chunk : k)
                          _ -> Nothing
                case more of
                  More r' -> handOver items (Pulling r' kept')
                  Done rest
                    | BS.all blank rest -> handOver items Ending
                    | otherwise -> writeIORef queue items >> fail' (failing.undecodable "bytes after the end of the answer")
  return (next, readIORef failure)
  where
    blank b = b == 32 || b == 10 || b == 13 || b == 9

-- | Connect to a WebSocket endpoint, and run an action with the channel.
-- The connection is closed when the action ends. It is @wss:\/\/@, over
-- TLS, when the base URL is @https:\/\/@, and @ws:\/\/@ otherwise, over TCP
-- with keepalive or the transport's Unix socket, whose busy listener makes
-- the connection wait ('unixTransport').
--
-- A connection that is not made, or credentials that cannot be read, fail
-- with 'Unreachable': the server heard nothing. A handshake that the server
-- refuses fails with 'Unexpected' and its status, or 'Redirected' and its
-- location for a redirect, which is not followed ('connectWith' follows
-- it): the websockets package reads the head of such an answer, never its
-- body. A connection that ends
-- after the request of the handshake was sent fails with 'Unanswered'.
connect :: Client e -> SocketEndpoint i up down -> i -> (Channel up down -> IO a) -> IO (Either (Failure e) a)
connect c e i act = socketCall c e i act (once c.transport noCredential)

-- | A connection to a WebSocket endpoint, its handshake sent by a function:
-- once ('connect'), or by the wrapper ('connectWith'), which acts only on
-- what comes before the action starts.
socketCall ::
  Client e ->
  SocketEndpoint i up down ->
  i ->
  (Channel up down -> IO a) ->
  ((H.Request -> IO (Either (Failure e) a, Seen)) -> H.Request -> IO (Either (Failure e) a)) ->
  IO (Either (Failure e) a)
socketCall c e i act sending = case renderRequest e.request i of
  Left r -> return (Left (Unwritable r.parameter r.reason))
  Right rendered -> sending attempt (handshakeRequest rendered)
  where
    t = c.transport
    -- the handshake as a request of http-client, which the wrapper can
    -- send elsewhere as it sends any other
    handshakeRequest rendered =
      t.base
        { H.path = basePath t <> L.toStrict (B.toLazyByteString (encodePathSegmentsRelative rendered.segments)),
          H.queryString = renderQuery True (queryTextToQuery [(k, Just v) | (k, v) <- rendered.query]),
          H.requestHeaders = rendered.headers,
          H.redirectCount = 0
        }
    attempt req = do
      let host = C.unpack (H.host req)
          port = H.port req
          -- the connection, as a stream of the websockets package
          open = case (t.unixPath, t.tlsContext) of
            (Just file, _) -> openUnix file >>= socketStream
            (Nothing, Just ctx) | H.secure req -> tlsConnection ctx t.authorityStore host port >>= tlsStream
            _ -> connectTcp host port >>= socketStream
      opened <- try open
      case opened of
        Left (CannotConnect why) -> return (Left (Unreachable why), NotSent why)
        Right stream -> do
          started <- newIORef False
          let path = C.unpack (H.path req <> H.queryString req)
              app conn = writeIORef started True >> act (channelOf e.up e.down conn)
          r <-
            try (WS.runClientWithStream stream host path (connectionOptions t.settings) (H.requestHeaders req) app)
              `finally` WSS.close stream
          begun <- readIORef started
          case r of
            Right x -> return (Right x, Final)
            Left ex
              -- another thread stops this one: the call ends, not as a failure
              | Just (_ :: SomeAsyncException) <- fromException ex -> throwIO ex
              | Just (WS.RequestRejected _ rh) <- fromException ex -> return (refusedHandshake rh)
              | Just (WS.MalformedResponse rh _) <- fromException ex,
                WS.responseCode rh /= 101 ->
                  return (refusedHandshake rh)
              | otherwise ->
                  let why = described ex
                   in return (Left (Unanswered why), if begun then Final else MaybeSent why)
    described ex
      | Just (he :: WS.HandshakeException) <- fromException ex = T.pack (show he)
      | Just (ce :: WS.ConnectionException) <- fromException ex = T.pack (show ce)
      | Just (ie :: IOError) <- fromException ex = T.pack (show ie)
      | otherwise = T.pack (show ex)
    refusedHandshake rh =
      let st = Status (WS.responseCode rh) (WS.responseMessage rh)
          hs = WS.responseHeaders rh
          failure = case lookup hLocation hs of
            Just location | st.statusCode >= 300 && st.statusCode < 400 -> Redirected st (TE.decodeLatin1 location)
            _ -> Unexpected st ""
       in (Left failure, AnswerOf st hs)

-- | The options of a WebSocket connection: the bound on answers
-- ('maxAnswer') is the most bytes of a message, and of one frame.
connectionOptions :: TransportSettings -> WS.ConnectionOptions
connectionOptions s =
  WS.defaultConnectionOptions
    { WS.connectionFramePayloadSizeLimit = limit,
      WS.connectionMessageDataSizeLimit = limit
    }
  where
    limit = maybe WS.NoSizeLimit (WS.SizeLimit . fromIntegral) s.maxAnswer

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
          -- a frame or a message over the bound ('maxAnswer'): 1009, the code
          -- of RFC 6455 for a message too big, which the websockets package
          -- reports as a parse error that says it exceeded its limit
          Left (WS.ParseException why)
            | "exceeded limit" `isInfixOf` why -> return (Closed 1009 (T.pack why))
            | otherwise -> return (Closed 1002 (T.pack why))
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
  | -- | an answer longer than the bound of the transport ('maxAnswer'),
    -- which is given, in bytes: none of it is kept, and it is not asked
    -- again. The server may have done what was asked
    OversizedAnswer !Int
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
--
-- The request is sent once, and a redirect is not followed: it is an
-- answer like any other. 'exchangeWith' sends it with the wrapper. Only a
-- request of an idempotent method, written on a kept connection that
-- fails it before any answer, is sent again, on a new connection, as
-- 'call' sends it: a @POST@, as JSON-RPC sends, never is. When that new
-- connection is not made, the outcome is 'NotConnected', though the first
-- sending may have reached the server.
exchange :: Transport -> ByteString -> ByteString -> L.ByteString -> IO Exchanged
exchange t m ct bytes = once t notConnected (attemptExchange t) (exchangeRequest t m ct bytes)

-- | The request of 'exchange'.
exchangeRequest :: Transport -> ByteString -> ByteString -> L.ByteString -> H.Request
exchangeRequest t m ct bytes = httpRequest t m (Rendered [] [] [] (Just (ct, bytes)))

-- | What 'exchange' gives when the credential cannot be read.
notConnected :: Text -> Exchanged
notConnected why = NotConnected ("no credentials: " <> why)

-- | Send a request of 'exchange', and read the whole answer.
attemptExchange :: Transport -> H.Request -> IO (Exchanged, Seen)
attemptExchange t req =
  (answer' `catch` \(ex :: H.HttpException) -> return (exchangeFailure ex))
    `catch` \(CannotConnect why) -> return (NotConnected why, NotSent why)
  where
    answer' = do
      responding t req $ \res -> do
        let st = H.responseStatus res
            hs = H.responseHeaders res
        readBody t.settings.maxAnswer req res >>= \case
          Left n -> return (OversizedAnswer n, Final)
          Right body -> return (Answered st (lookup hContentType hs) body, AnswerOf st hs)

-- | What an exception of http-client says of an exchange.
exchangeFailure :: H.HttpException -> (Exchanged, Seen)
exchangeFailure = \case
  H.HttpExceptionRequest _ (H.ResponseBodyTooShort _ _) ->
    (CutShort, MaybeSent "the answer ended before the length it announced")
  ex -> either (\why -> (NotConnected why, NotSent why)) (\why -> (NoAnswer why, MaybeSent why)) (classify ex)

-- | How 'withExchange' reads an answer, and tells its failures.
data Exchange f a = Exchange
  { -- | the form of an answer of 200
    form :: Form a,
    -- | the failure of an outcome that is not an answer of 200: an answer
    -- of another status, read whole, or no whole answer; an answer of 200
    -- that ends, or grows past the bound, while it is read
    failed :: Exchanged -> f,
    -- | the failure of bytes that are not of the form, and why
    malformed :: Text -> f,
    -- | an answer of 200 that is not of the form before its first item,
    -- read whole: its items, a failure, or 'Nothing' for 'malformed'
    whole :: L.ByteString -> Either (Maybe f) (Stream a)
  }

-- | 'exchange' with an answer of 200 read one item at a time, as
-- 'withCall' reads a stream: for a protocol over HTTP whose answers may be
-- large, such as the result of a call of JSON-RPC ("Warpy.Rpc"). The
-- action is given @next@, which gives the next item, and 'Nothing' after
-- the last; the connection is open while it runs. Any other outcome is a
-- failure, and the action does not run.
withExchange ::
  Transport -> ByteString -> ByteString -> L.ByteString -> Exchange f a -> (IO (Maybe a) -> IO r) -> IO (Either f r)
withExchange t m ct bytes x act =
  once t (Left . x.failed . notConnected) (attemptEach t x act) (exchangeRequest t m ct bytes)

-- | 'withExchange' with the wrapper of 'callWith', which acts only on what
-- comes before the action starts.
withExchangeWith ::
  Recovery ->
  Transport ->
  ByteString ->
  ByteString ->
  L.ByteString ->
  Exchange f a ->
  (IO (Maybe a) -> IO r) ->
  IO (Either f r)
withExchangeWith p t m ct bytes x act =
  recovering p t (Left . x.failed . notConnected) (attemptEach t x act) (exchangeRequest t m ct bytes)

-- | Send a request of 'withExchange', and read its answer.
attemptEach :: Transport -> Exchange f a -> (IO (Maybe a) -> IO r) -> H.Request -> IO (Either f r, Seen)
attemptEach t x act req = do
  begun <- newIORef False
  let answer' = responding t req $ \res -> do
        let st = H.responseStatus res
            hs = H.responseHeaders res
        if st /= status200
          then
            readBody bound req res >>= \case
              Left n -> return (Left (x.failed (OversizedAnswer n)), Final)
              Right body -> return (Left (x.failed (Answered st (lookup hContentType hs) body)), AnswerOf st hs)
          else do
            writeIORef begun True
            (next, failure) <- puller failing bound x.whole x.form (H.responseBody res)
            r <- act next
            failure >>= \case
              Just f -> return (Left f, Final)
              Nothing -> return (Right r, Final)
      -- items may have been handed over: the answer is not asked again
      thrown (out, seen) = readIORef begun <&> \started -> (Left (x.failed out), if started then Final else seen)
  (answer' `catch` \(ex :: H.HttpException) -> thrown (exchangeFailure ex))
    `catch` \(CannotConnect why) -> thrown (NotConnected why, NotSent why)
  where
    bound = t.settings.maxAnswer
    failing = Failing (x.failed . OversizedAnswer) x.malformed (x.failed . NoAnswer)

-- | What one request came to, as the wrapper of 'callWith' reads it.
data Seen
  = -- | nothing to act on: an answer that the endpoint takes, a value that
    -- cannot be written, a list or a channel already begun
    Final
  | -- | an answer that the endpoint does not take: its status and headers
    AnswerOf !Status !ResponseHeaders
  | -- | nothing was sent, and why
    NotSent !Text
  | -- | the request was sent, or may have been, and no whole answer came,
    -- and why
    MaybeSent !Text

-- | What a failure says of its request.
seenOf :: Failure e -> Seen
seenOf = \case
  Unreachable why -> NotSent why
  Unanswered why -> MaybeSent why
  _ -> Final

-- | Send a request once, with the transport's credential read for it: what
-- 'call' does. The first function gives the result of a credential that
-- cannot be read. The attempt itself may send an idempotent request again
-- on a new connection ('responding').
once :: Transport -> (Text -> a) -> (H.Request -> IO (a, Seen)) -> H.Request -> IO a
once t unreadable attempt req =
  authorizing t >>= \case
    Left why -> return (unreadable why)
    Right auth -> fst <$> attempt (authorized auth req)

-- | How 'callWith' and the other wrappers recover a call: their bounds, the
-- waits they choose, how they wait, and whom they tell. 'defaultRecovery'
-- gives every field; change those that a call needs, as in
-- @defaultRecovery {repeatable = True}@.
data Recovery = Recovery
  { -- | the most requests that one call may send, the first, the repeats
    -- and the redirects included; the first is always sent
    maxRequests :: !Int,
    -- | the most redirects that one call may follow
    maxRedirects :: !Int,
    -- | the most time that one call may spend waiting between its
    -- requests, in microseconds, all its waits together. A wait that would
    -- go over it is not waited: the call ends at once with the failure
    -- that asked for it. The time of each request is bounded apart, by the
    -- transport's 'timeout'
    maxWaiting :: !Int,
    -- | the wait before the @n@th repeat (1 for the first), in
    -- microseconds, when the server named none (no @Retry-After@)
    backoff :: Int -> Int,
    -- | whether the call may be sent twice whatever its method: a @POST@
    -- that only reads, as most methods of JSON-RPC do. A request of an
    -- idempotent method (@GET@, @HEAD@, @PUT@, @DELETE@, @OPTIONS@,
    -- @TRACE@) may be sent twice without it
    repeatable :: !Bool,
    -- | how to wait a number of microseconds. A test records the waits
    -- here instead of sleeping. An asynchronous exception thrown to the
    -- calling thread during the wait ends the call, as it ends
    -- 'threadDelay'
    sleep :: Int -> IO (),
    -- | the time now, to read a @Retry-After@ that is a date
    clock :: IO UTCTime,
    -- | told each step before it is taken, for a log
    onStep :: Step -> IO ()
  }

-- | What the wrapper of 'callWith' does next, and why: what its hook
-- ('onStep') is told before each step.
data Step
  = -- | an answer said "not now" with this status (408, 413, 429, 502,
    -- 503, 504), or a redirect asked for a wait (@Retry-After@): the next
    -- request goes after this many microseconds
    Waiting !Status !Int
  | -- | nothing was sent, or no whole answer came to a request that may be
    -- sent twice, and why: the same request goes again after this many
    -- microseconds
    Repeating !Text !Int
  | -- | an answer redirected the call with this status: the next request
    -- goes to this URL with this method
    Following !Status !Method !Text
  | -- | an answer refused the credential (401), which is read at each
    -- request ('EachRequest'): the request goes again at once, with the
    -- credential read again. Once a call
    RereadingCredential
  | -- | the call ends after this many requests, with the failure of the
    -- last, and why: a bound was reached, a redirect may not be followed,
    -- or a request may not be sent twice. A failure that no rule acts on
    -- (a 404) ends the call with no such step
    GivingUp !Int !Text
  deriving stock (Eq, Show)

-- | At most 10 requests a call, 5 redirects and a minute of waiting; a
-- wait of 1 second before the first repeat when the server names none,
-- doubled at each repeat up to 32 seconds; a request repeated only when its
-- method is idempotent; 'threadDelay', the system's clock, and no hook.
--
-- The waits are those of the exponential backoff that Google's APIs ask
-- of their clients (1, 2, 4, 8 ... seconds, up to 32 or 64), without the
-- random part, which a caller may add in 'sleep', upwards only, so that a
-- wait that a server asked is kept. Five redirects is the limit that RFC
-- 2068 (section 10.3) set and that RFC 9110 notes clients still keep.
defaultRecovery :: Recovery
defaultRecovery =
  Recovery
    { maxRequests = 10,
      maxRedirects = 5,
      maxWaiting = 60000000,
      backoff = \n -> 1000000 * 2 ^ min 5 (max 0 (n - 1)),
      repeatable = False,
      sleep = threadDelay,
      clock = getCurrentTime,
      onStep = \_ -> return ()
    }

-- | Call an endpoint as 'call' does, and recover from what HTTP says can be
-- recovered: wait and send again when the server says "not now" (429,
-- 503), follow a redirect, send again when nothing was sent, or when no
-- whole answer came to a request that may be sent twice, and read the
-- credential again once after a 401. The rules are in the header of this
-- module. When it gives up, the failure is that of the last request.
callWith :: (Whole o) => Recovery -> Client e -> Endpoint i o -> i -> IO (Either (Failure e) o)
callWith p c e i = either (return . Left) (recovering p c.transport noCredential (attemptCall c e)) (requestOf c e i)

-- | 'withCall' with the wrapper of 'callWith', which acts only on what
-- comes before the action starts: once it has, a failure ends the call,
-- since the action cannot be told to forget what it got.
withCallWith ::
  Recovery -> Client e -> Endpoint i (Stream a) -> i -> (IO (Maybe a) -> IO r) -> IO (Either (Failure e) r)
withCallWith p c e i act = streamCall c e i act (recovering p c.transport noCredential)

-- | 'callEach' with the wrapper of 'callWith', as 'withCallWith'.
callEachWith :: Recovery -> Client e -> Endpoint i (Stream a) -> i -> (a -> IO Bool) -> IO (Either (Failure e) ())
callEachWith p c e i each = withCallWith p c e i (eachOf each)

-- | 'callStrict' with the wrapper of 'callWith'.
callStrictWith :: Recovery -> Client e -> Endpoint i (Stream a) -> i -> IO (Either (Failure e) [a])
callStrictWith p c e i =
  either (return . Left) (recovering p c.transport noCredential (strictAttempt c e)) (requestOf c e i)

-- | 'callStrictChoice' with the wrapper of 'callWith'.
callStrictChoiceWith ::
  Recovery -> Client e -> Endpoint i (Either (Stream a) (Stream b)) -> i -> IO (Either (Failure e) (Either [a] [b]))
callStrictChoiceWith p c e i =
  either (return . Left) (recovering p c.transport noCredential (choiceAttempt c e)) (requestOf c e i)

-- | 'connect' with the wrapper of 'callWith', which acts only on the
-- handshake: once the action has started, a failure ends the call.
connectWith ::
  Recovery -> Client e -> SocketEndpoint i up down -> i -> (Channel up down -> IO a) -> IO (Either (Failure e) a)
connectWith p c e i act = socketCall c e i act (recovering p c.transport noCredential)

-- | 'exchange' with the wrapper of 'callWith': for a protocol over HTTP,
-- such as JSON-RPC ("Warpy.Rpc"), whose requests are @POST@s, sent again
-- after "no whole answer" only when the policy says that they are
-- 'repeatable'.
exchangeWith :: Recovery -> Transport -> ByteString -> ByteString -> L.ByteString -> IO Exchanged
exchangeWith p t m ct bytes = recovering p t notConnected (attemptExchange t) (exchangeRequest t m ct bytes)

-- | Where the wrapper stands in a call.
data Tally = Tally
  { -- | the requests sent, the one being read included
    sent :: !Int,
    -- | the redirects followed
    hops :: !Int,
    -- | the requests sent again after a failure or a "not now"
    repeats :: !Int,
    -- | the microseconds waited
    waited :: !Integer,
    -- | whether a 401 had the credential read again
    reread :: !Bool,
    -- | the method and URL of each request of the call, for loops
    visited :: ![(Method, String)]
  }

-- | Send a request, and recover from its outcome by the rules of
-- 'callWith', until a result is final or a rule or bound says to stop.
-- The credential is read at each request that goes to the origin of the
-- transport, and to no other.
recovering :: Recovery -> Transport -> (Text -> a) -> (H.Request -> IO (a, Seen)) -> H.Request -> IO a
recovering p t unreadable attempt first = go (Tally 1 0 0 0 False [key first]) first
  where
    go n req = do
      (result, seen) <- send req
      let stop why = p.onStep (GivingUp n.sent why) >> return result
          -- the same request again, after a wait
          again wait step
            | n.sent >= p.maxRequests = stop (boundOfRequests n)
            | n.waited + wait > toInteger p.maxWaiting = stop (tooLong wait n)
            | otherwise = do
                let w = fromInteger wait
                p.onStep (step w)
                p.sleep w
                go n {sent = n.sent + 1, repeats = n.repeats + 1, waited = n.waited + wait} req
          backoff' = toInteger (p.backoff (n.repeats + 1))
          mayRepeat = p.repeatable || H.method req `elem` idempotent
          once' = "a " <> TE.decodeLatin1 (H.method req) <> " that is not stated repeatable"
      case seen of
        Final -> return result
        NotSent why -> again backoff' (Repeating why)
        MaybeSent why
          | mayRepeat -> again backoff' (Repeating why)
          | otherwise -> stop ("no whole answer came to " <> once' <> ", which may have run: " <> why)
        AnswerOf st hs -> do
          asked <- maybe (return Nothing) (retryAfter p.clock) (lookup hRetryAfter hs)
          let notNow = again (fromMaybe backoff' asked) (Waiting st)
          case st.statusCode of
            code
              | code `elem` [301, 302, 303, 307, 308],
                Just location <- lookup hLocation hs ->
                  redirect n req st location asked stop
            401
              | not eachRequest || not (sameOrigin req t.base) -> return result
              | n.reread -> stop "the credential was refused again after it was read again"
              | n.sent >= p.maxRequests -> stop (boundOfRequests n)
              | otherwise -> do
                  p.onStep RereadingCredential
                  go n {sent = n.sent + 1, reread = True} req
            429 -> notNow
            503
              | Just _ <- asked -> notNow
              | mayRepeat -> notNow
              | otherwise -> stop ("a 503 without Retry-After to " <> once' <> ": it may come from a proxy")
            413 | Just _ <- asked -> notNow
            408 -> notNow
            code
              | code == 502 || code == 504 ->
                  if mayRepeat then notNow else stop ("a gateway failed " <> once' <> ", which may have run")
            _ -> return result
    -- follow a redirect, after the wait that it asked, if any
    redirect n req st location asked stop = case follow t (H.requestHeaders first) req st location of
      Left why -> stop why
      Right next
        | key next `elem` n.visited -> stop ("a loop of redirects, back to " <> T.pack (snd (key next)))
        | n.hops >= p.maxRedirects -> stop ("the bound of " <> T.pack (show p.maxRedirects) <> " redirects")
        | n.sent >= p.maxRequests -> stop (boundOfRequests n)
        | Just wait <- asked, n.waited + wait > toInteger p.maxWaiting -> stop (tooLong wait n)
        | otherwise -> do
            -- no wait asked is no time waited
            let wait = fromMaybe 0 asked
            mapM_ (\w -> p.onStep (Waiting st (fromInteger w)) >> p.sleep (fromInteger w)) asked
            p.onStep (Following st (H.method next) (T.pack (snd (key next))))
            go
              n {sent = n.sent + 1, hops = n.hops + 1, waited = n.waited + wait, visited = key next : n.visited}
              next
    -- a request, with the credential if it goes to the transport's origin
    send req
      | sameOrigin req t.base =
          authorizing t >>= \case
            Left why -> return (unreadable why, NotSent ("no credentials: " <> why))
            Right auth -> attempt (authorized auth req)
      | otherwise = attempt req
    eachRequest = case t.settings.credential of
      Just (EachRequest _) -> True
      _ -> False
    key req = (H.method req, show (H.getUri req))
    boundOfRequests n = "the bound of " <> T.pack (show n.sent) <> " requests"
    tooLong wait n =
      "a wait of " <> seconds wait <> " is more than the bound leaves, " <> seconds (toInteger p.maxWaiting - n.waited)
    seconds us = T.pack (show (fromInteger us / 1000000 :: Double)) <> " s"

-- | The methods that RFC 9110 defines as idempotent (section 9.2.2): a
-- request of one of them may be sent twice with the effect of once.
idempotent :: [Method]
idempotent = [methodGet, methodHead, methodPut, methodDelete, methodOptions, methodTrace]

-- | The methods that RFC 9110 defines as safe (section 9.2.1): a request of
-- one of them changes nothing on the server.
safe :: [Method]
safe = [methodGet, methodHead, methodOptions, methodTrace]

-- | Whether two requests go to the same origin: the same scheme, host and
-- port (RFC 9110, section 4.3.1).
sameOrigin :: H.Request -> H.Request -> Bool
sameOrigin a b = H.secure a == H.secure b && lower (H.host a) == lower (H.host b) && H.port a == H.port b
  where
    lower = C.map toLower

-- | The request that a redirect of a request leads to, or why it is not
-- followed. 307 and 308 send the same request, body included, there; 303
-- sends a @GET@ (a @HEAD@ stays one) without a body; 301 and 302 are
-- followed for the safe methods only, which they keep. The location is
-- resolved against the URL of the request (RFC 3986, section 5).
--
-- The headers are those of the first request of the call, given, to a
-- location of the transport's origin, all of them. To another origin go
-- only @Accept@, @Content-Type@ with a body that goes along (307, 308),
-- and the transport's @Connection@; http-client writes @Host@ for the new
-- origin. Every other header that the endpoint wrote is left out, and so
-- is the credential of the transport: a header parameter of a typed API
-- is as likely to be a key (@X-Api-Key@) as anything else, and warpy
-- cannot tell which. A caller whose API needs them at another origin
-- makes that call itself, from 'Redirected'.
--
-- Refused: a location
-- with a user and password (RFC 9110, section 4.2.4), a scheme other than
-- @http@ and @https@, @https@ to @http@, another origin on a transport of
-- a Unix socket, which reaches its own server whatever the URL, and
-- @https@ on a transport made for @http@, which holds no TLS.
follow :: Transport -> RequestHeaders -> H.Request -> Status -> ByteString -> Either Text H.Request
follow t original req st location = do
  method' <- case st.statusCode of
    303 -> Right (if H.method req == methodHead then methodHead else methodGet)
    code
      | code == 307 || code == 308 || H.method req `elem` safe -> Right (H.method req)
      | otherwise ->
          Left $
            "a "
              <> T.pack (show code)
              <> " to a "
              <> TE.decodeLatin1 (H.method req)
              <> " is not followed: it may mean the same method there, or a GET as browsers send"
  ref <- maybe (Left ("a Location that is no URL: " <> where')) Right (parseURIReference escaped)
  let target = ref `relativeTo` H.getUri req
  case uriAuthority target of
    Just authority | not (null authority.uriUserInfo) -> Left ("a Location with a user and password: " <> where')
    _ -> Right ()
  next <- either (\why -> Left (T.pack why <> ": " <> where')) Right (HI.setUriEither req target)
  reachable next
  let crossed = not (sameOrigin next t.base)
      -- a request has a content type when it has a body, and only then
      carries = st.statusCode /= 303 && any ((== hContentType) . fst) (H.requestHeaders req)
      kept (h, _)
        | h == hContentType = carries
        | crossed = h == hAccept || h == hConnection
        | otherwise = True
  Right
    next
      { H.method = method',
        H.requestHeaders = filter kept original,
        H.requestBody = if st.statusCode == 303 then H.RequestBodyBS "" else H.requestBody req
      }
  where
    escaped = escapeURIString isAllowedInURI (C.unpack location)
    where' = TE.decodeLatin1 location
    reachable next
      | H.secure req && not (H.secure next) = Left ("a redirect from https to http: " <> where')
      | Just _ <- t.unixPath,
        not (sameOrigin next t.base) =
          Left ("a redirect elsewhere than the server of the Unix socket: " <> where')
      | H.secure next, Nothing <- t.tlsContext = Left ("a redirect to https on a transport made for http: " <> where')
      | otherwise = Right ()

-- | The wait that a value of @Retry-After@ asks, in microseconds: a number
-- of seconds, or a date, a date past being no wait (RFC 9110, section
-- 10.2.3); 'Nothing' for a value that is neither, which counts as none.
retryAfter :: IO UTCTime -> ByteString -> IO (Maybe Integer)
retryAfter clock value
  | not (BS.null v) && C.all isDigit v = return (Just (read (C.unpack v) * 1000000))
  | otherwise = do
      now <- clock
      return ((\d -> max 0 (ceiling (diffUTCTime d now * 1000000))) <$> httpDate now (C.unpack v))
  where
    v = C.strip value

-- | A date of HTTP in any of its three forms (RFC 9110, section 5.6.7): the
-- one of today, and the two obsolete ones that a recipient must still
-- read. A year of two digits is the latest year that ends with them and is
-- no more than 50 years after now, as that section says.
httpDate :: UTCTime -> String -> Maybe UTCTime
httpDate now s =
  parse "%a, %d %b %Y %H:%M:%S GMT"
    <|> parse "%a %b %e %H:%M:%S %Y"
    <|> (parse "%A, %d-%b-%y %H:%M:%S GMT" >>= century)
  where
    parse format = parseTimeM False defaultTimeLocale format s
    century d =
      let (y, m, day) = toGregorian (utctDay d)
          (thisYear, _, _) = toGregorian (utctDay now)
          limit = thisYear + 50
       in (\day' -> d {utctDay = day'}) <$> fromGregorianValid (limit - (limit - y) `mod` 100) m day
