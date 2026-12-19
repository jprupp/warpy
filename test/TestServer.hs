-- |
-- Module      : TestServer
-- Copyright   : (c) 2026 JP Rupp
-- License     : MIT
-- Maintainer  : jprupp@protonmail.ch
-- Stability   : experimental
-- Portability : POSIX
--
-- The least of an HTTP server, on the sockets of the package network, for
-- the tests of the client: a request of HTTP/1.1 read whole (its head, then
-- the bytes of its @Content-Length@), handed to a function, and its answer
-- written with a @Content-Length@ and closed. The body of an answer is
-- written in the pieces that the function gives, one send each, so that a
-- test can cut a JSON list where it likes. And a server of WebSocket, on
-- the same sockets, with the server side of the websockets package. And
-- 'endpoints', which answers the endpoints of warpy with their handlers,
-- from what the package already has: 'parseRequest' and the @send@ of a
-- response, with no router but a walk down a list.
--
-- warpy has no server of its own: its tests must not need warp, which is
-- what the package warpy-server brings. This is not a server for anything
-- else: no chunks in requests, no pipelining, and no keep-alive but in
-- 'withKeepingServer' and 'withKeepingTlsServer', which answer one request
-- after another on a connection and close the idle ones when the test says.
module TestServer
  ( Req (..),
    Resp (..),
    respond,
    withTcpServer,
    withUnixServer,
    withBusyUnixServer,
    withSocketServer,
    withRawServer,
    Scripted (..),
    Script (..),
    newScript,
    withScriptServer,
    withTlsServer,
    withKeepingServer,
    withKeepingTlsServer,
    withLateServer,
    Handled (..),
    endpoints,
  )
where

import Control.Concurrent (forkIO)
import Control.Concurrent.Async (async, cancel, withAsync)
import Control.Concurrent.MVar (MVar, newEmptyMVar, putMVar, readMVar, takeMVar)
import Control.Exception (IOException, SomeException, bracket, finally, handle, try)
import Control.Monad (forM_, forever, void, when)
import Data.Aeson.Encoding qualified as E
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Builder qualified as B
import Data.ByteString.Char8 qualified as C
import Data.ByteString.Lazy qualified as L
import Data.CaseInsensitive (CI)
import Data.CaseInsensitive qualified as CI
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.Text (Text)
import Network.HTTP.Types (Status (..), decodePathSegments, parseQueryText)
import Network.Socket qualified as S
import Network.Socket.ByteString qualified as SB
import Network.TLS qualified as TLS
import Network.WebSockets qualified as WS
import Numeric (showHex)
import System.Directory (getTemporaryDirectory, removeFile)
import System.IO.Unsafe (unsafeInterleaveIO)
import Warpy

-- | A request, as the server read it.
data Req = Req
  { method :: !ByteString,
    -- | the path and the query, as sent
    target :: !ByteString,
    headers :: ![(CI ByteString, ByteString)],
    body :: !ByteString
  }
  deriving stock (Show)

-- | An answer: the status, its reason, headers, and the pieces of the body.
data Resp = Resp
  { status :: !Int,
    reason :: !ByteString,
    headers :: ![(ByteString, ByteString)],
    -- | lazy: a body sent chunked ('Transfer-Encoding: chunked' among the
    -- headers) is read as it is sent, in the memory of one piece
    pieces :: [ByteString]
  }

-- | An answer of a status, a content type and a body in one piece.
respond :: Int -> ByteString -> ByteString -> Resp
respond st ct b = Resp st "Status" [("Content-Type", ct) | not (BS.null ct)] [b]

-- | Run a server on a port of the loopback, and an action with the port.
withTcpServer :: (Req -> IO Resp) -> (Int -> IO a) -> IO a
withTcpServer handler act =
  bracket open S.close $ \sock -> do
    port <- S.socketPort sock
    withAsync (acceptLoop sock (serveHttp handler)) (\_ -> act (fromIntegral port))
  where
    open = do
      sock <- S.socket S.AF_INET S.Stream S.defaultProtocol
      S.setSocketOption sock S.ReuseAddr 1
      S.bind sock (S.SockAddrInet 0 (S.tupleToHostAddress (127, 0, 0, 1)))
      S.listen sock 16
      return sock

-- | Run a server on a Unix socket, and an action with its path.
withUnixServer :: (Req -> IO Resp) -> (FilePath -> IO a) -> IO a
withUnixServer handler act = do
  tmp <- getTemporaryDirectory
  let file = tmp <> "/warpy-test-server.sock"
  bracket (open file) (\s -> S.close s >> removeFile file) $ \sock ->
    withAsync (acceptLoop sock (serveHttp handler)) (\_ -> act file)
  where
    open file = do
      sock <- S.socket S.AF_UNIX S.Stream S.defaultProtocol
      S.bind sock (S.SockAddrUnix file)
      S.listen sock 16
      return sock

-- | Run a server on a Unix socket whose listener is busy: its backlog is 1
-- and its queue is full, and it accepts nothing until the action given to
-- the test is run. The test gets the path and that action. A connection
-- that a client tries before then finds no room: a socket in the mode that
-- the package network gives (non-blocking) fails at once with EAGAIN, where
-- a blocking one sleeps in the kernel until the server accepts.
withBusyUnixServer :: (Req -> IO Resp) -> (FilePath -> IO () -> IO a) -> IO a
withBusyUnixServer handler act = do
  tmp <- getTemporaryDirectory
  let file = tmp <> "/warpy-test-busy.sock"
  go <- newEmptyMVar
  bracket (open file) (\s -> S.close s >> removeFile file) $ \sock -> do
    -- fill the queue with connections that say nothing: the first that
    -- finds no room ends the loop, and no accept has been made
    fillers <- fill file []
    let accepting = do
          mapM_ S.close fillers
          putMVar go ()
    withAsync (takeMVar go >> acceptLoop sock (serveHttp handler)) (\_ -> act file accepting)
      `finally` mapM_ S.close fillers
  where
    open file = do
      sock <- S.socket S.AF_UNIX S.Stream S.defaultProtocol
      S.bind sock (S.SockAddrUnix file)
      S.listen sock 1
      return sock
    fill file held = do
      filler <- S.socket S.AF_UNIX S.Stream S.defaultProtocol
      try (S.connect filler (S.SockAddrUnix file)) >>= \case
        Right () -> fill file (filler : held)
        Left (_ :: IOException) -> S.close filler >> return held

-- | Run a server of WebSocket on a port of the loopback, which accepts every
-- connection and hands it to the function with the path it asked for, and
-- an action with the port.
withSocketServer :: (ByteString -> WS.Connection -> IO ()) -> (Int -> IO a) -> IO a
withSocketServer handler act =
  bracket open S.close $ \sock -> do
    port <- S.socketPort sock
    withAsync (acceptLoop sock serveSocket) (\_ -> act (fromIntegral port))
  where
    serveSocket conn = do
      pending <- WS.makePendingConnection conn WS.defaultConnectionOptions
      WS.acceptRequest pending >>= handler (WS.requestPath (WS.pendingRequest pending))
    open = do
      sock <- S.socket S.AF_INET S.Stream S.defaultProtocol
      S.bind sock (S.SockAddrInet 0 (S.tupleToHostAddress (127, 0, 0, 1)))
      S.listen sock 16
      return sock

-- | Run a server on a port of the loopback that gives each connection to
-- the function, closed after it, for a server that misbehaves: one that
-- never answers, or closes without answering.
withRawServer :: (S.Socket -> IO ()) -> (Int -> IO a) -> IO a
withRawServer each act =
  bracket open S.close $ \sock -> do
    port <- S.socketPort sock
    withAsync (acceptLoop sock each) (\_ -> act (fromIntegral port))
  where
    open = do
      sock <- S.socket S.AF_INET S.Stream S.defaultProtocol
      S.bind sock (S.SockAddrInet 0 (S.tupleToHostAddress (127, 0, 0, 1)))
      S.listen sock 16
      return sock

-- | What a scripted server does with a request.
data Scripted
  = -- | answer it
    Reply !Resp
  | -- | read it and close the connection without an answer: the request
    -- reached the server, which may have run it
    HangUp

-- | Answers given in order, one a request, and a record of the requests in
-- the order they came: what each carried, so that a test of the client
-- sees its method, path, headers and body. A request that comes after the
-- last answer gets a 500 that says so, so that a client that sends too
-- many fails its test.
data Script = Script
  { -- | answer a request with the next answer
    serve :: Req -> IO (Maybe Resp),
    -- | the requests so far
    received :: IO [Req],
    -- | put answers after those left, for a test that must know the port
    -- of a server before it can write an answer (a @Location@ to another)
    append :: [Scripted] -> IO ()
  }

-- | A script of answers.
newScript :: [Scripted] -> IO Script
newScript first = do
  state <- newIORef (first, [])
  let serve' req = atomicModifyIORef' state $ \(answers, seen) -> case answers of
        Reply r : more -> ((more, req : seen), Just r)
        HangUp : more -> ((more, req : seen), Nothing)
        [] -> (([], req : seen), Just (respond 500 "text/plain" "the script has no more answers"))
  return
    Script
      { serve = serve',
        received = reverse . snd <$> readIORef state,
        append = \more -> atomicModifyIORef' state (\(answers, seen) -> ((answers <> more, seen), ()))
      }

-- | Run a server on a port of the loopback that answers as a script says,
-- and an action with the port.
withScriptServer :: Script -> (Int -> IO a) -> IO a
withScriptServer script = withRawServer (serveOrHangUp script.serve)

-- | Run a server of HTTP over TLS on a port of the loopback that answers as
-- a script says, and an action with the port. Its certificate, for
-- @localhost@, is signed by the authority of @test\/data\/test-ca.pem@, the
-- fixtures of warpy-server's tests.
withTlsServer :: Script -> (Int -> IO a) -> IO a
withTlsServer script act = do
  params <- tlsParams
  -- a client that refuses the certificate ends the handshake: no failure
  -- of the server
  let each conn = handle (\(_ :: SomeException) -> return ()) $ do
        ctx <- TLS.contextNew conn params
        TLS.handshake ctx
        serveOver (TLS.recvData ctx) (TLS.sendData ctx . L.fromStrict) script.serve
        TLS.bye ctx
  withRawServer each act

-- | The parameters of the servers over TLS: the certificate of
-- @test\/data\/test-server.pem@ and its key.
tlsParams :: IO TLS.ServerParams
tlsParams = do
  credential <-
    TLS.credentialLoadX509 "test/data/test-server.pem" "test/data/test-server-key.pem" >>= either fail return
  let shared = (TLS.serverShared TLS.defaultParamsServer) {TLS.sharedCredentials = TLS.Credentials [credential]}
  return TLS.defaultParamsServer {TLS.serverShared = shared}

-- | Run a server on a port of the loopback that keeps its connections, as a
-- server of HTTP\/1.1 does: it answers one request after another on each,
-- and writes no @Connection: close@. The function answers a request, or
-- gives 'Nothing' to close its connection without an answer.
--
-- The action gets the port, and an action that closes every connection
-- open then, as a server closes a connection that was idle for too long:
-- for a client that kept the connection of an answered call and writes its
-- next request on it. Each is closed when that action returns, so that no
-- request written after it is read. Run it between requests: it waits for
-- a connection whose request is being answered.
withKeepingServer :: (Req -> IO (Maybe Resp)) -> (Int -> IO () -> IO a) -> IO a
withKeepingServer handler act = do
  open <- newIORef []
  let each conn =
        kept open conn (S.shutdown conn S.ShutdownBoth) $
          serveKept (SB.recv conn 4096) (SB.sendAll conn) handler
  withRawServer each (\port -> act port (closeKept open))

-- | 'withKeepingServer' over TLS, with the certificate of 'withTlsServer'.
-- A connection is closed as a server of TLS closes an idle one: with the
-- alert that says so (@close_notify@), then the connection under it.
withKeepingTlsServer :: (Req -> IO (Maybe Resp)) -> (Int -> IO () -> IO a) -> IO a
withKeepingTlsServer handler act = do
  params <- tlsParams
  open <- newIORef []
  let each conn = handle (\(_ :: SomeException) -> return ()) $ do
        ctx <- TLS.contextNew conn params
        TLS.handshake ctx
        kept open conn (TLS.bye ctx >> S.shutdown conn S.ShutdownBoth) $
          serveKept (TLS.recvData ctx) (TLS.sendData ctx . L.fromStrict) handler
  withRawServer each (\port -> act port (closeKept open))

-- | The connections that a keeping server has open: how to end each, and
-- what is filled once it is closed.
type Kept = IORef [(IO (), MVar ())]

-- | Serve a connection of a keeping server, which is closed at the end.
kept :: Kept -> S.Socket -> IO () -> IO () -> IO ()
kept open conn end serve = do
  closed <- newEmptyMVar
  atomicModifyIORef' open (\cs -> ((end, closed) : cs, ()))
  (serve `finally` S.close conn) `finally` putMVar closed ()

-- | End every connection of a keeping server, and wait until each is
-- closed. One that its client closed already is ended in vain.
closeKept :: Kept -> IO ()
closeKept open = do
  connections <- atomicModifyIORef' open ([],)
  forM_ connections $ \(end, _) -> handle (\(_ :: SomeException) -> return ()) end
  forM_ connections $ \(_, closed) -> readMVar closed

-- | Run an action with a port of the loopback that refuses connections, as
-- a port where nothing listens, and an action that makes a script's
-- server listen there: for a server that comes up while a client tries.
-- The socket is bound, so that no other test takes the port, and does not
-- listen, so that the kernel refuses a connection.
withLateServer :: Script -> (Int -> IO () -> IO a) -> IO a
withLateServer script act = do
  loop <- newIORef Nothing
  let stop = readIORef loop >>= mapM_ cancel
  bracket open (\sock -> stop >> S.close sock) $ \sock -> do
    port <- S.socketPort sock
    let start = do
          S.listen sock 16
          a <- async (acceptLoop sock (serveOrHangUp script.serve))
          atomicModifyIORef' loop (const (Just a, ()))
    act (fromIntegral port) start
  where
    open = do
      sock <- S.socket S.AF_INET S.Stream S.defaultProtocol
      S.bind sock (S.SockAddrInet 0 (S.tupleToHostAddress (127, 0, 0, 1)))
      return sock

-- | Accept connections, each in a thread of its own, closed after. A
-- client that hangs up early, as one that stops reading a list does, is no
-- failure of the server.
acceptLoop :: S.Socket -> (S.Socket -> IO ()) -> IO ()
acceptLoop sock each = forever $ do
  (conn, _) <- S.accept sock
  void (forkIO (handle hungUp (each conn) `finally` S.close conn))
  where
    hungUp :: IOException -> IO ()
    hungUp _ = return ()

-- | Read one request, answer it, and let the connection be closed.
serveHttp :: (Req -> IO Resp) -> S.Socket -> IO ()
serveHttp handler = serveOrHangUp (fmap Just . handler)

-- | Read one request, answer it or not ('Nothing': close without an
-- answer), and let the connection be closed.
serveOrHangUp :: (Req -> IO (Maybe Resp)) -> S.Socket -> IO ()
serveOrHangUp handler conn = serveOver (SB.recv conn 4096) (SB.sendAll conn) handler

-- | Read one request with a function that gives the next bytes (none at
-- the end), and answer it or not with a function that sends bytes.
serveOver :: IO ByteString -> (ByteString -> IO ()) -> (Req -> IO (Maybe Resp)) -> IO ()
serveOver recv sendAll handler = void (serveOne False recv sendAll handler)

-- | Read requests one after another, as 'serveOver' reads one, and answer
-- each on the connection, which stays open for the next: until the client
-- or the server ends the connection, or a request gets no answer.
serveKept :: IO ByteString -> (ByteString -> IO ()) -> (Req -> IO (Maybe Resp)) -> IO ()
serveKept recv sendAll handler = serveOne True recv sendAll handler >>= (`when` serveKept recv sendAll handler)

-- | Read one request and answer it or not: whether it was answered. The
-- answer says @Connection: close@ unless the connection is kept.
serveOne :: Bool -> IO ByteString -> (ByteString -> IO ()) -> (Req -> IO (Maybe Resp)) -> IO Bool
serveOne keep recv sendAll handler = do
  (headBytes, rest) <- readHead ""
  let ls = C.lines (C.filter (/= '\r') headBytes)
  case ls of
    requestLine : headerLines -> do
      let (m, target') = case C.words requestLine of
            a : b : _ -> (a, b)
            _ -> ("", "")
          hs =
            [ (CI.mk k, C.dropWhile (== ' ') (C.drop 1 v))
            | l <- headerLines,
              let (k, v) = C.break (== ':') l
            ]
          len = maybe 0 (maybe 0 fst . C.readInt) (lookup "Content-Length" hs)
      b <- readBody len rest
      handler (Req m target' hs b) >>= maybe (return False) (\r -> answer r >> return True)
    [] -> return False
  where
    closing = ["Connection: close" | not keep]
    answer r
      | ("Transfer-Encoding", "chunked") `elem` r.headers = do
          let headLines =
                ["HTTP/1.1 " <> C.pack (show r.status) <> " " <> r.reason]
                  <> [k <> ": " <> v | (k, v) <- r.headers]
                  <> closing
                  <> ["", ""]
          sendAll (BS.intercalate "\r\n" headLines)
          mapM_ (\b -> sendAll (C.pack (showHex (BS.length b) "") <> "\r\n" <> b <> "\r\n")) (filter (not . BS.null) r.pieces)
          sendAll "0\r\n\r\n"
      | otherwise = do
          let total = sum (map BS.length r.pieces)
              headLines =
                ["HTTP/1.1 " <> C.pack (show r.status) <> " " <> r.reason]
                  <> [k <> ": " <> v | (k, v) <- r.headers]
                  <> ["Content-Length: " <> C.pack (show total)]
                  <> closing
                  <> ["", ""]
          sendAll (BS.intercalate "\r\n" headLines)
          mapM_ sendAll r.pieces
    readHead acc = case BS.breakSubstring "\r\n\r\n" acc of
      (h, t) | not (BS.null t) -> return (h, BS.drop 4 t)
      _ -> do
        chunk <- recv
        if BS.null chunk then return (acc, "") else readHead (acc <> chunk)
    readBody len acc
      | BS.length acc >= len = return (BS.take len acc)
      | otherwise = do
          chunk <- recv
          if BS.null chunk then return acc else readBody len (acc <> chunk)

-- | An endpoint with its handler, which answers a value or an error of the
-- API.
data Handled e = forall i o. Handled (Endpoint i o) (i -> IO (Either e o))

-- | Answer a request with the first endpoint of its method whose path it
-- matches, or the API's error of a path not found. The query and a body are
-- given to the endpoint as they came: the parameters of a form, the limit
-- of a body and the refusal of unknown parameters are the server's, and
-- their tests are in warpy-server.
endpoints :: forall e. Errors e -> [Handled e] -> Req -> IO Resp
endpoints errs handled req = case [act | Handled e h <- handled, Just act <- [answering e h]] of
  act : _ -> act
  [] -> return (failure errs.notFound)
  where
    (pathPart, queryPart) = C.break (== '?') req.target
    segments = decodePathSegments pathPart
    query = [(k, maybe "" id v) | (k, v) <- parseQueryText queryPart]
    answering :: Endpoint i o -> (i -> IO (Either e o)) -> Maybe (IO Resp)
    answering e h
      | e.method /= req.method = Nothing
      | otherwise = do
          caps <- matchPath (pathPieces e.request) segments
          let incoming = Incoming caps query req.headers (Just (L.fromStrict req.body))
          Just $ case parseRequest e.request incoming of
            Left problem -> return (failure (errs.param problem))
            Right i -> h i >>= either (return . failure) (sent . e.response.send)
    failure e =
      let (st, hs, enc) = errorAnswer errs e
          contentType = ("Content-Type", "application/json")
       in Resp st.statusCode "Error" (contentType : original hs) [strict (E.encodingToLazyByteString enc)]
    sent o = case o.body of
      Bytes b -> return (Resp o.status.statusCode "OK" (original o.headers) [strict b])
      InPieces ps -> Resp o.status.statusCode "OK" (original o.headers <> [("Transfer-Encoding", "chunked")]) <$> lazily ps
      Prepared set -> set >>= \p -> sent (Outgoing o.status o.headers p)
    -- the pieces of a stream, read as the socket takes them: the framing of
    -- the pieces as a server writes it, with no separator for an empty piece
    lazily ps = do
      -- the framing taken out first, so that nothing keeps the head of the
      -- list of actions while the body is sent
      let !before = build ps.before
          !between = build ps.between
          !after = build ps.after
          go first = \case
            [] -> return [after]
            a : as ->
              unsafeInterleaveIO $
                a >>= \case
                  Nothing -> return [after]
                  Just b
                    | L.null b -> go first as
                    | otherwise -> ((if first then strict b else between <> strict b) :) <$> go False as
      (before :) <$> go True ps.actions
      where
        build = L.toStrict . B.toLazyByteString
    original hs = [(CI.original k, v) | (k, v) <- hs]
    strict = L.toStrict

-- | The captures of a path, if it is the path of the pieces.
matchPath :: [PathPiece] -> [Text] -> Maybe [(Text, Text)]
matchPath (Fixed t : ps) (s : ss) | t == s = matchPath ps ss
matchPath (Variable n _ ok : ps) (s : ss) | ok s = ((n, s) :) <$> matchPath ps ss
matchPath [] [] = Just []
matchPath _ _ = Nothing
