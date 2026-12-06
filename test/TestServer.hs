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
-- else: no chunks in requests, no keep-alive, no pipelining.
module TestServer
  ( Req (..),
    Resp (..),
    respond,
    withTcpServer,
    withUnixServer,
    withBusyUnixServer,
    withSocketServer,
    withRawServer,
    Handled (..),
    endpoints,
  )
where

import Control.Concurrent (forkIO)
import Control.Concurrent.Async (withAsync)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Exception (IOException, bracket, finally, handle, try)
import Control.Monad (forever, void)
import Data.Aeson.Encoding qualified as E
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as C
import Data.CaseInsensitive (CI)
import Data.CaseInsensitive qualified as CI
import Data.ByteString.Lazy qualified as L
import Data.Text (Text)
import Network.HTTP.Types (Status (..), decodePathSegments, parseQueryText)
import Network.Socket qualified as S
import Network.Socket.ByteString qualified as SB
import Network.WebSockets qualified as WS
import System.Directory (getTemporaryDirectory, removeFile)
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
    pieces :: ![ByteString]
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
serveHttp handler conn = do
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
      r <- handler (Req m target' hs b)
      let total = sum (map BS.length r.pieces)
          headLines =
            ["HTTP/1.1 " <> C.pack (show r.status) <> " " <> r.reason]
              <> [k <> ": " <> v | (k, v) <- r.headers]
              <> ["Content-Length: " <> C.pack (show total), "Connection: close", "", ""]
      SB.sendAll conn (BS.intercalate "\r\n" headLines)
      mapM_ (SB.sendAll conn) r.pieces
    [] -> return ()
  where
    readHead acc = case BS.breakSubstring "\r\n\r\n" acc of
      (h, t) | not (BS.null t) -> return (h, BS.drop 4 t)
      _ -> do
        chunk <- SB.recv conn 4096
        if BS.null chunk then return (acc, "") else readHead (acc <> chunk)
    readBody len acc
      | BS.length acc >= len = return (BS.take len acc)
      | otherwise = do
          chunk <- SB.recv conn 4096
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
            Right i -> either failure (sent . e.response.send) <$> h i
    failure e =
      let (st, hs, enc) = errorAnswer errs e
          contentType = ("Content-Type", "application/json")
       in Resp st.statusCode "Error" (contentType : original hs) [strict (E.encodingToLazyByteString enc)]
    sent o = Resp o.status.statusCode "OK" (original o.headers) [strict o.body]
    original hs = [(CI.original k, v) | (k, v) <- hs]
    strict = L.toStrict

-- | The captures of a path, if it is the path of the pieces.
matchPath :: [PathPiece] -> [Text] -> Maybe [(Text, Text)]
matchPath (Fixed t : ps) (s : ss) | t == s = matchPath ps ss
matchPath (Variable n _ ok : ps) (s : ss) | ok s = ((n, s) :) <$> matchPath ps ss
matchPath [] [] = Just []
matchPath _ _ = Nothing
