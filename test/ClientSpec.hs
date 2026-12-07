module ClientSpec (spec) where

import Control.Concurrent (yield)
import Control.Concurrent.Async (Async, async, asyncThreadId, cancel, poll, wait)
import Control.Exception (bracket, finally)
import Control.Monad (replicateM, unless, void)
import Data.Aeson.Encoding qualified as E
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as L
import Data.IORef (atomicModifyIORef', modifyIORef', newIORef, readIORef)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import GHC.Conc (BlockReason (..), ThreadStatus (..), threadStatus)
import Network.HTTP.Types (Status, status404, status409, status503)
import Network.Socket qualified as S
import Network.Socket.ByteString qualified as SB
import System.Directory (getTemporaryDirectory, removeFile)
import System.Environment (lookupEnv, setEnv, unsetEnv)
import System.Timeout (timeout)
import Network.WebSockets qualified as WS
import Test.Hspec
import Test.Hspec.QuickCheck (prop)
import Test.QuickCheck
import TestServer
import Toy
import Warpy

-- | Wait until each thread has ended or sleeps in a foreign call (a
-- connection that waits in the kernel), with no pause: the threads that
-- have not reached either yield to it.
settled :: [Async a] -> IO ()
settled as = do
  states <- mapM (threadStatus . asyncThreadId) as
  unless (all parked states) $ yield >> settled as
  where
    parked = \case
      ThreadFinished -> True
      ThreadDied -> True
      ThreadBlocked BlockedOnForeignCall -> True
      _ -> False

-- | The toy endpoints with handlers like those of the server, the notes it
-- has seen kept in memory.
toyHandlers :: IO [Handled ToyError]
toyHandlers = do
  notes <- newIORef []
  return
    [ Handled bestItem $ \() -> ok (Item (ItemId 1) "best" [] Nothing),
      Handled getItem $ \q -> case q.id of
        ItemId 7 -> ok (Item q.id "lamp" (if q.brief then [] else ["light"]) (Just 1200))
        _ -> return (Left NotFound),
      Handled (listItems limits) $ \q ->
        ok [Item (ItemId (q.offset + i)) "item" q.tags Nothing | i <- [0 .. min 3 q.limit - 1]],
      Handled postNote $ \note -> do
        new <- atomicModifyIORef' notes $ \ns -> (note : ns, note `notElem` ns)
        ok (new, hex.render note),
      Handled health $ \() -> ok (Health False (Just 100) ["the toy is unwell"]),
      Handled (balances Main) $ \as ->
        ok (Map.fromList [(a, Balance (fromIntegral (T.length t) * 1000) 1) | a@(Address t) <- as]),
      Handled height $ \() -> ok 100,
      Handled rawTx $ \q -> case q.format of
        AsJson -> ok (Left (TxJson "ab" 250))
        AsHex -> ok (Right "0100ab"),
      Handled dbStats $ \() ->
        ok (DbStats 1764900000 (Cache (Just 1073741824) Nothing) [Family "default" (Just 4096) [Just 1, Nothing]])
    ]
  where
    ok = return . Right

-- | A client of a server on a port of the loopback.
clientOf :: Int -> IO (Client ToyError)
clientOf port =
  newClient toyErrors defaultTransportSettings ("http://127.0.0.1:" <> T.pack (show port) <> "/")
    >>= either (fail . T.unpack) return

-- | Run the toy endpoints on the test server, and a client of them.
withToy :: (Client ToyError -> IO a) -> IO a
withToy act = do
  handlers <- toyHandlers
  withTcpServer (endpoints toyErrors handlers) (\port -> clientOf port >>= act)

-- | Run a server that gives every request to a function, and a client.
withServer :: (Req -> IO Resp) -> (Client ToyError -> IO a) -> IO a
withServer handler act = withTcpServer handler (\port -> clientOf port >>= act)

-- | The JSON of a list of numbers, cut into pieces of the given sizes, and
-- the rest in one.
cutJson :: [Number] -> [Int] -> [BS.ByteString]
cutJson xs = cut (L.toStrict (E.encodingToLazyByteString (E.list numberJson.encode xs)))

-- | Numbers one a line, cut as 'cutJson' cuts.
cutLines :: [Number] -> [Int] -> [BS.ByteString]
cutLines xs = cut (L.toStrict (ticks.response.send xs).body)

-- | Bytes cut into pieces of the given sizes, and the rest in one.
cut :: BS.ByteString -> [Int] -> [BS.ByteString]
cut = go
  where
    go b [] = [b | not (BS.null b)]
    go b (n : ns)
      | BS.null b = []
      | otherwise = let (h, t) = BS.splitAt n b in h : go t ns

-- | Numbers with arbitrary fields, for the list that is cut.
numbersOf :: Gen [Number]
numbersOf = listOf (Number <$> arbitrary <*> arbitrary)

-- | Run an action with these variables of proxies set, and the others that
-- http-client reads unset (in either case), as they were after it.
withProxyEnv :: [(String, String)] -> IO a -> IO a
withProxyEnv vars act = bracket (mapM (\n -> (n,) <$> lookupEnv n) names) restore $ \_ -> do
  mapM_ unsetEnv names
  mapM_ (uncurry setEnv) vars
  act
  where
    names = ["http_proxy", "https_proxy", "no_proxy", "HTTP_PROXY", "HTTPS_PROXY", "NO_PROXY"]
    restore = mapM_ (\(n, v) -> maybe (unsetEnv n) (setEnv n) v)

-- | Read a connection until the client closes it, and never answer.
silent :: S.Socket -> IO ()
silent conn = SB.recv conn 4096 >>= \b -> if BS.null b then return () else silent conn

-- | Read the start of a request, and close without answering.
closing :: S.Socket -> IO ()
closing conn = void (SB.recv conn 4096)

isUnanswered :: Either (Failure e) a -> Bool
isUnanswered = \case Left (Unanswered _) -> True; _ -> False

isUndecodable, isUnexpected, isUnreachable :: Either (Failure e) a -> Bool
isUndecodable = \case Left (Undecodable _ _) -> True; _ -> False
isUnexpected = \case Left (Unexpected _ _) -> True; _ -> False
isUnreachable = \case Left (Unreachable _) -> True; _ -> False

-- | The status of a refusal, if it is one.
refusalOf :: Either (Failure e) a -> Maybe Status
refusalOf = \case
  Left (Refused st _) -> Just st
  _ -> Nothing

spec :: Spec
spec = do
  describe "a typed call" $ do
    it "sends a capture and a flag, and reads the answer" $ withToy $ \c -> do
      call c getItem (GetItem (ItemId 7) False) `shouldReturn` Right (Item (ItemId 7) "lamp" ["light"] (Just 1200))
      call c getItem (GetItem (ItemId 7) True) `shouldReturn` Right (Item (ItemId 7) "lamp" [] (Just 1200))
    it "gives the API's error as a value" $ withToy $ \c ->
      call c getItem (GetItem (ItemId 8) False) `shouldReturn` Left (Refused status404 NotFound)
    it "sends query parameters and a list" $ withToy $ \c -> do
      Right xs <- call c (listItems limits) (ListItems ["a", "b"] Descending 2 5)
      map (.id) xs `shouldBe` [ItemId 5, ItemId 6]
      map (.tags) xs `shouldBe` [["a", "b"], ["a", "b"]]
    it "posts hexadecimal text, and tells 202 from 200" $ withToy $ \c -> do
      call c postNote (BS.pack [1, 2, 255]) `shouldReturn` Right (True, "0102ff")
      call c postNote (BS.pack [1, 2, 255]) `shouldReturn` Right (False, "0102ff")
    it "reads a health report answered 503" $ withToy $ \c ->
      call c health () `shouldReturn` Right (Health False (Just 100) ["the toy is unwell"])
    it "sends addresses split on pipes, and reads a map keyed by them" $ withToy $ \c ->
      call c (balances Main) [Address "mab", Address "mc"]
        `shouldReturn` Right (Map.fromList [(Address "mab", Balance 3000 1), (Address "mc", Balance 2000 1)])
    it "reads text" $ withToy $ \c -> call c height () `shouldReturn` Right 100
    it "reads JSON or hexadecimal, as a parameter chooses" $ withToy $ \c -> do
      call c rawTx (RawTx (BS.pack [0xab]) AsJson) `shouldReturn` Right (Left (TxJson "ab" 250))
      call c rawTx (RawTx (BS.pack [0xab]) AsHex) `shouldReturn` Right (Right "0100ab")
    it "reads null for what is not known" $ withToy $ \c ->
      fmap (.cache) <$> call c dbStats () `shouldReturn` Right (Cache (Just 1073741824) Nothing)
  describe "a failure" $ do
    it "is undecodable when a success does not decode" $
      withServer (\_ -> return (respond 200 "application/json" "{\"id\":")) $ \c ->
        call c bestItem () >>= (`shouldSatisfy` isUndecodable)
    it "is unexpected when the status is neither the endpoint's nor the API's" $
      withServer (\_ -> return (respond 418 "text/plain" "teapot")) $ \c -> do
        r <- call c bestItem ()
        r `shouldSatisfy` isUnexpected
        refusalOf r `shouldBe` Nothing
    it "is a refusal when the status is the API's, with its error" $ do
      let conflict =
            "{\"error\":\"multiple-tx-index\",\
            \\"message\":\"Multiple txs match that index\",\"txids\":[\"a\"]}"
      withServer (\_ -> return (respond 409 "application/json" conflict)) $ \c ->
        call c bestItem () `shouldReturn` Left (Refused status409 (Conflict ["a"]))
    it "is unreachable when nothing listens" $ do
      port <- freePort
      c <- clientOf port
      call c bestItem () >>= (`shouldSatisfy` isUnreachable)
      connect c events () (\_ -> return ()) >>= (`shouldSatisfy` isUnreachable)
    it "is unanswered when the server closes after the request: it may have run it" $
      withRawServer closing $ \port -> do
        c <- clientOf port
        call c bestItem () >>= (`shouldSatisfy` isUnanswered)
    it "is unanswered when the server never answers, once the caller's bound passes" $
      withRawServer silent $ \port -> do
        Client t errs <- clientOf port
        r <- timeout 10000000 (call (Client (withTimeout (Just 200000) t) errs) bestItem ())
        fmap isUnanswered r `shouldBe` Just True
    it "is unreachable, with nothing sent, when the credential cannot be read" $ do
      requests <- newIORef (0 :: Int)
      let answer _ = modifyIORef' requests (+ 1) >> return (respond 200 "application/json" "{}")
          settings = defaultTransportSettings {credential = Just (basicFile "/nonexistent/warpy-cookie")}
      withTcpServer answer $ \port -> do
        Right t <- newTransport settings ("http://127.0.0.1:" <> T.pack (show port) <> "/")
        call (Client t toyErrors) bestItem () >>= (`shouldSatisfy` isUnreachable)
        readIORef requests `shouldReturn` 0
    it "is unwritable, with nothing sent, when a codec refuses a value" $ do
      requests <- newIORef (0 :: Int)
      let answer _ = modifyIORef' requests (+ 1) >> return (respond 200 "application/json" "{}")
      withServer answer $ \c -> do
        call c (balances Main) [Address "ma", Address "tb"]
          `shouldReturn` Left (Unwritable "active" "not an address of this network")
        readIORef requests `shouldReturn` 0
        -- the server counts what it gets: a call that is written reaches it
        _ <- call c bestItem ()
        readIORef requests `shouldReturn` 1
    it "reads an error whose header the API documents" $
      withServer (\_ -> return (respond 503 "application/json" "{\"error\":\"server-busy\"}")) $ \c ->
        call c bestItem () `shouldReturn` Left (Refused status503 Busy)
  describe "a list read one item at a time" $ do
    prop "gives every item, wherever the pieces are cut" $
      forAll numbersOf $ \xs -> forAll (listOf (chooseInt (1, 40))) $ \cuts -> ioProperty $ do
        let answer _ = return (Resp 200 "OK" [("Content-Type", "application/json")] (cutJson xs cuts))
        withServer answer $ \c -> do
          seen <- newIORef []
          r <- callEach c numbers (fromIntegral (length xs)) (\x -> modifyIORef' seen (x :) >> return True)
          got <- reverse <$> readIORef seen
          return (r == Right () && got == xs)
    it "stops when the function says so" $ do
      let xs = [Number k (k * k) | k <- [0 .. 99]]
          answer _ = return (Resp 200 "OK" [("Content-Type", "application/json")] (cutJson xs (repeat 7)))
      withServer answer $ \c -> do
        seen <- newIORef (0 :: Int)
        r <- callEach c numbers 100 (\_ -> atomicModifyIORef' seen (\n -> (n + 1, n + 1 < 10)))
        r `shouldBe` Right ()
        readIORef seen `shouldReturn` 10
    it "is undecodable when the list is cut short" $ do
      let answer _ = return (Resp 200 "OK" [("Content-Type", "application/json")] ["[{\"n\":1,\"square\":1},{\"n\""])
      withServer answer $ \c -> callEach c numbers 2 (\_ -> return True) >>= (`shouldSatisfy` isUndecodable)
  describe "a stream of JSON lines read one value at a time" $ do
    let ndjson = [("Content-Type", "application/x-ndjson")]
    prop "gives every value, wherever the pieces are cut" $
      forAll numbersOf $ \xs -> forAll (listOf (chooseInt (1, 40))) $ \cuts -> ioProperty $ do
        withServer (\_ -> return (Resp 200 "OK" ndjson (cutLines xs cuts))) $ \c -> do
          seen <- newIORef []
          r <- callEach c ticks () (\x -> modifyIORef' seen (x :) >> return True)
          got <- reverse <$> readIORef seen
          return (r == Right () && got == xs)
    it "stops when the function says so, as a client of a stream without end does" $ do
      let xs = [Number k (k * k) | k <- [0 .. 999]]
      withServer (\_ -> return (Resp 200 "OK" ndjson (cutLines xs (repeat 5)))) $ \c -> do
        seen <- newIORef (0 :: Int)
        callEach c ticks () (\_ -> atomicModifyIORef' seen (\n -> (n + 1, n + 1 < 10))) `shouldReturn` Right ()
        readIORef seen `shouldReturn` 10
    it "skips white lines, and reads a last line without its newline" $
      let pieces = ["\n{\"n\":1,\"square\":1}\r\n  \n{\"n\":2,", "\"square\":4}"]
       in withServer (\_ -> return (Resp 200 "OK" ndjson pieces)) $ \c ->
            call c ticks () `shouldReturn` Right [Number 1 1, Number 2 4]
    it "is undecodable at a line that is not a value" $
      withServer (\_ -> return (Resp 200 "OK" ndjson ["{\"n\":1,\"square\":1}\n{\"n\"\n"])) $ \c ->
        callEach c ticks () (\_ -> return True) >>= (`shouldSatisfy` isUndecodable)
    it "reads an error of the API whole" $
      withServer (\_ -> return (respond 503 "application/json" "{\"error\":\"server-busy\"}")) $ \c ->
        callEach c ticks () (\_ -> return True) `shouldReturn` Left (Refused status503 Busy)
  describe "a WebSocket" $ do
    it "goes over TLS for a base URL of https, and is unreachable when TLS is not made" $
      -- a server that closes at once: the handshake of TLS fails, before
      -- any request of WebSocket is sent
      withRawServer (\_ -> return ()) $ \port -> do
        Right c <- newClient toyErrors defaultTransportSettings ("https://127.0.0.1:" <> T.pack (show port) <> "/")
        r <- timeout 10000000 (connect c events () (\_ -> return ()))
        fmap isUnreachable r `shouldBe` Just True
    it "talks in typed messages each way, on the endpoint's path" $ do
      let server p conn = do
            let ch = channelOf eventJson subscribeJson conn
            ch.receive >>= \case
              Message (Subscribe ts) -> do
                mapM_ (\(i, t) -> ch.send (Event (TE.decodeUtf8 p <> ":" <> t) i)) (zip [1 ..] ts)
                ch.close 1000 "done"
              _ -> ch.close 1008 "not a subscription"
      withSocketServer server $ \port -> do
        c <- clientOf port
        r <- connect c events () $ \ch -> do
          ch.send (Subscribe ["a", "b"])
          sequence [ch.receive, ch.receive, ch.receive]
        r `shouldBe` Right [Message (Event "/events:a" 1), Message (Event "/events:b" 2), Closed 1000 "done"]
    it "lets the caller's timeout end it, not as a failure" $ do
      -- a server that says nothing: the action waits for a message
      withSocketServer (\_ conn -> void (WS.receiveDataMessage conn)) $ \port -> do
        c <- clientOf port
        timeout 200000 (connect c events () (\ch -> ch.receive)) >>= (`shouldSatisfy` null)
    it "gives a message that does not decode as garbled" $ do
      let server _ conn = WS.sendTextData conn ("{\"topic\":" :: Text) >> WS.sendClose conn ("" :: Text)
      withSocketServer server $ \port -> do
        c <- clientOf port
        r <- connect c events () (\ch -> ch.receive)
        r `shouldSatisfy` \case
          Right (Garbled _) -> True
          _ -> False
  describe "the transport" $ do
    it "carries calls over a Unix socket" $ do
      handlers <- toyHandlers
      withUnixServer (endpoints toyErrors handlers) $ \file -> do
        Right t <- unixTransport defaultTransportSettings file "http://localhost/"
        call (Client t toyErrors) height () `shouldReturn` Right 100
    it "waits for room when the listener's queue is full, as a blocking socket does" $ do
      handlers <- toyHandlers
      withBusyUnixServer (endpoints toyErrors handlers) $ \file accepting -> do
        Right t <- unixTransport defaultTransportSettings file "http://localhost/"
        calls <- replicateM 8 (async (call (Client t toyErrors) height ()))
        (do
            -- every call has tried to connect: it gave up, or it waits
            settled calls
            gaveUp <- mapM poll calls
            [show r | Just r <- gaveUp] `shouldBe` []
            accepting
            mapM wait calls `shouldReturn` replicate 8 (Right 100))
          `finally` mapM_ cancel calls
    it "ends a wait for room when the caller's bound passes" $ do
      handlers <- toyHandlers
      withBusyUnixServer (endpoints toyErrors handlers) $ \file _ -> do
        Right t <- unixTransport defaultTransportSettings file "http://localhost/"
        r <- timeout 10000000 (call (Client (withTimeout (Just 200000) t) toyErrors) height ())
        -- the bound ended it, not a refusal of the connection
        r `shouldSatisfy` \case
          Just (Left (Unreachable why)) -> "longer than the bound" `T.isInfixOf` why
          _ -> False
    it "ends a wait for room when the caller cancels the call" $ do
      handlers <- toyHandlers
      withBusyUnixServer (endpoints toyErrors handlers) $ \file _ -> do
        Right t <- unixTransport defaultTransportSettings file "http://localhost/"
        waiting <- async (call (Client t toyErrors) height ())
        settled [waiting]
        poll waiting >>= (`shouldSatisfy` null)
        timeout 10000000 (cancel waiting) `shouldReturn` Just ()
    it "sends a bearer token, and never shows it" $ do
      seen <- newIORef Nothing
      let answer req = do
            modifyIORef' seen (const (lookup "Authorization" req.headers))
            return (respond 200 "text/plain; charset=utf-8" "100")
          settings = defaultTransportSettings {credential = Just (Bearer "s3cret")}
      withTcpServer answer $ \port -> do
        Right t <- newTransport settings ("http://127.0.0.1:" <> T.pack (show port) <> "/")
        call (Client t toyErrors) height () `shouldReturn` Right 100
        readIORef seen `shouldReturn` Just "Bearer s3cret"
        show settings `shouldNotSatisfy` T.isInfixOf "s3cret" . T.pack
    it "refuses authorities that cannot be read, or a file that holds none" $ do
      tmp <- getTemporaryDirectory
      let empty = tmp <> "/warpy-test-no-authority.pem"
      writeFile empty "not a certificate\n"
      missing <- newTransport defaultTransportSettings {authorities = Just "/nonexistent/ca.pem"} "https://x/"
      none <- newTransport defaultTransportSettings {authorities = Just empty} "https://x/"
      removeFile empty
      map (either (const True) (const False)) [missing, none] `shouldBe` [True, True]
    it "sends requests under the path of the base URL" $ do
      seen <- newIORef ""
      let answer req = modifyIORef' seen (const req.target) >> return (respond 200 "text/plain; charset=utf-8" "1")
      withTcpServer answer $ \port -> do
        Right c <- newClient toyErrors defaultTransportSettings ("http://127.0.0.1:" <> T.pack (show port) <> "/api/")
        call c height () `shouldReturn` Right 1
        readIORef seen `shouldReturn` "/api/compat/q/getblockcount"
  describe "proxies from the environment" $ do
    -- a proxy of the tests: a script that answers what reaches it, and
    -- keeps the request, whose target names the server it was meant for
    let viaProxy vars url settings act = do
          proxy <- newScript [Reply (respond 200 "text/plain; charset=utf-8" "100")]
          withScriptServer proxy $ \proxyPort -> do
            let at = "http://127.0.0.1:" <> show proxyPort
            made <- withProxyEnv [(n, if v == "PROXY" then at else v) | (n, v) <- vars] (url >>= newTransport settings)
            t <- either (fail . T.unpack) return made
            r <- act t
            (r,) <$> proxy.received
        bearer = defaultTransportSettings {credential = Just (Bearer "s3cret")}
    it "sends a call to a loopback address through http_proxy, its credential included" $ do
      direct <- newScript [Reply (respond 200 "text/plain; charset=utf-8" "1")]
      withScriptServer direct $ \port -> do
        let url = "http://127.0.0.1:" <> T.pack (show port) <> "/"
        (r, seen) <- viaProxy [("http_proxy", "PROXY")] (return url) bearer $ \t -> call (Client t toyErrors) height ()
        r `shouldBe` Right 100
        [(q.target, lookup "Authorization" q.headers) | q <- seen]
          `shouldBe` [(TE.encodeUtf8 url <> "compat/q/getblockcount", Just "Bearer s3cret")]
        length <$> direct.received `shouldReturn` 0
    it "sends a call to another host through http_proxy" $ do
      (r, seen) <-
        viaProxy [("http_proxy", "PROXY")] (return "http://warpy.invalid/") bearer $ \t ->
          call (Client t toyErrors) height ()
      r `shouldBe` Right 100
      map (.target) seen `shouldBe` ["http://warpy.invalid/compat/q/getblockcount"]
    it "sends a call straight to a host that no_proxy names" $ do
      direct <- newScript [Reply (respond 200 "text/plain; charset=utf-8" "1")]
      withScriptServer direct $ \port -> do
        let url = "http://127.0.0.1:" <> T.pack (show port) <> "/"
        (r, seen) <-
          viaProxy [("http_proxy", "PROXY"), ("no_proxy", "localhost,127.0.0.1")] (return url) bearer $ \t ->
            call (Client t toyErrors) height ()
        r `shouldBe` Right 1
        seen `shouldSatisfy` null
    it "reads the proxy when the transport is made, not at each call" $ do
      direct <- newScript [Reply (respond 200 "text/plain; charset=utf-8" "1")]
      withScriptServer direct $ \port -> do
        let url = "http://127.0.0.1:" <> T.pack (show port) <> "/"
        Right t <- withProxyEnv [] (newTransport bearer url)
        (r, seen) <- viaProxy [("http_proxy", "PROXY")] (return url) bearer $ \_ -> call (Client t toyErrors) height ()
        r `shouldBe` Right 1
        seen `shouldSatisfy` null
    it "sends a call of a Unix socket to the socket, not the proxy, but in the form for a proxy" $ do
      proxy <- newScript []
      withScriptServer proxy $ \proxyPort -> do
        handlers <- toyHandlers
        seen <- newIORef []
        let recording q = modifyIORef' seen (q.target :) >> endpoints toyErrors handlers q
        withUnixServer recording $ \file -> do
          let at = "http://127.0.0.1:" <> show proxyPort
          Right t <-
            withProxyEnv [("http_proxy", at)] (unixTransport defaultTransportSettings file "http://localhost/")
          -- the target is the whole URL, which a server must take (RFC
          -- 9112, section 3.2.2) and the toy server does not: a 404
          call (Client t toyErrors) height () `shouldReturn` Left (Refused status404 NotFound)
          readIORef seen `shouldReturn` ["http://localhost/compat/q/getblockcount"]
          length <$> proxy.received `shouldReturn` 0
    it "does not reach an https server when https_proxy is set" $ do
      server <- newScript [Reply (respond 200 "text/plain; charset=utf-8" "1")]
      withTlsServer server $ \port -> do
        let url = "https://localhost:" <> T.pack (show port) <> "/"
            trusting = defaultTransportSettings {authorities = Just "test/data/test-ca.pem"}
        (r, seen) <-
          viaProxy [("https_proxy", "PROXY")] (return url) trusting $ \t -> call (Client t toyErrors) height ()
        -- http-client would tunnel through the proxy with a manager that
        -- warpy's transports do not give it: nothing is sent
        r `shouldBe` Left (Unreachable "TLS is not supported")
        seen `shouldSatisfy` null
        length <$> server.received `shouldReturn` 0
  where
    freePort = bracket (S.socket S.AF_INET S.Stream S.defaultProtocol) S.close $ \sock -> do
      S.bind sock (S.SockAddrInet 0 (S.tupleToHostAddress (127, 0, 0, 1)))
      fromIntegral <$> S.socketPort sock
