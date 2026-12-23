module RpcSpec (spec) where

import Control.Exception (bracket, try)
import Control.Monad (void)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as L
import Data.Bytewise.Json (Value (..), (.=))
import Data.Bytewise.Json qualified as A
import Data.Bytewise.Json.KeyMap qualified as KM
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.Text (Text)
import Data.Text qualified as T
import Network.HTTP.Types (status401, status403)
import Network.Socket qualified as S
import Network.Socket.ByteString qualified as SB
import System.Directory (getTemporaryDirectory, removeFile)
import Test.Hspec
import Test.Hspec.QuickCheck (prop)
import TestServer
import Warpy
import Warpy.Rpc

-- | An integer in JSON.
intJson :: Json Int
intJson = jsonOf "Int" integer A.int A.parseJSON

-- | Text in JSON.
textJson :: Json Text
textJson = jsonOf "Text" string A.text A.parseJSON

-- | @add a [b]@: two parameters, the second optional.
add :: Method (Int, Maybe Int) Int
add = method "add" "The sum" ((,) <$> param "a" intJson fst <*> optionalParam "b" intJson snd) intJson

-- | @echo text@.
echo :: Method Text Text
echo = method "echo" "The same text" (param "text" textJson id) textJson

-- | @loading@: always the error of a node that warms up.
loading :: Method () Value
loading = method "loading" "Never ready" (pure ()) (jsonOf "Any" anything A.toEncoding A.parseJSON)

-- | A toy server of JSON-RPC, in the manners of the nodes: an error object
-- under 500 or 404, 401 with an empty body without the password, and 403
-- with a sentence for a batch that holds a method it does not allow.
toyNode :: Req -> IO Resp
toyNode = toyNodeOf (return "Basic dXNlcjpwYXNz")

-- | The toy node, with the value of @Authorization@ that it takes now: a
-- node that started again takes a new cookie.
toyNodeOf :: IO BS.ByteString -> Req -> IO Resp
toyNodeOf expected req = do
  wanted <- expected
  return $ if lookup "Authorization" req.headers /= Just wanted then respond 401 "" "" else answering
  where
    answering =
      case A.decodeStrict req.body of
        Just (Array calls)
          | any ((== Just "forbidden") . methodOf) calls ->
              respond 403 "text/plain" "the method forbidden is not allowed"
          | otherwise -> answerWith 200 (A.list id (reverse [snd (answer c) | c <- foldr (:) [] calls]))
        Just c -> let (st, a) = answer c in answerWith st a
        Nothing -> answerWith 500 (A.pairs ("result" .= Null <> A.pair "error" (errorObject (-32700) "Parse error")))
    answerWith st v = respond st "application/json" (L.toStrict (A.encodingToLazyByteString v))
    methodOf = \case
      Object o -> KM.lookup "method" o
      _ -> Nothing
    answer :: Value -> (Int, A.Encoding)
    answer c@(Object o) = case (methodOf c, KM.lookup "params" o) of
      (Just "add", Just (Array ps)) -> case foldr (:) [] ps of
        [Number a] -> ok (Number a)
        [Number a, Number b] -> ok (Number (a + b))
        _ -> failed 500 (-1) "bad params"
      (Just "echo", Just (Array ps)) | [t] <- foldr (:) [] ps -> ok t
      (Just "loading", _) -> failed 500 (-28) "Loading block index..."
      _ -> failed 404 (-32601) "Method not found"
      where
        idOf = maybe Null id (KM.lookup "id" o)
        ok r = (200, A.pairs ("result" .= r <> "error" .= Null <> "id" .= idOf))
        failed st code m = (st, A.pairs ("result" .= Null <> A.pair "error" (errorObject code m) <> "id" .= idOf))
    answer _ = (500, A.null_)
    errorObject :: Int -> Text -> A.Encoding
    errorObject code m = A.pairs ("code" .= code <> "message" .= m)

-- | A client of the toy node with credentials, or with none.
withNode :: Maybe Credential -> (RpcClient -> IO a) -> IO a
withNode cred act = withTcpServer toyNode (\port -> clientAt cred port >>= act)

-- | A client of a server on a port of the loopback.
clientAt :: Maybe Credential -> Int -> IO RpcClient
clientAt cred port = do
  let settings = defaultTransportSettings {connectionPerCall = True, credential = cred}
  t <- newTransport settings ("http://127.0.0.1:" <> T.pack (show port) <> "/")
  either (fail . T.unpack) (\tr -> return (RpcClient tr JsonRpc10)) t

-- | A port of the loopback where nothing listens.
freePort :: IO Int
freePort = bracket (S.socket S.AF_INET S.Stream S.defaultProtocol) S.close $ \sock -> do
  S.bind sock (S.SockAddrInet 0 (S.tupleToHostAddress (127, 0, 0, 1)))
  fromIntegral <$> S.socketPort sock

-- | Read a connection until the client closes it, and never answer.
silent :: S.Socket -> IO ()
silent conn = SB.recv conn 4096 >>= \b -> if BS.null b then return () else silent conn

-- | Read the start of a request, and close without answering.
closing :: S.Socket -> IO ()
closing conn = void (SB.recv conn 4096)

userPass :: Maybe Credential
userPass = Just (Basic "user" "pass")

spec :: Spec
spec = describe "JSON-RPC" $ do
  describe "the law: what the client writes, a server reads back" $ do
    prop "add" $ \a b -> paramsRoundTrip add (a, b) == Right ()
    prop "echo" $ \t -> paramsRoundTrip echo (T.pack t) == Right ()
    it
      "is broken by a value written as null in an optional parameter, and by a codec that does not read what it writes"
      $ do
        let ofNull = method "null" "" (optionalParam "a" (nullableJson intJson) id) intJson
            ofText =
              method "text" "" (param "a" (jsonOf "Int" integer (A.text . T.pack . show) A.parseJSON) id) intJson
        paramsRoundTrip ofNull (Just (Just 1)) `shouldBe` Right ()
        paramsRoundTrip ofNull Nothing `shouldBe` Right ()
        paramsRoundTrip ofNull (Just Nothing) `shouldBe` Left "what the client writes reads back as Nothing"
        either
          (T.isPrefixOf "what the client writes does not read back: a: ")
          (const False)
          (paramsRoundTrip ofText (1 :: Int))
          `shouldBe` True
  it "calls a method, leaving a trailing optional parameter out" $ withNode userPass $ \c -> do
    rpc c add (2, Just 3) `shouldReturn` Right 5
    rpc c add (2, Nothing) `shouldReturn` Right 2
  it "gives the error object under 500 and 404" $ withNode userPass $ \c -> do
    rpc c loading () `shouldReturn` Left (RpcFailed (RpcError (-28) "Loading block index..." Nothing))
    rpc c (method "nope" "" (pure ()) intJson) ()
      `shouldReturn` Left (RpcFailed (RpcError (-32601) "Method not found" Nothing))
  it "fails an answer over the bound on answers, and none under it" $ do
    let settings n = defaultTransportSettings {connectionPerCall = True, credential = userPass, maxAnswer = n}
        clientOf' n port = do
          t <- newTransport (settings n) ("http://127.0.0.1:" <> T.pack (show port) <> "/")
          either (fail . T.unpack) (\tr -> return (RpcClient tr JsonRpc10)) t
    withTcpServer toyNode $ \port -> do
      small <- clientOf' (Just 10) port
      rpc small echo "x" `shouldReturn` Left (RpcTooLarge 10)
      large <- clientOf' (Just 1000) port
      rpc large echo "x" `shouldReturn` Right "x"
  it "tells a refusal without a body from an error" $ withNode Nothing $ \c ->
    rpc c echo "x" `shouldReturn` Left (RpcRefused status401 "")
  it "runs a batch, each call with its own answer, in whatever order they come" $ withNode userPass $ \c -> do
    r <- runBatch c ((,,) <$> one add (1, Just 1) <*> one echo "hi" <*> one loading ())
    r `shouldBe` Right (Right 2, Right "hi", Left (RpcError (-28) "Loading block index..." Nothing))
  it "gives one failure for a batch that the server refuses whole" $ withNode userPass $ \c -> do
    r <- runBatch c ((,) <$> one echo "a" <*> one (method "forbidden" "" (pure ()) intJson) ())
    r `shouldBe` Left (RpcRefused status403 "the method forbidden is not allowed")
  describe "a node that is not there, or does not answer" $ do
    it "is unreachable when the connection is refused: nothing was sent" $ do
      c <- freePort >>= clientAt userPass
      rpc c echo "x" >>= (`shouldSatisfy` \case Left (RpcUnreachable _) -> True; _ -> False)
    it "has no answer when it closes after the request: the call may have run" $
      withRawServer closing $ \port -> do
        c <- clientAt userPass port
        rpc c echo "x" >>= (`shouldSatisfy` \case Left (RpcNoAnswer _) -> True; _ -> False)
    it "is found by TCP keepalive, which every connection has" $
      withRawServer silent $ \port -> do
        sock <- connectTcp "127.0.0.1" port
        S.getSocketOption sock S.KeepAlive `shouldReturn` 1
        S.close sock
    it "is unreachable for a host with no address" $ do
      sock <- try (connectTcp "no-such-host.invalid" 80)
      either (\(CannotConnect _) -> True) (const False) sock `shouldBe` True
  describe "a credential read at each request" $ do
    it "takes a new cookie, written when the node started again, on the same transport" $ do
      tmp <- getTemporaryDirectory
      let file = tmp <> "/warpy-test-cookie"
          -- Basic of __cookie__:first and of __cookie__:second
          first = "Basic X19jb29raWVfXzpmaXJzdA=="
          second = "Basic X19jb29raWVfXzpzZWNvbmQ="
      expected <- newIORef first
      BS.writeFile file "__cookie__:first"
      withTcpServer (toyNodeOf (readIORef expected)) $ \port -> do
        c <- clientAt (Just (basicFile file)) port
        rpc c echo "a" `shouldReturn` Right "a"
        writeIORef expected second
        BS.writeFile file "__cookie__:second\n"
        rpc c echo "b" `shouldReturn` Right "b"
        removeFile file
        rpc c echo "c" >>= (`shouldSatisfy` \case Left (RpcUnreachable _) -> True; _ -> False)
  it "shows no credentials" $
    show (defaultTransportSettings {credential = userPass}) `shouldSatisfy` \t ->
      "<hidden>" `T.isInfixOf` T.pack t && not ("pass" `T.isInfixOf` T.pack t)
