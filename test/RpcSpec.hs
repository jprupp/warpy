module RpcSpec (spec) where

import Data.Aeson (Value (..), (.=))
import Data.Aeson qualified as A
import Data.Aeson.Encoding qualified as E
import Data.Aeson.KeyMap qualified as KM
import Data.Text (Text)
import Data.Text qualified as T
import Network.HTTP.Types (status200, status401, status403, status404, status500)
import Network.Wai qualified as Wai
import Network.Wai.Handler.Warp qualified as Warp
import Test.Hspec
import Test.Hspec.QuickCheck (prop)
import Warpy
import Warpy.Rpc

-- | An integer in JSON.
intJson :: Json Int
intJson = jsonOf "Int" integer E.int A.parseJSON

-- | Text in JSON.
textJson :: Json Text
textJson = jsonOf "Text" string E.text A.parseJSON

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
-- with an empty body for a batch that holds a method it does not allow.
toyNode :: Wai.Application
toyNode req respond
  | lookup "Authorization" (Wai.requestHeaders req) /= Just "Basic dXNlcjpwYXNz" =
      respond (Wai.responseLBS status401 [] "")
  | otherwise = do
      request <- Wai.strictRequestBody req
      respond $ case A.decode request of
        Just (Array calls)
          | any ((== Just "forbidden") . methodOf) calls -> Wai.responseLBS status403 [] ""
          | otherwise -> answerWith status200 (A.toJSON (reverse [snd (answer c) | c <- foldr (:) [] calls]))
        Just c -> let (st, a) = answer c in answerWith st a
        Nothing -> answerWith status500 (A.object ["result" .= Null, "error" .= errorObject (-32700) "Parse error"])
  where
    answerWith st v = Wai.responseLBS st [("Content-Type", "application/json")] (A.encode v)
    methodOf = \case
      Object o -> KM.lookup "method" o
      _ -> Nothing
    answer c@(Object o) = case (methodOf c, KM.lookup "params" o) of
      (Just "add", Just (Array ps)) -> case foldr (:) [] ps of
        [Number a] -> ok (Number a)
        [Number a, Number b] -> ok (Number (a + b))
        _ -> failed status500 (-1) "bad params"
      (Just "echo", Just (Array ps)) | [t] <- foldr (:) [] ps -> ok t
      (Just "loading", _) -> failed status500 (-28) "Loading block index..."
      _ -> failed status404 (-32601) "Method not found"
      where
        idOf = maybe Null id (KM.lookup "id" o)
        ok r = (status200, A.object ["result" .= r, "error" .= Null, "id" .= idOf])
        failed st code m = (st, A.object ["result" .= Null, "error" .= errorObject code m, "id" .= idOf])
    answer _ = (status500, Null)
    errorObject :: Int -> Text -> Value
    errorObject code m = A.object ["code" .= code, "message" .= m]

-- | A client of the toy node with credentials, or with none.
withNode :: Maybe Credential -> (RpcClient -> IO a) -> IO a
withNode cred act =
  Warp.testWithApplication (return toyNode) $ \port -> do
    let settings = defaultTransportSettings {connectionPerCall = True, credential = cred}
    t <- newTransport settings ("http://127.0.0.1:" <> T.pack (show port) <> "/")
    either (fail . T.unpack) (\tr -> act (RpcClient tr JsonRpc10)) t

userPass :: Maybe Credential
userPass = Just (Basic "user" "pass")

spec :: Spec
spec = describe "JSON-RPC" $ do
  describe "the law: what the client writes, a server reads back" $ do
    prop "add" $ \a b -> paramsRoundTrip add (a, b) == Right ()
    prop "echo" $ \t -> paramsRoundTrip echo (T.pack t) == Right ()
  it "calls a method, leaving a trailing optional parameter out" $ withNode userPass $ \c -> do
    rpc c add (2, Just 3) `shouldReturn` Right 5
    rpc c add (2, Nothing) `shouldReturn` Right 2
  it "gives the error object under 500 and 404" $ withNode userPass $ \c -> do
    rpc c loading () `shouldReturn` Left (RpcFailed (RpcError (-28) "Loading block index..." Nothing))
    rpc c (method "nope" "" (pure ()) intJson) ()
      `shouldReturn` Left (RpcFailed (RpcError (-32601) "Method not found" Nothing))
  it "tells a refusal without a body from an error" $ withNode Nothing $ \c ->
    rpc c echo "x" `shouldReturn` Left (RpcRefused status401)
  it "runs a batch, each call with its own answer, in whatever order they come" $ withNode userPass $ \c -> do
    r <- runBatch c ((,,) <$> one add (1, Just 1) <*> one echo "hi" <*> one loading ())
    r `shouldBe` Right (Right 2, Right "hi", Left (RpcError (-28) "Loading block index..." Nothing))
  it "gives one failure for a batch that the server refuses whole" $ withNode userPass $ \c -> do
    r <- runBatch c ((,) <$> one echo "a" <*> one (method "forbidden" "" (pure ()) intJson) ())
    r `shouldBe` Left (RpcRefused status403)
  it "shows no credentials" $
    show (defaultTransportSettings {credential = userPass}) `shouldSatisfy` \t ->
      "<hidden>" `T.isInfixOf` T.pack t && not ("pass" `T.isInfixOf` T.pack t)
