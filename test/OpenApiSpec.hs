module OpenApiSpec (spec) where

import Control.Monad ((<=<))
import Data.Aeson qualified as A
import Data.Aeson.Encoding qualified as E
import Data.Aeson.Key qualified as K
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString.Lazy qualified as L
import Data.List (sort)
import Data.Maybe (isJust)
import Data.Text qualified as T
import Data.Yaml qualified as Y
import System.Directory (findExecutable, getTemporaryDirectory, removeFile)
import System.Exit (ExitCode (..))
import System.Process (readProcessWithExitCode)
import Test.Hspec
import Toy
import Warpy
import Warpy.Tree (Tree, toJsonBytes)

-- | The toy API's file, as a JSON value.
toyFile :: Either [T.Text] A.Value
toyFile = valueOf <$> openApi toyInfo toyErrors (describedApi Main)

-- | A test of the toy API's file.
withFile :: (A.Value -> Expectation) -> Expectation
withFile act = either (expectationFailure . T.unpack . T.unlines) act toyFile

-- | The aeson value of a tree: what its JSON reads as, which forgets the
-- order of the keys.
valueOf :: Tree -> A.Value
valueOf = either (error . ("valueOf: " <>)) id . A.eitherDecode . toJsonBytes

-- | A test of the toy API's file, as warpy writes it.
withTree :: (Tree -> Expectation) -> Expectation
withTree act =
  either (expectationFailure . T.unpack . T.unlines) act (openApi toyInfo toyErrors (describedApi Main))

-- | The value at a path of keys.
at :: [T.Text] -> A.Value -> Maybe A.Value
at [] v = Just v
at (k : ks) (A.Object o) = KM.lookup (K.fromText k) o >>= at ks
at _ _ = Nothing

-- | Every error of the toy API.
everyError :: [ToyError]
everyError = [NotFound, UserError "x", ServerError, TooLarge, Conflict ["a"], WrongMethod ["GET"], Busy]

-- | The text of a JSON string, or nothing.
asText :: A.Value -> T.Text
asText = \case
  A.String t -> t
  _ -> ""

-- | The keys of an object, in order.
keysAt :: A.Value -> Maybe [T.Text]
keysAt = \case
  A.Object o -> Just (map K.toText (KM.keys o))
  _ -> Nothing

-- | The items of an array.
arrayAt :: A.Value -> Maybe [A.Value]
arrayAt = \case
  A.Array xs -> Just (foldr (:) [] xs)
  _ -> Nothing

spec :: Spec
spec = describe "the OpenAPI file" $ do
  it "is written for the whole toy API" $
    either (Left . T.unlines) (const (Right ())) toyFile `shouldBe` Right ()
  it "has an operation for each endpoint, and a second for a POST with a form" $ withFile $ \v -> do
    at ["openapi"] v `shouldBe` Just (A.String "3.1.1")
    map (\p -> isJust (at ("paths" : p) v)) [["/item/{id}", "get"], ["/item/best", "get"], ["/items", "get"]]
      `shouldBe` [True, True, True]
    at ["paths", "/items", "post", "requestBody", "content", "application/x-www-form-urlencoded"] v
      `shouldSatisfy` isJust
  it "gives a POST its own name and words when the endpoint gives them" $ withFile $ \v -> do
    let op m = at ["paths", "/compat/balance", m] v
    (op "post" >>= at ["operationId"]) `shouldBe` Just (A.String "postBalances")
    (op "post" >>= at ["summary"]) `shouldBe` Just (A.String "Balances of many addresses")
    (op "post" >>= at ["description"]) `shouldBe` Just (A.String "As the GET, with the addresses in a form.")
    (op "get" >>= at ["summary"]) `shouldBe` Just (A.String "Balances of addresses")
    -- and the name made of the GET's otherwise
    at ["paths", "/items", "post", "operationId"] v `shouldBe` Just (A.String "get_items_post")
  it "shows a stream of JSON lines with the schema of one line and examples of lines" $ withFile $ \v -> do
    let media = at ["paths", "/ticks", "get", "responses", "200", "content", "application/x-ndjson"] v
    (media >>= at ["schema", "$ref"]) `shouldBe` Just (A.String "#/components/schemas/Number")
    (media >>= at ["example"])
      `shouldBe` Just (A.String "{\"n\":1,\"square\":1}\n{\"n\":2,\"square\":4}\n")
  it "checks the examples of a stream of lines line by line" $ do
    let wrong =
          exampleAnswers [InHand [Number 1 1]] $
            get "Wrong" (segment "wrong") (jsonLines (Json "Number" string numberJson.encode numberJson.decode []))
    examplesConform toyErrors [document wrong] `shouldSatisfy` (not . null)
    examplesConform toyErrors [document ticks] `shouldBe` []
  it "refuses two schemas of one name, rather than keep one of them" $ do
    let one = get "One" (segment "one") (json numberJson)
        another = Json "Number" (described "Another" numberJson.schema) numberJson.encode numberJson.decode []
        other = get "Other" (segment "other") (json another)
        again = get "Again" (segment "again") (json numberJson)
    openApi toyInfo toyErrors [document one, document other] `shouldSatisfy` \case
      Left ps -> "two schemas are named Number" `elem` ps
      Right _ -> False
    -- the same schema twice is one schema
    openApi toyInfo toyErrors [document one, document again] `shouldSatisfy` either (const False) (const True)
  it "documents an alias at its own path, under its own names" $ do
    let rename s = if s == "balance" then "wallet" else s
        alias = aliasAt "getWallet" rename (balances Main)
    case openApi toyInfo toyErrors [document (balances Main), document alias] of
      Left ps -> expectationFailure (T.unpack (T.unlines ps))
      Right tree -> do
        let v = valueOf tree
        at ["paths", "/compat/wallet", "get", "operationId"] v `shouldBe` Just "getWallet"
        at ["paths", "/compat/wallet", "post", "operationId"] v `shouldBe` Just "getWallet_post"
        at ["paths", "/compat/balance", "get", "operationId"] v `shouldSatisfy` isJust
  it "shows the defaults of parameters, typed as their schemas" $ withFile $ \v -> do
    let params = at ["paths", "/items", "get", "parameters"] v
        limitDefault = case params of
          Just (A.Array ps) ->
            [d | p <- foldr (:) [] ps, at ["name"] p == Just "limit", Just d <- [at ["schema", "default"] p]]
          _ -> []
    limitDefault `shouldBe` [A.Number 100]
  it "lists both statuses of the health report, and its header" $ withFile $ \v -> do
    at ["paths", "/health", "get", "responses", "503", "headers", "Retry-After"] v `shouldSatisfy` isJust
    at ["paths", "/health", "get", "responses", "200"] v `shouldSatisfy` isJust
  it "lists both forms of an answer that a parameter chooses" $ withFile $ \v -> do
    let content = at ["paths", "/compat/rawtx/{txid}", "get", "responses", "200", "content"] v
    (at ["application/json"] =<< content, at ["text/plain; charset=utf-8"] =<< content)
      `shouldSatisfy` \(a, b) -> isJust a && isJust b
  it "describes the WebSocket in an extension of its path" $ withFile $ \v -> do
    at ["paths", "/events", "x-warpy-websocket", "serverMessages"] v `shouldSatisfy` isJust
  it "says what the API is, who answers for it, and the tags in their order" $ withFile $ \v -> do
    at ["info", "contact", "name"] v `shouldBe` Just "Toy maker"
    at ["info", "license"] v `shouldBe` Just (A.object [("name", "MIT")])
    (map (at ["name"]) <$> (arrayAt =<< at ["tags"] v)) `shouldBe` Just [Just "Items", Just "Network"]
  it "puts each named schema once in the components" $ withFile $ \v -> do
    map (\n -> isJust (at ["components", "schemas", n] v)) ["Item", "Error", "Health", "DbStats", "Balance"]
      `shouldBe` replicate 5 True
  describe "examples" $ do
    it "shows an endpoint's answer as its response writes it" $ withFile $ \v -> do
      let item =
            A.object
              [("id", A.Number 7), ("name", "lamp"), ("tags", A.toJSON ["light" :: T.Text]), ("price", A.Number 1200)]
          content = at ["paths", "/item/{id}", "get", "responses", "200", "content", "application/json"] v
      (at ["example"] =<< content) `shouldBe` Just item
    it "shows each example under the status it is answered with" $ withFile $ \v -> do
      let okAt st = at ["paths", "/health", "get", "responses", st, "content", "application/json", "example"] v
          okOf = (=<<) (at ["ok"])
      (okOf (okAt "200"), okOf (okAt "503")) `shouldBe` (Just (A.Bool True), Just (A.Bool False))
    it "shows the body of an example request as the client renders it" $ withFile $ \v ->
      at ["paths", "/notes", "post", "requestBody", "content", "text/plain", "example"] v
        `shouldBe` Just "0102ff"
    it "shows the one example of a parameter in its schema, and none where none is given" $ withFile $ \v -> do
      let params = arrayAt =<< at ["paths", "/item/{id}", "get", "parameters"] v
      (map (at ["schema", "example"]) <$> params) `shouldBe` Just [Just "7", Nothing]
      -- no choice of one example, which Swagger UI would show as a list
      (map (at ["examples"]) <$> params) `shouldBe` Just [Nothing, Nothing]
    it "shows an example of a parameter only if its codec reads it back, and not the schema's own" $ do
      let picky =
            Codec
              "Word"
              (withExamples ["in the schema"] string)
              (\t -> if t == "ok" then Right t else Left "no")
              id
              (const Nothing)
              ["ok", "bad"]
          e = get "A word" (segment "word" *> required "w" picky id) (text textCodec)
          param =
            at ["paths", "/word", "get", "parameters"]
              =<< either
                (const Nothing)
                (Just . valueOf)
                (openApi toyInfo toyErrors [document e])
      (map (at ["schema", "example"]) <$> (arrayAt =<< param)) `shouldBe` Just [Just "ok"]
      (map (at ["schema", "examples"]) <$> (arrayAt =<< param)) `shouldBe` Just [Nothing]
    it "shows several examples of a parameter as a choice named by their values" $ do
      let long = T.replicate 50 "a"
          words' = withCodecExamples ["one", long] textCodec
          e = get "A word" (segment "word" *> required "w" words' id) (text textCodec)
          param =
            at ["paths", "/word", "get", "parameters"]
              =<< either
                (const Nothing)
                (Just . valueOf)
                (openApi toyInfo toyErrors [document e])
      (map (fmap sort . keysAt <=< at ["examples"]) <$> (arrayAt =<< param))
        `shouldBe` Just [Just [T.replicate 39 "a" <> "\x2026", "one"]]
      (map (at ["schema", "example"]) <$> (arrayAt =<< param)) `shouldBe` Just [Nothing]
      [r.query | t <- trialRequests [document e], Right r <- [t.request]] `shouldBe` [[("w", "one")]]
    it "shows an example of a list in one parameter as an array of its items" $ withFile $ \v -> do
      let params = arrayAt =<< at ["paths", "/compat/balance", "get", "parameters"] v
      (map (at ["schema", "example"]) <$> params) `shouldBe` Just [Just (A.toJSON ["mabc" :: T.Text])]
    it "shows an empty example for a body of text that has none, which Swagger UI leaves blank" $ do
      let e = post "A note" (segment "note" *> body (textBody "text/plain" 100 hex) id) (text textCodec)
          content =
            at ["paths", "/note", "post", "requestBody", "content", "text/plain"]
              =<< either (const Nothing) (Just . valueOf) (openApi toyInfo toyErrors [document e])
      (at ["example"] =<< content) `shouldBe` Just ""
    it "lists in the form of a POST the fields with an example or required, and names the others" $ withFile $ \v -> do
      let items = at ["paths", "/items", "post", "requestBody"] v
          balance = at ["paths", "/compat/balance", "post", "requestBody"] v
          form = ["content", "application/x-www-form-urlencoded", "schema"]
      (keysAt =<< at (form <> ["properties"]) =<< items) `shouldBe` Just ["limit", "tags"]
      (at ["description"] =<< items)
        `shouldSatisfy` maybe False (\d -> all (`T.isInfixOf` asText d) ["`order`", "`offset`"])
      (at (form <> ["properties", "active", "examples"]) =<< balance) `shouldBe` Just (A.toJSON [["mabc" :: T.Text]])
      (at (form <> ["required"]) =<< balance) `shouldBe` Just (A.toJSON ["active" :: T.Text])
    it "says what an error means for one endpoint, with its body" $ withFile $ \v -> do
      let notFound = at ["paths", "/item/{id}", "get", "responses", "404"] v
      (at ["description"] =<< notFound) `shouldBe` Just "No item has this number."
      (at ["content", "application/json", "example", "error"] =<< notFound)
        `shouldBe` Just "not-found-or-invalid-arg"
    it "documents the header of an error once, where the API's errors describe it" $ withFile $ \v -> do
      let busy = at ["paths", "/items", "get", "responses", "503"] v
      (at ["headers", "Retry-After", "schema", "type"] =<< busy) `shouldBe` Just "integer"
      (at ["content", "application/json", "example", "error"] =<< busy)
        `shouldBe` Just "server-busy"
      let errorHeaders e = let (_, hs, _) = errorAnswer toyErrors e in hs
      errorHeaders Busy `shouldBe` [("Retry-After", "1")]
      errorHeaders NotFound `shouldBe` []
    it "documents the headers of every error at its status" $
      concatMap (undocumentedHeaders toyErrors) everyError `shouldBe` []
    it "all conform to their schemas" $
      examplesConform toyErrors (describedApi Main) `shouldBe` []
    it "find a schema that refuses what the encoder writes" $ do
      let wrong = jsonOf "Wrong" integer (\() -> E.text "not a number") (\_ -> return ())
          e = exampleAnswers [()] (get "Wrong" (segment "wrong") (json wrong))
      examplesConform toyErrors [document e] `shouldSatisfy` (not . null)
  describe "the format of integers" $ do
    it "is written when the bounds are exactly a format's" $ do
      integerFormat (Just (-(2 ^ (63 :: Int)))) (Just (2 ^ (63 :: Int) - 1)) `shouldBe` Just "int64"
      integerFormat (Just 0) (Just 4294967295) `shouldBe` Just "uint32"
      integerFormat (Just (-128)) (Just 127) `shouldBe` Just "int8"
    it "is not written when they are not" $ do
      integerFormat (Just 0) (Just 100) `shouldBe` Nothing
      integerFormat (Just 0) Nothing `shouldBe` Nothing
    it "shows on a parameter of a bounded codec" $ withFile $ \v -> do
      let params = arrayAt =<< at ["paths", "/items", "get", "parameters"] v
          offset = [p | Just ps <- [params], p <- ps, at ["name"] p == Just "offset"]
      map (at ["schema", "format"]) offset `shouldBe` [Just "uint32"]
  it "has every type documented" $
    undocumentedTypes (describedApi Main) `shouldBe` []
  it "is JSON that reads back as the tree, its keys in the order written" $ withTree $ \tree -> do
    A.eitherDecode (openApiJson tree) `shouldBe` Right (valueOf tree)
    openApiJson tree `shouldSatisfy` L.isPrefixOf "{\"openapi\":\"3.1.1\",\"info\":{\"title\":"
  it "reads the same as YAML" $ withTree $ \tree -> do
    either (Left . show) Right (Y.decodeEither' (L.toStrict (openApiYaml tree))) `shouldBe` Right (valueOf tree)
  it "refuses two operations with one name" $ do
    let twice = [document height, document (operation "get_compat_q_getblockcount" health)]
    openApi toyInfo toyErrors twice `shouldSatisfy` either (const True) (const False)
  it "validates against the official schemas of OpenAPI 3.1" $ do
    python <- findExecutable "python3"
    case python of
      Nothing -> pendingWith "python3 is not installed"
      Just py -> do
        (code, _, _) <- readProcessWithExitCode py ["-I", "-c", "import jsonschema, referencing"] ""
        if code /= ExitSuccess
          then pendingWith "the Python package jsonschema is not installed"
          else withTree $ \tree -> do
            tmp <- getTemporaryDirectory
            let file = tmp <> "/warpy-openapi-spec.json"
            L.writeFile file (openApiJson tree)
            (result, _, problems) <- readProcessWithExitCode py ["-I", "scripts/validate-openapi.py", file] ""
            removeFile file
            (result, problems) `shouldBe` (ExitSuccess, "")
