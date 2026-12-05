module OpenApiSpec (spec) where

import Data.Aeson qualified as A
import Data.Aeson.Key qualified as K
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString.Lazy qualified as L
import Data.Maybe (isJust)
import Data.Text qualified as T
import Data.Yaml qualified as Y
import System.Directory (findExecutable, getTemporaryDirectory, removeFile)
import System.Exit (ExitCode (..))
import System.Process (readProcessWithExitCode)
import Test.Hspec
import Toy
import Warpy
import Warpy.Tree (Tree, toValue)

-- | The toy API's file, as a JSON value.
toyFile :: Either [T.Text] A.Value
toyFile = toValue <$> openApi toyInfo toyErrors.documented (describedApi Main)

-- | A test of the toy API's file.
withFile :: (A.Value -> Expectation) -> Expectation
withFile act = either (expectationFailure . T.unpack . T.unlines) act toyFile

-- | A test of the toy API's file, as warpy writes it.
withTree :: (Tree -> Expectation) -> Expectation
withTree act =
  either (expectationFailure . T.unpack . T.unlines) act (openApi toyInfo toyErrors.documented (describedApi Main))

-- | The value at a path of keys.
at :: [T.Text] -> A.Value -> Maybe A.Value
at [] v = Just v
at (k : ks) (A.Object o) = KM.lookup (K.fromText k) o >>= at ks
at _ _ = Nothing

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
  it "has every type documented" $
    undocumentedTypes (describedApi Main) `shouldBe` []
  it "is JSON that reads back as the tree, its keys in the order written" $ withTree $ \tree -> do
    A.decode (openApiJson tree) `shouldBe` Just (toValue tree)
    openApiJson tree `shouldSatisfy` L.isPrefixOf "{\"openapi\":\"3.1.1\",\"info\":{\"title\":"
  it "reads the same as YAML" $ withTree $ \tree -> do
    either (Left . show) Right (Y.decodeEither' (L.toStrict (openApiYaml tree))) `shouldBe` Right (toValue tree)
  it "refuses two operations with one name" $ do
    let twice = [document height, document (operation "get_compat_q_getblockcount" health)]
    openApi toyInfo [] twice `shouldSatisfy` either (const True) (const False)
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
