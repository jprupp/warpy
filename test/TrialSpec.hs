-- | The trial requests of an API ('trialRequests'): what the page of its
-- reference sends when a reader tries each operation without typing.
--
-- They are held to what Swagger UI really sent for the toy API's file, in
-- @test\/data\/toy-trials.jsonl@, written by @scripts\/swagger-trials.js@
-- (its header says how), and to the toy's own parsers,
-- which is the test that a server runs against its handlers.
module TrialSpec (spec) where

import Data.Aeson ((.:), (.:?))
import Data.Aeson qualified as A
import Data.Aeson.Types qualified as A
import Data.ByteString.Char8 qualified as C
import Data.ByteString.Lazy qualified as L
import Data.CaseInsensitive qualified as CI
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Network.HTTP.Types (decodePathSegments, parseQueryText)
import System.Environment (lookupEnv)
import Test.Hspec
import Toy
import Warpy

-- | A request as the test compares it: blank, with the names of the blank
-- parts, or sent, with its decoded texts, so that the encodings of the
-- page and of 'trialTarget' may differ.
data Seen
  = Blank [Text]
  | Sent
      { method :: Text,
        path :: [Text],
        query :: [(Text, Text)],
        headers :: [(Text, Text)],
        body :: Body
      }
  deriving stock (Eq, Show)

-- | A body as the test compares it: JSON as a value, since the page writes
-- it indented, a form as its fields.
data Body = NoBody | FormBody [(Text, Text)] | JsonBody A.Value | TextBody Text
  deriving stock (Eq, Show)

-- | A body of a content type.
bodyOf' :: Maybe Text -> Text -> Body
bodyOf' ct t = case T.takeWhile (/= ';') <$> ct of
  Nothing -> NoBody
  Just "application/x-www-form-urlencoded" -> FormBody (pairs (TE.encodeUtf8 t))
  Just "application/json" -> maybe (TextBody t) JsonBody (A.decodeStrict (TE.encodeUtf8 t))
  Just _ -> TextBody t
  where
    pairs = map (fmap (fromMaybe "")) . parseQueryText

-- | A trial as the test compares it, by method and path.
seenOf :: Trial -> ((Text, Text), Seen)
seenOf t = ((TE.decodeLatin1 t.method, t.template), either Blank sent t.request)
  where
    sent r =
      Sent
        { method = TE.decodeLatin1 t.method,
          path = r.path,
          query = r.query,
          headers = [(TE.decodeLatin1 (CI.foldedCase h), v) | (h, v) <- r.headers],
          body = case r.body of
            Nothing -> NoBody
            Just (ct, bs) -> bodyOf' (Just (TE.decodeLatin1 ct)) (TE.decodeUtf8 (L.toStrict bs))
        }

-- | A line of what the page sent, by method and path.
observed :: A.Value -> A.Parser ((Text, Text), Seen)
observed = A.withObject "trial" $ \o -> do
  m <- o .: "method"
  p <- o .: "path"
  sent <- o .:? "sent"
  invalid <- o .:? "invalid"
  nothing <- o .:? "nothing"
  seen <- case (sent, invalid, nothing :: Maybe Bool) of
    (Just s, _, _) -> flip (A.withObject "sent") s $ \r -> do
      target <- r .: "target"
      ct <- r .: "contentType"
      b <- r .: "body"
      hs <- fromMaybe mempty <$> r .:? "headers"
      let (segs, q) = C.break (== '?') (TE.encodeUtf8 target)
      return
        Sent
          { method = m,
            path = decodePathSegments segs,
            query = [(k, fromMaybe "" v) | (k, v) <- parseQueryText q],
            headers = Map.toList hs,
            body = bodyOf' ct b
          }
    (_, Just names, _) -> return (Blank names)
    -- a body taken from a file: the page shows no field, and sends nothing
    (_, _, Just True) -> return (Blank ["body"])
    _ -> fail "neither sent, invalid nor nothing"
  return ((m, p), seen)

-- | What the page sent for the toy API's file.
observedTrials :: IO (Map.Map (Text, Text) Seen)
observedTrials = do
  ls <- filter (not . C.null) . C.lines <$> C.readFile "test/data/toy-trials.jsonl"
  either fail (return . Map.fromList) (mapM line ls)
  where
    line l = maybe (Left (C.unpack l)) (A.parseEither observed) (A.decodeStrict l)

-- | Whether an endpoint's own parser reads each of its trial requests that
-- is not blank, or what it refuses: what a server's test does against its
-- handlers, here against the parser alone.
readsItsTrials :: Endpoint i o -> [Either String ()]
readsItsTrials e =
  [either (Left . show) (const (Right ())) (parseRequest e.request (incoming r)) | t <- trials, Right r <- [t.request]]
  where
    trials = trialRequests [document e]
    incoming r =
      let form = case r.body of
            Just ("application/x-www-form-urlencoded", bs) ->
              [(k, fromMaybe "" v) | (k, v) <- parseQueryText (L.toStrict bs)]
            _ -> []
       in Incoming
            { captures = [(n, v) | (Variable n _ _, v) <- zip (pathPieces e.request) r.path],
              query = r.query <> form,
              headers = [(h, TE.encodeUtf8 v) | (h, v) <- r.headers],
              bodyBytes = case r.body of
                Just ("application/x-www-form-urlencoded", _) -> Nothing
                other -> snd <$> other
            }

spec :: Spec
spec = describe "trial requests" $ do
  it "are what Swagger UI sends for the toy API's file" $ do
    -- WARPY_TOY_FILE=path writes the file, for scripts/swagger-trials.js
    lookupEnv "WARPY_TOY_FILE" >>= \case
      Nothing -> return ()
      Just f -> either (expectationFailure . show) (L.writeFile f . openApiJson) (openApi toyInfo toyErrors api)
    seen <- observedTrials
    Map.fromList (map seenOf (trialRequests api)) `shouldBe` seen
  it "are read by the toy's own parsers" $
    concat
      [ readsItsTrials getItem,
        readsItsTrials (listItems limits),
        readsItsTrials postNote,
        readsItsTrials (balances Main),
        readsItsTrials (balances Test),
        readsItsTrials rawTx
      ]
      `shouldSatisfy` all (== Right ())
  it "send a parameter with its example, or with its default" $ do
    let item = [t.request | t <- trialRequests [document getItem]]
    item `shouldBe` [Right (TrialRequest ["item", "7"] [("brief", "false")] [] Nothing)]
  it "send the default of a parameter in place of its example, but an empty one" $ do
    let q = [r.query | t <- trialRequests [document (listItems limits)], Right r <- [t.request], t.method == "GET"]
    q `shouldBe` [[("tags", "light"), ("order", "ascending"), ("limit", "100"), ("offset", "0")]]
  it "name a required part without an example as blank" $ do
    [t.request | t <- trialRequests [document numbers]] `shouldBe` [Left ["count"]]
    [t.request | t <- trialRequests [document rawTx]] `shouldBe` [Left ["txid"]]
  it "send the form of an operation under POST with the fields that it lists" $ do
    let posted = [r.body | t <- trialRequests [document (balances Main)], t.method == "POST", Right r <- [t.request]]
    posted `shouldBe` [Just ("application/x-www-form-urlencoded", "active=mabc")]
  it "give the target of a request, encoded" $
    trialTarget (TrialRequest ["item", "a b"] [("tags", "x,y")] [] Nothing) `shouldBe` "/item/a%20b?tags=x%2Cy"
  where
    api = describedApi Main
