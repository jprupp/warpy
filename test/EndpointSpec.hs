module EndpointSpec (spec) where

import Data.ByteString qualified as BS
import Data.Function ((&))
import Data.Maybe (isNothing)
import Data.Text (Text)
import Data.Text qualified as T
import Network.HTTP.Types (status200)
import Test.Hspec
import Test.Hspec.QuickCheck (prop)
import Test.QuickCheck
import Toy
import Warpy

-- | The law of an endpoint, as a property: no reason to fail.
law :: (Eq i, Show i) => Endpoint i o -> i -> Property
law e i = counterexample (either T.unpack (const "") r) (r == Right ())
  where
    r = requestRoundTrips e i

-- | The law of a JSON codec, as a property: no problem.
conformsTo :: (Eq a) => Json a -> a -> Property
conformsTo j x = counterexample (T.unpack (T.unlines ps)) (null ps)
  where
    ps = conforms j x

addressOf :: Net -> Gen Address
addressOf net = do
  rest <- listOf1 (elements ['a' .. 'z'])
  return (Address (T.pack (prefix : rest)))
  where
    prefix = case net of
      Main -> 'm'
      Test -> 't'

spec :: Spec
spec = do
  describe "the law: what the client renders, the server parses back" $ do
    prop "getItem" (law getItem)
    prop "bestItem" (law bestItem)
    prop "listItems" (law (listItems limits))
    prop "postNote" $ \ws -> law postNote (bytesOf ws)
    prop "numbers" $ \(NonNegative n) -> law numbers (fromInteger n)
    -- the codec of addresses is the same code on both networks, only its
    -- prefix differs
    prop "balances" $ forAll (listOf (addressOf Main)) (law (balances Main))
    it "balances, with no address and with one" $ do
      requestRoundTrips (balances Main) [] `shouldBe` Right ()
      requestRoundTrips (balances Main) [Address "ma"] `shouldBe` Right ()
    prop "rawTx" $ \ws f -> law rawTx (RawTx (bytesOf ws) f)
  describe "a selector that points at the wrong field fails the law" $
    it "is caught by requestRoundTrips" $ do
      let wrong =
            get "Wrong" (GetItem <$ segment "item" <*> capture "id" itemId (.id) <*> flag "brief" "" (const False)) $
              json itemJson
      requestRoundTrips wrong (GetItem (ItemId 1) True) `shouldSatisfy` either (const True) (const False)
  describe "the law of a JSON codec: what it writes validates and decodes back" $ do
    prop "Item" (conformsTo itemJson)
    prop "Number" (conformsTo numberJson)
    prop "Health" (conformsTo healthJson)
    prop "DbStats, with its nulls" (conformsTo dbStatsJson)
  describe "what the client renders" $ do
    it "leaves out parameters at their defaults" $
      ((.query) <$> renderRequest (listItems limits).request (ListItems [] Ascending 100 0)) `shouldBe` Right []
    it "writes a list in one parameter, joined by its first separator" $
      ((.query) <$> renderRequest (balances Main).request [Address "ma", Address "mb"])
        `shouldBe` Right [("active", "ma|mb")]
    it "writes a single capture with id for a selector" $
      ((.query) <$> renderRequest numbers.request 5) `shouldBe` Right [("count", "5")]
    it "writes the path of an endpoint without input" $
      ((.segments) <$> renderRequest bestItem.request ()) `shouldBe` Right ["item", "best"]
  describe "a refusal in the endpoint's own words" $ do
    let asked q = Incoming [] q [] Nothing
    it "carries the words, the place, the name, the text and the codec's reason" $
      parseRequest (balances Main).request (asked [("active", "ma|xyz")])
        `shouldBe` Left (Worded "invalid address" (Invalid InQuery "active" "ma|xyz" "not an address of this network"))
    it "words a missing parameter too" $
      parseRequest (balances Main).request (asked [])
        `shouldBe` Left (Worded "invalid address" (Missing InQuery "active"))
    it "keeps the nearest words" $
      parseRequest (refusedWith "outer" (refusedWith "inner" (required "n" natural Prelude.id))) (asked [("n", "x")])
        `shouldBe` Left (Worded "inner" (Invalid InQuery "n" "x" "not made of decimal digits"))
    it "leaves the other parameters in the API's words" $
      parseRequest (listItems limits).request (asked [("limit", "x")])
        `shouldSatisfy` either (\case Worded _ _ -> False; _ -> True) (const False)
    it "is the message of describeParamError" $
      describeParamError (Worded "invalid address" (Missing InQuery "active")) `shouldBe` "invalid address"
  describe "an alias of an endpoint" $ do
    let alias = summarised "An item, at /thing" (aliasAt "getThing" (\s -> if s == "item" then "thing" else s) getItem)
    it "is at its own path, with the captures of the original" $
      ((.segments) <$> renderRequest alias.request (GetItem (ItemId 7) False)) `shouldBe` Right ["thing", "7"]
    it "parses what the original parses" $
      parseRequest alias.request (Incoming [("id", "7")] [("brief", "true")] [] Nothing)
        `shouldBe` Right (GetItem (ItemId 7) True)
    it "has its own operation name and summary" $
      (alias.operationId, alias.summary) `shouldBe` (Just "getThing", "An item, at /thing")
    prop "keeps the law" $ \n b -> law alias (GetItem (ItemId n) b)
  describe "an unknown parameter" $
    it "is described by its name alone, with the route's names beside it for the application" $
      describeParamError (Unknown ["limt"] ["limit", "offset"]) `shouldBe` "Unknown parameter: limt"
  describe "a response of JSON lines" $ do
    it "is read whole by a call, white lines skipped and the last newline optional" $
      ticks.response.receive
        status200
        (Just "application/x-ndjson")
        "{\"n\":1,\"square\":1}\n\n {\"n\":2,\"square\":4}"
        & fmap (fmap inHand)
        & (`shouldBe` Just (Right (Just [Number 1 1, Number 2 4])))
    it "is written one value a line" $
      bodyBytes (ticks.response.send (InHand [Number 1 1, Number 2 4])).body
        `shouldBe` Just "{\"n\":1,\"square\":1}\n{\"n\":2,\"square\":4}\n"
  describe "a codec of the network chosen at start" $ do
    it "refuses the addresses of the other network" $
      (address Main).parse "tabc" `shouldBe` (Left "not an address of this network" :: Either Text Address)
    it "refuses to write them, naming the parameter and the first one refused" $
      ((.query) <$> renderRequest (balances Main).request [Address "ma", Address "tb", Address "tc"])
        `shouldBe` Left (Refusal "active" "not an address of this network")
    it "fails the law for an input that it refuses to write" $
      requestRoundTrips (balances Main) [Address "tb"]
        `shouldBe` Left "the client refuses to write active: not an address of this network"
    -- each network against an address of its own and of the other: the four
    -- pairs in every case, since a few random cases would miss some
    prop "refuses exactly what its parser refuses" $
      conjoin
        [ forAll (addressOf other) $ \a@(Address t) ->
            isNothing ((address net).refuse a) === either (const False) (const True) ((address net).parse t)
        | net <- [Main, Test],
          other <- [Main, Test]
        ]
  where
    bytesOf = BS.pack
    inHand = \case
      InHand xs -> Just xs
      Paged _ _ -> Nothing
