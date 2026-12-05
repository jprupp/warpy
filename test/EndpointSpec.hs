module EndpointSpec (spec) where

import Data.ByteString qualified as BS
import Data.Maybe (isNothing)
import Data.Text (Text)
import Data.Text qualified as T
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
    prop "balances, on each network" $
      forAll (elements [Main, Test]) $ \net -> forAll (listOf (addressOf net)) (law (balances net))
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
  describe "a codec of the network chosen at start" $ do
    it "refuses the addresses of the other network" $
      (address Main).parse "tabc" `shouldBe` (Left "not an address of this network" :: Either Text Address)
    it "refuses to write them, naming the parameter and the first one refused" $
      ((.query) <$> renderRequest (balances Main).request [Address "ma", Address "tb", Address "tc"])
        `shouldBe` Left (Refusal "active" "not an address of this network")
    it "fails the law for an input that it refuses to write" $
      requestRoundTrips (balances Main) [Address "tb"]
        `shouldBe` Left "the client refuses to write active: not an address of this network"
    prop "refuses exactly what its parser refuses" $
      forAll (elements [Main, Test]) $ \net -> forAll (elements [Main, Test]) $ \other ->
        forAll (addressOf other) $ \a@(Address t) ->
          isNothing ((address net).refuse a) === either (const False) (const True) ((address net).parse t)
  where
    bytesOf = BS.pack
