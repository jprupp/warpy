module EndpointSpec (spec) where

import Data.ByteString qualified as BS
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
      (renderRequest (listItems limits).request (ListItems [] Ascending 100 0)).query `shouldBe` []
    it "writes a list in one parameter, joined by its first separator" $
      (renderRequest (balances Main).request [Address "ma", Address "mb"]).query `shouldBe` [("active", "ma|mb")]
    it "writes a single capture with id for a selector" $
      (renderRequest numbers.request 5).query `shouldBe` [("count", "5")]
    it "writes the path of an endpoint without input" $
      (renderRequest bestItem.request ()).segments `shouldBe` ["item", "best"]
  describe "a codec of the network chosen at start" $
    it "refuses the addresses of the other network" $
      (address Main).parse "tabc" `shouldBe` (Left "not an address of this network" :: Either Text Address)
  where
    bytesOf = BS.pack
