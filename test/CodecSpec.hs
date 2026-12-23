module CodecSpec (spec) where

import Data.ByteString qualified as BS
import Data.List.NonEmpty (NonEmpty (..), nonEmpty)
import Data.Text qualified as T
import Data.Word (Word16, Word32)
import Numeric.Natural (Natural)
import Test.Hspec
import Test.Hspec.QuickCheck (prop)
import Test.QuickCheck (NonNegative (..), elements, forAll, listOf, (.&&.), (===))
import Warpy

spec :: Spec
spec = do
  describe "the law: what a codec renders, it parses back" $ do
    prop "natural" $ \(NonNegative n) -> roundTrips natural (fromInteger n :: Natural)
    prop "bounded Word32" $ \w -> roundTrips (bounded "Word32") (w :: Word32)
    prop "bool" $ \b -> roundTrips bool b
    prop "hex" $ \ws -> roundTrips hex (BS.pack ws)
    prop "separated" $ \w ws -> roundTrips (separated "|," (bounded "Word16")) ((w :: Word16) :| ws)
    prop "cuts a list at each separator, and only there" $
      forAll ((,) <$> elements [",", "|,", "é,"] <*> (T.pack <$> listOf (elements "ab|,é"))) $ \(seps, t) -> do
        let cut = T.split (`elem` (seps :: [Char])) t
        (separated seps textCodec).parse t === maybe (Left "an empty list") Right (nonEmpty cut)
          .&&. (separatedOrEmpty seps textCodec).parse t === Right (filter (not . T.null) cut)
    prop "separatedOrEmpty" $ \ws -> roundTrips (separatedOrEmpty "|," (bounded "Word16")) (ws :: [Word16])
    prop "enumCodec" $ \b -> roundTrips (enumCodec "Bit" [("zero", False), ("one", True)] bit) b
    it "at the edges that random values meet by chance only" $ do
      map (roundTrips natural) [0, 1, 10 ^ (40 :: Int) - 1] `shouldBe` replicate 3 True
      map (roundTrips (bounded "Word32")) [0, 1, maxBound :: Word32] `shouldBe` replicate 3 True
      roundTrips hex BS.empty `shouldBe` True
      roundTrips (separated "|," (bounded "Word16")) ((maxBound :: Word16) :| []) `shouldBe` True
      roundTrips (separatedOrEmpty "|," (bounded "Word16")) ([] :: [Word16]) `shouldBe` True
      roundTrips (separatedOrEmpty "|," (bounded "Word16")) [0 :: Word16] `shouldBe` True
  describe "numbers are strict" $ do
    it "refuses a sign, spaces and other bases" $ do
      map natural.parse ["+1", "-1", " 1", "0x10", "1e3", ""] `shouldSatisfy` all isLeft
    it "refuses a number too large for its type instead of wrapping it" $ do
      (bounded "Word32").parse "4294967296" `shouldBe` (Left "larger than 4294967295" :: Either T.Text Word32)
      (bounded "Word32").parse "4294967295" `shouldBe` Right (maxBound :: Word32)
    it "refuses more than 40 digits" $
      natural.parse (T.replicate 41 "1") `shouldSatisfy` isLeft
  describe "hex" $ do
    it "reads both cases and writes lowercase" $ do
      hex.parse "00FFab" `shouldBe` Right (BS.pack [0, 255, 171])
      hex.render (BS.pack [0, 255, 171]) `shouldBe` "00ffab"
    it "refuses odd lengths and other characters" $
      map hex.parse ["0", "0g", "zz", "0 0"] `shouldSatisfy` all isLeft
    it "reads white space with spaced" $
      (spaced hex).parse " 00\nff " `shouldBe` Right (BS.pack [0, 255])
  describe "lists" $ do
    it "reads Blockchain.info's active=a|b,c" $
      (separatedOrEmpty "|," natural).parse "1|2,3" `shouldBe` Right [1, 2, 3]
    it "reads an empty text, and empty items, as nothing" $
      (separatedOrEmpty "|," natural).parse "|1||" `shouldBe` Right [1]
    it "refuses an empty list where it must not be empty" $
      (separated "," natural).parse "" `shouldSatisfy` isLeft
    it "says why its first bad item is refused, and does not read on" $
      (separated "," (mapCodec "First" (\x -> if x == 3 then error "read on" else Right x) id natural)).parse "1,x,3"
        `shouldBe` Left "not made of decimal digits"
    it "writes joined by the first separator" $
      (separated "|," natural).render (1 :| [2]) `shouldBe` "1|2"
  where
    bit b = if b then "one" else "zero"
    isLeft = either (const True) (const False)
