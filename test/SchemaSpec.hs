module SchemaSpec (spec) where

import Control.Exception (ErrorCall, evaluate)
import Data.Aeson (Value (..), toEncoding, (.=))
import Data.Aeson qualified as A
import Data.Aeson.Encoding qualified as E
import Data.ByteString.Lazy.Char8 qualified as LC
import Data.Text (Text)
import Data.Text qualified as T
import System.Directory (findExecutable)
import System.Exit (ExitCode (..))
import System.Process (readProcessWithExitCode)
import Test.Hspec
import Test.Hspec.QuickCheck (prop)
import Test.QuickCheck
import Warpy
import Warpy.Pattern qualified as P
import Warpy.Tree (Tree (..))

-- | The characters of the patterns and texts generated: few, so that
-- a text often matches, and with some that a regular expression escapes.
alphabet :: [Char]
alphabet = "ab/'.-"

-- | A pattern of a few levels, over 'alphabet'.
genPattern :: Int -> Gen P.Pattern
genPattern n
  | n <= 0 = leaf
  | otherwise =
      oneof
        [ leaf,
          mconcat <$> resize 3 (listOf (genPattern (n - 1))),
          P.alternatives <$> resize 3 (listOf (genPattern (n - 1))),
          do
            lo <- choose (0, 2)
            hi <- elements [Nothing, Just lo, Just (lo + 1), Just 3]
            P.times lo hi <$> genPattern (n - 1),
          P.perhaps <$> genPattern (n - 1),
          P.anyNumberOf <$> genPattern (n - 1),
          P.oneOrMore <$> genPattern (n - 1)
        ]
  where
    leaf =
      oneof
        [ P.literal . T.pack <$> resize 2 (listOf (elements alphabet)),
          P.charIn <$> resize 2 (listOf ((\a b -> (min a b, max a b)) <$> elements alphabet <*> elements alphabet))
        ]

-- | A short text over 'alphabet'.
genText :: Gen Text
genText = T.pack <$> resize 6 (listOf (elements alphabet))

-- | A Base58 string, as the addresses of Bitcoin are written.
base58 :: P.Pattern
base58 = P.oneOrMore (P.charIn [('1', '9'), ('A', 'H'), ('J', 'N'), ('P', 'Z'), ('a', 'k'), ('m', 'z')])

-- | A derivation path: @m/44'/0'/0@.
derivation :: P.Pattern
derivation = P.literal "m" <> P.anyNumberOf (P.literal "/" <> P.oneOrMore P.digit <> P.perhaps (P.literal "'"))

-- | Whether evaluating a value stops the program with 'error'.
isError :: a -> Expectation
isError x = evaluate x `shouldThrow` (\(_ :: ErrorCall) -> True)

spec :: Spec
spec = do
  describe "a pattern" $ do
    it "matches the whole text, not a part of it" $ do
      map (P.matches derivation) ["m", "m/44'/0'/0", "m/1/2'"] `shouldBe` [True, True, True]
      map (P.matches derivation) ["", "m/", "m/a", "xm/1", "m/1x", "m//1"] `shouldSatisfy` not . or
      map (P.matches base58) ["1A1zP1eP5QGefi2DMPTfTL5SLmv7DivfNa", "0OIl", ""] `shouldBe` [True, False, False]
    it "is written as a regular expression anchored at both ends" $ do
      P.patternText derivation `shouldBe` "^m(?:\\/[0-9]+'?)*$"
      P.patternText base58 `shouldBe` "^[1-9A-HJ-NP-Za-km-z]+$"
      P.patternText (P.times 64 (Just 64) (P.charIn [('0', '9'), ('a', 'f')])) `shouldBe` "^[0-9a-f]{64}$"
      P.patternText (P.literal "a.b" <> P.alternatives [P.literal "x", P.literal "yz"]) `shouldBe` "^a\\.b(?:x|yz)$"
      P.patternText (P.alternatives [P.literal "x", P.literal "yz"]) `shouldBe` "^(?:x|yz)$"
    it "repeats a pattern that matches nothing without looping" $
      P.matches (P.anyNumberOf (P.anyNumberOf (P.literal "a"))) "aaab" `shouldBe` False
    it "is a mistake for a count below zero, or a most below the least" $ do
      isError (P.patternText (P.times (-1) Nothing P.digit))
      isError (P.patternText (P.times 2 (Just 1) P.digit))
    it "matches nothing with no choice" $ do
      P.matches (P.alternatives []) "" `shouldBe` False
      P.matches (P.charIn []) "a" `shouldBe` False
    it "is matched as Python's re matches its regular expression" $ do
      python <- findExecutable "python3"
      case python of
        Nothing -> pendingWith "python3 is not installed"
        Just py -> do
          -- 400 pairs in one call of Python, 35 ms: the nested shapes of a
          -- pattern are too many to state, and Python's re is the reference
          cases <- generate (vectorOf 400 ((,) <$> resize 3 (sized genPattern) <*> genText))
          let input = A.encode [(P.patternText p, t) | (p, t) <- cases]
          (code, out, err) <- readProcessWithExitCode py ["-I", "scripts/match-patterns.py"] (LC.unpack input)
          (code, err) `shouldBe` (ExitSuccess, "")
          case A.eitherDecode (LC.pack out) :: Either String [Bool] of
            Left why -> expectationFailure (why <> err)
            Right theirs ->
              [(P.patternText p, t, ours) | ((p, t), want) <- zip cases theirs, let ours = P.matches p t, ours /= want]
                `shouldBe` []
  describe "a string schema with a pattern" $ do
    let s = matching derivation string
    it "validates what matches and refuses what does not" $ do
      validate s (String "m/44'/0'") `shouldBe` []
      map (.message) (validate s (String "m/x")) `shouldBe` ["does not match ^m(?:\\/[0-9]+'?)*$"]
    it "shows the pattern in the OpenAPI file" $
      schemaTree s `shouldBe` TObject [("type", TString "string"), ("pattern", TString "^m(?:\\/[0-9]+'?)*$")]
    it "is a mistake for a string of a charset, or for what is no string" $ do
      isError (matching derivation (hexString Nothing)).shape
      isError (matching derivation boolean).shape
  describe "an object schema with more fields" $ do
    let base = named "Check" (object [field "ok" boolean])
        more = withFields [field "text" string] base
    it "has the fields of both, and no name of its own" $ do
      validate more (A.object ["ok" .= True, "text" .= ("fine" :: Text)]) `shouldBe` []
      map (.message) (validate more (A.object ["ok" .= True])) `shouldBe` ["missing field text"]
      more.name `shouldBe` Nothing
    it "is a mistake for a field that the object has, or for what is no object" $ do
      isError (withFields [field "ok" string] base).shape
      isError (withFields [field "text" string] string).shape
  describe "JSON values" $ do
    prop "a Boolean conforms and writes what aeson writes" $ \b ->
      conforms booleanJson b === [] .&&. E.encodingToLazyByteString (booleanJson.encode b) === A.encode b
    prop "a nullable value conforms and writes what aeson writes for a Maybe" $ \m ->
      let j = nullableJson (aeson "Count" (integerBetween (Just 0) Nothing))
          n = fmap getNonNegative m :: Maybe Integer
       in conforms j n === []
            .&&. E.encodingToLazyByteString (j.encode n) === E.encodingToLazyByteString (toEncoding n)
    it "shows null and the first example of the value" $
      (nullableJson booleanJson).examples `shouldBe` [Nothing, Just True]
