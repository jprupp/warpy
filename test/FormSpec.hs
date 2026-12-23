-- | The forms of a stream: each written whole and in pages of every size
-- gives the same bytes, which its reader and 'wholeItems' read back to the
-- same items, fed in chunks of every size. Streams nested in objects
-- ('Headed', 'ArrayOfParts') to a depth of two, and those not of their
-- form.
module FormSpec (spec) where

import Control.Exception (SomeException, try)
import Control.Monad (forM_)
import Data.Aeson qualified as A
import Data.Aeson.Encoding qualified as E
import Data.ByteString qualified as BS
import Data.ByteString.Builder qualified as B
import Data.ByteString.Lazy qualified as L
import Data.Either (isLeft)
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Word (Word8)
import Test.Hspec
import Test.QuickCheck
import Warpy
import Warpy.Stream (Cut, Next (..), Reader (..), readerOf, wholeItems, written)

intJson :: Json Int
intJson = aeson "Int" integer

-- | A head of two fields: a name and a height.
data Head = Head Text Int
  deriving stock (Eq, Show)

headJson :: Json Head
headJson =
  jsonOf
    "Head"
    (object [field "name" string, field "height" integer])
    (\(Head n h) -> E.pairs (E.pair "name" (E.text n) <> E.pair "height" (E.int h)))
    (A.withObject "Head" (\o -> Head <$> o A..: "name" <*> o A..: "height"))

-- | A head with no field.
emptyJson :: Json ()
emptyJson = jsonOf "Empty" (object []) (const (E.pairs mempty)) (A.withObject "Empty" (const (return ())))

-- | One object: a head, then its numbers streamed.
block :: JsonForm (Part Head Int)
block = Headed headJson "tx" (ArrayOf intJson)

-- | Objects in a list, in a field: a depth of two.
blocks :: JsonForm (Part Head Int)
blocks = InField "blocks" (ArrayOfParts block)

-- | The items of a list of objects, each with its numbers.
itemsOf :: [(Head, [Int])] -> [Part Head Int]
itemsOf = concatMap (\(h, xs) -> Opens h : map Inside xs)

-- | The value that aeson writes for a list of objects.
valueOf :: [(Head, [Int])] -> A.Value
valueOf bs =
  A.object
    [ "blocks"
        A..= [A.object ["name" A..= n, "height" A..= h, "tx" A..= xs] | (Head n h, xs) <- bs]
    ]

-- | The bytes that the server sends for a stream of a form: pieces with
-- their separators, an empty piece with none.
sentBytes :: Form a -> Stream a -> IO L.ByteString
sentBytes f s = payload ((streamed "application/json" "" string [] f).send s).body
  where
    payload = \case
      Bytes b -> return b
      Prepared set -> set >>= payload
      InPieces p -> do
        let go wrote = \case
              [] -> return mempty
              a : as ->
                a >>= \case
                  Nothing -> return mempty
                  Just b
                    | L.null b -> go wrote as
                    | otherwise -> (((if wrote then p.between else mempty) <> B.lazyByteString b) <>) <$> go True as
        sent <- go False p.actions
        return (B.toLazyByteString (p.before <> sent <> p.after))

-- | The bytes of a stream that is sent whole, 'Nothing' if it is not.
whole :: Form a -> Stream a -> Maybe L.ByteString
whole f s = bodyBytes ((streamed "application/json" "" string [] f).send s).body

-- | Items cut into pages of the sizes given, in turn, with empty pages
-- between.
paged :: [Int] -> [a] -> Stream a
paged sizes = stream . map return . go (cycle (if null sizes then [1] else sizes))
  where
    go _ [] = [[]]
    go (n : ns) xs = let (p, rest) = splitAt n xs in [] : p : go ns rest
    go [] xs = [xs]

-- | The items that a reader gives, fed the bytes in chunks of the size
-- given.
readIn :: Int -> Form a -> L.ByteString -> Either Cut [a]
readIn n f got = go (readerOf Nothing f) (chunks (L.toStrict got))
  where
    chunks b
      | BS.null b = []
      | otherwise = BS.take n b : chunks (BS.drop n b)
    go r [] = r.ends
    go r (c : cs) =
      r.feed c >>= \(xs, next) -> case next of
        More r' -> (xs <>) <$> go r' cs
        Done rest
          | BS.all (`elem` [32, 10]) (BS.concat (rest : cs)) -> Right xs
          | otherwise -> error "bytes after the value"

genBlocks :: Gen [(Head, [Int])]
genBlocks = listOf ((,) <$> (Head <$> elements ["a", "b\"}{", "c,\"tx\":"] <*> arbitrary) <*> listOf arbitrary)

spec :: Spec
spec = do
  describe "a list" $
    it "has the bytes of a list encoded at once, for pages of its items" $
      property $ \(sizes :: [Positive Int]) (xs :: [Int]) -> ioProperty $ do
        out <- sentBytes (FormJson (ArrayOf intJson)) (paged (map getPositive sizes) xs)
        return (out === A.encode xs)
  describe "bytes in hexadecimal text" $ do
    it "are written as their digits, whole and in pages" $
      property $ \(sizes :: [Positive Int]) (bs :: [[Word8]]) -> ioProperty $ do
        let items = map BS.pack bs
        out <- sentBytes FormHex (paged (map getPositive sizes) items)
        return (out === B.toLazyByteString (B.byteStringHex (BS.concat items)))
    it "are read back, in chunks of any size and whole" $
      property $ \(Positive n) (bs :: [Word8]) ->
        let digits = B.toLazyByteString (B.byteStringHex (BS.pack bs)) <> "\n"
         in (BS.concat <$> readIn n FormHex digits) === Right (BS.pack bs)
              .&&. (BS.concat <$> wholeItems FormHex digits) === Right (BS.pack bs)
    it "are refused of an odd length or not hexadecimal" $ do
      readIn 1 FormHex "abc" `shouldSatisfy` isLeft
      wholeItems FormHex "0g" `shouldSatisfy` isLeft
  describe "items whose bytes are at hand" $ do
    -- bytes that the codec would not write, to see that they go out as
    -- they are
    let at x = Encoded (B.intDec (x * 10)) x
    it "go out as they are in a list and in lines" $ do
      sentBytes (FormJson (ArrayOf intJson)) (streamEncoded [return [at 1, at 2], return [], return [at 3]])
        `shouldReturn` "[10,20,30]"
      sentBytes (FormLines intJson) (streamEncoded [return [at 1], return [at 2]]) `shouldReturn` "10\n20\n"
      sentBytes (FormJson (InField "result" (ArrayOf intJson))) (streamEncoded [return [at 1]])
        `shouldReturn` "{\"result\":[10]}"
    it "are written from their values where the form does not write JSON items" $ do
      let hexAt b = Encoded "\"ignored\"" b
      sentBytes (FormJson (InField "result" HexString)) (streamEncoded [return [hexAt "\1\2"], return [hexAt "\255"]])
        `shouldReturn` "{\"result\":\"0102ff\"}"
      sentBytes (FormJson block) (streamEncoded [return [Encoded "x" (Opens (Head "x" 1)), Encoded "y" (Inside 2)]])
        `shouldReturn` "{\"name\":\"x\",\"height\":1,\"tx\":[2]}"
    it "are their values when drained" $ do
      drain (readingAhead 1 (streamEncoded [return [at 1, at 2], return [at 3]])) `shouldReturn` [1, 2, 3]
      drain (readingAhead 1 (streamOfEncoded [at 1, at 2, at 3])) `shouldReturn` [1, 2, 3]
    it "go out as they are in one body, for a list in hand" $ do
      whole (FormJson (ArrayOf intJson)) (streamOfEncoded [at 1, at 2, at 3]) `shouldBe` Just "[10,20,30]"
      whole (FormJson (ArrayOf intJson)) (streamOfEncoded []) `shouldBe` Just "[]"
      whole (FormLines intJson) (streamOfEncoded [at 1, at 2]) `shouldBe` Just "10\n20\n"
      whole (FormJson (InField "result" (ArrayOf intJson))) (streamOfEncoded [at 1]) `shouldBe` Just "{\"result\":[10]}"
    it "are written from their values in one body where the form does not write JSON items" $ do
      whole FormHex (streamOfEncoded [Encoded "x" "\1\2", Encoded "y" "\255"]) `shouldBe` Just "0102ff"
      whole (FormJson block) (streamOfEncoded [Encoded "x" (Opens (Head "x" 1)), Encoded "y" (Inside 2)])
        `shouldBe` Just "{\"name\":\"x\",\"height\":1,\"tx\":[2]}"
    it "make the answer of a list in hand, of any length" $
      forM_ [0, 1, 511, 512, 513, 1600, 4000, 30000] $ \n -> do
        let xs = [1000 .. 999 + n]
            answer s = (jsonList intJson).send s
            inHand = answer (streamOf xs)
            encoded = answer (streamOfEncoded [Encoded (B.intDec x) x | x <- xs])
        (encoded.status, encoded.headers, bodyBytes encoded.body)
          `shouldBe` (inHand.status, inHand.headers, bodyBytes inHand.body)
        bodyBytes inHand.body `shouldBe` Just (A.encode xs)
  describe "the bytes of an answer sent whole" $ do
    it "come in chunks of 2 kB, 4 kB and 8 kB, which the server sends together, then of 32 kB" $ do
      let sizes n = map BS.length (L.toChunks (builtBytes (B.lazyByteString (L.replicate n 97))))
      sizes 100 `shouldBe` [100]
      sizes 2048 `shouldBe` [2048]
      sizes 14288 `shouldBe` [2048, 4080, 8160]
      sizes 100000 `shouldBe` [2048, 4080, 8160, 32752, 32752, 20208]
    it "are those of the JSON of a value" $ do
      -- no number is split between two chunks: each is full but for a few bytes
      let sizes = map BS.length (L.toChunks (encodeJson (list intJson) [10000 .. 26000]))
      zipWith (-) [2048, 4080, 8160, 32752, 32752] sizes `shouldSatisfy` all (\free -> free >= 0 && free < 32)
      length sizes `shouldBe` 6
    it "are built as they are sent, not before" $
      L.take 2000 (encodeJson (list intJson) ([1000 .. 5000] <> error "read before it is sent"))
        `shouldBe` L.take 2000 (encodeJson (list intJson) [1000 .. 5000])
  describe "an object of a head and a streamed field" $ do
    it "is written as aeson writes it, whole and in pages" $
      property $ \(sizes :: [Positive Int]) (n :: Int) (xs :: [Int]) -> ioProperty $ do
        let items = Opens (Head "x" n) : map Inside xs
            expected = A.encode (A.object ["name" A..= ("x" :: Text), "height" A..= n, "tx" A..= xs])
        inOne <- sentBytes (FormJson block) (streamOf items)
        inPages <- sentBytes (FormJson block) (paged (map getPositive sizes) items)
        return (A.decode inOne === Just (A.decode expected :: Maybe A.Value) .&&. inPages === inOne)
    it "is one piece for one page, and closed by its last page" $ do
      let items = [Opens (Head "x" 1), Inside 2, Inside 3]
          pieceCount ps = case ((streamed "application/json" "" string [] (FormJson block)).send (stream ps)).body of
            Prepared set ->
              set >>= \case
                InPieces p -> length . takeWhile isJust <$> sequence p.actions
                _ -> fail "not pieces"
            _ -> fail "not set up"
      pieceCount [return items] `shouldReturn` 1
      pieceCount [return (take 2 items), return (drop 2 items)] `shouldReturn` 2
    it "keeps the order of the head's fields, and works with a head of no field" $ do
      fmap B.toLazyByteString (written block [Opens (Head "x" 1), Inside 2, Inside 3])
        `shouldBe` Right "{\"name\":\"x\",\"height\":1,\"tx\":[2,3]}"
      fmap B.toLazyByteString (written (Headed emptyJson "tx" (ArrayOf intJson)) [Opens (), Inside 2])
        `shouldBe` Right "{\"tx\":[2]}"
      fmap B.toLazyByteString (written block [Opens (Head "x" 1)])
        `shouldBe` Right "{\"name\":\"x\",\"height\":1,\"tx\":[]}"
  describe "objects in a list in a field" $ do
    it "is written as aeson writes it, whole and in pages" $
      property $
        forAll genBlocks $ \bs -> \(sizes :: [Positive Int]) -> ioProperty $ do
          inOne <- sentBytes (FormJson blocks) (streamOf (itemsOf bs))
          inPages <- sentBytes (FormJson blocks) (paged (map getPositive sizes) (itemsOf bs))
          return (A.decode inOne === Just (valueOf bs) .&&. inPages === inOne)
    it "is read back, in chunks of any size and whole" $
      property $
        forAll genBlocks $ \bs -> \(Positive n) -> ioProperty $ do
          out <- sentBytes (FormJson blocks) (streamOf (itemsOf bs))
          return $
            readIn n (FormJson blocks) out === Right (itemsOf bs)
              .&&. wholeItems (FormJson blocks) out === Right (itemsOf bs)
              -- as aeson writes it, with its own order of fields
              .&&. readIn n (FormJson blocks) (A.encode (valueOf bs)) === Right (itemsOf bs)
    it "is an empty list for no item" $
      sentBytes (FormJson blocks) (paged [2] []) `shouldReturn` "{\"blocks\":[]}"
  describe "a stream not of its form" $ do
    it "is refused written whole" $ do
      written block [Inside 1] `shouldSatisfy` isLeft
      written block [Opens (Head "x" 1), Opens (Head "y" 2)] `shouldSatisfy` isLeft
      written block [] `shouldSatisfy` isLeft
      written blocks [Inside 1, Opens (Head "x" 1)] `shouldSatisfy` isLeft
    it "fails the page that breaks it" $ do
      r <- try (sentBytes (FormJson blocks) (stream [return [Opens (Head "x" 1), Inside 1], return [Inside 2], return []]))
      either (const False) (const True) (r :: Either SomeException L.ByteString) `shouldBe` True
      bad <- try (sentBytes (FormJson block) (stream [return [Inside 1], return [Inside 2]]))
      either (const True) (const False) (bad :: Either SomeException L.ByteString) `shouldBe` True
    it "is refused when read" $ do
      readIn 3 (FormJson block) "{\"name\":\"x\",\"height\":1}" `shouldSatisfy` isLeft
      readIn 3 (FormJson block) "[1]" `shouldSatisfy` isLeft
      readIn 3 (FormJson blocks) "{\"blocks\":[{\"name\":\"x\",\"height\":1,\"tx\":[1]},2]}" `shouldSatisfy` isLeft
