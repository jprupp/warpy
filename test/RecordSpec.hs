-- |
-- Module      : RecordSpec
-- Copyright   : (c) 2026 JP Rupp
-- License     : MIT
-- Maintainer  : jprupp@protonmail.ch
-- Stability   : experimental
-- Portability : POSIX
--
-- The JSON of warpy, byte by byte, against two files of recorded data, so
-- that a change of the code that writes and reads JSON changes none of it.
--
-- @test\/data\/json-written.txt@ has a line for each value of 'writings':
-- its name, a tab, and the bytes written for it. @test\/data\/json-read.txt@
-- has a line for each document read: the name of a reader of 'readings', a
-- tab, the document, a tab, and what the reader makes of it. That is
-- @refused@, or @=@ and the value, written again as JSON or shown. The
-- wording of a refusal is there only where a client of a server sees it.
-- In both files a byte that is not printable ASCII, and the percent sign,
-- are a percent sign and two hexadecimal digits, and @%(1000*[)@ is a text
-- a number of times: here a thousand brackets.
--
-- Each document is read whole and cut into chunks of one, three and seven
-- bytes. Where that changes the result, the line has each one.
--
-- = Making the files again
--
-- @WARPY_RECORD=1 haskell-dev test Record@ writes both files from the code
-- as it is, and fails if that changed them: what they record is what an API
-- answers, so read the difference before keeping it. The documents of the
-- second file are its own: to add one, add a line of the reader's name, a
-- tab and the document, and make the files again.
module RecordSpec (spec) where

import Control.Exception (evaluate)
import Control.Monad (forM, forM_, when)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Builder qualified as B
import Data.ByteString.Char8 qualified as C
import Data.ByteString.Lazy qualified as L
import Data.Bytewise.Json (Encoding, FromJSON, ToJSON, Value)
import Data.Bytewise.Json qualified as A
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Int (Int64)
import Data.List (nub)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Word (Word32, Word64)
import Numeric (showHex)
import Numeric.Natural (Natural)
import System.Environment (lookupEnv)
import Test.Hspec
import TestServer
import Toy
import Warpy
import Warpy.Pattern qualified as P
import Warpy.Rpc
import Warpy.Stream
import Warpy.Tree

-- The calls of the JSON library, all of them.

-- | The bytes of what an encoder writes.
encoded :: Encoding -> L.ByteString
encoded = A.encodingToLazyByteString

-- | The JSON value of a text, if it is one.
decoded :: L.ByteString -> Maybe Value
decoded = A.decode

-- | The codec of a type that the JSON library knows.
known :: (ToJSON a, FromJSON a) => Text -> Schema -> Json a
known = aeson

-- | The tree of a JSON value.
treeOf :: Value -> Tree
treeOf = fromValue

-- | The JSON values of a list, if a text is one.
decodedList :: L.ByteString -> Maybe [Value]
decodedList = A.decode

-- | A JSON value written in the test.
value :: L.ByteString -> Value
value t = maybe (error ("not JSON: " <> show t)) id (decoded t)

-- The files.

writtenFile, recordedReadings :: FilePath
writtenFile = "test/data/json-written.txt"
recordedReadings = "test/data/json-read.txt"

-- | Bytes as the files have them. A byte more than 1024 times in a row is
-- written once, with its number.
escaped :: L.ByteString -> ByteString
escaped = BS.concat . map run . BS.group . L.toStrict
  where
    run g
      | BS.length g > 1024 = "%(" <> C.pack (show (BS.length g)) <> "*" <> one' (BS.head g) <> ")"
      | otherwise = BS.concatMap one' g
    one' w
      | w >= 0x20 && w < 0x7f && w /= 0x25 = BS.singleton w
      | otherwise = "%" <> (if w < 16 then "0" else "") <> C.pack (showHex w "")

-- | The bytes of a text of the files.
unescaped :: ByteString -> L.ByteString
unescaped t = case C.break (== '%') t of
  (a, rest)
    | BS.null rest -> L.fromStrict a
    | Just more <- BS.stripPrefix "%(" rest,
      Just (n, text') <- C.readInt more,
      (again, beyond) <- C.break (== ')') text' ->
        L.fromStrict (a <> BS.concat (replicate n (BS.drop 1 again))) <> unescaped (BS.drop 1 beyond)
    | otherwise -> case decodeHex (TE.decodeLatin1 (BS.take 2 (BS.drop 1 rest))) of
        Just b -> L.fromStrict (a <> b) <> unescaped (BS.drop 3 rest)
        Nothing -> error ("an escape that is none: " <> show (BS.take 3 rest))

-- | The fields of the lines of a file.
linesOf :: FilePath -> IO [[ByteString]]
linesOf f = map (C.split '\t') . C.lines <$> BS.readFile f

-- | Two texts are the same, or where they part.
same :: String -> ByteString -> ByteString -> Expectation
same what expected got =
  when (expected /= got) . expectationFailure $
    what <> ": at byte " <> show at <> " expected " <> near expected <> " but got " <> near got
  where
    at = length (takeWhile id (BS.zipWith (==) expected got))
    near = show . BS.take 120 . BS.drop (at - 40)

-- What is written.

-- | Text with what JSON escapes, what it might, and characters of one to
-- four bytes.
hardText :: Text
hardText =
  "\"quoted\" back\\slash /slash \b\f\n\r\t\0\x1b\x7f <b>&'</b> \xe9 \x20ac \x2028\x2029 \xfeff \
  \\xffff \x1f600 \x10ffff"

-- | Every character of one byte in Latin-1.
latin :: Text
latin = T.pack ['\0' .. '\xff']

intJson :: Json Int
intJson = known "Int" integer

doubleJson :: Json Double
doubleJson = known "Double" number

textJson :: Json Text
textJson = known "Text" string

valueJson :: Json Value
valueJson = known "Value" anything

-- | Each value written, by its name.
writings :: IO [(Text, L.ByteString)]
writings =
  concat
    <$> sequence
      [ return codecs,
        return trees,
        return schemas,
        return documents,
        return errors,
        return requests,
        streams,
        calls'
      ]
  where
    -- the values of a codec, numbered
    each n j xs = [(n <> " " <> shown i, encodeJson j x) | (i, x) <- zip [1 :: Int ..] xs]
    codecs =
      concat
        [ each
            "item"
            itemJson
            [ Item (ItemId 0) "" [] Nothing,
              Item (ItemId maxBound) hardText ["", latin] (Just 0),
              Item (ItemId 7) "lamp" ["light", "home"] (Just (2 ^ (64 :: Int))),
              Item (ItemId 1) "long" (map shown [1 .. 100 :: Int]) (Just (10 ^ (40 :: Int)))
            ],
          each "number" numberJson [Number 0 0, Number minBound maxBound, Number (-1) 1],
          each "health" healthJson [Health True Nothing [], Health False (Just 900000) [hardText, "b"]],
          each "balances main" (balancesJson Main) (map (balancesOf "m") [0, 1, 30]),
          each "balances test" (balancesJson Test) (map (balancesOf "t") [0, 1, 30]),
          each "transaction" txJson [TxJson "00ff" 0, TxJson "" maxBound],
          each
            "database"
            dbStatsJson
            [ DbStats 0 (Cache Nothing Nothing) [],
              DbStats 1 (Cache (Just 0) (Just 5)) [Family "f" Nothing [], Family "g" (Just 1) [Just 2, Nothing]]
            ],
          each "subscription" subscribeJson [Subscribe [], Subscribe ["a", hardText]],
          each "event" eventJson [Event "" 0, Event hardText minBound],
          each "list" (list numberJson) [[], [Number 1 1], [Number i (i * i) | i <- [1 .. 1200]]],
          each "list of lists" (list (list intJson)) [[], [[]], [[1], [], [2, 3]]],
          each "nullable" (nullableJson numberJson) [Nothing, Just (Number 1 1)],
          each "list of nullable" (list (nullableJson booleanJson)) [[Nothing, Just True, Just False]],
          each "boolean" booleanJson [True, False],
          each "Int" intJson [0, -1, minBound, maxBound],
          each "Int64" (known "Int64" integer) [minBound, maxBound :: Int64],
          each "Word32" (known "Word32" integer) [0, maxBound :: Word32],
          each "Word64" (known "Word64" integer) [0, maxBound :: Word64],
          each "Integer" (known "Integer" integer) [0, -(10 ^ (30 :: Int)), 10 ^ (30 :: Int) :: Integer],
          each "Natural" (known "Natural" integer) [0, 10 ^ (30 :: Int) :: Natural],
          each "Bool" (known "Bool" boolean) [True, False],
          each "Text" textJson ["", "plain", hardText, latin, T.replicate 3000 "a\xe9\n"],
          each "Maybe Text" (known "MaybeText" (nullable string)) [Nothing, Just ("" :: Text)],
          each
            "Double"
            doubleJson
            ( [0, -0.0, 1, -1, 0.1, 0.5, 1 / 3, 100, 12345.678, 0.01, 0.001, 1e-7, 1234567, 12345678, 1e20, 1e21, 1e22]
                <> [9007199254740993, 5.0e-324, 1.7976931348623157e308, 1 / 0, -1 / 0, 0 / 0]
            ),
          each
            "Value"
            valueJson
            (map value ["null", "{\"b\":1,\"a\":[{},[],\"x\"],\"\":true}", "[1.50,1e3,-0,1e400,1E-7]"])
        ]
    balancesOf prefix n =
      Map.fromList
        [ (Address (prefix <> T.singleton c <> T.singleton d), Balance (fromIntegral i * 10 ^ i) (fromIntegral i))
        | (i, (d, c)) <- zip [0 .. n - 1 :: Int] [(d, c) | d <- "abc", c <- ['a' .. 'z']]
        ]
    trees =
      [ ("tree " <> n, toJsonBytes t)
      | (n, t) <-
          [ ("null", TNull),
            ("true", TBool True),
            ("false", TBool False),
            ("string", TString hardText),
            ("empty object", TObject []),
            ("empty array", TArray []),
            ( "object in its order",
              TObject [("b", TNull), ("a", TArray [TObject [("\"\n\xe9", TNumber 1)]]), ("b", TBool True)]
            ),
            ("whole numbers", TArray (map TNumber [0, 1, -1, 10, 100, 1e21, 123456789012345678901234567890, 1e40])),
            ("fractions", TArray (map TNumber [0.5, -0.25, 12.50, 0.1, 0.01, 1.5e-7, 123456.789, 1e-400])),
            ("largest exponent written out", treeOf (value "1e1024")),
            ("smallest exponent not written out", treeOf (value "1e1025")),
            ( "sorted from a value",
              treeOf (value "{\"b\":{\"z\":1,\"y\":2},\"a\":[1.0,\"\xc3\xa9\"],\"aa\":null,\"B\":false}")
            )
          ]
      ]
    schemas =
      [("schema " <> n, toJsonBytes (schemaTree s)) | (n, s) <- theSchemas]
        <> [ ("schemas with names", either (error . show) (toJsonBytes . TObject) (components (map snd theSchemas))),
             ( "schemas of the toy",
               either
                 (error . show)
                 (toJsonBytes . TObject)
                 (components [itemJson.schema, dbStatsJson.schema, (balancesJson Main).schema])
             )
           ]
    documents =
      [ (n, either (error . show) openApiJson f)
      | (n, f) <-
          [ ("OpenAPI main", openApi toyInfo toyErrors (describedApi Main)),
            ("OpenAPI test", openApi toyInfo toyErrors (describedApi Test)),
            ("OpenAPI other", openApi otherInfo toyErrors otherApi),
            ("OpenAPI examples", openApi (info "Examples" "1") toyErrors examplesApi),
            ("OpenAPI empty", openApi (info "" "") toyErrors [])
          ]
      ]
    errors =
      [ ("error " <> shown i, errorText e)
      | (i, e) <-
          zip
            [1 :: Int ..]
            [ NotFound,
              UserError "",
              UserError hardText,
              ServerError,
              TooLarge,
              Conflict [],
              Conflict ["ab", latin],
              WrongMethod ["GET"],
              Busy
            ]
      ]
        <> [ ("refusal " <> shown i, errorText (toyErrors.param p))
           | (i, p) <-
               zip
                 [1 :: Int ..]
                 [ Missing InPath "id",
                   Missing InBody hardText,
                   Invalid InQuery "limit" "-1" "out of range",
                   Invalid InHeader "x" hardText "why",
                   Unknown ["a", "b\""] ["c"],
                   Unknown [] [],
                   BodyTooLarge 1000,
                   BadBody "no body",
                   BadBody hardText,
                   Worded "invalid address" (Missing InQuery "active")
                 ]
           ]
        <> [("refusal in words", L.fromStrict (TE.encodeUtf8 (describeParamError (BodyTooLarge 1000))))]
    requests =
      [ ("request body " <> n, either (error . show) id b)
      | (n, b) <-
          [ ("item", bodyOf' postItem (Item (ItemId 7) hardText ["light"] Nothing)),
            ("list", bodyOf' postNumbers [Number 1 1, Number 2 4]),
            ("note", bodyOf' postNote (BS.pack [0 .. 255]))
          ]
      ]
    bodyOf' :: Endpoint i o -> i -> Either Text L.ByteString
    bodyOf' e i = case renderRequest e.request i of
      Left r -> Left r.reason
      Right r -> maybe (Left "no body") (Right . snd) r.bodyOut
    streams =
      concat
        <$> sequence
          [ ways "stream of a list" (jsonList numberJson) numberJson [[Number 1 1, Number 2 4], [], [Number 3 9]],
            ways "stream of nothing" (jsonList numberJson) numberJson [],
            ways "stream of lines" (jsonLines eventJson) eventJson [[Event "a\n" 1], [Event hardText 2, Event "" 3]],
            ways "stream in a field" (jsonStream linkJson (InField hardText (ArrayOf intJson))) intJson [[1], [2, 3]],
            pages "stream of octets" (octets "application/octet-stream" string) [["\0\xff"], ["ab", ""]],
            pages "stream of hexadecimal" (hexText "text/plain" string) [["\0\xff"], ["ab", ""]],
            pages "stream of a hexadecimal string" (jsonStream linkJson HexString) [["\0\xff"], ["ab", ""]],
            pages "stream of an empty hexadecimal string" (jsonStream linkJson HexString) [],
            pages "stream with a head" (jsonStream linkJson headed) [[Opens (Event "h" 1), Inside 1], [Inside 2]],
            pages "stream with a head only" (jsonStream linkJson headed) [[Opens (Event hardText 1)]],
            pages "stream with an empty head" (jsonStream linkJson bareHead) [[Opens (), Inside 1]],
            pages
              "stream of parts"
              (jsonStream linkJson parts)
              [[Opens (Event "h" 1), Inside 1, Inside 2, Opens (Event "i" 2)], [Opens (Event "j" 3), Inside 3]],
            pages "stream of no parts" (jsonStream linkJson parts) []
          ]
    -- a list and lines, whose items may come as bytes: the four ways that a
    -- handler gives them write the same
    ways :: Text -> Response (Stream a) -> Json a -> [[a]] -> IO [(Text, L.ByteString)]
    ways n r j ps = do
      plain' <- pages n r ps
      let at a = Encoded (B.lazyByteString (encodeJson j a)) a
      others <- mapM (sent r) [EncodedInHand (map at (concat ps)), PagedEncoded 1 (map (return . Just . map at) ps)]
      return (plain' <> [(n <> ", encoded " <> w, b) | (w, b) <- zip ["in hand", "in pages"] others])
    pages :: Text -> Response (Stream a) -> [[a]] -> IO [(Text, L.ByteString)]
    pages n r ps = do
      inHand <- sent r (InHand (concat ps))
      paged <- sent r (Paged 1 (map (return . Just) ps))
      return [(n <> ", in hand", inHand), (n <> ", in pages", paged)]
    calls' = do
      seen <- newIORef ""
      let node req = writeIORef seen req.body >> return (respond 401 "" "")
      withTcpServer node $ \port -> do
        t <- newTransport defaultTransportSettings (local port) >>= either (fail . T.unpack) return
        let sending :: Text -> Envelope -> (RpcClient -> IO x) -> IO (Text, L.ByteString)
            sending n env act = do
              _ <- act (RpcClient t env)
              b <- readIORef seen
              return ("JSON-RPC " <> n, L.fromStrict b)
        sequence
          [ sending "1.0" JsonRpc10 (\c -> rpc c noParams ()),
            sending "1.1" JsonRpc11 (\c -> rpc c noParams ()),
            sending "2.0" JsonRpc20 (\c -> rpc c noParams ()),
            sending "all parameters" JsonRpc10 (\c -> rpc c three (hardText, Just 1, Just True)),
            sending "an inner parameter absent" JsonRpc10 (\c -> rpc c three ("", Nothing, Just False)),
            sending "the last parameters absent" JsonRpc10 (\c -> rpc c three ("a", Nothing, Nothing)),
            sending "a stream" JsonRpc10 (\c -> rpcStrict c someNumbers ()),
            sending "a batch of one" JsonRpc10 (\c -> runBatch c (one noParams ())),
            sending
              "a batch"
              JsonRpc20
              (\c -> runBatch c ((,) <$> one noParams () <*> one three ("a", Just minBound, Nothing)))
          ]

-- | The body of an answer, its pieces put together as a server sends them.
sent :: Response o -> o -> IO L.ByteString
sent r o = whole ((r.send o).body)
  where
    whole = \case
      Bytes b -> return b
      Prepared set -> set >>= whole
      InPieces ps -> do
        got <- untilNothing ps.actions
        let between = B.toLazyByteString ps.between
            full = filter (not . L.null) got
        return (B.toLazyByteString ps.before <> L.intercalate between full <> B.toLazyByteString ps.after)
    untilNothing = \case
      [] -> return []
      a : as -> a >>= maybe (return []) (\b -> (b :) <$> untilNothing as)

errorText :: ToyError -> L.ByteString
errorText e = let (_, _, b) = errorAnswer toyErrors e in encoded b

-- | A codec that only documents a stream.
linkJson :: Json ()
linkJson = Json "Stream" (named "Stream" anything) (const (treeEncoding TNull)) (const (return ())) []
  where
    treeEncoding = toEncoding

headed :: JsonForm (Part Event Int)
headed = Headed eventJson "items" (ArrayOf intJson)

-- | A form whose head has no field of its own.
bareHead :: JsonForm (Part () Int)
bareHead =
  Headed (Json "Bare" (object []) (const (toEncoding (TObject []))) (const (return ())) []) "items" (ArrayOf intJson)

parts :: JsonForm (Part Event Int)
parts = ArrayOfParts headed

noParams :: Method () Int
noParams = method "getblockcount" "The height" (pure ()) intJson

three :: Method (Text, Maybe Int, Maybe Bool) Int
three =
  method
    "three"
    "Three parameters"
    ((,,) <$> param "a" textJson a <*> optionalParam "b" intJson b <*> optionalParam "c" booleanJson c)
    intJson
  where
    a (x, _, _) = x
    b (_, x, _) = x
    c (_, _, x) = x

someNumbers :: Method () (Stream Number)
someNumbers = streamMethod "numbers" "Some numbers" (pure ()) (ArrayOf numberJson)

postItem :: Endpoint Item ()
postItem =
  exampleRequests
    [Item (ItemId 1) "a \"b\"" [] Nothing]
    (post "Keep an item" (segment "item" *> body (jsonBody 1000 itemJson) id) (json linkJson))

postNumbers :: Endpoint [Number] ()
postNumbers = post "Keep numbers" (segment "numbers" *> body (jsonBody 1000 (list numberJson)) id) (json linkJson)

-- | An API with what the toy API has not: a file with everything that
-- 'Info' can say, bodies of JSON, a list of numbers with a default, an
-- integer that a double cannot hold, and streams with heads.
otherApi :: [Described]
otherApi =
  [ document postItem,
    document postNumbers,
    document
      ( get
          hardText
          ( segment "sums"
              *> ( (,)
                     <$> doc hardText (defaulted "n" 10 (bounded "Word64" :: Codec Word64) fst)
                     <*> defaulted "big" maxBound (bounded "Word64" :: Codec Word64) snd
                 )
          )
          (json (list (jsonExamples [1, 1000] word64Json)))
      ),
    document
      ( exampleAnswers
          [InHand [Opens (Event "h" 1), Inside 1]]
          (get "Parts" (segment "parts") (jsonStream linkJson parts))
      ),
    document (exampleAnswers [InHand [Event hardText 1]] (get "Lines" (segment "lines") (jsonLines eventJson))),
    document (get "Octets" (segment "octets") (octets "application/octet-stream" string)),
    document (deprecate (get "Hexadecimal" (segment "hex") (hexText "text/plain" (hexString Nothing))))
  ]
  where
    word64Json = known "Word64" (integerBetween (Just 0) (Just (2 ^ (64 :: Int) - 1))) :: Json Word64

-- | An API whose examples the file shows as choices, named by what they
-- are, and lines whose examples are those of their type.
examplesApi :: [Described]
examplesApi =
  [ document . exampleRequests choices . exampleAnswers choices $
      post "Choose" (segment "choose" *> body (jsonBody 1000 choiceJson) id) (json choiceJson),
    document . exampleAnswers ["short", long <> "a", long <> "b", "short"] $
      get "Text" (segment "text") (text textCodec),
    document (get "Lines" (segment "lines") (jsonLines (jsonExamples (items <> [short]) itemJson)))
  ]
  where
    long = T.replicate 38 "a" <> "\xe9\x1f600"
    -- the same in the first 39 characters of their JSON, more than 40 long
    items = [Item (ItemId 1) (T.replicate 30 "\xe9\x1f600" <> end) [] Nothing | end <- ["a", "b"]]
    -- short enough for its name to show the order of its fields
    short = Item (ItemId 3) "" [] (Just 1)
    choices = map Left (items <> [short]) <> [Right 5]
    choiceJson :: Json (Either Item Int)
    choiceJson =
      Json
        { name = "Choice",
          schema = anyOf [itemJson.schema, integer],
          encode = either itemJson.encode intJson.encode,
          decode = const (fail "written only"),
          examples = []
        }

otherInfo :: Info
otherInfo =
  (info hardText "2")
    { description = Just latin,
      contact = Just (Contact Nothing Nothing (Just "toy@example.com")),
      license = Just (License "MIT" (Just "https://example.com/licence")),
      servers = ["https://example.com/api", "/"],
      tags = [("a", hardText)]
    }

-- | A schema of every shape, bound and format.
theSchemas :: [(Text, Schema)]
theSchemas =
  [ ("string", string),
    ("string bounded", lengthBetween (Just 0) (Just 100) string),
    ("string bounded above", lengthBetween Nothing (Just 123456789) string),
    ("string with a format", withFormat "date-time" string),
    ("string of a pattern", matching (P.literal "a.\"\xe9" <> P.oneOrMore (P.charIn [('a', 'z')])) string),
    ("hexadecimal", hexString Nothing),
    ("hexadecimal of a length", hexString (Just 64)),
    ( "hexadecimal of either case",
      let s = string in s {shape = SString (Str Nothing Nothing (Just HexAny) Nothing Nothing)}
    ),
    ("decimal digits", decimalString),
    ("integer", integer),
    ("integer of 21 million coins", integerBetween (Just 0) (Just 2100000000000000)),
    ("integer above", integerBetween (Just (-5)) Nothing),
    ("integer below", integerBetween Nothing (Just (10 ^ (30 :: Int)))),
    ("number", number),
    ("boolean", boolean),
    ("null", nullSchema),
    ("array", array (array string)),
    ("object", object [field "a" string, optionalField "b\"" integer]),
    ("object without fields", object []),
    ("object of optional fields", object [optionalField "a" string]),
    ("object with others", openObject [field "a" string]),
    ("map", dictionary boolean),
    ("any of", anyOf [string, integer]),
    ("nullable", nullable string),
    ("enumeration", enum ["a", hardText]),
    ("constant string", constant (value "\"a\"")),
    ("constant value", constant (value "{\"b\":[1.50,null],\"a\":true}")),
    ("anything", anything),
    ("described", described hardText string),
    ( "with examples",
      withExamples (map value ["1", "{\"b\":1,\"a\":2}", "\"\\u00e9\"", "1e30", "0.10"]) (described "d" anything)
    ),
    ("named", named "Leaf" (described "a leaf" string)),
    ("named within", object [field "x" (named "Branch" (array (named "Leaf" (described "a leaf" string))))])
  ]
    <> [ ("integer of " <> n, integerBetween (Just lo) (Just hi))
       | (n, lo, hi) <-
           concat
             [ [("int" <> shown b, -(2 ^ (b - 1)), 2 ^ (b - 1) - 1), ("uint" <> shown b, 0, 2 ^ b - 1)]
             | b <- [8, 16, 32, 64 :: Int]
             ]
       ]

-- What is read.

-- | The readers, by name: what each makes of a document.
withReadings :: (Map.Map Text (L.ByteString -> IO ByteString) -> IO a) -> IO a
withReadings act = do
  answer <- newIORef (200, "")
  let server _ = (\(st, b) -> respond st "application/json" (L.toStrict b)) <$> readIORef answer
  withTcpServer server $ \port -> do
    let settings = defaultTransportSettings {connectionPerCall = True}
    t <- newTransport settings (local port) >>= either (fail . T.unpack) return
    c <- newClient toyErrors settings (local port) >>= either (fail . T.unpack) return
    act (Map.fromList (pureOnes <> served answer (RpcClient t JsonRpc10) c))
  where
    pureOnes = [(n, return . f) | (n, f) <- codecs <> forms <> bodies <> parameters <> checks]
    codecs =
      [ ("item", through itemJson),
        ("number", through numberJson),
        ("health", through healthJson),
        ("balances main", through (balancesJson Main)),
        ("balances test", through (balancesJson Test)),
        ("transaction", through txJson),
        ("database", through dbStatsJson),
        ("subscription", through subscribeJson),
        ("event", through eventJson),
        ("list", through (list numberJson)),
        ("nullable", through (nullableJson numberJson)),
        ("boolean", through booleanJson),
        ("Int", through intJson),
        ("Word32", through (known "Word32" integer :: Json Word32)),
        ("Word64", through (known "Word64" integer :: Json Word64)),
        ("Natural", through (known "Natural" integer :: Json Natural)),
        ("Integer", through (known "Integer" integer :: Json Integer)),
        ("Double", through doubleJson),
        ("Text", through textJson),
        ("Maybe Text", through (known "MaybeText" (nullable string) :: Json (Maybe Text))),
        ("Value", through valueJson)
      ]
    through j = inPieces (either (const "refused") (\x -> "=" <> L.toStrict (encodeJson j x)) . decodeJson j)
    -- each form, read whole and in chunks
    forms =
      concat
        [ form "list" (FormJson (ArrayOf numberJson)) (ofJson (ArrayOf numberJson)),
          form "field" (FormJson (InField "a" (ArrayOf numberJson))) (ofJson (InField "a" (ArrayOf numberJson))),
          form "hexadecimal string" (FormJson HexString) (ofJson HexString),
          form "head" (FormJson headed) (ofJson headed),
          form "parts" (FormJson parts) (ofJson parts),
          form "lines" (FormLines numberJson) (L.toStrict . L.concat . map ((<> "\n") . encodeJson numberJson)),
          form "octets" FormOctets BS.concat,
          form "hexadecimal" FormHex (TE.encodeUtf8 . encodeHex . BS.concat)
        ]
    ofJson f = either error' (L.toStrict . B.toLazyByteString) . written f
    error' why = error ("items that cannot be written: " <> T.unpack why)
    form :: Text -> Form a -> ([a] -> ByteString) -> [(Text, L.ByteString -> ByteString)]
    form n f items =
      [ ("whole " <> n, inPieces (either (const "refused") (("=" <>) . items) . wholeItems f)),
        ("chunks of " <> n, inChunks (readerOf Nothing f) items)
      ]
    -- a body of JSON, refused in the words that a client of a server sees
    bodies =
      [ ("request item", requested postItem (L.toStrict . encodeJson itemJson)),
        ("request numbers", requested postNumbers (L.toStrict . encodeJson (list numberJson))),
        ("request note", requested postNote (TE.encodeUtf8 . encodeHex))
      ]
    requested :: Endpoint i o -> (i -> ByteString) -> L.ByteString -> ByteString
    requested e out = inPieces $ \b -> case parseRequest e.request (Incoming [] [] [] (Just b)) of
      Left p -> "refused " <> L.toStrict (errorText (toyErrors.param p))
      Right i -> "=" <> out i
    -- the parameters of a call of JSON-RPC, as a server reads them
    parameters = [("parameters", maybe "refused" (TE.encodeUtf8 . parametersOf three) . decodedList)]
    parametersOf :: (Eq p, Show p) => Method p r -> [Value] -> Text
    parametersOf m vs = case m.params.run vs of
      Left why -> "refused " <> why
      Right (p, rest) ->
        "="
          <> shown p
          <> (if null rest then "" else ", left over " <> shown (length rest))
          <> either (", written back " <>) (const "") (paramsRoundTrip m p)
    checks =
      [ ("problems of " <> n, maybe "refused" (problems s) . decoded)
      | (n, s) <-
          [("Item", itemJson.schema), ("DbStats", dbStatsJson.schema), ("Balances", (balancesJson Main).schema)]
            <> theSchemas
      ]
    problems s v =
      "=" <> TE.encodeUtf8 (T.intercalate "; " [T.intercalate "." p.path <> ": " <> p.message | p <- validate s v])

-- | What a reader makes of a document cut into chunks of one, three and
-- seven bytes, and in one: where the size changes the result, all of them.
inAnyChunks :: ([ByteString] -> ByteString) -> L.ByteString -> ByteString
inAnyChunks f doc' =
  BS.intercalate " or, in other chunks, " (nub (map (f . chunksOf) [1, 3, 7, max 1 (BS.length strict)]))
  where
    chunksOf n = takeWhile (not . BS.null) (map (BS.take n . (`BS.drop` strict)) [0, n ..])
    strict = L.toStrict doc'

-- | What a reader of a lazy text makes of a document, whatever its chunks.
inPieces :: (L.ByteString -> ByteString) -> L.ByteString -> ByteString
inPieces f = inAnyChunks (f . L.fromChunks)

-- | What a reader of chunks makes of a document: the items, and the bytes
-- after the value if there are any, or the items that it gave before it
-- failed.
inChunks :: Reader a -> ([a] -> ByteString) -> L.ByteString -> ByteString
inChunks reader items = inAnyChunks (go [] reader)
  where
    go got r = \case
      [] -> either (const (refused got)) (\xs -> "=" <> allOf (xs : got)) r.ends
      c : cs -> case r.feed c of
        Left _ -> refused got
        Right (xs, More r') -> go (xs : got) r' cs
        Right (xs, Done rest)
          | BS.null beyond -> "=" <> allOf (xs : got)
          | otherwise -> "=" <> allOf (xs : got) <> " then " <> beyond
          where
            beyond = rest <> BS.concat cs
    allOf = items . concat . reverse
    refused got
      | all null got = "refused"
      | otherwise = "refused after " <> allOf got

-- | The readers of answers, through a server that gives the document.
served :: IORef (Int, L.ByteString) -> RpcClient -> Client ToyError -> [(Text, L.ByteString -> IO ByteString)]
served answer c client =
  [ ("answer 200", \b -> given 200 b >> endpointResult <$> call client bestItem ()),
    ("answer 404", \b -> given 404 b >> endpointResult <$> call client bestItem ()),
    ("JSON-RPC 200", \b -> given 200 b >> result (encodeJson numberJson) <$> rpc c aNumber ()),
    ("JSON-RPC 500", \b -> given 500 b >> result (encodeJson numberJson) <$> rpc c aNumber ()),
    ("JSON-RPC value", \b -> given 200 b >> result (encodeJson valueJson) <$> rpc c aValue ()),
    ( "JSON-RPC stream",
      \b ->
        given 200 b >> result (encodeJson (list numberJson)) <$> withRpc c someNumbers () pulled
    ),
    ( "JSON-RPC stream read whole",
      \b ->
        given 200 b >> result (encodeJson (list numberJson)) <$> rpcStrict c someNumbers ()
    ),
    ( "JSON-RPC batch",
      \b -> do
        given 200 b
        r <- runBatch c ((\x y -> [x, y]) <$> one aNumber () <*> one aNumber ())
        return
          ( either
              failure
              (BS.intercalate " and " . map (either rpcError (("=" <>) . L.toStrict . encodeJson numberJson)))
              r
          )
    )
  ]
  where
    given st b = writeIORef answer (st, b)
    aNumber = method "number" "" (pure ()) numberJson
    aValue = method "value" "" (pure ()) valueJson
    pulled next = next >>= maybe (return []) (\x -> (x :) <$> pulled next)
    endpointResult = \case
      Right x -> "=" <> L.toStrict (encodeJson itemJson x)
      Left (Refused _ e) -> "refused by the API: " <> L.toStrict (errorText e)
      Left (Unexpected _ b) -> "unexpected " <> L.toStrict b
      Left (Undecodable _ _) -> "undecodable"
      Left other -> error ("not an answer: " <> show other)
    result :: (a -> L.ByteString) -> Either RpcFailure a -> ByteString
    result out = either failure (("=" <>) . L.toStrict . out)
    failure = \case
      RpcFailed e -> rpcError e
      RpcRefused _ b -> "refused by the server: " <> L.toStrict b
      RpcMalformed _ -> "malformed"
      other -> error ("not an answer: " <> show other)
    rpcError e =
      "error "
        <> C.pack (show e.code)
        <> " "
        <> TE.encodeUtf8 e.message
        <> maybe "" ((" with " <>) . L.toStrict . encodeJson valueJson) e.errorData

shown :: (Show a) => a -> Text
shown = T.pack . show

local :: Int -> Text
local port = "http://127.0.0.1:" <> shown port <> "/"

-- | What the readers make now of the documents of the file.
readings :: [[ByteString]] -> IO [(ByteString, ByteString, ByteString)]
readings recorded = withReadings $ \readers ->
  forM recorded $ \case
    n : document' : _
      | Just reader <- Map.lookup (TE.decodeUtf8 n) readers -> do
          r <- reader (unescaped document') >>= evaluate
          return (n, document', escaped (L.fromStrict r))
    l -> fail ("not a line of a reader and a document: " <> show (map (BS.take 100) l))

spec :: Spec
spec = describe "the JSON on record" $ do
  again <- runIO (isJust <$> lookupEnv "WARPY_RECORD")
  when again . it "is made again" $ do
    old <- mapM BS.readFile [writtenFile, recordedReadings]
    ws <- writings
    BS.writeFile writtenFile (C.unlines [TE.encodeUtf8 n <> "\t" <> escaped b | (n, b) <- ws])
    rs <- linesOf recordedReadings >>= readings
    BS.writeFile recordedReadings (C.unlines [BS.intercalate "\t" [n, d, r] | (n, d, r) <- rs])
    new <- mapM BS.readFile [writtenFile, recordedReadings]
    when (old /= new) (expectationFailure "the files changed: read the difference")
  it "is written the same" $ do
    recorded <- linesOf writtenFile
    now <- writings
    map (TE.encodeUtf8 . fst) now `shouldBe` map (BS.concat . take 1) recorded
    forM_ (zip recorded now) $ \(l, (n, b)) ->
      same (T.unpack n) (BS.concat (drop 1 l)) (escaped b)
  it "is read the same" $ do
    recorded <- linesOf recordedReadings
    now <- readings recorded
    recorded `shouldSatisfy` (not . null)
    forM_ (zip recorded now) $ \(l, (n, d, r)) ->
      same (C.unpack (n <> " of " <> BS.take 200 d)) (BS.concat (drop 2 l)) r
  it "has documents of every reader" $ do
    used <- map (BS.concat . take 1) <$> linesOf recordedReadings
    withReadings (return . filter (`notElem` used) . map TE.encodeUtf8 . Map.keys) `shouldReturn` []
