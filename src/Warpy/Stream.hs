{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}

-- |
-- Module      : Warpy.Stream
-- Copyright   : (c) 2026 JP Rupp
-- License     : MIT
-- Maintainer  : jprupp@protonmail.ch
-- Stability   : experimental
-- Portability : POSIX
--
-- Answers that are sent and read in parts: the long lists of an API, a
-- stream of events, the bytes of a raw block.
--
-- = The problem
--
-- An answer read whole is held whole: by the server, which encodes it
-- before it sends the first byte, and by the client, which reads the last
-- byte before it gives the first item. A list of thousands of
-- transactions, or a block of hundreds of megabytes in hexadecimal, then
-- costs as much memory as it is long, on both sides.
--
-- = The idea
--
-- An endpoint whose response is a t'Stream' is sent and read in parts by
-- its description alone. Its handler gives pages of items, each read by an
-- action ('stream'), and the server sends each page as it is read, a few
-- read ahead (@Warpy.Server@ of warpy-server). Its client reads items one
-- at a time as they come ('Warpy.Client.withCall', 'Warpy.Client.callEach',
-- 'Warpy.Client.withSource'). Each side holds a few pages or one item, not
-- the answer.
--
-- The t'Form' of a stream says how its items are written and read: a JSON
-- array, JSON lines, a string of hexadecimal, bytes as they are, or one of
-- those under the first field of a JSON object. The server writes with it
-- ('framing'), the client reads with it ('readerOf'), and the bytes on the
-- wire are those of the same answer sent whole.
--
-- = Reading a stream whole is the exception, and says so
--
-- 'Warpy.Client.call' does not compile on a stream ('Whole'): the call
-- that reads it whole is 'Warpy.Client.callStrict', a name that says what
-- it costs. A response that is small by nature is described whole
-- ('Warpy.Response.jsonListStrict').
module Warpy.Stream
  ( -- * Streams
    Stream (..),
    Encoded (..),
    stream,
    streamUntil,
    streamEncoded,
    streamOf,
    streamOfEncoded,
    readingAhead,
    defaultReadAhead,
    drain,
    Whole,

    -- * Forms
    Form (..),
    JsonForm (..),
    Part (..),
    Framing (..),
    framing,
    Writer (..),
    writerOf,
    placed,
    written,
    wholeItems,
    jsonItems,

    -- * Reading
    Reader (..),
    Next (..),
    Cut (..),
    readerOf,
  )
where

import Data.Bytewise.Json (Value (..))
import Data.Bytewise.Json qualified as A
import Data.Bytewise.Json.KeyMap qualified as KM
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Base16 qualified as B16
import Data.ByteString.Builder (Builder)
import Data.ByteString.Builder qualified as B
import Data.ByteString.Lazy qualified as L
import Data.ByteString.Unsafe qualified as BU
import Data.Foldable (foldlM, toList)
import Data.Kind (Constraint, Type)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Word (Word8)
import GHC.TypeLits (ErrorMessage (..), TypeError)
import Warpy.Json (Json (..), decodeJson, decodeJsonValue, list)

-- | The items of an answer, as the server gives them and as the client
-- holds what it read whole.
data Stream a
  = -- | items in hand, sent as one body: a list that the handler has
    -- already read, or what 'Warpy.Client.callStrict' read
    InHand [a]
  | -- | 'InHand', of items whose bytes are at hand: each a t'Encoded'
    EncodedInHand [Encoded a]
  | -- | pages of items, each read by an action, so many read ahead of the
    -- network; an action that gives 'Nothing' ends the stream there, and
    -- the actions after it are not run
    Paged !Int [IO (Maybe [a])]
  | -- | 'Paged', of items whose bytes are at hand: each a t'Encoded'
    PagedEncoded !Int [IO (Maybe [Encoded a])]

-- | An item with the bytes that its codec writes for it, already at hand:
-- a transaction stored serialized, whose JSON is the hexadecimal of those
-- bytes. A list or lines of JSON sends the bytes as they are, with no
-- decoding and no encoding again; the item itself, lazy, is decoded only
-- if read ('drain', or a form that does not write items as JSON). The
-- bytes must be those that the codec of the response writes for the item:
-- the stream keeps its type, and the client reads them with that codec.
data Encoded a = Encoded
  { -- | the JSON of the item, as its codec writes it
    bytes :: !Builder,
    -- | the item
    value :: a
  }

-- | 'stream' of items whose bytes are at hand.
streamEncoded :: [IO [Encoded a]] -> Stream a
streamEncoded = PagedEncoded defaultReadAhead . map (fmap Just)

-- | Pages of items, each read by an action, 'defaultReadAhead' ahead.
stream :: [IO [a]] -> Stream a
stream = streamUntil . map (fmap Just)

-- | 'stream' whose actions may end it: 'Nothing' ends it, as a paged read
-- that finds its last page short, or a source of events that closes. The
-- list of actions may have no end.
streamUntil :: [IO (Maybe [a])] -> Stream a
streamUntil = Paged defaultReadAhead

-- | Items in hand, sent as one body.
streamOf :: [a] -> Stream a
streamOf = InHand

-- | 'streamOf' of items whose bytes are at hand: the answer is the one that
-- 'streamOf' gives for the items, headers included, without encoding them
-- again. For a list that one read has given whole; 'streamEncoded' is for one
-- that comes in pages, and the server cannot tell that it is short.
streamOfEncoded :: [Encoded a] -> Stream a
streamOfEncoded = EncodedInHand

-- | How many pages the server reads ahead of the network.
readingAhead :: Int -> Stream a -> Stream a
readingAhead n = \case
  Paged _ ps -> Paged n ps
  PagedEncoded _ ps -> PagedEncoded n ps
  s -> s

-- | Four pages read ahead: enough to keep the reading and the network both
-- busy, few enough that a slow client costs a few pages of memory.
defaultReadAhead :: Int
defaultReadAhead = 4

-- | All the items of a stream, its actions run in order: for tests and
-- for what reads a stream whole.
drain :: Stream a -> IO [a]
drain = \case
  InHand xs -> return xs
  EncodedInHand xs -> return (map (.value) xs)
  Paged _ ps -> go ps
  PagedEncoded _ ps -> go (map (fmap (fmap (map (.value)))) ps)
  where
    go [] = return []
    go (p : more) =
      p >>= \case
        Nothing -> return []
        Just xs -> (xs <>) <$> go more

-- | That an answer is read whole: true of every type but a t'Stream', on
-- which it is an error of the compiler that names the calls to use.
type family Whole (o :: Type) :: Constraint where
  Whole (Stream a) =
    TypeError
      ( 'Text "The answer of this endpoint is a stream: read it with callEach, withCall or withSource,"
          ':$$: 'Text "or whole, at the cost of its length in memory, with callStrict."
      )
  Whole (Either a b) = (Whole a, Whole b)
  Whole o = ()

-- | How the items of a stream are written and read.
data Form a where
  -- | a JSON value made of the items ('JsonForm')
  FormJson :: JsonForm a -> Form a
  -- | JSON values, one a line (@application\/x-ndjson@)
  FormLines :: Json a -> Form a
  -- | bytes as they are, each item a part of the body
  FormOctets :: Form ByteString
  -- | bytes in hexadecimal, as text without quotes, each item a part of
  -- the bytes: haskoin-store's raw blocks of Blockchain.info. White space
  -- is skipped when read.
  FormHex :: Form ByteString

-- | How the items of a stream make one JSON value.
data JsonForm a where
  -- | a JSON array of the items
  ArrayOf :: Json a -> JsonForm a
  -- | a JSON string, the items being parts of the bytes that it holds in
  -- hexadecimal: haskoin-store's raw blocks
  HexString :: JsonForm ByteString
  -- | a JSON object whose first field, of the name given, holds the value:
  -- @{\"result\": ...}@. A reader takes the fields after it, if any, whole,
  -- as JSON-RPC's @error@ and @id@.
  InField :: Text -> JsonForm a -> JsonForm a
  -- | a JSON object written in parts: the fields of a head, then a last
  -- field, of the name given, whose value the items after the head make in
  -- the inner form. The stream is one 'Opens' with the head, then the
  -- 'Inside' items: @Headed blockHead \"tx\" (ArrayOf tx)@ writes
  -- @{\"hash\":…,\"tx\":[…]}@ with the transactions streamed. The head's
  -- codec writes an object, without the field of the name given.
  Headed :: Json h -> Text -> JsonForm a -> JsonForm (Part h a)
  -- | a JSON array of values written in parts, each begun by an 'Opens'
  -- item: @ArrayOfParts (Headed blockHead \"tx\" (ArrayOf tx))@ writes a
  -- list of blocks, each with its transactions streamed. Forms nest to any
  -- depth: the inner form of a 'Headed' may be an 'ArrayOfParts' too.
  ArrayOfParts :: JsonForm (Part h a) -> JsonForm (Part h a)

-- | An item of a stream of values written in parts ('Headed',
-- 'ArrayOfParts'): the head of a value, which begins it, or an item inside
-- the value begun last.
data Part h a
  = Opens h
  | Inside a
  deriving stock (Eq, Show)

-- | What the server writes: before the first page, between two, after the
-- last, and each page. A page without items writes nothing, and no
-- separator is written for it.
data Framing a = Framing
  { before :: Builder,
    between :: Builder,
    after :: Builder,
    page :: [a] -> Builder,
    -- | a page of the JSON of its items, at hand as t'Encoded' items, for the forms
    -- whose items are written as JSON: lists and lines
    pageOfJson :: Maybe ([Builder] -> Builder)
  }

-- | How a form is written, when its separators depend on nothing but the
-- form: every form but those with 'Headed' or 'ArrayOfParts', which
-- 'placed' tells apart and 'writerOf' writes.
framing :: Form a -> Framing a
framing = \case
  FormJson f -> jsonFraming f
  FormLines j ->
    let line b = b <> "\n"
     in Framing mempty mempty mempty (inGroups (\x -> j.encode x <> A.unsafeBytes "\n")) (Just (foldMap line))
  FormOctets -> Framing mempty mempty mempty (foldMap B.byteString) Nothing
  FormHex -> Framing mempty mempty mempty (foldMap B.byteStringHex) Nothing
  where
    jsonFraming :: JsonForm b -> Framing b
    jsonFraming = \case
      ArrayOf j -> Framing "[" "," "]" (items j.encode) (Just commaSeparated)
      HexString -> Framing "\"" mempty "\"" (foldMap B.byteStringHex) Nothing
      InField k f ->
        let r = jsonFraming f
         in r {before = "{" <> A.fromEncoding (A.text k) <> ":" <> r.before, after = r.after <> "}"}
      Headed {} -> error "Warpy.Stream.framing: a Headed form is written by writerOf"
      ArrayOfParts _ -> error "Warpy.Stream.framing: an ArrayOfParts form is written by writerOf"
    items enc = \case
      [] -> mempty
      x : xs -> A.fromEncoding (enc x) <> inGroups (\y -> A.unsafeBytes "," <> enc y) xs
    commaSeparated = \case
      [] -> mempty
      x : xs -> x <> foldMap ("," <>) xs

-- | Items written one after the other, 64 in each buffer: an 'A.Encoding' is
-- written whole, so one for each item would take a buffer for each, and one
-- for all of them would hold a long list in memory before its first byte is
-- sent.
inGroups :: (a -> A.Encoding) -> [a] -> Builder
inGroups enc = \case
  [] -> mempty
  xs -> let (now, later) = splitAt 64 xs in A.fromEncoding (foldMap enc now) <> inGroups enc later

-- | Whether the separators of a JSON form depend on the items before
-- them: a form with 'Headed' or 'ArrayOfParts', which 'writerOf' writes;
-- the others are written by 'framing'.
placed :: JsonForm a -> Bool
placed = \case
  ArrayOf _ -> False
  HexString -> False
  InField _ f -> placed f
  Headed {} -> True
  ArrayOfParts _ -> True

-- | How a JSON form is written, item by item: what comes before the first
-- item; the state before it; the bytes of an item, which depend on nothing
-- else, so that items are encoded in any thread; what comes before an
-- item, by the state that the items before it left, and the state after
-- it; and what closes the value, by the state at its end. A 'Left' is a
-- stream that is not of the form: an item before its head, a second head
-- in one object, an object without its head.
data Writer a
  = forall s.
    Writer
      Builder
      s
      (a -> Either Text Builder)
      (s -> a -> Either Text (Builder, s))
      (s -> Either Text Builder)

-- | The writer of a JSON form.
writerOf :: JsonForm a -> Writer a
writerOf = \case
  ArrayOf j ->
    let place first _ = Right (if first then mempty else ",", False)
     in Writer "[" True (Right . A.fromEncoding . j.encode) place (const (Right "]"))
  HexString -> Writer "\"" () (Right . B.byteStringHex) (\_ _ -> Right (mempty, ())) (const (Right "\""))
  InField k f -> case writerOf f of
    Writer o s0 b p c -> Writer ("{" <> A.fromEncoding (A.text k) <> ":" <> o) s0 b p (fmap (<> "}") . c)
  Headed j k f -> case writerOf f of
    Writer o s0 b p c ->
      let bytes = \case
            Opens h -> (<> o) <$> headOf j k h
            Inside x -> b x
          place st x = case (st, x) of
            (Nothing, Opens _) -> Right (mempty, Just s0)
            (Just _, Opens _) -> Left "a second head in one object"
            (Nothing, Inside _) -> Left "an item before the head of its object"
            (Just s, Inside y) -> fmap Just <$> p s y
          close = \case
            Nothing -> Left "an object without its head"
            Just s -> (<> "}") <$> c s
       in Writer mempty Nothing bytes place close
  ArrayOfParts f -> case writerOf f of
    Writer o s0 b p c ->
      let place st x = case (st, x) of
            (Nothing, Opens _) -> do
              (sep, s') <- p s0 x
              Right (o <> sep, Just s')
            (Just s, Opens _) -> do
              end <- c s
              (sep, s') <- p s0 x
              Right (end <> "," <> o <> sep, Just s')
            (Nothing, Inside _) -> Left "an item before the head of its value"
            (Just s, Inside _) -> fmap Just <$> p s x
          close = \case
            Nothing -> Right "]"
            Just s -> (<> "]") <$> c s
       in Writer "[" Nothing b place close

-- | The bytes of a head: its object without the closing brace, then the
-- name of the field that the items fill.
headOf :: Json h -> Text -> h -> Either Text Builder
headOf j k h =
  case BS.unsnoc (trimmed (L.toStrict (A.encodingToLazyByteString (j.encode h)))) of
    Just (fields, 125)
      | trimmed fields == "{" -> Right ("{" <> key)
      | "{" `BS.isPrefixOf` fields -> Right (B.byteString fields <> "," <> key)
    _ -> Left ("the head of a field " <> k <> " is not a JSON object")
  where
    key = A.fromEncoding (A.text k) <> ":"
    trimmed = BS.dropWhileEnd blank . BS.dropWhile blank

-- | A whole value of a JSON form, written from its items.
written :: JsonForm a -> [a] -> Either Text Builder
written f ys = case writerOf f of
  Writer o s0 b p c -> do
    let go (acc, s) y = do
          bytes <- b y
          (sep, s') <- p s y
          Right (acc <> sep <> bytes, s')
    (body, s) <- foldlM go (mempty, s0) ys
    end <- c s
    Right (o <> body <> end)

-- | The items of a whole body of a form, or why it is not one.
wholeItems :: Form a -> L.ByteString -> Either Text [a]
wholeItems = \case
  FormJson f -> \bytes -> either (Left . T.pack) (jsonItems f) (A.eitherDecode bytes)
  FormLines j -> mapM (decodeJson j) . filter (not . L.all blank) . L.split 10
  FormOctets -> \bytes -> Right [L.toStrict bytes | not (L.null bytes)]
  FormHex -> \bytes ->
    (\b -> [b | not (BS.null b)]) . fst <$> unhex BS.empty (BS.filter (not . blank) (L.toStrict bytes)) True

-- | The items of a JSON value of a form, or why it is not one.
jsonItems :: JsonForm a -> Value -> Either Text [a]
jsonItems f v = case (f, v) of
  (ArrayOf j, _) -> decodeJsonValue (list j) v
  (HexString, String t) -> (\b -> [b | not (BS.null b)]) . fst <$> unhex BS.empty (TE.encodeUtf8 t) True
  (HexString, _) -> Left "not a string of hexadecimal"
  (InField k g, Object o) -> case KM.lookup k o of
    Just inner -> jsonItems g inner
    Nothing -> Left ("no field " <> k)
  (InField k _, _) -> Left ("not an object with a field " <> k)
  (Headed j k g, Object o) -> case KM.lookup k o of
    Just inner -> do
      h <- decodeJsonValue j (Object (KM.delete k o))
      xs <- jsonItems g inner
      Right (Opens h : map Inside xs)
    Nothing -> Left ("no field " <> k)
  (Headed _ k _, _) -> Left ("not an object with a field " <> k)
  (ArrayOfParts g, Array xs) -> concat <$> mapM (jsonItems g) (toList xs)
  (ArrayOfParts _, _) -> Left "not a list"

-- | Why a stream cannot be read on.
data Cut
  = -- | a part held for an item not complete yet passed the bound
    ItemTooLarge !Int
  | -- | the bytes are not of the form, or the body ends before its end
    NotOfForm !Text
  deriving stock (Eq, Show)

-- | What a reader does after a chunk.
data Next a
  = -- | it reads on
    More (Reader a)
  | -- | the value ended: the bytes after it
    Done ByteString

-- | A reader of a stream, fed the chunks of a body as they come: each
-- chunk gives the items that it completes.
data Reader a = Reader
  { feed :: ByteString -> Either Cut ([a], Next a),
    -- | the body ends here: the last items, or why it is not whole
    ends :: Either Cut [a]
  }

-- | A reader of a form, under a bound on the bytes of an item, if any:
-- an item or a line, complete or not yet, that is longer than the bound
-- cuts the reading with 'ItemTooLarge'. The bytes of a 'HexString',
-- 'FormOctets' or 'FormHex' stream are handed over as they come, and need no
-- bound.
readerOf :: Maybe Int -> Form a -> Reader a
readerOf bound = \case
  FormJson f -> jsonReader bound f
  FormLines j -> linesReader bound j
  FormOctets -> octets
  FormHex -> hexText BS.empty
  where
    octets = Reader (\chunk -> Right ([chunk | not (BS.null chunk)], More octets)) (Right [])
    -- carry: a digit of a byte whose other digit is in the next chunk
    hexText carry =
      Reader
        { feed = \chunk -> do
            (bytes, carry') <- either (Left . NotOfForm) Right (unhex carry (BS.filter (not . blank) chunk) False)
            Right ([bytes | not (BS.null bytes)], More (hexText carry')),
          ends = if BS.null carry then Right [] else Left (NotOfForm "hexadecimal of an odd length")
        }

-- | The cut for a size over the bound, if there is a bound and the size
-- passes it.
overBound :: Maybe Int -> Int -> Maybe Cut
overBound bound n = case bound of
  Just b | n > b -> Just (ItemTooLarge b)
  _ -> Nothing

-- | A reader of a JSON form.
jsonReader :: Maybe Int -> JsonForm a -> Reader a
jsonReader bound = \case
  ArrayOf j -> itemsReader bound j
  HexString -> hexReader
  InField k f -> fieldReader bound k (jsonReader bound f)
  Headed j k f -> headedReader bound j k (jsonReader bound f)
  ArrayOfParts f -> partsReader (jsonReader bound f)

-- | A reader of JSON values one a line. A last line without its newline is
-- read too; lines of white space are skipped.
linesReader :: Maybe Int -> Json a -> Reader a
linesReader bound j = go 0 []
  where
    -- the bytes of the line being read, newest first, and how many
    go size partial = Reader {feed, ends = lineItems [L.fromChunks (reverse partial)]}
      where
        feed chunk = case BS.split 10 chunk of
          [] -> Right ([], More (go size partial))
          [only]
            | Just cut <- overBound bound (size + BS.length only) -> Left cut
            | otherwise -> Right ([], More (go (size + BS.length only) (only : partial)))
          first : rest ->
            let ended = L.fromChunks (reverse (first : partial)) : map L.fromStrict (init rest)
                lastPart = last rest
                next
                  | Just cut <- overBound bound (BS.length lastPart) = Left cut
                  | otherwise = Right $ More (go (BS.length lastPart) [lastPart])
             in upTo item (filter (not . L.all blank) ended) next
    lineItems ls = mapM item (filter (not . L.all blank) ls)
    item l
      | Just cut <- overBound bound (fromIntegral (L.length l)) = Left cut
      | otherwise = either (Left . NotOfForm) Right (decodeJson j l)

-- | A reader of a JSON array, item by item.
itemsReader :: Maybe Int -> Json a -> Reader a
itemsReader bound j = go startScan
  where
    go s =
      Reader
        { feed = \chunk -> case scan s chunk of
            Left why -> Left (NotOfForm why)
            Right (s', raw, rest) ->
              let next
                    | Just cut <- overBound bound (sum (map BS.length s'.partial)) = Left cut
                    | s'.finished = Right (Done rest)
                    | otherwise = Right (More (go s'))
               in upTo item raw next,
          ends = Left (NotOfForm "the list ends before its end")
        }
    item raw
      | Just cut <- overBound bound (fromIntegral (L.length raw)) = Left cut
      | otherwise = either (Left . NotOfForm) Right (decodeJson j raw)

-- | The items of a chunk, decoded in order. A failure after the first item
-- hands over those before it, and the reader then fails, at the next chunk
-- or at the end: what a client got before a fault is not taken back.
upTo :: (b -> Either Cut a) -> [b] -> Either Cut (Next a) -> Either Cut ([a], Next a)
upTo f = go []
  where
    go acc [] next = case next of
      Right n -> Right (reverse acc, n)
      Left why
        | null acc -> Left why
        | otherwise -> Right (reverse acc, More (failing why))
    go acc (b : bs) next = case f b of
      Right x -> go (x : acc) bs next
      Left why
        | null acc -> Left why
        | otherwise -> Right (reverse acc, More (failing why))

-- | A reader that has failed.
failing :: Cut -> Reader a
failing why = Reader {feed = const (Left why), ends = Left why}

-- | Where the reading of an array stands between two chunks.
data Scan = Scan
  { begun :: !Bool,
    finished :: !Bool,
    depth :: !Int,
    inString :: !Bool,
    escaped :: !Bool,
    -- | the bytes of the item being read, from earlier chunks, newest first
    partial :: ![ByteString]
  }

-- | Before the array.
startScan :: Scan
startScan = Scan False False 0 False False []

-- | Read a chunk of an array: the items that it ends, where the reading
-- stands, and the bytes after the array if it ended.
scan :: Scan -> ByteString -> Either Text (Scan, [L.ByteString], ByteString)
scan s0 chunk = go s0 0 0 []
  where
    n = BS.length chunk
    -- i: the byte; from: where the bytes of the current item start in this
    -- chunk; done: the items read, newest first
    go s i from done
      | i >= n = Right (s {partial = BS.drop from chunk : s.partial}, reverse done, BS.empty)
      | not s.begun =
          if blank w
            then go s (i + 1) (i + 1) done
            else
              if w == 91
                then go s {begun = True} (i + 1) (i + 1) done
                else Left "the answer is not a JSON array"
      | s.inString =
          if s.escaped
            then go s {escaped = False} (i + 1) from done
            else case w of
              92 -> go s {escaped = True} (i + 1) from done
              34 -> go s {inString = False} (i + 1) from done
              _ -> go s (nextInString i) from done
      | otherwise = case w of
          34 -> go s {inString = True} (i + 1) from done
          123 -> go s {depth = s.depth + 1} (i + 1) from done
          91 -> go s {depth = s.depth + 1} (i + 1) from done
          125 -> go s {depth = s.depth - 1} (i + 1) from done
          93
            | s.depth > 0 -> go s {depth = s.depth - 1} (i + 1) from done
            | otherwise ->
                Right (s {finished = True, partial = []}, reverse (itemOf s i from done), BS.drop (i + 1) chunk)
          44
            | s.depth == 0 -> go s {partial = []} (i + 1) (i + 1) (itemOf s i from done)
          -- the next byte that matters, found in one search (after this
          -- one, which may be a comma inside an item)
          _ -> go s (skipTo structural (i + 1)) from done
      where
        w = BU.unsafeIndex chunk i
    -- the first byte from i on that the predicate takes, or the end
    skipTo p i = maybe n (+ i) (BS.findIndex p (BU.unsafeDrop i chunk))
    -- the next quote or backslash in a string, found with memchr: strings
    -- are most of a list, and few have a backslash
    nextInString i =
      let rest = BU.unsafeDrop i chunk
          quote = fromMaybe (BS.length rest) (BS.elemIndex 34 rest)
       in i + fromMaybe quote (BS.elemIndex 92 (BS.take quote rest))
    structural b = b == 34 || b == 44 || b == 91 || b == 93 || b == 123 || b == 125
    -- the item that ends at byte i, if it is not blank (the end of an empty
    -- array)
    itemOf (Scan {partial = p}) i from done =
      let bytes = L.fromChunks (reverse (BS.take (i - from) (BS.drop from chunk) : p))
       in if L.all blank bytes then done else bytes : done

-- | A reader of a JSON string of hexadecimal: each chunk gives the bytes
-- that it completes.
hexReader :: Reader ByteString
hexReader = before
  where
    before =
      Reader
        { feed = \chunk -> case BS.dropWhile blank chunk of
            rest
              | BS.null rest -> Right ([], More before)
              | BS.head rest == 34 -> (inside BS.empty).feed (BS.tail rest)
              | otherwise -> Left (NotOfForm "not a string of hexadecimal"),
          ends = Left (NotOfForm "the answer is empty")
        }
    -- carry: a digit of a byte whose other digit is in the next chunk
    inside carry =
      Reader
        { feed = \chunk -> do
            let (digits, rest) = BS.break (== 34) chunk
                closed = not (BS.null rest)
            (bytes, carry') <- either (Left . NotOfForm) Right (unhex carry digits closed)
            Right ([bytes | not (BS.null bytes)], if closed then Done (BS.tail rest) else More (inside carry')),
          ends = Left (NotOfForm "the string ends before its end")
        }

-- | Bytes from hexadecimal digits, after a digit carried from before: the
-- bytes, and a digit left over for the next chunk. At the end of the
-- string none may be left over.
unhex :: ByteString -> ByteString -> Bool -> Either Text (ByteString, ByteString)
unhex carry digits final
  | final && odd (BS.length all') = Left "hexadecimal of an odd length"
  | otherwise = case B16.decode (BS.take (2 * count) all') of
      Left _ -> Left "not hexadecimal"
      Right bytes -> Right (bytes, BS.copy (BS.drop (2 * count) all'))
  where
    all' = carry <> digits
    count = BS.length all' `div` 2

-- | A reader of a value under the first field of an object: the opening
-- up to the value, the value, then the rest of the object, whose bytes are
-- read whole (bounded) and must close it.
fieldReader :: Maybe Int -> Text -> Reader a -> Reader a
fieldReader bound k inner = opening BS.empty
  where
    key = L.toStrict (B.toLazyByteString (A.fromEncoding (A.text k)))
    -- the bytes of the opening read so far: a few
    opening held =
      Reader
        { feed = \chunk -> case open (held <> chunk) of
            Left why -> Left (NotOfForm why)
            Right Nothing
              | BS.length (held <> chunk) > 4096 -> Left (NotOfForm "an object too long before its value")
              | otherwise -> Right ([], More (opening (held <> chunk)))
            Right (Just rest) -> value [] inner rest,
          ends = Left (NotOfForm "the answer ends before its value")
        }
    -- @{ "k" :@ and the bytes after it; 'Nothing' if more bytes are needed
    open bytes = do
      a <- token 123 (BS.dropWhile blank bytes)
      case a of
        Nothing -> Right Nothing
        Just afterBrace -> do
          let b = BS.dropWhile blank afterBrace
          if BS.length b < BS.length key
            then if b `BS.isPrefixOf` key then Right Nothing else Left ("no field " <> k <> " first")
            else
              if key `BS.isPrefixOf` b
                then
                  token 58 (BS.dropWhile blank (BS.drop (BS.length key) b)) >>= \case
                    Nothing -> Right Nothing
                    Just rest -> Right (Just rest)
                else Left ("no field " <> k <> " first")
    token w bytes
      | BS.null bytes = Right Nothing
      | BS.head bytes == w = Right (Just (BS.tail bytes))
      | otherwise = Left "not the object of the answer"
    -- feed the inner reader; once it is done, the rest of the object
    value acc r bytes = case r.feed bytes of
      Left cut -> Left cut
      Right (items, More r') -> Right (acc <> items, More (reading r'))
      Right (items, Done rest) -> fmap (\(more, step) -> (acc <> items <> more, step)) (closing (closeScan 0) rest)
    reading r = Reader {feed = value [] r, ends = r.ends >>= \_ -> Left (NotOfForm "the object ends before its end")}
    -- after the value: the other fields, if any, then the brace
    closing s bytes = case closeScan' s bytes of
      Left why -> Left (NotOfForm why)
      Right (Left s')
        | Just cut <- overBound bound s'.size -> Left cut
        | otherwise -> Right ([], More (Reader (closing s') (Left (NotOfForm "the object ends before its end"))))
      Right (Right rest) -> Right ([], Done rest)

-- | The items of a reader, changed.
mapReader :: (a -> b) -> Reader a -> Reader b
mapReader f r =
  Reader
    { feed = \chunk -> fmap (\(xs, n) -> (map f xs, mapNext n)) (r.feed chunk),
      ends = map f <$> r.ends
    }
  where
    mapNext = \case
      More r' -> More (mapReader f r')
      Done rest -> Done rest

-- | A reader of an object written in parts ('Headed'): the fields of its
-- head, read whole (bounded) up to the field of the name given, then the
-- items of that field's value, then the rest of the object, read whole
-- (bounded), which must close it.
headedReader :: Maybe Int -> Json h -> Text -> Reader a -> Reader (Part h a)
headedReader bound j k inner = heading BS.empty
  where
    key = L.toStrict (B.toLazyByteString (A.fromEncoding (A.text k)))
    heading held =
      Reader
        { feed = \chunk ->
            let bytes = held <> chunk
             in case fieldAt key bytes of
                  Left why -> Left (NotOfForm why)
                  Right Nothing
                    | Just cut <- overBound bound (BS.length bytes) -> Left cut
                    | otherwise -> Right ([], More (heading bytes))
                  Right (Just (at, after)) -> do
                    let fields = BS.dropWhileEnd (\w -> blank w || w == 44) (BS.take at bytes)
                    h <- either (Left . NotOfForm) Right (decodeJson j (L.fromStrict (fields <> "}")))
                    (items, next) <- value (mapReader Inside inner) (BS.drop after bytes)
                    Right (Opens h : items, next),
          ends = Left (NotOfForm ("the answer ends before its field " <> k))
        }
    value r bytes = case r.feed bytes of
      Left cut -> Left cut
      Right (items, More r') -> Right (items, More (reading r'))
      Right (items, Done rest) -> fmap (\(more, step) -> (items <> more, step)) (closing (closeScan 0) rest)
    reading r = Reader {feed = value r, ends = r.ends >>= \_ -> Left (NotOfForm "the object ends before its end")}
    closing c bytes = case closeScan' c bytes of
      Left why -> Left (NotOfForm why)
      Right (Left c')
        | Just cut <- overBound bound c'.size -> Left cut
        | otherwise -> Right ([], More (Reader (closing c') (Left (NotOfForm "the object ends before its end"))))
      Right (Right rest) -> Right ([], Done rest)

-- | Where a field of the name given (its JSON string) begins in the bytes
-- of an object, and where its value begins; 'Nothing' if more bytes are
-- needed to tell. Only the fields of the object itself count, not those
-- of the values inside it.
fieldAt :: ByteString -> ByteString -> Either Text (Maybe (Int, Int))
fieldAt key bytes = go 0 (0 :: Int) False False 0
  where
    n = BS.length bytes
    -- i, depth, inside a string, after a backslash, the last byte of note
    go i depth quoted escaping prev
      | i >= n = Right Nothing
      | quoted =
          if escaping
            then go (i + 1) depth True False prev
            else case w of
              92 -> go (i + 1) depth True True prev
              34 -> go (i + 1) depth False False 34
              _ -> go (i + 1) depth True False prev
      | blank w = go (i + 1) depth False False prev
      | depth == 0 = if w == 123 then go (i + 1) 1 False False 123 else Left "not an object"
      | depth == 1 && w == 34 && (prev == 123 || prev == 44) =
          let rest = BS.drop i bytes
           in if BS.length rest < BS.length key
                then if rest `BS.isPrefixOf` key then Right Nothing else go (i + 1) depth True False prev
                else
                  if key `BS.isPrefixOf` rest
                    then case BS.uncons (BS.dropWhile blank (BS.drop (BS.length key) rest)) of
                      Nothing -> Right Nothing
                      Just (58, after) -> Right (Just (i, n - BS.length after))
                      Just _ -> go (i + 1) depth True False prev
                    else go (i + 1) depth True False prev
      | otherwise = case w of
          34 -> go (i + 1) depth True False prev
          _
            | w == 123 || w == 91 -> go (i + 1) (depth + 1) False False w
            | w == 125 || w == 93 ->
                if depth == 1
                  then Left "an object without the field of its items"
                  else go (i + 1) (depth - 1) False False w
            | otherwise -> go (i + 1) depth False False w
      where
        w = BS.index bytes i

-- | A reader of a JSON array of values written in parts ('ArrayOfParts'),
-- each read by the reader given.
partsReader :: Reader a -> Reader a
partsReader inner = opening
  where
    ended = Left (NotOfForm "the list ends before its end")
    opening = Reader {feed = open, ends = ended}
    open chunk = case BS.uncons (BS.dropWhile blank chunk) of
      Nothing -> Right ([], More opening)
      Just (91, rest) -> first rest
      Just _ -> Left (NotOfForm "not a list")
    first chunk = case BS.uncons (BS.dropWhile blank chunk) of
      Nothing -> Right ([], More (Reader first ended))
      Just (93, rest) -> Right ([], Done rest)
      Just _ -> element inner chunk
    element r chunk = case r.feed chunk of
      Left cut -> Left cut
      Right (items, More r') -> Right (items, More (Reader (element r') (r'.ends >>= const ended)))
      Right (items, Done rest) -> fmap (\(more, next) -> (items <> more, next)) (between rest)
    between chunk = case BS.uncons (BS.dropWhile blank chunk) of
      Nothing -> Right ([], More (Reader between ended))
      Just (44, rest) -> element inner rest
      Just (93, rest) -> Right ([], Done rest)
      Just _ -> Left (NotOfForm "not a list")

-- | Where the reading of the end of an object stands: its depth below the
-- object, a string, and how many bytes were read.
data Close = Close {level :: !Int, quoted :: !Bool, escaping :: !Bool, size :: !Int}

-- | At the end of the value of the first field.
closeScan :: Int -> Close
closeScan n = Close 0 False False n

-- | Read up to the brace that closes the object: where the reading stands,
-- or the bytes after the brace.
closeScan' :: Close -> ByteString -> Either Text (Either Close ByteString)
closeScan' c0 chunk = go c0 0
  where
    n = BS.length chunk
    go c i
      | i >= n = Right (Left c {size = c.size + n})
      | c.quoted =
          if c.escaping
            then go c {escaping = False} (i + 1)
            else case w of
              92 -> go c {escaping = True} (i + 1)
              34 -> go c {quoted = False} (i + 1)
              _ -> go c (i + 1)
      | otherwise = case w of
          34 -> go c {quoted = True} (i + 1)
          123 -> go c {level = c.level + 1} (i + 1)
          91 -> go c {level = c.level + 1} (i + 1)
          125
            | c.level == 0 -> Right (Right (BS.drop (i + 1) chunk))
            | otherwise -> go c {level = c.level - 1} (i + 1)
          93 -> go c {level = c.level - 1} (i + 1)
          _ -> go c (i + 1)
      where
        w = BS.index chunk i

-- | JSON's white space.
blank :: Word8 -> Bool
blank b = b == 32 || b == 10 || b == 13 || b == 9
