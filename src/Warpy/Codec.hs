-- |
-- Module      : Warpy.Codec
-- Copyright   : (c) 2026 JP Rupp
-- License     : MIT
-- Maintainer  : jprupp@protonmail.ch
-- Stability   : experimental
-- Portability : POSIX
--
-- How a value is written as the text of a parameter: in a segment of the
-- path, in the query string, in a header, or in a body of text.
--
-- A t'Codec' is one value read three ways: the server parses with it, the
-- client renders with it, and the documentation shows its schema and its
-- examples. They cannot disagree, because there is nothing else to read.
-- The law that ties them is that parsing what was rendered gives the value
-- back; the tests of warpy check it for every codec here, and an
-- application checks its own with 'roundTrips'.
--
-- = Strict numbers
--
-- 'natural' and 'bounded' read decimal digits and nothing else. 'read' would
-- also take a sign, spaces and, at a type of fixed width, a number too
-- large, which it wraps: @4294967296@ read as a 'Data.Word.Word32' is @0@,
-- and a client would get another page than it asked for. Here a number
-- that does not fit is refused, with its reason.
--
-- = Lists
--
-- 'separated' reads a list from one parameter, split on any of a set of
-- characters, and writes it joined by the first of them: @separated ","@
-- for @txids=a,b,c@, @separated "|,"@ for Blockchain.info's @active=a|b@.
-- Its list is never empty, so that what it writes, it reads back: an empty
-- list would be written as an empty text, which reads as one empty item.
-- 'separatedOrEmpty' reads an empty text as the empty list and drops empty
-- items, for parameters that take a list that may be empty.
module Warpy.Codec
  ( -- * Codecs
    Codec (..),
    roundTrips,

    -- * Text and numbers
    textCodec,
    natural,
    bounded,
    bool,
    hex,
    enumCodec,

    -- * Lists
    separated,
    separatedOrEmpty,

    -- * Changing a codec
    mapCodec,
    spaced,
    refusing,
    describedCodec,
    withCodecExamples,

    -- * Hexadecimal
    encodeHex,
    decodeHex,
  )
where

import Control.Applicative ((<|>))
import Data.Bits (shiftL, (.|.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Builder qualified as B
import Data.ByteString.Lazy qualified as L
import Data.Char (isAscii, isDigit, isSpace, ord)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NE
import Data.Maybe (listToMaybe, mapMaybe)
import Data.Text qualified as T
import Data.Text.Array qualified as A
import Data.Text.Encoding qualified as TE
import Data.Text.Internal (Text (..), text)
import Numeric.Natural (Natural)
import Warpy.Schema (Schema, array, described, enum, hexString, integerBetween, string)

-- | How a value is written as text, and read back.
data Codec a = Codec
  { -- | the name of the type, for the documentation: @BlockHash@
    name :: !Text,
    -- | the schema of the text, as the documentation shows it
    schema :: !Schema,
    -- | read a value, or say why the text is not one
    parse :: Text -> Either Text a,
    -- | write a value that 'refuse' does not refuse
    render :: a -> Text,
    -- | why a value cannot be written, if it cannot: an address that the
    -- network has no text for. 'Nothing' for every value of most codecs
    -- (@const Nothing@). The client checks it before it writes a value, and
    -- a call fails with the reason before any request is sent; 'render' is
    -- never given a value that this refuses. The server never asks: what it
    -- reads, it has.
    refuse :: !(a -> Maybe Text),
    -- | examples, which the documentation of a parameter shows rendered,
    -- and the page of the reference sends when a reader tries the
    -- operation: none unless given ('withCodecExamples')
    examples :: ![a]
  }

-- | Whether a codec reads back what it writes, for a value. A value that
-- the codec refuses to write is not read back: a property test generates
-- values that it writes, and tests 'refuse' apart.
roundTrips :: (Eq a) => Codec a -> a -> Bool
roundTrips c x = case c.refuse x of
  Just _ -> False
  Nothing -> c.parse (c.render x) == Right x

-- | Any text, as it is.
textCodec :: Codec Text
textCodec = Codec "Text" string Right id (const Nothing) []

-- | A natural number in decimal digits, and nothing else: no sign, no
-- spaces, no other base. At most 40 digits, so that a request cannot make
-- the server build a number of any size.
natural :: Codec Natural
natural =
  Codec
    { name = "Natural",
      schema = integerBetween (Just 0) Nothing,
      parse = digits,
      render = T.pack . show,
      refuse = const Nothing,
      examples = []
    }

-- | The decimal digits of a natural number.
digits :: Text -> Either Text Natural
digits t
  | T.null t = Left "no digits"
  | T.length t > 40 = Left "more than 40 digits"
  | T.all isDigit t = Right (T.foldl' (\acc c -> acc * 10 + fromIntegral (ord c - ord '0')) 0 t)
  | otherwise = Left "not made of decimal digits"

-- | A natural number of a type with bounds, refused if it does not fit.
-- The type must be unsigned, as 'Data.Word.Word32' is: its decimal digits
-- cannot write a negative number.
bounded :: forall a. (Integral a, Bounded a, Show a) => Text -> Codec a
bounded n =
  Codec
    { name = n,
      schema = integerBetween (Just 0) (Just (toInteger (maxBound :: a))),
      parse = \t -> do
        x <- digits t
        if toInteger x <= toInteger (maxBound :: a)
          then Right (fromIntegral x)
          else Left ("larger than " <> T.pack (show (maxBound :: a))),
      render = T.pack . show,
      refuse = const Nothing,
      examples = []
    }

-- | @true@ or @false@, and nothing else.
bool :: Codec Bool
bool =
  Codec
    { name = "Boolean",
      schema = enum ["true", "false"],
      parse = \case
        "true" -> Right True
        "false" -> Right False
        _ -> Left "neither true nor false",
      render = \b -> if b then "true" else "false",
      refuse = const Nothing,
      examples = []
    }

-- | Bytes in lowercase hexadecimal. Uppercase digits are read too; they are
-- written lowercase.
hex :: Codec ByteString
hex =
  Codec
    { name = "Hex",
      schema = hexString Nothing,
      parse = maybe (Left "not hexadecimal of whole bytes") Right . decodeHex,
      render = encodeHex,
      refuse = const Nothing,
      examples = []
    }

-- | One of a fixed set of words.
enumCodec :: Text -> [(Text, a)] -> (a -> Text) -> Codec a
enumCodec n table write =
  Codec
    { name = n,
      schema = enum (map fst table),
      parse = \t -> maybe (Left ("not one of " <> T.intercalate ", " (map fst table))) Right (lookup t table),
      render = write,
      refuse = const Nothing,
      examples = []
    }

-- | A list in one parameter, split on any of the characters given, written
-- joined by the first. Never empty.
--
-- The items must not hold a separator when written, or they would be read
-- as two: the codecs of hashes, addresses and numbers do not.
separated :: [Char] -> Codec a -> Codec (NonEmpty a)
separated seps c =
  Codec
    { name = "List of " <> c.name,
      schema = described ("Separated by " <> T.pack (quotedSeps seps)) (array c.schema),
      parse = \t -> case mapM c.parse (splitAtAny seps t) of
        Right (x : xs) -> Right (x :| xs)
        Right [] -> Left "an empty list"
        Left why -> Left why,
      render = T.intercalate (T.pack (take 1 seps)) . map c.render . NE.toList,
      refuse = firstRefusal c . NE.toList,
      examples = [x :| [] | x <- take 1 c.examples]
    }

-- | A list in one parameter that may be empty: an empty text is the empty
-- list, and empty items are dropped, as Blockchain.info reads @active@.
separatedOrEmpty :: [Char] -> Codec a -> Codec [a]
separatedOrEmpty seps c =
  Codec
    { name = "List of " <> c.name,
      schema = described ("Separated by " <> T.pack (quotedSeps seps)) (array c.schema),
      parse = mapM c.parse . filter (not . T.null) . splitAtAny seps,
      render = T.intercalate (T.pack (take 1 seps)) . map c.render,
      refuse = firstRefusal c,
      examples = [take 1 c.examples | not (null c.examples)]
    }

-- | A text cut at each of some characters, as @T.split (`elem` seps)@ cuts
-- it.
splitAtAny :: [Char] -> Text -> [Text]
splitAtAny seps t = foldl' (\parts c -> concatMap (cutAt c) parts) [t] seps

-- | A text cut at each place of a character. An ASCII character is looked
-- for in the bytes, one after the other. 'T.split' and 'T.splitOn' decode
-- every character of the text to compare it, several times the work.
cutAt :: Char -> Text -> [Text]
cutAt c t@(Text arr off len)
  | isAscii c = go off
  | otherwise = T.split (== c) t
  where
    go from
      | to == end = [item]
      | otherwise = item : go (to + 1)
      where
        !to = next from
        item = text arr from (to - from)
    next i
      | i < end && A.unsafeIndex arr i /= sep = next (i + 1)
      | otherwise = i
    !end = off + len
    !sep = fromIntegral (ord c)

-- | Why the first item of a list that a codec refuses cannot be written.
firstRefusal :: Codec a -> [a] -> Maybe Text
firstRefusal c xs = listToMaybe (mapMaybe c.refuse xs)

-- | The separators as a reader sees them: @"|" or ","@.
quotedSeps :: [Char] -> String
quotedSeps = foldr (\s acc -> show [s] <> (if null acc then "" else " or " <> acc)) ""

-- | A codec of another type: parse further, and render back.
mapCodec :: Text -> (a -> Either Text b) -> (b -> a) -> Codec a -> Codec b
mapCodec n to from c =
  Codec
    { name = n,
      schema = c.schema,
      parse = \t -> c.parse t >>= to,
      render = c.render . from,
      refuse = c.refuse . from,
      examples = [y | Right y <- map to c.examples]
    }

-- | A codec that ignores white space in what it reads, around and inside:
-- for example hexadecimal broken over lines.
spaced :: Codec a -> Codec a
spaced c = c {parse = c.parse . T.filter (not . isSpace)}

-- | A codec that also refuses to write some values, saying why: an address
-- of a kind that the network has none of. The client then fails a call
-- with that reason before it sends anything ('Warpy.Error.Unwritable').
refusing :: (a -> Maybe Text) -> Codec a -> Codec a
refusing check c = c {refuse = \x -> check x <|> c.refuse x}

-- | Say what the values of a codec are.
describedCodec :: Text -> Codec a -> Codec a
describedCodec d c = c {schema = described d c.schema}

-- | Give a codec examples, in place of those it has: the documentation of
-- a parameter of the codec shows them, rendered by it, and the page of the
-- reference sends the first when a reader tries the operation
-- ('Warpy.OpenApi.trialRequests'). An example that the codec refuses to
-- write, or does not read back, is not shown.
--
-- Give them where the parameter is used, and only values that the server
-- answers: the codecs of this module have none, since a library cannot
-- know which number or which word a server takes for a trial (@0@ for a
-- limit may ask for every item).
withCodecExamples :: [a] -> Codec a -> Codec a
withCodecExamples xs c = c {examples = xs}

-- | Bytes in lowercase hexadecimal.
encodeHex :: ByteString -> Text
encodeHex = TE.decodeLatin1 . L.toStrict . B.toLazyByteString . B.byteStringHex

-- | Bytes from hexadecimal, of either case, if it is that and of whole
-- bytes.
decodeHex :: Text -> Maybe ByteString
decodeHex t
  | odd (BS.length bs) = Nothing
  -- unfoldrN stops early at the first character that is no digit: the
  -- bytes are whole only if every one was read
  | BS.length out == half = Just out
  | otherwise = Nothing
  where
    bs = TE.encodeUtf8 t
    half = BS.length bs `div` 2
    (out, _) = BS.unfoldrN half step 0
    step i = do
      hi <- nibble (BS.index bs i)
      lo <- nibble (BS.index bs (i + 1))
      Just ((hi `shiftL` 4) .|. lo, i + 2)
    nibble w
      | w >= 48 && w <= 57 = Just (w - 48)
      | w >= 97 && w <= 102 = Just (w - 87)
      | w >= 65 && w <= 70 = Just (w - 55)
      | otherwise = Nothing
