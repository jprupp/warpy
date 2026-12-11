-- |
-- Module      : Warpy.Tree
-- Copyright   : (c) 2026 JP Rupp
-- License     : MIT
-- Maintainer  : jprupp@protonmail.ch
-- Stability   : experimental
-- Portability : POSIX
--
-- A JSON document whose objects keep their keys in the order written,
-- rendered as JSON or as YAML.
--
-- = Why not aeson's Value
--
-- An OpenAPI file is read by people as much as by programs, and its keys
-- have an order that helps them: @openapi@, @info@, @paths@, then
-- @components@; in an operation, @summary@ before @responses@. aeson's
-- 'Data.Aeson.Value' keeps the keys of an object in a map, which sorts
-- them. A t'Tree' is a list of pairs, so they come out as written.
--
-- = Why a YAML writer of its own
--
-- The @yaml@ package parses and writes YAML through libyaml, in C. Writing
-- the YAML of a tree of JSON takes a few dozen lines: block style for
-- objects and arrays, and every string quoted as JSON quotes it, which is a
-- valid double-quoted scalar of YAML. 'toYaml' never needs to know the rules
-- of plain scalars, which are where YAML is hard (@no@, @1e3@, @0x10@ and
-- @2026-12-05@ are not strings to a reader of YAML 1.1). Keys are written
-- plain only when they are made of letters, digits and underscores and
-- start with a letter; the words that YAML 1.1 reads as booleans or null
-- are quoted.
module Warpy.Tree
  ( Tree (..),
    fromValue,
    toValue,
    toEncoding,
    toJsonBytes,
    toYaml,
  )
where

import Data.Aeson (Value (..))
import Data.Aeson qualified as A
import Data.Aeson.Encoding qualified as E
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString.Builder (Builder)
import Data.ByteString.Builder qualified as B
import Data.ByteString.Lazy qualified as L
import Data.Char (isAlpha, isAlphaNum, isAscii)
import Data.Scientific (Scientific)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Vector qualified as V

-- | A JSON value whose objects keep the order of their keys.
data Tree
  = TObject ![(Text, Tree)]
  | TArray ![Tree]
  | TString !Text
  | TNumber !Scientific
  | TBool !Bool
  | TNull
  deriving stock (Eq, Show)

-- | A tree from an aeson value. The keys of its objects come in the order
-- of aeson's map: sorted.
fromValue :: Value -> Tree
fromValue = \case
  Object o -> TObject [(Key.toText k, fromValue v) | (k, v) <- KeyMap.toList o]
  Array a -> TArray (map fromValue (V.toList a))
  String s -> TString s
  Number n -> TNumber n
  Bool b -> TBool b
  Null -> TNull

-- | The aeson value of a tree, which forgets the order of the keys. A key
-- that comes twice keeps its last value.
toValue :: Tree -> Value
toValue = \case
  TObject ps -> Object (KeyMap.fromList [(Key.fromText k, toValue v) | (k, v) <- ps])
  TArray xs -> Array (V.fromList (map toValue xs))
  TString s -> String s
  TNumber n -> Number n
  TBool b -> Bool b
  TNull -> Null

-- | The JSON of a tree, keys in their order.
toEncoding :: Tree -> A.Encoding
toEncoding = \case
  TObject ps -> E.pairs (mconcat [E.pair (Key.fromText k) (toEncoding v) | (k, v) <- ps])
  TArray xs -> E.list toEncoding xs
  TString s -> E.text s
  TNumber n -> E.scientific n
  TBool b -> E.bool b
  TNull -> E.null_

-- | The JSON text of a tree.
toJsonBytes :: Tree -> L.ByteString
toJsonBytes = E.encodingToLazyByteString . toEncoding

-- | The YAML text of a tree, in block style, ending with a line break.
toYaml :: Tree -> L.ByteString
toYaml t = B.toLazyByteString (top t)
  where
    top = \case
      TObject [] -> "{}\n"
      TArray [] -> "[]\n"
      TObject ps -> mconcat [pairAt 0 k v | (k, v) <- ps]
      TArray xs -> mconcat [itemAt 0 x | x <- xs]
      scalar -> inline scalar <> "\n"

-- | A pair of an object at an indentation, with its line break.
pairAt :: Int -> Text -> Tree -> Builder
pairAt n k v = indent n <> key k <> ":" <> valueAfter n v

-- | An item of an array at an indentation, with its line break.
itemAt :: Int -> Tree -> Builder
itemAt n v =
  indent n <> "-" <> case v of
    TObject ((k, x) : ps) ->
      " " <> key k <> ":" <> valueAfter (n + 2) x <> mconcat [pairAt (n + 2) k' x' | (k', x') <- ps]
    TArray (x : xs) -> " " <> nestedItem (n + 2) x <> mconcat [itemAt (n + 2) x' | x' <- xs]
    other -> " " <> inline other <> "\n"
  where
    -- the first item of an array in an array, on the line of its dash
    nestedItem m x = case x of
      TObject _ -> trimmed (itemAt m x)
      TArray _ -> trimmed (itemAt m x)
      _ -> "- " <> inline x <> "\n"
    trimmed b = B.lazyByteString (L.dropWhile (== 32) (B.toLazyByteString b))

-- | What follows the colon of a key: a scalar or an empty collection on the
-- same line, or the lines of a collection, indented under it.
valueAfter :: Int -> Tree -> Builder
valueAfter n = \case
  TObject [] -> " {}\n"
  TArray [] -> " []\n"
  TObject ps -> "\n" <> mconcat [pairAt (n + 2) k v | (k, v) <- ps]
  TArray xs -> "\n" <> mconcat [itemAt (n + 2) x | x <- xs]
  scalar -> " " <> inline scalar <> "\n"

-- | A scalar, or an empty collection, on one line.
inline :: Tree -> Builder
inline = \case
  TString s -> quoted s
  TNumber x -> E.fromEncoding (E.scientific x)
  TBool True -> "true"
  TBool False -> "false"
  TNull -> "null"
  TObject [] -> "{}"
  TArray [] -> "[]"
  other -> E.fromEncoding (toEncoding other)

-- | A key: plain when it cannot be read as anything but a string.
key :: Text -> Builder
key k
  | plain = B.byteString (TE.encodeUtf8 k)
  | otherwise = quoted k
  where
    plain = case T.uncons k of
      Just (c, rest) ->
        isAscii c
          && isAlpha c
          && T.all (\x -> isAscii x && (isAlphaNum x || x == '_')) rest
          && T.toLower k `notElem` special
      Nothing -> False
    special = ["y", "n", "yes", "no", "on", "off", "true", "false", "null"]

-- | A string quoted as JSON quotes it, which YAML reads the same.
quoted :: Text -> Builder
quoted = E.fromEncoding . E.text

-- | Spaces.
indent :: Int -> Builder
indent n = B.byteString (TE.encodeUtf8 (T.replicate n " "))
