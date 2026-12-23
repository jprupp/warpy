-- |
-- Module      : Warpy.Tree
-- Copyright   : (c) 2026 JP Rupp
-- License     : MIT
-- Maintainer  : jprupp@protonmail.ch
-- Stability   : experimental
-- Portability : POSIX
--
-- A JSON document whose objects keep their keys in the order written,
-- rendered as JSON.
--
-- = Keys in order
--
-- An OpenAPI file is read by people as much as by programs, and its keys
-- have an order that helps them: @openapi@, @info@, @paths@, then
-- @components@; in an operation, @summary@ before @responses@.
-- 'Data.Bytewise.Json.Value' keeps the keys of an object in a map, which sorts
-- them. A t'Tree' is a list of pairs, so they come out as written.
module Warpy.Tree
  ( Tree (..),
    fromValue,
    toEncoding,
    toJsonBytes,
  )
where

import Data.Bytewise.Json (Number, Value (..))
import Data.Bytewise.Json qualified as A
import Data.Bytewise.Json.KeyMap qualified as KeyMap
import Data.ByteString.Lazy qualified as L
import Data.Text (Text)

-- | A JSON value whose objects keep the order of their keys.
data Tree
  = TObject ![(Text, Tree)]
  | TArray ![Tree]
  | TString !Text
  | TNumber !Number
  | TBool !Bool
  | TNull
  deriving stock (Eq, Show)

-- | A tree from a 'Value'. The keys of its objects come in the order
-- of its map: sorted.
fromValue :: Value -> Tree
fromValue = \case
  Object o -> TObject [(k, fromValue v) | (k, v) <- KeyMap.toList o]
  Array a -> TArray (map fromValue a)
  String s -> TString s
  Number n -> TNumber n
  Bool b -> TBool b
  Null -> TNull

-- | The JSON of a tree, keys in their order.
toEncoding :: Tree -> A.Encoding
toEncoding = \case
  TObject ps -> A.pairs (mconcat [A.pair k (toEncoding v) | (k, v) <- ps])
  TArray xs -> A.list toEncoding xs
  TString s -> A.text s
  TNumber n -> A.number n
  TBool b -> A.bool b
  TNull -> A.null_

-- | The JSON text of a tree.
toJsonBytes :: Tree -> L.ByteString
toJsonBytes = A.encodingToLazyByteString . toEncoding
