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
-- @components@; in an operation, @summary@ before @responses@. aeson's
-- 'Data.Aeson.Value' keeps the keys of an object in a map, which sorts
-- them. A t'Tree' is a list of pairs, so they come out as written.
module Warpy.Tree
  ( Tree (..),
    fromValue,
    toEncoding,
    toJsonBytes,
  )
where

import Data.Aeson (Value (..))
import Data.Aeson qualified as A
import Data.Aeson.Encoding qualified as E
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString.Lazy qualified as L
import Data.Scientific (Scientific)
import Data.Text (Text)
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
