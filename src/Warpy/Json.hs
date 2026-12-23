-- |
-- Module      : Warpy.Json
-- Copyright   : (c) 2026 JP Rupp
-- License     : MIT
-- Maintainer  : jprupp@protonmail.ch
-- Stability   : experimental
-- Portability : POSIX
--
-- How a value is written as JSON, read back, and documented: a t'Json'.
--
-- = The encoder stays the application's
--
-- A t'Json' holds the encoder that the application already has, an aeson
-- t'Encoding' written directly to bytes, and never makes a 'Value' on the
-- way: a server of long answers spends most of its time encoding, and a
-- 'Value' in between costs it twice. The decoder is a 'Value' parser, as
-- always: the client has the time. The schema is written beside them
-- by hand, and 'conforms' is the property that holds it to the encoder:
-- what the encoder writes validates against the schema, and decodes back
-- to the value.
--
-- = Context
--
-- An encoder that depends on something known when the program starts, such
-- as the network that decides how an address is written, is a function
-- that makes a t'Json': @blockJson :: Network -> Json BlockData@. Nothing
-- in warpy needs to know.
module Warpy.Json
  ( -- * JSON codecs
    Json (..),
    aeson,
    jsonOf,
    list,
    booleanJson,
    nullableJson,
    jsonExamples,

    -- * Using one
    encodeJson,
    builtBytes,
    decodeJson,
    decodeJsonValue,

    -- * Checking one
    conforms,
  )
where

import Data.Bytewise.Json (Encoding, FromJSON, Parser, ToJSON, Value, parseEither)
import Data.Bytewise.Json qualified as A
import Data.ByteString.Builder (Builder)
import Data.ByteString.Builder.Extra qualified as BE
import Data.ByteString.Builder.Internal qualified as BI
import Data.ByteString.Lazy qualified as L
import Data.Text (Text)
import Data.Text qualified as T
import Warpy.Schema (Problem (..), Schema, array, boolean, named, nullable, validate)

-- | A JSON codec: write, read, document.
data Json a = Json
  { -- | the name of the type, for the documentation
    name :: !Text,
    -- | what the JSON looks like; named, it goes to the components of the
    -- OpenAPI file
    schema :: !Schema,
    -- | write a value, straight to bytes
    encode :: a -> Encoding,
    -- | read a value
    decode :: Value -> Parser a,
    -- | examples, which the documentation shows as the encoder writes them
    examples :: ![a]
  }

-- | The codec of a type's 'ToJSON' and 'FromJSON' instances, with its schema, which is given
-- the name.
aeson :: (ToJSON a, FromJSON a) => Text -> Schema -> Json a
aeson n s = Json n (named n s) A.toEncoding A.parseJSON []

-- | A codec of an encoder and a decoder, with its schema, which is given the
-- name.
jsonOf :: Text -> Schema -> (a -> Encoding) -> (Value -> Parser a) -> Json a
jsonOf n s enc dec = Json n (named n s) enc dec []

-- | A JSON array of values of a codec.
list :: Json a -> Json [a]
list j =
  Json
    { name = "List of " <> j.name,
      schema = array j.schema,
      encode = A.list j.encode,
      decode = A.withArray "list" (mapM j.decode . foldr (:) []),
      examples = [take 2 j.examples | not (null j.examples)]
    }

-- | @true@ or @false@.
booleanJson :: Json Bool
booleanJson = Json "Boolean" boolean A.bool A.parseJSON [True, False]

-- | A value of a codec, or @null@ for 'Nothing': the bytes that 'toEncoding'
-- writes for a 'Maybe' of a type, when the codec writes what the type's
-- instance does. The documentation shows @null@ and the codec's first
-- example.
--
-- 'Just' 'Nothing' and 'Nothing' of a @Maybe (Maybe a)@ are both @null@:
-- nesting this codec loses the difference, as the instance of 'Maybe' does.
-- Prefer a field that may be missing ('Warpy.Schema.optionalField') or a
-- type of its own where the difference matters.
nullableJson :: Json a -> Json (Maybe a)
nullableJson j =
  Json
    { name = "Nullable " <> j.name,
      schema = nullable j.schema,
      encode = maybe A.null_ j.encode,
      decode = \case
        A.Null -> return Nothing
        v -> Just <$> j.decode v,
      examples = Nothing : map Just (take 1 j.examples)
    }

-- | Give a codec examples. They are shown in the documentation as its
-- encoder writes them, so that an example cannot disagree with the server.
jsonExamples :: [a] -> Json a -> Json a
jsonExamples xs j = j {examples = xs}

-- | The JSON text of a value, written whole when its first byte is read, in
-- the buffers of its t'Encoding', without a copy.
encodeJson :: Json a -> a -> L.ByteString
encodeJson j = A.encodingToLazyByteString . j.encode

-- | The bytes of an answer that is sent whole, in chunks of 2 kB, 4 kB and
-- 8 kB, then of the 32 kB of a chunk of a lazy byte string.
--
-- Most answers of an API are under 2 kB, and a buffer of that size is taken
-- from the block of the core that runs. The first buffer of
-- 'Data.ByteString.Builder.toLazyByteString', of 4 kB, is an object of its
-- own to the runtime, taken under a lock that all cores share, and copied
-- into a second one to trim it. Nothing is trimmed here: the answer is sent
-- and dropped at once.
--
-- 'Data.ByteString.Builder.lazyByteString', with which the server writes
-- the answer, copies a chunk of up to 8160 bytes behind what is there
-- already, and a longer one is a send of its own. So the first three chunks
-- are no longer than that and go out with the head of the answer, and what
-- follows them is in as few chunks as can be.
builtBytes :: Builder -> L.ByteString
builtBytes = BE.toLazyByteStringWith growing L.empty
  where
    growing = BI.customStrategy next firstSize (\_ _ -> False)
    next = \case
      Nothing -> BI.newBuffer firstSize
      Just (full, least) -> BI.newBuffer (max least (sizeAfter (BI.bufferSize full)))
    firstSize = 2048
    sizeAfter size
      | size < BE.smallChunkSize = BE.smallChunkSize
      | size < mostCopied = mostCopied
      | otherwise = BE.defaultChunkSize
    -- the longest chunk that is copied
    mostCopied = 2 * BE.smallChunkSize

-- | A value from JSON text, or why it is not one.
decodeJson :: Json a -> L.ByteString -> Either Text a
decodeJson j bytes = case A.eitherDecode bytes of
  Left why -> Left (T.pack why)
  Right v -> decodeJsonValue j v

-- | A value from a JSON value, or why it is not one.
decodeJsonValue :: Json a -> Value -> Either Text a
decodeJsonValue j v = either (Left . T.pack) Right (parseEither j.decode v)

-- | The problems of a codec with a value: what its encoder writes must
-- parse as JSON, validate against its schema, and decode back to the same
-- value. No problem is the property that a test checks over random values.
conforms :: (Eq a) => Json a -> a -> [Text]
conforms j x = case A.eitherDecode (encodeJson j x) of
  Left why -> ["the encoder writes text that is not JSON: " <> T.pack why]
  Right v ->
    [ T.intercalate "." p.path <> ": " <> p.message | p <- validate j.schema v
    ]
      <> case decodeJsonValue j v of
        Left why -> ["what the encoder writes does not decode: " <> why]
        Right y
          | y == x -> []
          | otherwise -> ["what the encoder writes decodes to another value"]
