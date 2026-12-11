-- |
-- Module      : Warpy.Schema
-- Copyright   : (c) 2026 JP Rupp
-- License     : MIT
-- Maintainer  : jprupp@protonmail.ch
-- Stability   : experimental
-- Portability : POSIX
--
-- What a JSON value, or the text of a parameter, looks like: a t'Schema',
-- rendered as JSON Schema 2020-12 in the OpenAPI file ('schemaTree'), and
-- checked against values by 'validate'.
--
-- = Why a type of its own, with a validator
--
-- The schemas of an API's types are written by hand beside their encoders,
-- which stay as fast as they are (see DESIGN.md, section 7). What keeps a
-- hand-written schema true is a property test: random values, encoded by
-- the real encoder, must validate against the schema. That needs a
-- validator, and no maintained validator of JSON Schema 2020-12 exists in
-- Haskell. So the schema is a small algebraic type, the part of JSON Schema
-- that describes the JSON of an API, and its validator is a page of code
-- that checks exactly what the type can say. Anything the type cannot say
-- (a regular expression, for instance) is left out rather than written
-- and not checked: t'Str' has a 'Charset' instead of a pattern, because
-- a character set can be checked and rendered both.
--
-- = Names
--
-- A schema with a 'named' name goes to @components\/schemas@ of the OpenAPI
-- file, and is referred to by @$ref@ wherever it is used. The name is the
-- identity: two different schemas with one name are a mistake that
-- 'components' reports.
module Warpy.Schema
  ( -- * Schemas
    Schema (..),
    Shape (..),
    Str (..),
    Charset (..),
    Field (..),

    -- * Building
    string,
    hexString,
    decimalString,
    integer,
    integerBetween,
    number,
    boolean,
    nullSchema,
    array,
    object,
    openObject,
    field,
    optionalField,
    dictionary,
    anyOf,
    nullable,
    enum,
    constant,
    anything,
    named,
    described,
    withExamples,
    withFormat,
    lengthBetween,
    matching,
    withFields,

    -- * Checking
    Problem (..),
    validate,

    -- * Rendering
    schemaTree,
    integerFormat,
    components,
  )
where

import Data.Aeson (Value (..))
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Char (isDigit, isHexDigit, isUpper)
import Data.List (nub)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, isJust)
import Data.Scientific (floatingOrInteger, fromFloatDigits)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Vector qualified as V
import Warpy.Pattern (Pattern, matches, patternText)
import Warpy.Tree (Tree (..), fromValue)

-- | A schema: what a value looks like, with what the documentation says
-- of it.
data Schema = Schema
  { -- | the name under which it goes to @components\/schemas@, if any
    name :: !(Maybe Text),
    -- | what it is, for a reader
    description :: !(Maybe Text),
    -- | examples, as JSON values
    examples :: ![Value],
    -- | the values it allows
    shape :: !Shape
  }
  deriving stock (Eq, Show)

-- | The values that a schema allows.
data Shape
  = -- | a string
    SString !Str
  | -- | a whole number, between bounds if they are given
    SInteger !(Maybe Integer) !(Maybe Integer)
  | -- | any number
    SNumber
  | -- | @true@ or @false@
    SBoolean
  | -- | @null@
    SNull
  | -- | an array of items of one schema
    SArray !Schema
  | -- | an object with these fields, and other fields if the flag is set
    SObject ![Field] !Bool
  | -- | an object whose keys are any text and whose values have one schema
    SMap !Schema
  | -- | a value that one of these schemas at least allows
    SAnyOf ![Schema]
  | -- | one of these strings
    SEnum ![Text]
  | -- | exactly this value
    SConst !Value
  | -- | any value
    SAny
  deriving stock (Eq, Show)

-- | What a string is made of.
data Str = Str
  { minLength :: !(Maybe Int),
    maxLength :: !(Maybe Int),
    -- | the characters it may have
    charset :: !(Maybe Charset),
    -- | a format, such as @date-time@: shown, not checked
    format :: !(Maybe Text),
    -- | a pattern of the whole string, which the validator checks
    -- ("Warpy.Pattern")
    textPattern :: !(Maybe Pattern)
  }
  deriving stock (Eq, Show)

-- | A set of characters that a string is made of, which the validator
-- checks and the OpenAPI file shows as a pattern.
data Charset
  = -- | @0-9@ and @a-f@: hexadecimal as the API writes it
    HexLower
  | -- | @0-9@ and @a-f@ and @A-F@
    HexAny
  | -- | @0-9@
    Digits
  deriving stock (Eq, Show)

-- | A field of an object.
data Field = Field
  { key :: !Text,
    schema :: !Schema,
    -- | whether every value has it
    isRequired :: !Bool
  }
  deriving stock (Eq, Show)

-- | A schema of a shape, with no name, description or examples.
plain :: Shape -> Schema
plain = Schema Nothing Nothing []

-- | Any string.
string :: Schema
string = plain (SString (Str Nothing Nothing Nothing Nothing Nothing))

-- | Lowercase hexadecimal, of this many characters if given.
hexString :: Maybe Int -> Schema
hexString n = plain (SString (Str n n (Just HexLower) Nothing Nothing))

-- | Decimal digits, as a string.
decimalString :: Schema
decimalString = plain (SString (Str (Just 1) Nothing (Just Digits) Nothing Nothing))

-- | Any whole number.
integer :: Schema
integer = plain (SInteger Nothing Nothing)

-- | A whole number between two bounds, inclusive.
integerBetween :: Maybe Integer -> Maybe Integer -> Schema
integerBetween lo hi = plain (SInteger lo hi)

-- | Any number.
number :: Schema
number = plain SNumber

-- | @true@ or @false@.
boolean :: Schema
boolean = plain SBoolean

-- | @null@.
nullSchema :: Schema
nullSchema = plain SNull

-- | An array of items of a schema.
array :: Schema -> Schema
array = plain . SArray

-- | An object with exactly these fields.
object :: [Field] -> Schema
object fs = plain (SObject fs False)

-- | An object with these fields and maybe others: for a type that a newer
-- server may give more fields.
openObject :: [Field] -> Schema
openObject fs = plain (SObject fs True)

-- | A field that every value has.
field :: Text -> Schema -> Field
field k s = Field k s True

-- | A field that a value may leave out.
optionalField :: Text -> Schema -> Field
optionalField k s = Field k s False

-- | An object of any keys whose values have a schema.
dictionary :: Schema -> Schema
dictionary = plain . SMap

-- | A value that one of these schemas allows.
anyOf :: [Schema] -> Schema
anyOf = plain . SAnyOf

-- | A value of a schema, or @null@.
nullable :: Schema -> Schema
nullable s = anyOf [s, nullSchema]

-- | One of these strings.
enum :: [Text] -> Schema
enum = plain . SEnum

-- | Exactly this value.
constant :: Value -> Schema
constant = plain . SConst

-- | Any value: for a type whose schema is not written yet. The generator
-- of the OpenAPI file lists the named schemas that are 'anything'.
anything :: Schema
anything = plain SAny

-- | Give a schema a name, under which it goes to @components\/schemas@.
named :: Text -> Schema -> Schema
named n s = s {name = Just n}

-- | Say what a schema is.
described :: Text -> Schema -> Schema
described d s = s {description = Just d}

-- | Give a schema examples.
withExamples :: [Value] -> Schema -> Schema
withExamples xs s = s {examples = xs}

-- | Give a string schema a format, such as @date-time@, which is shown and
-- not checked. A schema of another shape is left as it is.
withFormat :: Text -> Schema -> Schema
withFormat f s = case s.shape of
  SString st -> s {shape = SString st {format = Just f}}
  _ -> s

-- | A string schema of the strings that a pattern matches whole:
-- @matching base58 string@. The validator checks it, and the OpenAPI file
-- shows it as the @pattern@ of JSON Schema ('patternText').
--
-- A pattern says which characters a string has, so a schema that already
-- says it ('hexString', 'decimalString') takes no pattern, and neither does
-- a schema that is not a string: both are mistakes in the program, which
-- stop it with 'error' the first time the schema is used, as a test of the
-- OpenAPI file does, rather than a schema that drops what it was told.
matching :: Pattern -> Schema -> Schema
matching p s = case s.shape of
  SString st
    | Just c <- st.charset ->
        error ("Warpy.Schema.matching: a string of " <> T.unpack (charsetName c) <> " takes no pattern")
    | otherwise -> s {shape = SString st {textPattern = Just p}}
  other -> error ("Warpy.Schema.matching: a pattern of something that is not a string: " <> show other)

-- | An object schema with more fields: the JSON of a type that adds fields
-- to the JSON of another, as haskoin-store's health checks add a @text@ to
-- the fields of their results. The new schema has no name, since it is not
-- the schema it extends; 'named' gives it one.
--
-- The schema is written out whole, not as an @allOf@ of the other and the
-- new fields: an object schema that refuses other fields (all but those of
-- 'openObject') would refuse the new fields inside an @allOf@, which every
-- validator of JSON Schema reads so. A schema that is not an object, or a
-- field that it has already, is a mistake in the program, which stops it
-- with 'error' the first time the schema is used.
withFields :: [Field] -> Schema -> Schema
withFields fs s = case s.shape of
  SObject old open
    | (k : _) <- [f.key | f <- fs, f.key `elem` map (.key) old] ->
        error ("Warpy.Schema.withFields: the object has the field " <> T.unpack k <> " already")
    | otherwise -> s {name = Nothing, shape = SObject (old <> fs) open}
  other -> error ("Warpy.Schema.withFields: fields for something that is not an object: " <> show other)

-- | Bound the length of a string schema. A schema of another shape is left
-- as it is.
lengthBetween :: Maybe Int -> Maybe Int -> Schema -> Schema
lengthBetween lo hi s = case s.shape of
  SString st -> s {shape = SString st {minLength = lo, maxLength = hi}}
  _ -> s

-- | Where a value is not what its schema says, and why.
data Problem = Problem
  { -- | the keys and indices from the top of the value to the place
    path :: ![Text],
    message :: !Text
  }
  deriving stock (Eq, Show)

-- | The problems of a value against a schema: none if it is allowed.
validate :: Schema -> Value -> [Problem]
validate = go []
  where
    go at s v = case (s.shape, v) of
      (SAny, _) -> []
      (SString st, String t) -> stringProblems at st t
      (SInteger lo hi, Number n) -> case floatingOrInteger n :: Either Double Integer of
        Right i ->
          [Problem at ("below the minimum " <> shown m) | Just m <- [lo], i < m]
            <> [Problem at ("above the maximum " <> shown m) | Just m <- [hi], i > m]
        Left _ -> [Problem at "not a whole number"]
      (SNumber, Number _) -> []
      (SBoolean, Bool _) -> []
      (SNull, Null) -> []
      (SArray item, Array xs) -> concat [go (at <> [shown i]) item x | (i, x) <- zip [0 :: Int ..] (V.toList xs)]
      (SObject fs open, Object o) ->
        let present = KeyMap.toList o
            known = map (.key) fs
            fieldProblems f = case KeyMap.lookup (Key.fromText f.key) o of
              Nothing -> [Problem at ("missing field " <> f.key) | f.isRequired]
              Just x -> go (at <> [f.key]) f.schema x
         in concatMap fieldProblems fs
              <> [ Problem at ("unexpected field " <> Key.toText k)
                 | not open,
                   (k, _) <- present,
                   Key.toText k `notElem` known
                 ]
      (SMap item, Object o) -> concat [go (at <> [Key.toText k]) item x | (k, x) <- KeyMap.toList o]
      (SAnyOf ss, _)
        | any (null . (`validate` v)) ss -> []
        | otherwise -> [Problem at ("allowed by none of the " <> shown (length ss) <> " schemas")]
      (SEnum ts, String t)
        | t `elem` ts -> []
        | otherwise -> [Problem at ("not one of " <> T.intercalate ", " ts)]
      (SConst c, _)
        | c == v -> []
        | otherwise -> [Problem at "not the constant"]
      (shape, _) -> [Problem at ("expected " <> kind shape <> ", found " <> found v)]
    stringProblems at st t =
      let n = T.length t
       in catMaybes
            [ st.minLength >>= \m -> if n < m then Just (Problem at ("shorter than " <> shown m)) else Nothing,
              st.maxLength >>= \m -> if n > m then Just (Problem at ("longer than " <> shown m)) else Nothing,
              st.charset >>= \c ->
                if T.all (allowedIn c) t then Nothing else Just (Problem at ("not made of " <> charsetName c)),
              st.textPattern >>= \p ->
                if matches p t then Nothing else Just (Problem at ("does not match " <> patternText p))
            ]
    kind = \case
      SString _ -> "a string"
      SInteger _ _ -> "a whole number"
      SNumber -> "a number"
      SBoolean -> "a boolean"
      SNull -> "null"
      SArray _ -> "an array"
      SObject _ _ -> "an object"
      SMap _ -> "an object"
      SEnum _ -> "a string"
      SAnyOf _ -> "one of several"
      SConst _ -> "a constant"
      SAny -> "anything"
    found = \case
      String _ -> "a string"
      Number _ -> "a number"
      Bool _ -> "a boolean"
      Null -> "null"
      Array _ -> "an array"
      Object _ -> "an object"

-- | Whether a character is of a set.
allowedIn :: Charset -> Char -> Bool
allowedIn = \case
  HexLower -> \c -> isHexDigit c && not (isUpper c)
  HexAny -> isHexDigit
  Digits -> isDigit

-- | The name of a set of characters, in a problem.
charsetName :: Charset -> Text
charsetName = \case
  HexLower -> "lowercase hexadecimal digits"
  HexAny -> "hexadecimal digits"
  Digits -> "decimal digits"

-- | The pattern of a set of characters, in the OpenAPI file.
charsetPattern :: Charset -> Text
charsetPattern = \case
  HexLower -> "^[0-9a-f]*$"
  HexAny -> "^[0-9a-fA-F]*$"
  Digits -> "^[0-9]*$"

-- | Text of a value that has a 'Show' instance.
shown :: (Show a) => a -> Text
shown = T.pack . show

-- | The JSON Schema of a schema. A named schema is a reference to
-- @#\/components\/schemas\/name@, except at the top, where 'components'
-- renders it whole.
schemaTree :: Schema -> Tree
schemaTree s = case s.name of
  Just n -> TObject [("$ref", TString ("#/components/schemas/" <> n))]
  Nothing -> bodyTree s

-- | The JSON Schema of a schema, written out even if it has a name.
bodyTree :: Schema -> Tree
bodyTree s =
  TObject $
    [("description", TString d) | Just d <- [s.description]]
      <> shapePairs s.shape
      <> [("examples", TArray (map fromValue s.examples)) | not (null s.examples)]

-- | The format of whole numbers between bounds, when the bounds are exactly
-- those of a format of the OpenAPI format registry
-- (<https://spec.openapis.org/registry/format/>): @int64@ for the bounds of
-- a signed 64-bit integer, @uint32@ for those of an unsigned 32-bit one.
-- The schema writes it beside its bounds, for the code generators that read
-- formats and not bounds; the validator checks the bounds, and so the
-- format. Bounds that are not exactly a format's give none: a whole number
-- of 0 to 100 is not an @int8@, and saying so would claim the negative
-- numbers. This is why there is no way to set a format on an integer by
-- hand: it could disagree with the bounds.
integerFormat :: Maybe Integer -> Maybe Integer -> Maybe Text
integerFormat lo hi = lookup (lo, hi) formats
  where
    formats =
      [((Just (negate (2 ^ (b - 1))), Just (2 ^ (b - 1) - 1)), "int" <> T.pack (show b)) | b <- bits]
        <> [((Just 0, Just (2 ^ b - 1)), "uint" <> T.pack (show b)) | b <- bits]
    bits = [8, 16, 32, 64 :: Integer]

-- | The keywords of a shape.
shapePairs :: Shape -> [(Text, Tree)]
shapePairs = \case
  SString st ->
    [("type", TString "string")]
      <> [("minLength", int m) | Just m <- [st.minLength]]
      <> [("maxLength", int m) | Just m <- [st.maxLength]]
      <> [("pattern", TString (charsetPattern c)) | Just c <- [st.charset]]
      <> [("pattern", TString (patternText p)) | Just p <- [st.textPattern]]
      <> [("format", TString f) | Just f <- [st.format]]
  SInteger lo hi ->
    [("type", TString "integer")]
      <> [("format", TString f) | Just f <- [integerFormat lo hi]]
      <> [("minimum", TNumber (fromInteger m)) | Just m <- [lo]]
      <> [("maximum", TNumber (fromInteger m)) | Just m <- [hi]]
  SNumber -> [("type", TString "number")]
  SBoolean -> [("type", TString "boolean")]
  SNull -> [("type", TString "null")]
  SArray item -> [("type", TString "array"), ("items", schemaTree item)]
  SObject fs open ->
    [("type", TString "object")]
      <> [("properties", TObject [(f.key, schemaTree f.schema) | f <- fs]) | not (null fs)]
      <> [("required", TArray [TString f.key | f <- fs, f.isRequired]) | any (.isRequired) fs]
      <> [("additionalProperties", TBool False) | not open]
  SMap item -> [("type", TString "object"), ("additionalProperties", schemaTree item)]
  SAnyOf ss -> [("anyOf", TArray (map schemaTree ss))]
  SEnum ts -> [("type", TString "string"), ("enum", TArray (map TString ts))]
  SConst v -> [("const", fromValue v)]
  SAny -> []
  where
    int m = TNumber (fromFloatDigits (fromIntegral m :: Double))

-- | Every named schema that these schemas hold, at any depth, each once, as
-- @components\/schemas@ has them; or the names that are given to two
-- different schemas.
components :: [Schema] -> Either [Text] [(Text, Tree)]
components top =
  case [n | (n, ss) <- Map.toList found, length (nub ss) > 1] of
    [] -> Right [(n, bodyTree s) | (n, s : _) <- Map.toList found]
    clashes -> Left clashes
  where
    found = Map.fromListWith (flip (<>)) [(n, [s]) | s <- concatMap named' top, Just n <- [s.name]]
    named' s = [s | isJust s.name] <> concatMap named' (inner s.shape)
    inner = \case
      SArray item -> [item]
      SObject fs _ -> map (.schema) fs
      SMap item -> [item]
      SAnyOf ss -> ss
      _ -> []
