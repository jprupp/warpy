-- |
-- Module      : Warpy.Pattern
-- Copyright   : (c) 2026 JP Rupp
-- License     : MIT
-- Maintainer  : jprupp@protonmail.ch
-- Stability   : experimental
-- Portability : POSIX
--
-- Patterns of text, for the schemas of strings: a Base58 address, a
-- derivation path, a time written as a server writes it. A t'Pattern' is
-- built with combinators, matched by warpy's validator, and written in an
-- OpenAPI file as the regular expression of a JSON Schema @pattern@.
--
-- Its names are short and common (@literal@, @times@, @digit@), so the
-- module "Warpy" does not export them: import this one qualified.
--
-- > import Warpy.Pattern qualified as P
-- >
-- > base58 = P.oneOrMore (P.charIn [('1', '9'), ('A', 'H'), ('J', 'N'), ('P', 'Z'), ('a', 'k'), ('m', 'z')])
-- > path = P.literal "m" <> P.anyNumberOf (P.literal "/" <> P.oneOrMore P.digit <> P.perhaps (P.literal "'"))
--
-- = Why not a regular expression in a string
--
-- JSON Schema says that a @pattern@ is a regular expression of ECMA-262,
-- the language of JavaScript. Matching that language in Haskell takes a
-- library of regular expressions in another dialect (POSIX, PCRE), whose
-- differences from ECMA-262 would make the validator accept what another
-- validator refuses, or the reverse; or a parser of ECMA-262 of warpy's own,
-- with its lookaheads, back-references, Unicode classes and flags.
--
-- What the schemas of an API need is much less: characters from ranges,
-- literal text, sequences, alternatives and repetitions. That subset means
-- the same in every dialect, so warpy keeps to it, by construction: a
-- t'Pattern' cannot say more. Its text ('patternText') is anchored at both
-- ends, as a schema's pattern of a whole value must be (a JSON Schema
-- @pattern@ matches anywhere in the string otherwise), and uses only what
-- ECMA-262, Python and PCRE read alike. Its matcher ('matches') is a few
-- lines with no dependency, which tries every way to match and so cannot
-- disagree with a matcher that prefers some: the question is only whether
-- the whole text matches. A pattern that needs more than the subset is
-- written as a format of a string, which the documentation shows and the
-- validator does not check, rather than as a pattern that warpy would
-- check differently from others.
--
-- Two edges remain where readers differ, outside what a schema of an API
-- meets: Python's @$@ also matches before a final newline, so a validator
-- in Python accepts @"m\n"@ where this matcher and ECMA-262 do not; and
-- ECMA-262 without its @u@ flag reads a character above U+FFFF as two, so
-- a range of such characters means something else there. Keep the ranges
-- of a pattern below U+FFFF.
module Warpy.Pattern
  ( Pattern,

    -- * Building
    literal,
    charIn,
    digit,
    alternatives,
    times,
    perhaps,
    anyNumberOf,
    oneOrMore,

    -- * Using
    matches,
    patternText,
  )
where

import Data.Char (ord)
import Data.List (stripPrefix)
import Data.Text (Text)
import Data.Text qualified as T
import Numeric (showHex)

-- | A pattern of a whole text. Patterns in sequence are joined with '<>';
-- 'mempty' matches the empty text.
data Pattern
  = -- | this text, character for character
    PLiteral !Text
  | -- | one character in one of these inclusive ranges
    PClass ![(Char, Char)]
  | -- | these, one after the other
    PSequence ![Pattern]
  | -- | one of these
    PAlternatives ![Pattern]
  | -- | the pattern, at least so many times, and at most so many if given
    PRepeat !Int !(Maybe Int) !Pattern
  deriving stock (Eq, Show)

instance Semigroup Pattern where
  PSequence a <> PSequence b = PSequence (a <> b)
  PSequence a <> b = PSequence (a <> [b])
  a <> PSequence b = PSequence (a : b)
  a <> b = PSequence [a, b]

instance Monoid Pattern where
  mempty = PSequence []

-- | This text, exactly.
literal :: Text -> Pattern
literal = PLiteral

-- | One character in one of these ranges, both ends included:
-- @charIn [(\'a\', \'f\'), (\'0\', \'9\')]@.
charIn :: [(Char, Char)] -> Pattern
charIn = PClass

-- | One of the digits @0@ to @9@.
digit :: Pattern
digit = charIn [('0', '9')]

-- | One of these patterns.
alternatives :: [Pattern] -> Pattern
alternatives = PAlternatives

-- | A pattern repeated at least so many times, and at most so many times if
-- given: @times 64 (Just 64) hexDigit@. A count below zero, or a most below
-- the least, is a mistake in the program, which every dialect of regular
-- expressions refuses too: it stops the program with 'error' when the
-- pattern is used.
times :: Int -> Maybe Int -> Pattern -> Pattern
times lo hi p
  | lo < 0 = error ("Warpy.Pattern.times: a least count below zero: " <> show lo)
  | Just m <- hi, m < lo = error ("Warpy.Pattern.times: at most " <> show m <> " but at least " <> show lo)
  | otherwise = PRepeat lo hi p

-- | A pattern, or nothing.
perhaps :: Pattern -> Pattern
perhaps = times 0 (Just 1)

-- | A pattern any number of times, none included.
anyNumberOf :: Pattern -> Pattern
anyNumberOf = times 0 Nothing

-- | A pattern once or more.
oneOrMore :: Pattern -> Pattern
oneOrMore = times 1 Nothing

-- | Whether the whole of a text matches a pattern.
matches :: Pattern -> Text -> Bool
matches p t = any null (rests p (T.unpack t))

-- | What is left of a text after each way that a pattern matches its start.
rests :: Pattern -> String -> [String]
rests p s = case p of
  PLiteral t -> maybe [] pure (stripPrefix (T.unpack t) s)
  PClass rs -> case s of
    c : cs | any (\(a, b) -> a <= c && c <= b) rs -> [cs]
    _ -> []
  PSequence ps -> foldl (\acc q -> concatMap (rests q) acc) [s] ps
  PAlternatives ps -> concatMap (`rests` s) ps
  PRepeat lo hi q -> repeatFrom lo hi q s

-- | The rests of a repetition. Once the least count is reached, a pass that
-- consumes nothing ends it, so that a pattern that can match the empty text
-- does not repeat for ever.
repeatFrom :: Int -> Maybe Int -> Pattern -> String -> [String]
repeatFrom lo hi q s
  | hi == Just 0 = [s]
  | lo > 0 = [s'' | s' <- rests q s, s'' <- repeatFrom (lo - 1) (pred <$> hi) q s']
  | otherwise = s : [s'' | s' <- rests q s, length s' < length s, s'' <- repeatFrom 0 (pred <$> hi) q s']

-- | The regular expression of a pattern, anchored at both ends, in the
-- syntax that ECMA-262, the dialect of JSON Schema, reads as Python and
-- PCRE do: @^m(?:\/[0-9]+'?)*$@. Alternatives are grouped, so that the anchors
-- bind the whole of them.
patternText :: Pattern -> Text
patternText p = "^" <> inSequence p <> "$"
  where
    body = \case
      PLiteral t -> T.concatMap escape t
      PClass rs -> classText rs
      PSequence ps -> T.concat (map inSequence ps)
      PAlternatives [] -> nothing
      PAlternatives ps -> T.intercalate "|" (map body ps)
      PRepeat lo hi q -> atom q <> quantifier lo hi
    inSequence = \case
      q@(PAlternatives _) -> group (body q)
      q -> body q
    -- a pattern that a quantifier applies to as a whole
    atom = \case
      q@(PClass _) -> body q
      q@(PLiteral t) | T.length t == 1 -> body q
      q -> group (body q)
    group t = "(?:" <> t <> ")"
    quantifier lo hi = case (lo, hi) of
      (0, Just 1) -> "?"
      (0, Nothing) -> "*"
      (1, Nothing) -> "+"
      (n, Nothing) -> "{" <> shown n <> ",}"
      (n, Just m)
        | n == m -> "{" <> shown n <> "}"
        | otherwise -> "{" <> shown n <> "," <> shown m <> "}"
    shown = T.pack . show
    -- what matches nothing, as a class of no character and no choice do
    nothing = "[^\\s\\S]"
    classText = \case
      [] -> nothing
      rs -> "[" <> T.concat [range a b | (a, b) <- rs] <> "]"
    range a b
      | a == b = inClass a
      | otherwise = inClass a <> "-" <> inClass b
    -- the characters that mean something in a pattern, written with a
    -- backslash, and those that are not printable as escapes of their code
    escape c
      | c `elem` ("\\^$.|?*+()[]{}/" :: String) = T.pack ['\\', c]
      | otherwise = plain c
    inClass c
      | c `elem` ("\\]^-[" :: String) = T.pack ['\\', c]
      | otherwise = plain c
    plain c
      | ord c < 0x20 || ord c == 0x7f = "\\u" <> T.justifyRight 4 '0' (T.pack (showHex (ord c) ""))
      | otherwise = T.singleton c
