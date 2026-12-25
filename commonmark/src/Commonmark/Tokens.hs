{-# LANGUAGE CPP #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DeriveDataTypeable #-}
{-# LANGUAGE BangPatterns #-}

module Commonmark.Tokens
  ( Tok(..)
  , TokType(..)
  , SourcePos
  , tokenize
  , tokenizeFrom
  , untokenize
  , comparePos
  , posLT
  , posLE
  , posEq
  , PosKey(..)
  ) where

import           Unicode.Char    (isAlphaNum, isMark)
import           Unicode.Char.General.Compat  (isSpace)
import           Data.Text       (Text)
import qualified Data.Text       as T
import           Data.Data       (Data)
import           Text.Parsec.Pos
import           Data.Text.Normalize (normalize, NormalizationMode(NFC))

data Tok = Tok { tokType     :: !TokType
               , tokPos      :: !SourcePos
               , tokContents :: {-# UNPACK #-} !Text
               }
               deriving (Show, Eq, Data)

data TokType =
       Spaces
     | UnicodeSpace
     | LineEnd
     | WordChars
     | Symbol {-# UNPACK #-} !Char
     deriving (Show, Eq, Ord, Data)

-- | Convert a 'Text' into a list of 'Tok'. The first parameter
-- species the source name.  The text is normalized to NFC, and
-- U+0000 is replaced with U+FFFD, as required by the spec
-- (section 2.3, Insecure characters).
tokenize :: String -> Text -> [Tok]
tokenize name =
  {-# SCC tokenize #-} tokenizeFrom (initialPos name) . normalizeNFC

-- | Tokenize normalized text that starts at the given position.
tokenizeFrom :: SourcePos -> Text -> [Tok]
tokenizeFrom = go
  where
    -- We group \r\n, consecutive spaces, and consecutive alphanums;
    -- everything else gets in a token by itself.  We scan the text
    -- directly with T.span rather than using T.groupBy, which is
    -- considerably slower; the token contents are slices of the
    -- input, so no text is copied.
    go !pos t =
      case T.uncons t of
        Nothing
          | sourceColumn pos > 1 -> [Tok LineEnd pos ""]
            -- ensure we always have a completed line
          | otherwise -> []
        Just (c, rest) ->
          case c of
            ' '  -> let (sps, rest') = T.span (== ' ') t
                        !len = T.length sps
                    in Tok Spaces pos sps :
                       go (incSourceColumn pos len) rest'
            '\t' -> Tok Spaces pos (T.take 1 t) :
                    go (incSourceColumn pos
                          (4 - (sourceColumn pos - 1) `mod` 4)) rest
            '\r' -> let !len = case T.uncons rest of
                                 Just ('\n', _) -> 2
                                 _              -> 1
                    in Tok LineEnd pos (T.take len t) :
                       go (incSourceLine (setSourceColumn pos 1) 1)
                          (T.drop len t)
            '\n' -> Tok LineEnd pos (T.take 1 t) :
                    go (incSourceLine (setSourceColumn pos 1) 1) rest
            -- U+0000 is replaced with U+FFFD (spec section 2.3)
            '\0' -> Tok (Symbol '\xFFFD') pos "\xFFFD" :
                    go (incSourceColumn pos 1) rest
            _ | isWordChar c ->
                    let (ws, rest') = T.span isWordChar t
                        !len = T.length ws
                    in Tok WordChars pos ws :
                       go (incSourceColumn pos len) rest'
              | isSpace c ->
                    Tok UnicodeSpace pos (T.take 1 t) :
                    go (incSourceColumn pos 1) rest
              | otherwise ->
                    Tok (Symbol c) pos (T.take 1 t) :
                    go (incSourceColumn pos 1) rest

-- | Fast path for ASCII characters, which are by far the most
-- common, avoiding lookups in the Unicode property tables.
isWordChar :: Char -> Bool
isWordChar c
  | c < '\x80' = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') ||
                 (c >= '0' && c <= '9')
  | otherwise  = isAlphaNum c || isMark c
{-# INLINE isWordChar #-}

-- | Normalize to NFC.  ASCII text is already in NFC, so we can
-- skip normalization (which copies the text) in that common case.
normalizeNFC :: Text -> Text
normalizeNFC t
#if MIN_VERSION_text(2,0,2)
  | T.isAscii t = t
#endif
  | otherwise   = normalize NFC t

-- | Reverses 'tokenize'.  @untokenize . tokenize@ should be
-- the identity on text that is NFC-normalized and does not
-- contain U+0000.
untokenize :: [Tok] -> Text
untokenize = {-# SCC untokenize #-} mconcat . map tokContents


-- | Compare source positions by line and column before the source
-- name.  The derived 'Ord' instance of 'SourcePos' compares the
-- name first, which is slow because it is usually the same (often a
-- long file path) for all positions.
comparePos :: SourcePos -> SourcePos -> Ordering
comparePos a b =
  compare (sourceLine a) (sourceLine b) <>
  compare (sourceColumn a) (sourceColumn b) <>
  compare (sourceName a) (sourceName b)

posLT :: SourcePos -> SourcePos -> Bool
posLT a b = comparePos a b == LT

posLE :: SourcePos -> SourcePos -> Bool
posLE a b = comparePos a b /= GT

posEq :: SourcePos -> SourcePos -> Bool
posEq a b = sourceLine a == sourceLine b &&
            sourceColumn a == sourceColumn b &&
            sourceName a == sourceName b

-- | A 'SourcePos' ordered with 'comparePos', for use as a map key.
newtype PosKey = PosKey SourcePos

instance Eq PosKey where
  PosKey a == PosKey b = posEq a b

instance Ord PosKey where
  compare (PosKey a) (PosKey b) = comparePos a b
