{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DeriveDataTypeable #-}
{-# LANGUAGE BangPatterns #-}

module Commonmark.Tokens
  ( Tok(..)
  , TokType(..)
  , SourcePos
  , tokenize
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
  {-# SCC tokenize #-} go (initialPos name) . T.groupBy f .
    T.replace "\x0" "\xFFFD" . normalize NFC
  where
    -- We group \r\n, consecutive spaces, and consecutive alphanums;
    -- everything else gets in a token by itself.
    f '\r' '\n' = True
    f ' ' ' '   = True
    f x   y     = isWordChar x && isWordChar y

    isWordChar c  = isAlphaNum c || isMark c

    go !pos []
      | sourceColumn pos > 1 = [Tok LineEnd pos ""]
        -- ensure we always have a completed line
      | otherwise = []
    go !pos (!t:ts) = -- note that t:ts are guaranteed to be nonempty
      case T.head t of
         ' ' ->  Tok Spaces pos t :
                 go (incSourceColumn pos (T.length t)) ts
         '\t' -> Tok Spaces pos t :
                 go (incSourceColumn pos
                       (4 - (sourceColumn pos - 1) `mod` 4)) ts
         -- groupBy compares with the first character of the group, so
         -- \r\n\n is one group: split off any \n after the \r\n.
         '\r' -> let (le, rest) = T.splitAt 2 t
                 in Tok LineEnd pos le :
                    go (incSourceLine (setSourceColumn pos 1) 1)
                       (map T.singleton (T.unpack rest) ++ ts)
         '\n' -> Tok LineEnd pos t :
                 go (incSourceLine (setSourceColumn pos 1) 1) ts
         thead
           | isWordChar thead ->
                 Tok WordChars pos t :
                 go (incSourceColumn pos (T.length t)) ts
           | isSpace thead ->
                 Tok UnicodeSpace pos t :
                 go (incSourceColumn pos 1) ts
           | otherwise ->
                 Tok (Symbol thead) pos t :
                 go (incSourceColumn pos 1) ts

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
