{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE CPP          #-}
{-# LANGUAGE MagicHash    #-}
-- | Compact storage for the lines of a block.
module Commonmark.BlockLine
  ( BlockLine
  , fromToks
  , toToks
  , toText
  , splitLine
  )
where

import           Commonmark.Tokens
import           Data.Text              (Text)
#if MIN_VERSION_base(4,17,0) && MIN_VERSION_text(2,0,0)
import qualified Data.Text.Array        as A
import           Data.Text.Internal     (Text (..))
import           GHC.Exts               (isTrue#, sameByteArray#)
#else
import qualified Data.Text              as T
#endif

-- | A line of a block.  Where possible this is a slice of the input,
-- which is tokenized again when needed.  This takes much less memory
-- than keeping the tokens.
data BlockLine =
    Slice [Tok] !SourcePos {-# UNPACK #-} !Text
    -- ^ leading spaces, then the rest of the line and its position
  | Toks [Tok]

instance Show BlockLine where
  showsPrec d l = showParen (d > 10) $
    showString "fromToks " . showsPrec 11 (toToks l)

fromToks :: [Tok] -> BlockLine
fromToks = Toks

toToks :: BlockLine -> [Tok]
toToks (Toks ts)         = ts
toToks (Slice pre pos t) = pre ++ tokenizeFrom pos t
{-# NOINLINE toToks #-}

toText :: BlockLine -> Text
toText (Toks ts)      = untokenize ts
toText (Slice [] _ t) = t
toText (Slice pre _ t) = untokenize pre <> t

-- | Split off the first line.  The remaining tokens start with the
-- last token of this line, if there is one.
--
-- The line is a 'Slice' if its tokens are adjacent in the input, as
-- 'tokenize' leaves them.  Otherwise it is 'Toks': for example, if the
-- line had a U+0000, which 'tokenize' replaces, or if the caller
-- changed the tokens.  Leading spaces are kept as tokens, since the
-- block parser may have split a tab.
splitLine :: [Tok] -> (BlockLine, [Tok])
splitLine toks =
  case span ((== Spaces) . tokType) toks of
    (pre, ts@(t:_)) | Just (s, rest) <- sliceLine ts
                          -> (Slice pre (tokPos t) s, rest)
    _ -> case break ((== LineEnd) . tokType) toks of
           (xs, rest) -> (Toks (xs ++ take 1 rest), rest)

-- | The text of the first line, if it is contiguous in memory.
-- An empty 'LineEnd' is left out: 'tokenizeFrom' adds it again.
sliceLine :: [Tok] -> Maybe (Text, [Tok])
#if MIN_VERSION_base(4,17,0) && MIN_VERSION_text(2,0,0)
sliceLine []         = Nothing
sliceLine toks@(t:_) = go off0 toks
  where
    !(Text arr0 off0 _) = tokContents t
    go _ [] = Nothing
    go !end ts@(Tok ty _ (Text arr off len) : rest)
      | ty == LineEnd, len == 0       = slice end
      | off /= end || not (same arr)  = Nothing
      | ty == LineEnd                 = slice (end + len)
      | otherwise                     = go (end + len) rest
      where slice e = Just (Text arr0 off0 (e - off0), ts)
    same (A.ByteArray b) = case arr0 of
      A.ByteArray a -> isTrue# (sameByteArray# a b)
#else
sliceLine toks =
  case break ((== LineEnd) . tokType) toks of
    (xs, rest@(e:_)) -> Just (T.concat (map tokContents (xs ++ [e])), rest)
    _                -> Nothing
#endif
