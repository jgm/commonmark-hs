module Commonmark.Extensions.Internal
  ( nextIsSymbol
  ) where

import Commonmark.Tokens (Tok(..), TokType(..))
import Control.Monad (mzero)
import Text.Parsec (ParsecT, getInput)

-- | Succeeds, without consuming input, if the next token is the
-- given symbol; otherwise fails without consuming input.  Inline
-- parsers are tried at every token, and usually fail on the first
-- one, so checking it this way before running the full parser
-- (with its 'try', 'many', etc.) saves a lot of work.
nextIsSymbol :: Monad m => Char -> ParsecT [Tok] u m ()
nextIsSymbol c = do
  inp <- getInput
  case inp of
    (Tok (Symbol d) _ _ : _) | d == c -> return ()
    _                                 -> mzero
{-# INLINE nextIsSymbol #-}
