# Changelog for commonmark

## 0.4

  * Skip block starts that can't match. For every line, each block
    spec's `blockStart` was tried in turn, and nearly all of them
    fail. Add a field `blockCanStart` to BlockSpec: given the
    indentation and the type of the first non-space token on the rest
    of the line, it returns False if the block can't start there.
    `doBlockStarts` computes these once per attempt and skips specs
    whose check fails, without running their parsers.

    [API change]: New exports from Commonmark.Blocks:
    `anyBlockStart` (for blocks that may start anywhere),
    `noBlockStart` (for specs whose `blockStart` is mzero), and
    `nonindentedStart` (for blocks starting, after at most three
    spaces of indentation, with one of the given tokens). All
    block specs in commonmark and commonmark-extensions now have
    checks. BlockSpecs defined elsewhere need the new field; use
    `anyBlockStart` to keep the old behavior.

  * Dispatch inline parsers on the first token. Inline parsers are
    tried at every token, and most fail at once, but failing still
    costs time and allocation, which grows with the number of
    extensions. Now each inline parser is paired with the types of
    token it can start with (InlineParserSpec, built with `startsWith`
    or `anyTokenStart`), and `mkInlineParser` builds, once per syntax
    spec, a table from token type to the parsers that can start with
    it, in their original order. At each token only those parsers are
    tried.

    [API change]: `syntaxInlineParsers` and the corresponding argument of
    `mkInlineParser` now take `[InlineParserSpec m il]` rather than
    `[InlineParser m il]`.  Existing inline parsers can be wrapped with
    `anyTokenStart` to keep the old behavior.  New exports from
    Commonmark.Inlines: `InlineParserSpec(..)`, `startsWith`,
    `anyTokenStart`, `defaultInlineParserSpec`.

  * Use a strict left fold for mconcat on Html.
    `(<>)` on Html is strict in both arguments (in order to drop
    HtmlNull). So the default `mconcat`, a right fold, needed stack
    proportional to the number of elements.Define `mconcat` as a
    strict left fold, which runs in constant stack.

  * Don't break inline chunks at non-delimiter symbols.

  * Use `posLT` rather than the derived Ord instance of SourcePos
    (which compares source names first) when computing source ranges.

  * Specialise the parsers in the CLI and the benchmark.
    The parsers are polymorphic in the monad, so without specialisation
    every token fetch goes through a dictionary call to the monad's
    bind.  The library exposes its unfoldings so that users can
    specialise; do so in our own executables with
    -fspecialise-aggressively, so that the benchmark measures what
    users such as pandoc see.

  * Speed up the tokenizer. Scan the text directly with T.span instead
    of using T.groupBy, with a fast path for ASCII characters that
    avoids lookups in the Unicode property tables. Replace U+0000
    during the scan instead of in a separate pass, and skip NFC
    normalization (which copies the text) when the input is ASCII,
    since ASCII text is already in NFC.

  * Compare source positions by line and column first (lorenzo).
    The derived Eq and Ord instances of SourcePos compare the source name
    first. It is usually the same for all positions. Use comparison
    functions that compare line and column first, and a PosKey newtype
    for the map of preceding token types.

  * Expose unfoldings so that users can specialize the parsers (lorenzo).
    The parsers are polymorphic in the monad and the builder types, so
    without specialization every parser step goes through dictionaries.
    With the unfoldings exposed, a user such as pandoc can specialize them
    to its own types.

  * Remove obsolete derive Typeable.

  * Make inline links linear in the number of links in a
    paragraph (Sylvain Henry).

  * End an HTML block on its first line when that line meets the
    end condition (Laksh Agarwal).

  * Don't fail on a line with only spaces after block attributes (Laksh
    Agarwal).

  * Accept whitespace before ) in an inline link without a title (Laksh
    Agarwal).

  * Tokenize CR LF LF as two line endings (Laksh Agarwal).


## 0.3.2

  * Replace duplicate block specs in place (#180). When several
    block specs have the same blockType,
    `removeDuplicateBlockSpecs` still keeps the first, but now
    puts it in the position of the last. So an extension that
    overrides a default spec (e.g. `fancy_lists`' ListItem) takes
    the default's slot, instead of moving ahead of other
    extensions' specs and of the remaining default specs. This
    makes task_lists work regardless of whether it is combined
    before or after fancy_lists, and it fixes thematic breaks
    like `* * *` being parsed as nested lists when fancy_lists is
    enabled.

  * delimsMatch: disallow match for 1-length delims when there is no
    single-delim contsructor defined (e.g., with strikeout) (#181).

  * Test: read test file as bytestring, then convert.

  * Ensure that token stream always ends with a LineEnd (#179).
    If the input does not end with a line ending, we still add
    a LineEnd token at the end (with null text content).

## 0.3.1

  * Export `getPrecedingTokType` from Commonmark.Inlines [API change].
    (Actually this was already in the 0.3.0.1 release; this release
    just makes the version number change required by the PVP.)

## 0.3.0.1

  * Add test for cmark#383 case that motivated f47801c.

  * Add pathological tests from commonmark.js to the test suite.
    Ports the 31 pathological cases from commonmark.js's test/test.js
    (sizes 1000 and 10000) as a tasty test group with a 5-second
    per-test timeout, so nonlinear parsing behavior shows up as a
    test failure.

  * Fix `stackBottoms` lookup key in `processEm`, restoring linear
    behavior. (Regression since f47801c.)

  * Track bracket balance incrementally in `processBs`. Avoids quadratic
    performance in pathological cases.

  * Replace U+0000 with U+FFFD in tokenize, in accordance with the
    commonmark spec.

  * Html: don't merge adjacent text nodes in (<>); fixes quadratic rendering.

  * Disallow ASCII control characters in link destinations, per the
    commonmark spec.

  * Speed up `escapeURI`.

  * Prune `backtickSpans` state when no closer is found.  Avoids
    quadratic performance in pathological cases.

  * Autolink: implement GFM preceding-character restriction.

## 0.3

  * Applicative instances of IsBlock, IsInline etc. (Ashley Yakeley).
    [API change]

  * Require separation between title quotes and URL (Michael Howell).
    This commit brings commonmark-hs into alignment with commonmark.js.

  * Don't warn about deriving typeable.

  * Add CPP to avoid warning for ghc >= 9.10.

## 0.2.6.1

  * Fix parsing of link destinations that look like `code` or
    HTML (#136, Michael Howell).  This affects parsing of things
    like `` [link](`)`x` ``.

## 0.2.6

  * Make list tightness match the reference implementation closer (#150,
    Michael Howell). This solves the problem where blank lines in the middle
    of a list are attributed to the list itself instead of the item, making its
    parent list become spuriously loose.

  * Fix bug with entities inside link destinations (#149).
    The bug affects cases like this: `[link](\&#33;)`; the backslash
    escape was being ignored here.

  * Commonmark.Entity: export `pEntity` [API change].

## 0.2.5.1

  * Replace `source` with `search` in list of block tags.
    This is a spec 0.31 change that was forgotten in the last release.

## 0.2.5

  * Fix HTML comment parser to conform to 0.31.2 spec.

  * Update spec.txt tests to commonmark-spec 0.31.2.

  * Match HTML declaration blocks with lowercase letters
    (Michael Howell).

  * Specifically track the position where enders end (Michael Howell).

## 0.2.4.1

  * Commonmark.Html: Add `aria-hidden`, `d`, and `viewBox` to allowed attributes list.

  * Correctly merge list blanks with non-list blanks (#133, Michael Howell).

  * Do not look for backslashed hard breaks in link titles (#130, Michael Howell).

  * Work around ghc bug with `-K` RTS options, to set the stack space properly
    for tests (#129). See https://gitlab.haskell.org/ghc/ghc/-/issues/10445.

  * Revert block state completely if lazy line (#126). This fixes an issue with
    lazily-wrapped footnotes.

  * Avoid adding trailing newline to list block if it's already there
    (Michael Howell). This fixes tight/loose classification in a few
    cases.

  * Fix incorrectly parsing links with nested `[]` (Michael Howell).

## 0.2.4

  * Do not parse hard line breaks in fenced codeblock info (#116,
    Michael Howell). This change makes commonmark-hs conform to the spec
    and behave like other implementations when an info string in a code
    block ends with a backslash.

  * [API change] Commonmark.Inlines now exports `pEscapedSymbol`
    (#116, Michael Howell).

  * Tokenize combining marks as WordChars not Symbol (#114).

## 0.2.3

  * Re-export Text.Parsec.Pos from Commonmark.Types (Fraser
    Tweedale, #106).

## 0.2.2

  * Blocks: export `getParentListType` [API change].
  * Require unicode-data >= 0.3.
  * Change `mkFormattingSpecMap` so it integrates different
    FormattingSpecs that use the same character (#87).  Otherwise
    we have problems if you have one formatting spec that
    reacts to single delimiters and another that reacts to
    pairs; if the first fails to match, the fallback behavior
    is produced and the second never matches.
  * Use unicode-data's faster versions of Data.Char functions.
    This speeds up benchmarks for tokenize considerably; little difference
    in other benchmarks.  unicode-data is already a transitive dependency,
    via unicode-transforms.
  * Increase strictness in tokenize/go.
  * Remove legacy cpp needed to support ghc < 8.4.


## 0.2.1.1

  * Fix bug in `prettyShow` for `SourceRange` (#80).
    The bug led to an infinite loop in certain cases.

## 0.2.1

  * Use official 0.30 spec.txt.
  * Update HTML block parser for recent spec changes.
  * Fix test case from commonmark/cmark#383.  We need to index the list
    of stack bottoms not just by the length mod 3 of the closer but by
    whether it can be an opener, since this goes into the calculation of
    whether the delimiters can match.

## 0.2

* Commonmark.Inlines: export LinkInfo(..) [API change].
* Commonmark.Inlines: export pLink [API chage].
* Comonmark.ReferenceMap: Add linkPos field to LinkInfo [API change].
* Commonmark.Tokens: normalize unicode to NFC before tokenizing (#57).
  Normalization might affect detection of flankingness, recognition
  of reference links, etc.
* Commonmark.Html:  add data-prefix to non-HTML5 attributes, as pandoc does.
* Remove unnecessary build-depends.
* Use lightweight tasty-bench instead of criterion for benchmarks.

## 0.1.1.4

* Fix build with GHC 9.0.1 (Simon Jakobi, #72).

## 0.1.1.3

* Fix bug in links with spaces at the beginning or end of
  link description (#67).  We were putting flankingness constraints
  on the link delimiters, but this isn't requried by the spec.

## 0.1.1.2

* Fix bug in fix to #65 (#66).

## 0.1.1.1

* Fixed corner case with link suffix parsing, which could result
  in dropped tokens in certain cases (#65).

## 0.1.1

* Export `reverseSubforests` from `Commonmark.Blocks` [API change] (#64).

## 0.1.0.2

* Fix tight/loose list detection with multiple blank lines at end (#56).

## 0.1.0.1

* Set source position when we add a token in gobbleSpaces (#54).
  This fixes a bug in gobbling indented spaces in some nested contexts.
* Drop support for ghc 7.10/base 4.8.  We need StrictData.
  Move SCC annotations; ghc 8.0.x doesn't support them on declarations.

## 0.1.0.0

* Initial release
