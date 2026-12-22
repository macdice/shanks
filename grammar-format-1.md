# The grammar format, version 1

A `.grammar` file, such as `pony-0.78.2.grammar`, holds Pony's grammar
as one release of ponyc parses it: its tokens, from
`src/libponyc/ast/lexer.c`, and its parser's productions, from
`src/libponyc/ast/parser.c`, where they are written in the macros of
`parserapi.h`.  It is made by a tool from ponyc's source and isn't
edited by hand: a newer ponyc gives a new file.  Shanks's parser is
driven by it, and other checker implementations, such as schanks and
hoof, can use it too.

This document describes version 1, the version a file names with
`(format 1)`.

The file is read as the rules files are: the same s-expressions, and
the same subset of them (see `rules-format-3.md`).  Names are ponyc's
own, so that each form can be found in ponyc's source: tokens and the
parser's nodes are its `TK_` names, flags its `AST_FLAG_` names,
productions its `DEF` names.

## Header

| Form | Meaning |
|------|---------|
| `(format VERSION)` | 1: this format |
| `(pony VERSION)` | the release of ponyc the grammar was made from |
| `(source TEXT)` | where it was made from, such as the commit |

## The tokens

| Form | Meaning |
|------|---------|
| `(symbols (TOKEN TEXT)...)` | punctuation and operators: lexed as the first in the list that the text starts with (longer ones are listed first); a later one with the same text is never lexed, only a name for printing |
| `(keywords (TOKEN TEXT)...)` | words; a word that isn't one is `TK_ID` |
| `(test-keywords (TOKEN TEXT)...)` | words lexed only when ponyc is testing |
| `(newline-tokens (TOKEN NEW)...)` | TOKEN, first on its line, is lexed as NEW (as `TK_LPAREN_NEW`: a new expression, not a call) |
| `(abstract (TOKEN NAME)...)` | node kinds the parser and later passes build that aren't lexed, with ponyc's names for them |
| `(untabled TOKEN...)` | node kinds the productions make that no table names |

Also lexed, by rules not tables: `TK_ID`, `TK_INT`, `TK_FLOAT`,
`TK_STRING` (with its forms of escapes and triple quotes), comments
and whitespace.

## The productions

| Form | Meaning |
|------|---------|
| `(start NAME DESC)` | the production a file is parsed as, and what to call it in an error if no file is found there |
| `(production NAME DOC ITEM...)` | parse the ITEMs in order; DOC is ponyc's comment for it, often its EBNF |

A production is found when its first required token or production is;
after that the rest must follow, or it's a syntax error.  Optional
items before it don't count.  The node first built (by `node`, or by
the first token or production that builds one) is the parent; what
comes after are its children, in order.  No look-ahead; no left
recursion.

### Items

Each item is one of ponyc's macros.

| Item | Macro | Meaning |
|------|-------|---------|
| `(node TK)` | `AST_NODE` | a node TK, the parent if first |
| `(token DESC TK...)` | `TOKEN` | one of the tokens, as a node |
| `(skip DESC TK...)` | `SKIP` | one of the tokens, building nothing |
| `(terminate DESC TK...)` | `TERMINATE` | as `skip`, ending the construct DESC names (for its error message) |
| `(rule DESC NAME...)` | `RULE` | one of the productions |
| `(seq DESC NAME...)` | `SEQ` | as many of the productions as follow, none included |
| `(seq-stop-after DESC (NAME NAME) (TK...))` | `SEQ_STOP_AFTER_CHILD` | as `seq`, but stop once the child just added is one of the TKs |
| `(if TK ITEM...)` | `IF` | if the next token is TK, take it and parse the ITEMs; else add a `TK_NONE` node |
| `(if-else TK (ITEM...) (ITEM...))` | `IFELSE` | if the next token is TK, take it and parse the first ITEMs, else the second (nil: nothing) |
| `(while TK ITEM...)` | `WHILE` | while the next token is TK, take it and parse the ITEMs |

DESC is the description in ponyc's error messages ("expected DESC"),
nil where ponyc uses the token's own name.  A required item missing is
an error; these make one optional:

| Item | Macro | Meaning |
|------|-------|---------|
| `(opt ITEM)` | `OPT` | if missing, a `TK_NONE` node |
| `(opt-default TK ITEM)` | `OPT_DFLT` | if missing, a TK node |
| `(opt-none ITEM)` | `OPT_NO_DFLT` | if missing, nothing |
| `(top ITEM)` | `TOP` | if found, it becomes the parent |

and these shape the tree:

| Item | Macro | Meaning |
|------|-------|---------|
| `(map-id FROM TO)` | `MAP_ID` | if the parent is FROM, make it TO |
| `(reorder I...)` | `REORDER` | the children in that order (I indexes the children as they are) |
| `(build infix)` | `INFIX_BUILD` | the caller makes this production's node the parent of what it has so far (an infix operator) |
| `(build infix-reverse)` | `INFIX_REVERSE` | as `infix`, what it has so far becoming the last child (a call) |
| `(wrap I TK)`, `(unwrap I TK)` | `WRAP`, `UNWRAP` | wrap child I in a TK node, or unwrap it |
| `(annotate NAME)` | `ANNOTATE` | production NAME's result (an annotation list) is attached to the node, not made a child |
| `(scope)` | `SCOPE` | the node opens a scope |
| `(set-flag FLAG)` | `SET_FLAG` | flag the node |
| `(set-child-flag I FLAG)` | `SET_CHILD_FLAG` | flag child I |
| `(next-flags [FLAG])` | `NEXT_FLAGS` | flag the next token taken (none: clear any pending flag) |
| `(restart TK...)` | `RESTART` | after a syntax error, skip to one of these tokens (or the end) and go on |

### Special tokens

Two tokens are never lexed.  `TK_NEWLINE`, as the condition of `if`
and `if-else`, is true if a newline comes before the next token (and
takes nothing); and a production whose node is `TK_FLATTEN` gives its
children to its caller in its place.  Tokens named `TK_TEST_` are
lexed only when ponyc is testing.  `PRINT_INLINE`, a hint for printing
the grammar, is left out.
