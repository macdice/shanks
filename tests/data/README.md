# Test data from ponyc

`pony.g` is Pony's grammar as `ponyc --antlr` prints it, copied
unchanged from the ponyc repository
(https://github.com/ponylang/ponyc, commit 736c44a, December 2026).
`tests/lisp/shanks-grammar-tests.el` checks that Shanks's grammar
prints the same parser rules.  When ponyc's grammar changes, copy the
new `pony.g` here and change `shanks-parser.el` until the test passes.

It is the Pony developers' work, under ponyc's BSD 2-clause licence,
which is in `PONYC-LICENSE`.
