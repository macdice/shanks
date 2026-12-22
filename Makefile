EMACS ?= emacs
EL = shanks-match.el shanks-lexer.el shanks-grammar.el shanks-parser.el shanks-runtime.el shanks-builtin.el shanks-files.el shanks-net.el shanks-compile.el shanks-debug.el shanks-rules.el shanks-check.el shanks-edit.el shanks-remote.el shanks.el

all: compile

compile:
	$(EMACS) -Q --batch -L . --eval '(setq load-prefer-newer t)' -f batch-byte-compile $(EL)

test: compile
	./run-tests

# The page that typesets the checker's rules (doc/rules.html), and the
# answers other readers can check themselves against
# (pony-0.78.2.goals), from pony-0.78.2.rules, which
# shanks-check.el is compiled from.
rules: compile
	$(EMACS) -Q --batch -L . -l tools/rules-page.el
	$(EMACS) -Q --batch -L . -l tools/rules-table.el

# The page that typesets the grammar (doc/grammar.html), from
# pony-0.78.2.grammar.
grammar:
	$(EMACS) -Q --batch -l tools/grammar-page.el

# A trace of the operations' calls while ponyc's unit tests are
# checked (pony-0.78.2.trace), for other checker implementations to test their
# operations against one at a time.  TESTS is the file
# tools/extract-ponyc-tests.py writes from a ponyc checkout.
TESTS ?= /tmp/ponyc-tests.el
trace: compile
	$(EMACS) -Q --batch -L . -l tools/ops-trace.el \
	  --eval '(shanks-ops-trace "$(TESTS)" "pony-0.78.2.trace")'

clean:
	rm -rf *.elc eln

.PHONY: all compile test rules grammar trace clean
