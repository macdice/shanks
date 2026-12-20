EMACS ?= emacs
EL = shanks-match.el shanks-lexer.el shanks-grammar.el shanks-parser.el shanks-runtime.el shanks-builtin.el shanks-files.el shanks-net.el shanks-compile.el shanks-debug.el shanks-rules.el shanks-check.el shanks-edit.el shanks-remote.el shanks.el

all: compile

compile:
	$(EMACS) -Q --batch -L . --eval '(setq load-prefer-newer t)' -f batch-byte-compile $(EL)

test: compile
	./run-tests

# The page that typesets the checker's rules (doc/rules.html), and the
# answers other readers can check themselves against
# (rules/pony-0.78.goals), from rules/pony-0.78.rules, which
# shanks-check.el is compiled from.
rules: compile
	$(EMACS) -Q --batch -L . -l tools/rules-page.el
	$(EMACS) -Q --batch -L . -l tools/rules-table.el

clean:
	rm -rf *.elc eln

.PHONY: all compile test rules clean
