# pony-semantics: Pony, described as data

At attempt to describe the semantics of [Pony](https://ponylang.io)
using a made-up machine-readable notation.

The rules defined here were worked out from ponyc's source and behaviour by
human-directed LLM (Claude).  They have no official status or blessing from the
Pony project, and all mistakes are the fault of this project.  Corrections are
welcome!

These files drive the type checkers of four experimental implementations:

* [Shanks](https://github.com/macdice/shanks) -- an interpreter in Emacs Lisp
(where this project began)
* [cl-shanks] -- an interpreter/compiler for SBCL Common Lisp
* [Schanks] -- an interpreter for Chez Scheme and Guile Scheme
* [Hoof](https://github.com/macdice/hoof) -- a compiler written in Pony itself

## The formats

Not tied to a release of Pony:

| File | What it describes |
|---|---|
| `rules-format-4.md` | The rules files' format, version 4: the forms, patterns, premises and expressions, Γ's record, the terms, and what changed from version 3 |
| `rules-format-3.md` | Version 3, of which version 4 is an abbreviation |
| `grammar-format-1.md` | The grammar files' format, version 1: the token tables, the productions and their items, each one of ponyc's parser macros |
| `explanations-format-1.md` | How a checker explains an error, as data: the rule and premise that failed, the bindings, the goals being proved, and what the premise's judgments found |

## The files of a release

Each release's directory, `pony-VERSION/`, has these, named after it;
its own `README.md` says what is in them, how far they go and how to
check them:

| File | What it describes |
|---|---|
| `.rules` | The type checker's judgments, rules, tables and operations |
| `.goals` | An implementation's answer to every goal of the judgments that need no operations, for others to check themselves against |
| `.grammar` | ponyc's tokens and parser productions, made by machine from its `lexer.c` and `parser.c`; not to be edited |
| `.coverage` | What none of ponyc's unit-test programs takes or applies in the grammar and the rules |
| `.trace` | The operations called while checking ponyc's tests, with their answers: made by `tools/check-with`, not kept here (see Using these files) |
| `.errors` | Every message ponyc can report, with its pass and the tests that expect it |
| `.platforms` | Targets, `ifdef` flags, C types and sizes, FFI compatibility, the compiler's own names, shift limits |
| `.packages` | How packages are found and loaded |
| `.conformance` and `conformance/` | Programs and what ponyc does with each |
| `.divergences` | Where ponyc seems to behave oddly, with programs, for ponyc's authors |
| `.numbers`, `.syntax`, `.eval` | Machine words at run time, the syntax pass, and evaluation, as rules |

## Using these files

An implementation keeps a copy in its own tree, usually as `spec/`: this
repository's `LICENSE`, its `*.md` files and the directories of the
releases it reads, exactly as they are here, with the commit they came
from noted beside them.  It never edits its copy: a change is made here,
checked with the implementations (CONTRIBUTING.md), and then copied.
Working on an implementation and these files together is easier with
its copy replaced by a link to a checkout of this repository, until
both are ready to commit.

The trace of a checker's operations on ponyc's tests (`pony-VERSION.trace`,
which an implementation can replay to test its operations one at a time) is
made, not kept here: `tools/check-with --ponyc PONYC --trace FILE shanks` makes
it.

## Tools

The tools here make files from ponyc, or check the files, without any
one implementation:

| Tool | What it does |
|---|---|
| `tools/lint` | Checks every file of each release reads as s-expressions and names its release |
| `tools/check-with` | Checks this working tree with an implementation, at the commit `tools/implementations` pins or a checkout of your own |
| `tools/implementations` | The implementations, their repositories and pinned commits |
| `tools/ponyc-grammar` | Makes `pony-VERSION.grammar` from ponyc's `lexer.c` and `parser.c` |
| `tools/extract-ponyc-tests` | Extracts the programs and expectations of ponyc's own tests (`test/libponyc`) |
| `tools/conformance` | Makes a release's conformance corpus and manifest, or scores a checker against them |
| `tools/ponyc-front/` | Builds ponyc's front end without LLVM, and runs ponyc's tests or programs through it |

Tools that need a rules engine (coverage, sources, rule overlaps, the
audit of capability laws, totality and errors) are still in Schanks,
whose engine they share; `tools/check-with schanks` runs them.

## Where these files come from

Pony has no standard: the language is what ponyc does.  The published
papers on Pony's capabilities describe a core calculus, not the
compiler, and ponyc differs from them in many details.  So every file
here was extracted from ponyc itself, at the release a directory is
named after,, by hand where it couldn't
be done by machine, and checked against ponyc's behaviour, not against
a paper or anyone's idea of what Pony should be.

- The grammar is translated by machine from ponyc's `lexer.c` and
  `parser.c` (`tools/ponyc-grammar`), and not edited after.
  Parsers that read it are checked against the trees ponyc prints.
- The rules were written by reading ponyc's checker (`pass/`, `expr/`,
  `type/` and the rest), one function at a time, and comments in them
  name the C they follow.  They were then run, through two independent
  implementations (Shanks in Emacs Lisp, Schanks in Scheme), over
  ponyc's own unit tests, the standard library and generated programs,
  and compared with ponyc case by case: whether it accepts the program
  and, if not, ponyc's first error, its message and its line.  Where
  they disagreed, the rules changed to match ponyc.  Where ponyc seems
  wrong, the rules still match it, with a comment, and the case is in
  the divergences file.
- The numbers, platform and package files were worked out from ponyc's
  source and its code generator (what an operator does on overflow, a
  division by zero, a float out of an integer's range, a shift past the
  width), then confirmed by running programs through ponyc where it
  could run them.
- A conformance suite records what its release of ponyc does with each
  of its programs, run through ponyc's front end, not what anyone
  expected it to do.

Every file is pinned to its release: moving to another ponyc means a
new directory, checked again, rather than edits that quietly change
what the old one meant.  What is known still to differ is in each
directory's divergences file, its coverage file lists what ponyc's
tests never reach (so what has been checked less), and the `audit`
results in Schanks say how much of ponyc's set of errors the rules can
give.

## How this compares with other ways of specifying a language

The files borrow from several older ideas, and differ from each of them.

- PLT Redex (Racket) writes grammars, reduction relations and judgments
  as Racket code, runs them, tests them with random terms and typesets
  them.  The rules here are written much as Redex writes judgments, with
  the name after the line, but they are data, not a library: plain
  s-expressions in the subset Emacs Lisp and Scheme both read, that any
  language can load.  Shanks, Schanks and Shanks's `tools/rules-interp.py` read
  them independently, so a mistake in one reader shows as a
  disagreement with the others.
- The K Framework gives executable semantics of real languages (C,
  Java, JavaScript, the EVM) as rewriting rules, from which it derives
  an interpreter and analysis tools.  Like K's, these semantics are of a
  real language and are run against real programs; unlike K's, they are
  mostly a type checker, written as inference rules, with no single tool
  behind them.
- SpecTec (WebAssembly) and Ott keep one source for a language's
  definitions and generate from it the typeset document and, for
  SpecTec, an interpreter, and for Ott, definitions for proof
  assistants.  Here too one source serves people (Shanks's
  `doc/rules.html`, from each judgment's notation and documentation) and
  machines; there are no proof-assistant definitions, and nothing here
  has been proved.
- test262 is JavaScript's conformance suite, and ESMeta extracts a
  semantics from the prose of the ECMAScript standard and runs test262
  against it.  Each conformance suite plays test262's part; but with
  no standard to extract from, the semantics come from the compiler,
  and the suite records what the compiler does.

What is particular to these files:

- They describe one compiler, checked against it, errors included:
  the first error and its line, not just whether a program is accepted.
- The rules are tried in order and the first that applies decides, as
  in an algorithm, so they can be run directly; a judgment says whether
  it is pure, total or has effects.
- The checker's state is explicit: a record, Γ, that every
  implementation keeps the same, changed only by operations the rules
  file declares.  A trace of those operations' calls on ponyc's tests
  lets a new implementation test its operations one at a time.
- They come with the grammar, the conformance suite, what ponyc's tests
  don't reach, and where ponyc seems to be wrong, all pinned to one
  release of ponyc.

## Rules files beyond the type rules

`numbers`, `syntax` and `eval` are rules files in format 4, read by
Schanks's rules engine.  They use a few vocabulary words the type rules
don't: `+ - * quotient remainder modulo expt bit-and bit-or bit-xor
integer? nan? infinite? truncate string-length substring string-append
char-class`.  Schanks's engine has them; Shanks would need them to read
these files.  Each file declares the operations a host gives:
`table-rows`, and for `eval`, `machine-call` (which Schanks's tool
answers from `numbers`).

## The trees

`syntax` and `eval` are written over ponyc's own trees, as
`ponyc --pass=parse --ast` and `ponyc --pass=expr --ast` print them, so
ponyc can be asked directly.  (ponyc prints the tree on stderr; it may
crash after printing the main package, which doesn't matter.)  Each node
is written `(KIND ANNOTATIONS CHILD...)` for `syntax` and `(KIND TYPE
CHILD...)` for `eval`; the tools do the conversion.  A parser that builds
ponyc's tree (as the shared grammar describes it) can use the same rules.

## Empty directories

Some of ponyc's tests make an empty directory (a package with no files,
or a directory named like a source file).  git keeps no empty
directory, so each holds a file `.keep`; ponyc passes by any file whose
name starts with `.`, so the tests mean the same.

## Licence

These files are under the BSD-2 licence (`LICENSE`).  The grammar is
translated from ponyc's lexer and parser.  The programs in each release's `conformance/ponyc/` and its small
builtin package in `conformance/small/` come from ponyc's own tests
(`test/libponyc`), copyright the Pony developers, under ponyc's BSD-2
licence; so do the messages in each `.errors` file.  `LICENSE` gives
ponyc's notice too, so a copy of these files carries both.
