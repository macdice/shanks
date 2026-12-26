# Shanks's checker, rules and grammar

This is the part of Shanks that describes Pony as data: the type
checker, written as inference rules in a file of their own, the grammar
taken from ponyc's parser, and the other files Shanks shares with
Schanks (Chez Scheme), cl-shanks (Steel Bank Common Lisp) and Hoof (a
Pony compiler written in Pony).  The [README](README.md) covers running,
debugging and editing Pony with Shanks.

## Checking programs as ponyc would

ponyc rejects programs that break Pony's type and reference-capability
rules; Shanks's interpreter would mostly run them anyway.
`shanks-check.el` is a separate checker for those rules:

```
./shanks --check program.pony         # or a package directory
```

prints `file:line: message` for each error, using ponyc's own wording,
and exits with status 1 if there are any.  In Emacs, Flymake shows the
same errors as you type (`shanks-edit-check` turns this off), and if
`shanks-check-before-run` is set, `C-c C-c` checks first and asks
before running a program that ponyc would reject.

The checker needs the real `builtin` package to know the types of
numbers, strings and the rest.  It looks on `PONYPATH`, beside a
`ponyc` on `PATH`, and where `ponyup` installs ponyc; set
`shanks-check-builtin-directory` if yours is elsewhere.  Packages the
program uses come from ponyc's own sources there too, rather than
from Shanks's stand-ins.  Without them, `--check` says so and checks
only what it can.

At its centre are ponyc's capability rules written as tables: which
capabilities each one may be read as, aliased to, viewed through
another, recovered to, sent, and so on.  Around that are subtyping
(nominal and structural, with generics), expression typing, and the
flow checks: definite assignment, consumed variables, unreachable code,
partial calls, exhaustive matches.

Generic code is the subtle part.  A type parameter `A: Any #read` could
be `ref`, `val` or `box`, so what the program does to a value of type
`A` (aliasing it, consuming it, reading it through some receiver) is
recorded as a series of operations, and to compare two capabilities the
series is replayed for each capability `A` could start with.  This is
the approach of Paul Liétar's "Formalizing Generics for Pony" (Imperial
College, 2017), which ponyc also follows with its capability series.

## The rules, as rules

The checker is written the way type systems are written on paper:
inference rules, premises and a conclusion.  The rules are in a file of
their own, `pony-0.78.2.rules`, as s-expressions that don't depend
on Emacs Lisp, and Unicode symbols make them look much like the
mathematics:

```lisp
(judgment subtype (<: σ τ)
  "Subtyping: σ can be used where τ is expected. ..."
  (notation "%s <: %s")
  ...
  (rule
    (∀ σ ∈ σs (<: σ τ))
    ─── S-Union-L
    (<: (union . σs) τ))
  (rule
    (⊑ₛ (cap-of σ) (eph σ) (cap-of τ) (eph τ))
    ─── S-Param
    (<: (@ σ (param P _ _)) (@ τ (param P _ _))))
  ...)
```

Each rule is written as an inference rule: its premises, a line named
after the rule, as in Redex, and its conclusion; a rule with no
premises is the line and its conclusion.  (The older form, the name
first and no line for a rule without premises, still reads.)

The file also holds the facts the rules rest on, as tables: the deny
matrix of the capabilities (what each may do, and what it denies to
other references locally and globally) and the members of the
capability sets.  A test checks that the rules agree with the deny
matrix, and the rules page draws it as the paper does.

That file is the source.  `shanks-check.el` includes it with
`(shanks-rules-include "spec/pony-0.78.2/pony-0.78.2.rules")`, a macro that reads
the file when the checker is compiled and turns it into Lisp; the rest
of `shanks-check.el` is the operations the rules call.  There are
fifteen, and they are the boundary with the checker
implementation's own representation: the rules read the program through `method-part`,
`entity-part`, `node-part`, `local-part`, `context` and `entity` (a
definition by name), Γ's record through `gamma` and `set-gamma`, and
the file's tables through `table-rows`; they make what the checker
implementation must hold (`bind` a local, `make-method` a lambda's apply method,
`node-like` a new call node, `path-key` a consumed field path's
pseudo-local), and send out `note`s for the editor and
`throw-intrinsic`.  Everything else, method lookup, type resolution and
nominal subtyping included, is rules.  `shanks-rules.el` compiles each
judgment's rules into an ordinary function, with macros: the conclusion
is a pattern, premises are other judgments, side conditions in Lisp,
`∀`/`∃` over lists, pattern matches (`≡`), and `with`, which gives parts
of Γ values for a few premises and puts them back.  Each judgment
declares which positions are inputs and which are outputs (`⊢ e : τ`
computes τ; `σ <: τ` checks), and the first rule that applies gives the
result.  Judgments over recursive types can be coinductive: a goal met
again while it is being proved holds; a judgment whose outputs depend
on its inputs alone is pure, which the loader checks, and a checker implementation
may remember its answers (Shanks does where it pays: `:cached` where it
includes the file).

The generated code is meant to be as quick as Lisp written by hand: a
judgment with one output also gets a function that gives it without a
list, list functions given a `fn` become loops with no closure, `with`
becomes a dynamic `let`, and calls of Γ's and the program's parts with a
constant key compile to the variable or accessor itself (through
compiler macros, on Shanks's side).  Moving the last lookups into the
rules, with these, made checking the standard library about 45% faster
than before.

The same source is documentation.  `M-x shanks-rules-describe` shows a
judgment's rules typeset in text, `shanks-rules-latex` gives LaTeX for
mathpartir, and `tools/rules-page.el` writes them all to
`doc/rules.html`.  Written this way, the subcapability table turned out
to differ from ponyc's in one place (a capability set was counted below
itself), which the old Lisp had hidden.

No paper gives the complete, current rules of Pony's type system as
ponyc implements them.  These were pieced together from *Deny
Capabilities for Safe, Fast Actors* (Clebsch et al., 2015), George
Steed's *A Principled Design of Capabilities in Pony* (2016), Paul
Liétar's symbolic treatment of generics (*Formalizing Generics for
Pony*, 2017) as ponyc implements it, and ponyc's own source, checked
against its unit tests.  Where ponyc's code was too intricate to follow
with confidence, the checker gives the benefit of the doubt; the
commentary at the top of `shanks-check.el` lists where.

The whole checker is rules now: 509 judgments, 1439 rules.  Besides the
capability judgments (subcapabilities `≤ₜ` and `⊑`, viewpoint
adaptation `▷`, safe-to-move `⇝` and safe-to-write `◁`, sendability,
calling a method `⊢ₘ`, recovering `⇑ᵉ`, compatible capabilities `⊓`,
a type parameter's series `⟶`) and subtyping (`<:`, `≺`, `∋`, `≤ₘ`),
there are rules for types as written (`⊢ᵀ`, type arguments and their
constraints, a type's or a method's, where a single capability in a
constraint wants exactly that capability), for every kind of expression (`Γ ⊢ e : τ` and the
judgments it uses for locals, assignment, calls, fields, operators,
literals, sequences, returns, recover and consume, including consuming
a field, which is allowed only to give it a new value in the same
assignment: `⊢ᶠᶜ`), for branches and
where they meet (`if`, `match`, `try` and loops each check their
branches from the same Γ, and Γ goes on from their join `⊔`: a local
is defined if every branch that finishes defined it, and consumed if
any consumed it; a `try`'s else clause starts from where its body may
raise an error, its then clause starts from every way out of it
(returns, breaks and errors too), a case that may not match or whose
guard may be false passes what its pattern and guard did on to the next
case, a call's arguments come before its receiver, as ponyc evaluates
them, a break without a value goes to the loop's else
clause, `and` and `or` are branches too, and a scope that never
finishes, leaving only by jumps, needs its uninitialised `var`s set on
every jump), for matching (ponyc's
matchtype, `⊢ᵐᵗ`, which accepts, rejects or denies a match that would
have to tell capabilities apart at run time, such as a tuple taken
through a tag; and its newest rule, that a capture which could be `iso`
or `trn` needs an ephemeral operand: `⊢ᵉᵖʰ`), for lambdas and methods,
and for the methods the runtime calls itself or treats specially:
finalisers (`⊢ᶠⁱⁿᵃˡ`, which can't send a message), a primitive's
`_init`, `Main.runtime_override_defaults` (`⊢ʳᵒᵈ`), `noalloc` methods,
and a method's iftype specialisations (`⊢ᵐᵍ`, none shadowed by an
earlier guard).

Γ, the checker's context (the locals in scope, whether each is defined
or consumed on the path being checked, the method and type being
checked), is implicit: rules consult and change it through `gamma`,
`set-gamma` and `with`, and through judgments such as `defined(v)` and
`define(x, τ)`, in the order their premises are written.  So a rule decides before it acts,
and where the outcome depends on a judgment a pair of rules asks it:
one for when it holds, one, with `expect`, for the error.  Every error
the checker reports is such an `expect` premise.

It runs at about the speed of the Lisp it replaced (each judgment
builds its goal once rather than once per rule).

Because the rules are data, the engine can trace them.
`shanks-rules-trace` runs a check noting each judgment it asks and the
rules it tries, and `shanks-rules-format-trace` turns that into an
explanation, which is what the editor shows for a type error (see
"Editing" in the [README](README.md)).  A premise written `(when ...)`
rather than `(if ...)` says which cases a rule is for, so explanations
can leave out rules that were never meant to apply.

The editor's explanation (`C-c C-e`) of the type error in
`let a: A = B`:

```
✗ B ref^ <: A ref^
    rule S-Nominal:
        κε ⊑ κ′ε′    nominal<:(σ, τ)
        ────────────────────────────  S-Nominal
        σ@N κε <: τ@M κ′ε′
        ✓ ref ⊑ ref
        ✗ B ref^ ≺ A ref^
            rule N-Provides:
                ...
                (a side condition fails)
```

and for calling `b.poke()` (a `ref` method) on a `box`:

```
✗ box may call a ref method (arguments sendable: yes)
    rule Call:
        ...
        ✗ box ⊑ ref
            rule Sub:
                ...
                ✗ box ≤ ref
                    no rule's conclusion fits these
    rule Call-Recover:
        iso|trn = aliased(κ, ε)    κₘ ∈ {ref, box}    s = yes
        ...
        (a side condition fails)
```

and for using a local after consuming it:

```
In rule V-Consumed of Γ ⊢ x : τ:
    consumed-local(x)    ¬consumed(lookup(x))
    ─────────────────────────────────────────  V-Consumed
    Γ ⊢ x : ?
this premise fails: ¬consumed(lookup(x))
where x = i
```

## The shared files: one set per Pony version

In `spec/` are the files Shanks shares with the other implementations
that read them (Schanks, cl-shanks, Hoof): the files' formats, and a directory for
each version of Pony they describe, named after it, `spec/pony-0.78.2/`.
They live in their own repository, pony-semantics, and each project
keeps an identical copy of them: a change is made there, checked with
every implementation (its `CONTRIBUTING.md` says how), and copied here
whole with `tools/update-spec PONY-SEMANTICS-CHECKOUT`, which notes the
commit in `SPEC-COMMIT`.  (`tools/update-spec --link` makes `spec/` a
link to the checkout instead, to work on both together.)
`spec/README.md` describes them, and each version's own `README.md`
what is in it.  Besides
the files below, a version's directory describes ponyc's messages,
platforms and packages, and holds the conformance suite:

| File | What it is |
|------|------------|
| `pony-0.78.2.rules` | The judgments, rules, tables and operations, as ponyc 0.78.2 checks programs.  The source: hand-edited, and compiled into the checker |
| `pony-0.78.2.goals` | Shanks's answer to every goal of the judgments that need no operations, written from the rules file, for other readers to check themselves against |
| `pony-0.78.2.grammar` | Pony's grammar as ponyc 0.78.2 parses it: its tokens and its parser's productions, made from ponyc's `lexer.c` and `parser.c`.  Not to be edited: it is made again from a newer ponyc |
| `spec/grammar-format-1.md` | The grammar files' format, version 1: the token tables, the productions and their items, each one of ponyc's parser macros |
| `spec/rules-format-4.md` | The rules files' format, version 4, which the 0.78.2 file is in: the forms, patterns, premises and expressions, Γ's record, and the terms, with what changed from version 3.  Not tied to a Pony version |
| `spec/rules-format-3.md` | Version 3, of which version 4 is an abbreviation (Schanks's `tools/format4` writes either from the other) |
| `pony-0.78.2.trace` | The operations called while checking ponyc's tests, and their answers: made by `make trace`, not kept in git |

The version is in the name, and in the file too: `(pony "0.78.2")`,
beside `(format 4)` (the grammar's is `(format 1)`), the version of
the file's own format.  It is ponyc's release, 0.78.2, whose lexer and
parser the grammar was made from.  The intent is that when ponyc
changes, a new set of files follows it (`pony-0.79.0.rules`, its goals
and grammar), rather than edits that quietly change what 0.78.2 meant:
a reader can then say which Pony it checks, and keep checking an older
one.  For now there is only 0.78.2.  The format of the `.rules` files
is set out in `spec/rules-format-4.md`, so a file can be read without Shanks.

Version 4, written by Schanks, abbreviates version 3: binder forms such
as `(filter υ ∈ L P)` for `(filter (fn (υ) P) L)`, a judgment of one
output called as a function giving that output, tables looked up by
their key columns (`(number-types k)`), `(Γ env x)` and `(Δ n)` for Γ's
entries and the type parameters' constraints, `=` and `∈` comparing
data and `eq?` and `memq` the checker implementation's own values
(definitions and nodes).  Shanks reads a version 4 file by writing each
abbreviation out (`shanks-rules-format4-down`), so the rest of its
compiler is unchanged; `tools/rules-interp.py` reads version 4 itself.

Both files keep to a subset of s-expressions that Emacs Lisp's reader
and an R7RS Scheme reader read alike: lists, dotted pairs, integers,
strings with only the escapes `\\`, `\"`, `\n` and `\t`, `'D` for
`(quote D)`, and symbols that don't start with `#`, `?` or `'`, contain none of
``\ | [ ] ` ,`` or look like numbers; no vectors, characters, floats,
`#t`/`#f`, backquote or comma; and `nil` rather than `()`, which a
Scheme reader turns into the empty list after reading.  So Pony's
capability sets are written `:read`, `:send`, `:share`, `:alias` and
`:any` (Shanks reads them as `#read` and so on), and the unknown type's
helper is `⁇`.  A test checks both files against the subset, and they
read the same in Emacs and in Guile.

Working on the rules:

- edit `spec/pony-0.78.2/pony-0.78.2.rules`.  `make compile` (or the `shanks`
  launcher, which notices a changed rules file) builds the checker from
  it.  The loader checks the file as it reads it (`shanks-rules-lint`):
  every operation must be called by some judgment, calls of the
  vocabulary must have the arities it gives, error formats may use only
  `%s`, a judgment's outputs under `expect` must be `_`, a pure judgment
  may call no operation but `table-rows` and only pure judgments, and
  isn't coinductive, and no two judgments
  may share a name.  `M-x shanks-rules-align-table` lines up the columns
  of the table at point, and the docstring at point under its first
  character.  A symbol listed in `literals` always
  stands for itself, so it can't be used as a metavariable;
- `make rules` writes the rules page, `doc/rules.html`, and the goals
  file again;
- `./run-tests` checks that the goals file is current, that the Python
  reader (`tools/rules-interp.py`) agrees with every goal, that the deny
  matrix agrees with the subcapability rules, that `⊓` is symmetric in
  the goals, and that each operation the file names exists in Shanks with
  the arity the file gives.

Another checker uses a copy of both files: Hoof keeps exact copies, so
a change here is copied there whole, never merged by hand.

**The rules, for other checkers too.**  Because `pony-0.78.2.rules`
doesn't depend on Emacs Lisp, another implementation of Pony (such as
Hoof, a Pony compiler written in Pony) can read the same file and
compile or interpret it rather than keep its own checker.  The file's
header is its specification.  In short:

- a small expression vocabulary, in Scheme's spelling where Scheme has
  the word (`not`, `eqv?`, `memv`, `cond`, `first`, `map`, `every`, `fn`, ...),
  replaces the Lisp the rules used;
- patterns and premises are as above: `when`, `if`, `≡`, `¬`, `∀`,
  `∃`, `do`, `with` and `expect`;
- a judgment is written `(FLAG... judgment [ASCII-NAME] (NAME IN... →
  OUT...) DOC (notation TEXT) RULE...)`, and its rules call
  operations by name.  The file lists every operation with its arity
  and a description, which is its contract: what it takes and what it
  gives back.  Each checker implementation supplies its own, fifteen of them; Shanks's are
  the reference;
- nothing in it is Shanks's own.  Operations and tables have plain
  ASCII names, and each judgment whose name isn't ASCII gives one before
  its signature (`judgment subtype (<: σ τ)`), from which each checker implementation builds the
  names of its own functions and constants by its own convention.

Shanks gives its convention where it includes the file: the judgment
`subtype` compiles to `shanks-check--subtype-rules`, the operation
`entity` is `shanks-check--entity`, the table `deny` is
`shanks-check-deny`, with a short list of exceptions (Shanks's public
functions, and the few judgments used through a caching wrapper).  A
test checks that the functions it names exist with the arities the
file gives.  Hoof keeps an exact copy of the rules file.

For other readers to check themselves against, `pony-0.78.2.goals`
(written by `tools/rules-table.el`) holds Shanks's answers to every
combination of capabilities given to the judgments that need no
operations (subcapability, viewpoint adaptation, safe-to-move,
compatibility: 3,630 goals).  `tools/ponyc-cap-goals` checks those of
`⊑`, `⊓`, `▷` and `⇝` against ponyc itself: it compiles the C functions
they come from (`is_cap_sub_cap`, `is_cap_compat_cap`, `cap_view_upper`,
`cap_safetomove`) out of a ponyc checkout and runs them on the same
inputs; all 3,509 agree.  For the operations, `make trace
TESTS=/tmp/ponyc-tests.el` (`tools/ops-trace.el`) records the calls
whose arguments and results are plain data while ponyc's unit tests
are checked, up to 200 different ones of each operation, as `(call OP
(ARG...) RESULT PURE)` in `pony-0.78.2.trace`; PURE marks those
that give the same result again outside any program, which another
checker implementation can replay to test its operations one at a time (about 16,000
calls of 258 operations and the judgments that replaced some, 14,000
of them pure).  `tools/rules-interp.py`, a small
interpreter for the rules file in about 300 lines of Python, shows it
can be run without Emacs: the tests run it on the goals, and check
that the goals file is current.

**How close is it?**  ponyc's unit tests for the type checker are
small programs, each meant to compile or to fail with given messages.
`tools/extract-ponyc-tests.py` pulls them out of a ponyc checkout (of
the release the shared files describe: 0.78.2, commit c7a0a04), and
`shanks-check-oracle` runs them:

```
git clone --depth 1 --branch 0.78.2 https://github.com/ponylang/ponyc ~/src/ponyc-0.78.2
tools/extract-ponyc-tests.py ~/src/ponyc-0.78.2 /tmp/ponyc-tests.el
PONYPATH=~/src/ponyc-0.78.2/packages emacs -Q --batch -L . -l /tmp/ponyc-tests.el \
      --eval "(progn (require 'shanks-check) (pp (shanks-check-oracle)))"
```

Tests that need another package, or a builtin package of their own,
are left out.  ponyc's UseTest checks programs against a handler of its
own for a `test:` scheme, set up by each test to take an alias or a
guard or not, and to succeed or not: the extractor ends each of those
programs with a comment saying how, and the oracle has the checker act
as that handler.  A test that writes package directories for its use
commands to load (CShimTest, SourceTest), or gives packages as source
(`add_module`), has them recorded with it, and the oracle writes them
out and points the package names at them, as ponyc's
`module_add_magic_path` does; so are the output path and target a
CShimTest compiles for.  Against ponyc 0.78.2 (1,693 cases):

- of the 778 programs ponyc accepts, the checker accepts **all 778**:
  it doesn't complain about good code in ponyc's tests;
- of the 915 that ponyc rejects, it rejects **all 915**, and gives
  exactly ponyc's list of messages for 675 of the 678 tests that give
  them.

The same programs, with 131 more that take the parser's paths ponyc's
tests never take, are in the conformance suite that Shanks and Schanks
share (`spec/pony-0.78.2`, with ponyc's messages, platforms and
packages described for every implementation): `make conformance`
(`shanks-check-conformance`) runs them, comparing messages as ponyc's
tests do.  Of its 1,824 programs, Shanks gets ponyc's result on 1,820.

Some of ponyc's errors come after type checking, from its C shim pass,
reachability and code generation, and the checker gives those too,
decided from the program's declarations without compiling anything: a
C shim's undeclared names (as clang reports them, for a shim with no
preprocessor lines), its object's path, a cross build's sysroot; FFI
calls whose C types conflict, within a package or between packages
(`ffi-codegen` in the rules file); the compiler's own names; shifts
wider than their type; and instantiations that grow for ever.  As
ponyc, it gives them only for a program with no other errors.  The
target platform (`shanks-check-target-flags`, by default 64-bit Linux)
decides which FFI calls are compiled and how big C's types are, and
`shanks-check-codegen` turns these checks off, for a checker of the
type system alone.  ponyc only generates the calls it reaches from
`Main`; the checker takes every call, which is stricter.

A test that stops at one of ponyc's early passes counts only the
messages that pass gives: for the syntax and scope passes, those of
theirs that the checker finds (a name that differs from `this` only by
case, `this->` outside a box function, the parts a method or bare
lambda may have); for the name to refer passes, those and the name
errors.

As ponyc, the checker reports an error once rather than again for
what follows from it.  An expression a part of which has failed is
checked no further (its own errors are left out, though its other
parts are still checked); so is a method whose body has failed, a call
on a type that has an error, and a call naming an argument its method
doesn't have; an array literal's elements are bound to its element
type until the first that doesn't fit.  An error that ponyc gives in a
pass before expr (the scope pass, or the name to refer passes) leaves
out those of the passes after it, as ponyc stops there.

Arrow types are modelled as ponyc models them.  An arrow is worked out
as soon as its left side has a single capability; one whose left side
is a type parameter with a capability set stays whole, and where it is
compared it is split into one type for each capability the parameter
may start as, the parameter narrowed on both sides at once.  Viewpoint
adaptation follows ponyc's: through an ephemeral `iso` or `trn`, where
two or more references may not be sendable, those are seen through
`val` (each part of a tuple apart, an intersection or type parameter
whole), with arrows inside adapted from the outside in, and an arrow
built there flagged so that the downgrade holds once its parameter is
known.

`tools/message-dump.el` and `tools/message-table.py` break the misses
down by message: for each error ponyc's tests expect, how many tests
expect it, how often Shanks gives it, and where in ponyc's source it is
raised, which makes a checklist of what to write next.

On real code the first number is the one that matters.  Over the
non-test sources of ponyc 0.78.2's standard library (about 35 packages),
with ponyc's builtin package found (set `PONYPATH`), it reports no
errors, as ponyc reports none.  Without the builtin package it checks
what it can and reports 143.  Even so, a `--check` error in generic
code may be the checker's mistake.  The rejections it misses are
mostly the subtle ones ponyc's tests concentrate on: captures whose
capabilities ponyc would have to tell apart through type parameters,
the soundness of captures from intersections, and the finer
points of
`recover` and of viewpoints over type parameters, where the checker still gives the
benefit of the doubt (set `shanks-check-strict-generics` to stop that).  So treat a clean
`--check` as "probably fine" and ponyc as the judge.

Shanks's own `tests/` programs are not all valid Pony: the interpreter
is more forgiving than ponyc, and some of them lean on that (for
example, passing a `String ref` to `env.out.print`).  `--check` points
these out.

## The grammar

Shanks parses Pony with ponyc's own grammar, read from
`pony-0.78.2.grammar`, the file it shares with Schanks and Hoof.  ponyc
writes its parser as productions in C macros
(`src/libponyc/ast/parser.c`, built on `parserapi.h`), and its lexer
as tables (`lexer.c`); the grammar file has both, as s-expressions,
one form for each macro:

```lisp
(production lambdacapture
  "ID [COLON type] [ASSIGN infix]"
  (node TK_LAMBDACAPTURE)
  (token "name" TK_ID)
  (if TK_COLON (rule "capture type" type))
  (if TK_ASSIGN (rule "capture value" infix)))
```

The file isn't edited: it is made again from a newer ponyc.  Shanks
reads it when it is compiled (`shanks-grammar.el`):

- the lexer takes its keywords, symbols and the symbols that are other
  tokens at the start of a line (`(` there begins a new expression, not
  a call) from the file's tables;
- the parser interprets the productions as ponyc's `parserapi.c` does,
  item for item: deferred nodes, optional items and their default
  nodes, infix builders, reordering, flags and the restart after an
  error.  It builds ponyc's own tree, each node a `TK_` kind with its
  children in ponyc's order, and its syntax errors are ponyc's
  ("expected method body after =>", "unterminated try expression"),
  several to a file as ponyc's are.  So that it isn't slow, a rule
  whose first tokens can't begin it is skipped at once, which gives
  the same tree (a test checks);
- `shanks-parser.el` turns ponyc's tree into Shanks's, one function for
  each kind of node, and makes the checks of ponyc's syntax pass that
  Shanks makes (operators mixed without parentheses, semicolons and
  the like) with ponyc's messages.

`./shanks --grammar` prints the file's productions with ponyc's EBNF
for each, and `make grammar` typesets the grammar as
`doc/grammar.html`: the token tables, and each production as EBNF
made from its items, linked to the productions it uses and those that
use it.  `spec/grammar-format-1.md` describes the file's format.

Two things follow ponyc's design and might surprise:

- Annotations (`\nodoc\`, `\likely\`, ...) are tokens, allowed only
  where ponyc's grammar allows them.  Shanks ignores what they say.
- Some programs fit the grammar but break rules ponyc checks after
  parsing (in its syntax pass): a type alias without a type, a C API
  marker (`@`) on anything but a non-generic actor, and anything after
  `compile_intrinsic`.  Shanks reports these when it parses, with
  ponyc's messages.  Compile-time expressions (`#`) and value type
  arguments fit the grammar but are refused, as Shanks can't run them.

This replaced a parser written from ponyc's rules in a grammar
language of Shanks's own.  On the 6,256 sources tried (Shanks's tests,
packages and examples, ponyc's packages, and the snippets in ponyc's
unit tests), the two make the same trees and the same side tables
(capabilities, `?` marks, lines); the spans the editor uses differ
only where the old parser took in a `;` or `else` before a
parenthesised expression.  Syntax errors are now ponyc's.
