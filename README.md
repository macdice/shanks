# Shanks: a Pony interpreter in Emacs Lisp

Shanks runs programs written in [Pony](https://www.ponylang.io), the
actor-model language with reference capabilities, inside Emacs.  The name
refers to [Shanks's pony](https://en.wiktionary.org/wiki/shanks%27_pony).

This began in 2011 as sketches for a language that did not exist yet, an
"imaginary equine language" worked out from "doodles... on some scraps of paper
in a sushi restaurant".  Sylvan Clebsch was a colleague at the time, and
was busy [designing
Pony](https://www.ponylang.io/blog/2017/05/an-early-history-of-pony/).  (He's
a colleague again now, sort of, being at MSR.)

Anyway ~15 years later I became interested in type systems again, and decided
to try to produce a specification that would be good enough to drive a
new implementation.  LLMs helped grind through the long and painful rule
extraction phase.  Warning: none of this has any official status and I am not
affiliated with the Pony project.  May contain nuts.

Shanks's type checker matches 0.78.2 except for a couple of tiny details,
noted.  The "specification" files are also used by Schanks (same again in
Scheme) and Hoof (a Pony compiler written in Pony).

```
$ ./shanks examples/hello.pony
Hello, world.
```

## Running programs

From a shell:

```
./shanks program.pony [args...]       # a single-file program
./shanks path/to/package [args...]    # a directory of .pony files
```

The script byte-compiles the Lisp on first use.  If your Emacs was
built with native compilation, it also compiles the Lisp to native code
in the background (about half a minute, into `eln/`) and uses that once
it is ready, which makes programs roughly a third faster.  Set
`SHANKS_NO_NATIVE=1` to skip that.  It needs Emacs 28 or later; Emacs 29
is what it has been tested with.

Inside Emacs, add this directory to `load-path`, `(require 'shanks)`, then:

- `M-x shanks-run-buffer` (or `C-c C-c` in a `.pony` buffer, where
  `shanks-mode` is on) runs the program in the current buffer
  (together with the other `.pony` files in its directory, if they
  belong to the same program).  Output goes to `*shanks*`.
- `M-x shanks-run-file` runs a file or directory.
- `(shanks-run-string SOURCE)` runs Pony source and returns its output,
  which is handy for experiments and tests.

## Debugging

`C-c C-d` (`M-x shanks-debug-buffer`) runs the program under a stepping
debugger.  It stops before the first statement, shows an arrow at it,
and waits for one of these keys:

| Key         | Does                                                          |
|-------------|---------------------------------------------------------------|
| `SPC`, `s`  | step: run to the next statement, going into calls             |
| `n`         | next: run to the next statement of this method (or its caller) |
| `o`         | out: run until this method returns                            |
| `c`         | continue: run until a breakpoint, an error or the end         |
| `e`         | evaluate a Pony expression where the program has stopped      |
| `b`         | set or clear a breakpoint on this line                        |
| `a`         | show the actors                                               |
| `q`         | stop the program                                              |

`C-c C-b` sets or clears a breakpoint at any time, and `C-u C-c C-d`
runs straight to the first one.  While the program is stopped, the
`*shanks-debug*` window shows the variables in scope and the fields of
`this`, the calls in progress, and the messages waiting to be
processed.  Pony's messages are asynchronous, so a behaviour's call stack
starts afresh; the debugger remembers which method sent each message,
and where, so the stack goes on with the chain of senders ("message sent
by Main.create, main.pony:12").  `n` and `o` at the end of a behaviour
stop in the next message to be processed.  A run-time error stops the
program where it happened, so you can look around before it ends.

Once the program has more than one actor, the `*shanks-actors*` window
lists them all, named `Counter#1`, `Counter#2` and so on: which one is
running and in which behaviour, each actor's fields, the messages
waiting for it and who sent them, how many it has processed, and who
created it.  The running actor comes first, then those with work
waiting.  `w` on an actor there stops the program when that actor next
receives a message, at the first statement of the behaviour; `TAB` moves
between actors.  When the program finishes, the window shows every
actor's final state.  (`shanks-debug-show-actors` controls when the
window appears.)

Expressions you evaluate run in the program, so `e` can also change it:
`x = 5`, or `counter.inc(1)` to send a message.  Stopping points are
compiled into the program only when it runs under the debugger, so it
costs nothing otherwise.

## Talking to running programs

Pony has no protocol for reaching a running program from outside, and
no reflection to build one with, so a program has to opt in.  The
`remote` package (in `packages/remote`, written in ordinary Pony for
ponyc as well as Shanks) gives it a small text protocol over TCP: a
`RemoteServer` listens, the program `expose`s the behaviours it wants
reachable, and it can `publish` events.

```pony
use "net"
use "remote"

actor Main
  new create(env: Env) =>
    let counter = Counter
    let remote = RemoteServer(TCPListenAuth(env.root), "127.0.0.1", "7878", env.out)
    remote.expose("counter", "inc", "by: I64",
      {(args: RemoteArgs, reply: RemoteReply) ? => counter.inc(args.i64(0)?) } val)
    remote.expose("counter", "get", "reply",
      {(args: RemoteArgs, reply: RemoteReply) => counter.get(reply) } val)
```

A behaviour that should answer takes a `RemoteReply` and calls it with a
value.  You need not write the `expose` calls: in the program's buffer,
`M-x shanks-remote-insert-exposure` asks for an actor and writes one for
each of its public behaviours whose arguments can be sent (strings,
numbers and `Bool`).

`M-x shanks-remote-connect` then opens a shell on the running program:

```
Connected (shanks-remote 1).
Actors: counter, log.  :list shows their behaviours.
pony> let x = 20
pony> counter.inc(x * 2)
counter.inc(40): ok
[count] 40
pony> counter.get()
counter.get(): ok
counter.get() => 40
```

Each exposed actor is a variable in the shell, standing for the real
one: calling a behaviour on it sends the message.  Everything else you
type is evaluated by Shanks, so arguments can be any expression and
`let` keeps values.  Replies and published events appear as they
arrive; `TAB` completes actors and behaviours; `:list` shows what the
program exposes.  The protocol is plain lines of text (described in
`packages/remote/remote.pony`), so `nc` works too.
`examples/remote` is a program to try it on.

Shanks runs such programs itself: its `net` package (in
`packages/net`) has the shape of ponyc's but uses Emacs's sockets, and
covers TCP listeners, connections, `send` and `close`.  A program with
an open socket keeps running, so run servers from the command line,
not with `C-c C-c` (which would keep Emacs busy until `C-g`).  The
`remote` package has been tested under Shanks only: ponyc was not
available where it was written, so it may need small changes to
compile there.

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

### The rules, as rules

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

The whole checker is rules now: 507 judgments, 1435 rules.  Besides the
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
"Editing").  A premise written `(when ...)` rather than `(if ...)`
says which cases a rule is for, so explanations can leave out rules
that were never meant to apply.

### The shared files: one set per Pony version

In `spec/` are the files Shanks shares with the other implementations
that read them (Schanks, Hoof): the files' formats, and a directory for
each version of Pony they describe, named after it, `spec/pony-0.78.2/`.
Each project keeps an identical copy of `spec/`; `spec/README.md`
describes it, and each version's own `README.md` what is in it.  Besides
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
| `pony-0.78.2.trace.xz` | The operations called while checking ponyc's tests, and their answers (`make trace`) |

The version is in the name, and in the file too: `(pony "0.78.2")`,
beside `(format 4)` (the grammar's is `(format 1)`), the version of
the file's own format.  It is ponyc's release, 0.78.2, whose lexer and
parser the grammar was made from.  The intent is that when ponyc
changes, a new set of files follows it (`pony-0.79.0.rules`, its goals
and grammar), rather than edits that quietly change what 0.78.2 meant:
a reader can then say which Pony it checks, and keep checking an older
one.  For now there is only 0.78.2.  The format of the `.rules` files
is set out in `spec/rules-format-4.md`, so a file can be read without this
README or Shanks.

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
checker implementation can replay to test its operations one at a time (about 15,800
calls of 256 operations and the judgments that replaced some, 13,800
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
- of the 915 that ponyc rejects, it rejects **913 (99.8%)**, and gives
  exactly ponyc's list of messages for 673 of the 678 tests that give
  them.

The same programs, with 131 more that take the parser's paths ponyc's
tests never take, are in the conformance suite that Shanks and Schanks
share (`spec/pony-0.78.2`, with ponyc's messages, platforms and
packages described for every implementation): `make conformance`
(`shanks-check-conformance`) runs them, comparing messages as ponyc's
tests do.  Of its 1,824 programs, Shanks gets ponyc's result on 1,817.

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

## Editing

Shanks parses and checks Pony, so in `shanks-mode` it also helps edit
it.  As you type, it parses the buffer and runs the checker on it,
noting the type of every expression, and these use what it finds:

- Flymake marks syntax errors, and the checker's type and capability
  errors (above);
- ElDoc shows what is at point: the type of a name or expression
  (`env.args : Array[String val] val`), or the method a call calls, as
  the checker resolved it, with its documentation
  (`be OutStream.print(data: ByteSeq)  -- Print some bytes...`);
- `C-M-i` after `.` completes the members of the receiver's type,
  whatever the receiver is (`env.out.`, `xs(0)?.`, `foo().bar.`), even
  while the line doesn't parse yet.  Each comes with its signature, and
  methods the receiver's capability can't call are marked, as
  `append fun ref(...)  [needs ref; this is box]`;
- `M-.` goes to the method or field that a call or member really
  refers to, by the receiver's type, in the program or in ponyc's
  packages;
- `C-c C-t` (`shanks-edit-type-hints-mode`) shows the types inferred
  for local variables declared without one: `let n = xs.size()` gets
  `: USize val` after the `n`;
- `C-c C-e` (`shanks-edit-explain-error`) explains the type error at
  point by the checker's rules: which rules' conclusions fit the
  judgment that failed, which of their premises fail, and why, down
  through the rules they depend on, in the notation of the rules page.
  Every error is explained: the rule it came from, the premise that
  failed with the values involved, and, where that premise is a
  judgment, the rules it tried and why they failed.  For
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

- `M-x imenu` lists the types and methods in the buffer.

Where the checker doesn't know a type (it is incomplete, or the buffer
doesn't parse), these fall back to guessing from what is written down
(`let v: Vec`, a parameter or a field).  Only the buffer's own code is
checked as you edit; the package's other files, and the packages it
uses, are in scope as libraries.  In a 600-line file of `collections`
that takes about a third of a second for each change, after loading
ponyc's standard library once.

For help from ponyc itself, use its language server, `pony-lsp`
(installed with ponyc by `ponyup`), through Eglot: `M-x eglot` in a
Pony buffer starts it, since Shanks registers it with Eglot.  pony-lsp
gives diagnostics from the compiler, hover, go to definition and
references, rename and more, and Shanks's own Flymake, definitions and
ElDoc step aside for it.  pony-lsp does not complete names, so
Shanks's completion stays on alongside it.

If [ponylang-mode](https://github.com/ponylang/ponylang-mode) is
installed, `.pony` files open in it.  Otherwise they open in
`shanks-pony-mode`, which highlights and indents Pony simply.

### The standard library

The parts of the standard library that programs use most are written in
Lisp in `shanks-builtin.el`: `builtin` (numbers, `String`, `Array`,
`Env`, ...), most of `collections` (`Map`, `Set`, `List`, `Range`,
`Sort`, ...), `itertools` (`Iter`), `format`, `random`, `time` (with
timers running in virtual time), `promises`, `debug`, and the core of
`files` (`File`, `FilePath`, `FileLines`, `FileInfo`, `Path`), so that
programs can read and write files.

Everything else is loaded from ponyc's own Pony sources if you point
Shanks at them.  Set `PONYPATH` (or `shanks-package-directories`) to the
`packages` directory of a ponyc checkout:

```
git clone --depth 1 https://github.com/ponylang/ponyc
PONYPATH=ponyc/packages ./shanks my-program
```

With that, `cli`, `json`, `uri`, `ini`, `encode/base64`, `strings`,
`buffered`, `constrained_types`, `iregex`, `pony_test` and the
persistent collections run from their real source.  The stdlib's own
source also fills in any part of a Lisp-implemented package that Shanks
lacks (for example `collections.Flags` and `collections.List`).
Package aliases (`use pc = "collections/persistent"`) and `use`
clauses are scoped per file, as in ponyc.

## Is it even possible?

Yes.  Nothing in today's Pony rules out an interpreter, though a few
features shape what an interpreter can promise:

- **Reference capabilities** (`iso`, `trn`, `ref`, `val`, `box`, `tag`)
  are a compile-time discipline with no run-time representation, even
  in ponyc.  Shanks parses and ignores them, so correct programs run
  correctly, but unsafe programs are not rejected.
- **Types still matter at run time in three places**, and Shanks
  tracks just enough type information for them:
  - Number literals take their type from context.  `let x: U8 = 250`
    followed by `x + 10` must give `4`, and `I8(127) + 1` gives `-128`.
    Numbers carry their type at run time; a bare literal adopts the
    type of whatever it meets and defaults to `I64` or `F64`, as in
    ponyc.  Division by zero gives zero, and `+?` and friends raise
    errors on overflow.
  - `match`, `as` and `iftype` test types, including structural
    interfaces, tuples, unions and the element types of collections.
  - Method specialisations (`fun f() iftype A <: Stringable`) are
    chosen from the receiver's type arguments.
- **Evaluation order** follows ponyc's documented rules: arguments
  (positional, then `where` arguments as written) before the receiver,
  default arguments at the call site, primitives' `_init` before `Main`,
  and loops whose `else` clause also catches a `continue` that ends the
  loop or a `break` without a value.
- **Actors** run on a single-threaded scheduler with one FIFO queue of
  messages.  That is one of the schedules Pony allows: per-pair message
  ordering is preserved and behaviours run one at a time.  There is no
  parallelism, and programs that depend on a particular interleaving
  may see a different, but still legal, one.
- **The standard library** is the real work.  Even `String` and
  `Array` are written in Pony on top of raw pointers, C calls and LLVM
  intrinsics, hence the Lisp implementation of the core packages.

## What works

The test suite in `tests/` covers classes, constructors, default and
named arguments, traits with default methods, structural interfaces,
primitives as enumerations, `match` with captures, guards, tuples and
values, `as`, partial functions and `try`/`else`/`then`, generics
(classes, methods, constrained type parameters and defaults), lambdas
and their captures, partial application (`~`), method chaining (`.>`),
object literals, loops with `break`/`continue`/`else` and their values,
destructuring assignment, `recover`, `ifdef`, reading standard input,
reading and writing files,
wrapping arithmetic across all the integer types, and much of the
`String`, `Array`, `Map`, `Set`, `List`, `Range`, `Sort` and `Iter` APIs.
Run it with `./run-tests` (or `make test`).

The parser handles all but two of the 2,717 `.pony` files in the ponyc
repository (the two are test cases that are meant to be syntax errors).
Its grammar is ponyc's: see "The grammar" below.

Programs from ponyc's `examples` directory that run include `helloworld`,
`circle`, `counter`, `ring`, `spreader`, `mailbox`, `mixed`, `timers`,
`n-body`, `lambda`, `noalloc`, `iftype-specialization`,
`constrained_type`, `commandline` (through the real `cli` package),
`json` and the `uri` examples.

The stdlib's own `pony_test` suites also run.  These pass completely:
`itertools` (54 tests, running the real `Iter` source), `ini` (52),
`cli` (33), `buffered` (28), `encode/base64` (18), `random` (11, which
checks the PRNGs' exact outputs), `constrained_types` (4) and
`strings`.

`tools/ponyc-conformance PONYC-CHECKOUT` runs ponyc's own
`test/full-program-tests` (complete programs with expected exit codes
and output) and reports which pass; see the end of this file for the
current numbers.

## Limitations

- **The interpreter does not check statically.**  Run a program with
  `--check` (above) first for ponyc's errors; otherwise mistakes that
  ponyc would reject show up, if at all, as run-time errors.  Errors give the
  method and line they happened in and the Pony call stack.  A few
  behaviours depend on static types or capabilities and are
  approximated: whether `and` short-circuits in generic code, whether
  ponyc rules out a `match` case without evaluating it, and type tests
  that distinguish capabilities (`iso` from `iso!`, or `#read`).
- **No C FFI.**  `@printf`, `@puts`, `@snprintf` (into a `String`'s
  `cstring()`), `@strtod`, `@fprintf`, `@exit`, `@pony_exitcode` and a
  few runtime functions that `pony_test` needs are emulated; other C
  calls report an error.  So ponyc's own `net` (Shanks has a stand-in
  for its TCP parts, above), `process`, `signals`, `ssl`, the parts of
  `files` beyond those listed above, and similar packages do not work,
  nor do tests of the runtime itself (garbage collection, `_final`,
  scheduler options).
- **Speed and memory.**  Shanks compiles each function's syntax tree
  into Emacs Lisp closures the first time it runs, with per-call-site
  caches for method lookup and field positions.  Natively compiled, it
  manages a few million simple operations per second, and a method call
  costs two or three microseconds; the `bench/` programs run four to six
  times as fast as the first, tree-walking version.  That is fine for
  learning, tests and small programs, but `n-body` with its default
  fifty million steps is out of reach, and heavy property-based suites
  (the stdlib's `json` and `collections` tests) need more time and
  memory than is comfortable.
- **Recursion depth** is limited by Emacs's bytecode stack to about
  2,000 nested Pony calls.
- **Hash ordering.**  `Map` and `Set` iterate in insertion order, and
  the persistent collections use Emacs's hash functions, so iteration
  order differs from ponyc's.  ponyc does not promise an order.
- `Debug` prints nothing, as in a release build.  `ifdef` conditions
  see a 64-bit Linux platform.

## Layout

| File                | Contents                                                       |
|---------------------|----------------------------------------------------------------|
| `shanks-match.el`   | `shanks-case` and `shanks-let`: pattern matching on tagged lists, used throughout |
| `shanks-lexer.el`   | Tokens, as ponyc's lexer makes them, including the newline-sensitive `(`, `[` and `-` |
| `shanks-grammar.el` | ponyc's parser engine, driven by `pony-0.78.2.grammar`, which also gives the lexer its tables |
| `shanks-parser.el`  | ponyc's tree turned into Shanks's list-based ASTs, with ponyc's syntax-pass checks |
| `shanks-runtime.el` | Values, number types, run-time type tests, evaluator, actors   |
| `shanks-builtin.el` | The standard library parts written in Lisp                     |
| `shanks-files.el`   | The core of the `files` package                                |
| `shanks-net.el`     | TCP sockets for Shanks's `net` package                         |
| `shanks-compile.el` | Compiles syntax trees into closures, with per-site caches      |
| `shanks-debug.el`   | The stepping debugger                                          |
| `shanks-remote.el`  | The shell for programs that use `remote`, and `shanks-remote-insert-exposure` |
| `shanks-rules.el`   | A language of inference rules, compiled to Elisp by macros     |
| `shanks-check.el`   | The type and capability checker (`--check`), and `shanks-check-oracle` |
| `shanks-edit.el`    | Editing help (imenu, Flymake, xref, ElDoc, completion), and `shanks-pony-mode` |
| `shanks.el`         | Loading programs and packages, command line and `M-x` commands |
| `packages/`         | Pony packages that come with Shanks: `net` and `remote`        |
| `tests/`            | Pony programs with their expected output, and Lisp tests in `tests/lisp/` (`./run-tests`) |
| `spec/`            | The files shared with other implementations: the formats, and for each version of Pony, as `spec/pony-0.78.2/`, `pony-0.78.2.rules`, the checker's judgments and rules as s-expressions independent of Lisp (the source `shanks-check.el` is compiled from); `.goals`, its answers for other readers to check against; `.grammar`, ponyc's grammar; `.trace.xz`, the operations' answers; ponyc's messages, platforms and packages; and the conformance suite (`make conformance`) |
| `doc/rules.html`    | The rules typeset (`make rules`)                               |
| `doc/grammar.html`  | The grammar typeset (`make grammar`)                           |
| `examples/`         | A few small programs to try                                    |
| `bench/`            | Small benchmark programs; `bench/run.sh` times them            |
| `tools/`            | `ponyc-conformance`, which runs ponyc's full-program tests; `extract-ponyc-tests.py`, which extracts its type-checker tests; `message-dump.el` and `message-table.py`, the table of messages; `rules-page.el`, the rules typeset; `rules-interp.py` and `rules-table.el`, which run the rules file outside Emacs and check it against Shanks; `ponyc-cap-goals`, which checks the capability goals against ponyc's C; `ops-trace.el`, the trace of the operations |

Shanks's data is mostly lists headed by a tag, `(binop OP A B)` and
the like, and the code takes them apart with `shanks-case`, a thin
layer over `pcase` in which the head of a list is its tag, so patterns
need no backquotes or commas:

```elisp
(shanks-case type
  ((nom name args) ...)                    ; a list tagged nom
  (((union isect tuple)@k . ts) ...)       ; any of three tags, bound to k
  ((param n (:pred series-p)@c _) ...)     ; an element that passes a test
  (s :if (stringp s) ...)                  ; a guard
  (_ ...))
```

`shanks-let` destructures untagged lists, `((c . e) (split x))`.  The
commentary in `shanks-match.el` has the details.

Set `SHANKS_DEBUG=1` to get an Emacs backtrace for internal errors.

## Conformance with ponyc's own tests

`tools/ponyc-conformance` runs the 548 programs in ponyc's
`test/full-program-tests` (from a December 2026 checkout).  47 are
skipped because they need C code or are meant to fail to compile.  Of
the other 501:

- **395 pass.**
- About 95 of the failures test the Pony runtime itself: garbage
  collection and finalisers (`_final`), validation of `--pony...`
  runtime options, the ASIO event system, signals, child processes,
  scheduler statistics and C libraries.  An interpreter has nothing to
  say about these.
- About 13 depend on static types or reference capabilities that Shanks
  does not track, such as telling `String iso` from `String iso!` in a
  `match`, or ponyc ruling out a `match` case at compile time.

## Licence

Shanks is under the BSD 2-clause licence (`LICENSE`), as is the shared
specification in `spec/`, parts of which come from ponyc's own tests
under ponyc's BSD 2-clause licence (see `spec/pony-0.78.2/README.md`).
