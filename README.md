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

About fifteen years later I became interested in type systems again,
and set out to write down Pony as data: its grammar, and its type
system as inference rules, complete enough that a program could be
checked from the description alone, and checked exactly as ponyc
checks it.  That turned out to be a huge amount of work (LLMs helped
grind through the long and painful extraction from ponyc's source and
tests), but the result now matches ponyc 0.78.2 on its own tests, bar
a couple of tiny details, and it drives other implementations of Pony
besides this one: Schanks, a port to Chez Scheme; cl-shanks, a port to
Steel Bank Common Lisp; and [Hoof](https://github.com/macdice/hoof), a
Pony compiler written in Pony.  A taste of the rules file:

```lisp
(judgment safe-to-write (◁ κ τ a)
  "Safe to write: a value of type τ may be stored in a field of an
   object reached through a κ reference."
  (notation "%s ◁ %s (aliased: %s)")
  (rule
    (∀ τ ∈ τs (◁ κ τ a))
    ─── W-Parts
    (◁ κ ((or union isect tuple) . τs) a))
  (rule
    (⇝ κ (first (≐ κ′ (if a (if (= ε '^) nil '!) ε))) write)
    ─── W-Nominal
    (◁ κ (nom _ _ κ′ ε) a))
  ...)
```

[RULES.md](RULES.md) is about the rules, the grammar and the other
shared files, and how close they come to ponyc.  None of this has any
official status, and I am not affiliated with the Pony project.  May
contain nuts.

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

## Checking programs

```
./shanks --check program.pony         # or a package directory
```

prints `file:line: message` for each error that ponyc would report,
in ponyc's words, and exits with status 1 if there are any.  It needs
ponyc's `builtin` package: it looks on `PONYPATH`, beside a `ponyc` on
`PATH`, and where `ponyup` installs ponyc.  In Emacs, Flymake shows the
same errors as you type, and with `shanks-check-before-run` set, `C-c
C-c` checks first.  The checker is compiled from the rules file
described in [RULES.md](RULES.md).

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
  Every error is explained, down to the premise that failed and the
  values involved.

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
Its grammar is ponyc's: see [RULES.md](RULES.md).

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
| `spec/`             | The files shared with other implementations, a copy of pony-semantics: the rules, the grammar and the rest (see [RULES.md](RULES.md)) |
| `SPEC-COMMIT`, `tools/update-spec` | Which pony-semantics commit `spec/` is, and the script that copies it |
| `RULES.md`          | The checker's rules, the grammar and the shared files, in detail |
| `doc/rules.html`    | The rules typeset (`make rules`)                               |
| `doc/grammar.html`  | The grammar typeset (`make grammar`)                           |
| `examples/`         | A few small programs to try                                    |
| `bench/`            | Small benchmark programs; `bench/run.sh` times them            |
| `tools/`            | `ponyc-conformance`, which runs ponyc's full-program tests, and the tools for the rules and grammar (see [RULES.md](RULES.md)) |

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
description in `spec/`, a copy of pony-semantics, parts of which come
from ponyc under ponyc's BSD 2-clause licence (see `spec/LICENSE`).
