# The rules format, version 3

A `.rules` file, such as `pony-0.78.2.rules`, holds the judgments and
rules of Pony's type and capability checking, as one release of ponyc
implements them.  Shanks's checker (`shanks-check.el`) is compiled from
it by `shanks-rules-include` (`shanks-rules.el`), which supplies the
operations it names.  Other checker implementations, such as schanks
and hoof, read it too, supplying their own.  The `.goals` file beside it holds
Shanks's answers to every goal of the judgments that need no
operations, for such a reader to check itself against.

This document describes version 3, the version a file names with
`(format 3)`.

## S-expressions

The file is a sequence of s-expressions, in UTF-8, written in a subset
that Emacs Lisp's reader and an R7RS Scheme reader read alike:

- lists, dotted pairs, integers, strings, symbols, `'D` for
  `(quote D)` and `;` comments, and nothing else: no vectors,
  characters, floats, `#t` or `#f`, backquote, comma or `#'`;
- a string is in double quotes, and its only escapes are `\\`, `\"`,
  `\n` and `\t`;
- a symbol is any characters but whitespace, parentheses, quotes and
  `;`, so the rules' Greek and mathematical names (`⊢`, `Γ`, `σ`, `≤ₜ`,
  `→`) are symbols; but no symbol starts with `#`, `?` or `'`, contains
  ``\ | [ ] ` `` or a comma, or looks like a number;
- `nil` and `t` are written as those symbols, never as `()` or `#f` and
  `#t`: `nil` is false and the empty list, `t` is true.  A Scheme
  reader turns the symbol `nil` into the empty list after reading, and
  takes any value but the empty list as true.

Pony's capability sets, `#read #send #share #alias #any`, can't be
symbols in this subset, so they are written `:read :send :share :alias
:any`: a checker implementation gives them whatever names it uses.
(Shanks turns each of these five into `#NAME`, and no other symbol.)
A Scheme must read them as symbols, as R7RS does (in Guile, without
prefix keywords, its default).  Likewise the symbol for the type the
checker doesn't know, which would be `?`, is `⁇`.

## Forms, in order

| Form | Meaning |
|------|---------|
| `(format VERSION)` | 3: this subset of s-expressions, and the forms as described here |
| `(pony VERSION)` | the version of Pony the rules describe |
| `(source TEXT)` | where the file comes from |
| `(literals SYMBOL...)` | symbols that stand for themselves in patterns; any other symbol in a pattern is a metavariable |
| `(vocabulary (NAME ARITY DESCRIPTION)...)` | the operations an expression may use besides operations and judgments (below) |
| `(term NAME DESCRIPTION)...` | the data the rules match, and their shapes |
| `(table NAME DOC (COLUMN...) (VALUE...)...)...` | facts the rules consult (below) |
| `(operation NAME DOC (arity MIN MAX))...` | the operations rules may call, which each checker implementation provides (below) |
| `(FLAG... judgment [ASCII-NAME] (NAME IN... [→ OUT...]) [DOC] [(notation TEXT)] RULE...)...` | the judgments and their rules |

**Vocabulary.**  ARITY is a number of arguments, `(MIN MAX)`, or `n`
for any number.  A reader rejects, as it loads the file, one that
declares a word it doesn't implement, and rules may use only the words
declared.  A word that Scheme or SRFI-1 has means what it means there,
with one exception: `first`, `rest`, `second` and `nth` give false
where SRFI-1's would raise an error (past the end of a list), and
`head` gives false for anything but a pair.  `cond`, `and`, `or` and
`if` are as in Scheme; false is `nil`, the empty list.

**Tables**, such as the deny matrix of the capabilities, are read by
`table-rows`.  The first list names the columns and each after it is a
row, its values under the columns in order; a last column named with
`...` takes the rest of the row.  Spaces line the columns up.

**Operations**, which each checker implementation provides (Shanks's
are the reference), are the boundary between the rules and its own representation
of the program and of Γ, the checker's context (below).

A DOC is a string that describes what precedes it.  In a DOC, a line
break and the spaces around it read as one space, and a blank line
separates paragraphs, so a DOC's later lines may be indented to line
up under its first character.

## Names

The names of operations and tables, and a judgment's ASCII name, are
made of lower-case ASCII letters, digits and `-`, and are unique among
their kind, so that each checker implementation can build the names of its own functions
and constants from them, by its own convention.  (Shanks makes the
judgment `subtype` the function `shanks-check--subtype-rules`, the
operation `entity` `shanks-check--entity`, the table `deny` the
constant `shanks-check-deny`.)  A judgment's ASCII name is its name,
unless written before its signature, for a name that isn't ASCII:
`(judgment resolve (⊢ᵀ T q → τ) ...)`.

## Judgments

A judgment with no rules is the checker implementation's to provide, like an operation:
it is declared so that rules can use it as a premise.

The judgments come in nine sections, each opening with a comment:
capabilities, the algebra of types, types as written, definitions and
lookup, subtyping, Γ (scopes and flow), expressions, matching, and
methods and definitions.  Within a section, its main judgments come
first, then the others in the order the rules above them first use
them.  A rule may use a judgment declared after it.

A judgment's signature names its positions as its rules use them:
inputs, then after `→` its outputs, if it has any.  A judgment with
outputs computes them; one without is a predicate.

Flags, written before `judgment`:

- `total`: some rule always applies; it is an internal error if none
  does.
- `coinductive`: a goal met again while it is being proved may be
  assumed to hold, as for recursive types.
- `effects`: its rules change Γ, so it must never be asked again just
  to explain an error.
- `pure`: its outputs depend on its inputs alone.  Its rules call no
  operation but `table-rows`, have no `do` or `with` premise, and call
  only judgments that are pure too; it isn't coinductive, whose
  answers can rest on assumptions still open.  A reader rejects a file
  whose pure judgments break this, and a checker implementation may remember a pure
  judgment's answers.

A rule calls an operation by its name, and `(function F)` names a
vocabulary function.  A judgment shadows a vocabulary function of the
same name.

A judgment's notation TEXT says how to show a goal to people: each
`%s` is the next position's value, and `%N$s` the Nth's (from 1), as
in printf.  It means nothing to a checker.

## Rules

RULE is `(rule NAME [PREMISE... ───] (J ARG...))`, written as an
inference rule: its premises, a line, and its conclusion, the last
element.  The line is a symbol made of `─` (U+2500) alone; a rule with
premises must have exactly one, just before the conclusion, and an
axiom, a rule with none, has no line.

To use a judgment, try its rules in order; the first whose conclusion
matches the goal and whose premises all hold gives the result.  In the
conclusion, the input positions are patterns, matched against the
goal's values, and the output positions are expressions, evaluated
once the premises hold.

### Patterns

A symbol listed in `literals` is never a metavariable, in any rule, so
a rule must not name one with it.

| Pattern | Matches |
|---------|---------|
| `_` | anything |
| a literal, `nil`, `t`, a number or a string | itself |
| any other symbol | anything, as a metavariable that names it; a second use in the same rule must match an equal value |
| `(or P...)` | if any P does |
| `(@ X P)` | P, and names the whole value X |
| `(P . Q)` | a pair: P its first element, Q the rest; so `(P1 P2)` matches a two-element list |

### Premises

Premises are checked in order, each binding names that later ones and
the conclusion's outputs may use.

| Premise | Holds when |
|---------|------------|
| `(J ARG...)` | judgment J holds: its input positions are expressions, its output positions patterns matched against what it computes |
| `(when EXPR)` | EXPR is true.  Written first, it says which goals the rule is for at all |
| `(if EXPR)` | EXPR is true |
| `(≡ P EXPR)` | EXPR's value matches the pattern P |
| `(¬ PREMISE...)` | the premises do not all hold (they bind nothing outside) |
| `(∀ X ∈ EXPR PREMISE...)` | for every element X of the list EXPR, the premises hold |
| `(∃ X ∈ EXPR PREMISE...)` | for some element X, they hold (and bind what they bind, for the first such X) |
| `(do EXPR...)` | always: it evaluates, for an effect on Γ |
| `(with ((KEY EXPR)...) PREMISE...)` | the premises hold with each part KEY of Γ's record (as `gamma` names them) given EXPR's value, all the EXPRs evaluated first.  Each part is put back afterwards, whether or not the premises hold, and if checking stops inside them.  What they bind stays bound |
| `(expect PREMISE FORMAT ARG...)` | always.  PREMISE should hold; if it doesn't, report the Pony error FORMAT at the current position, and go on as if it held.  Each `%s` is replaced by the next ARG's value, printed: a string as it is, anything else as written in this file; FORMAT has no other directive.  Where PREMISE is a judgment, its outputs are `_`: nothing it would compute is used |

### Expressions

A literal, a string, a number, `nil` or `t` is itself; a metavariable
is its value; `'D`, `(quote D)`, is the datum D.  `(OP ARG...)`
applies OP, which is one of the vocabulary, an operation, or a
judgment J used as a function: with its inputs as arguments, it gives
the list of its outputs, or false if no rule applies (a predicate
gives true or false).  A list whose head is none of these is a datum
built from its evaluated elements.  Arguments are evaluated left to
right; `and`, `or` and `if` evaluate only what they need.

### Comments

Comments (`;` to the end of the line) are for people: they say why a
rule is as it is.  Shanks's typeset page of the rules
(`doc/rules.html`) is made from the DOCs.

## Γ, the context

A checker implementation keeps the checker's state outside the rules
and lets operations read and change it.  Every one keeps the same record; Shanks's names
are in brackets.  Lists are newest first.

**Scope and flow facts**

- `env`: the locals in scope, each `(NAME TYPE KIND RECOVER LINE)`,
  KIND `let`, `var`, `param` or `barrier` (where a lambda or object's
  scope starts).  It only grows by push, and is restored to an earlier
  value Γ₀ on leaving a scope; the locals declared since Γ₀ are the
  newest `(length env) - (length Γ₀)`.  [env]
- `state`: flow facts, each `(VAR DEFINED . CONSUMED)`: a newer fact
  for a VAR hides older ones; a VAR may be a pseudo-local for a
  consumed field path.  A local with no fact is defined and not
  consumed.  [state]
- `reported`: the locals already reported as not always assigned, so
  each is reported once.  [reported-vars]

**Ways out**, noted as they are met, each list growing by push until
the construct that owns it ends and restores it:

- `breaks`: `(STATE TYPE UNSET)` at the innermost loop's breaks.
- `continues`: `(STATE . UNSET)` at its continues.
- `errors`: STATE where the innermost try's body may raise one.
  [error-states]
- `exits`: `(STATE ENV TARGET-ENV)` at each jump out of a scope
  (return, break, continue), TARGET-ENV where it lands.
- `absorbed`: STATE at breaks and continues in a repeat's condition
  that its body never reaches.

A mark (`exits-now`) is the four counts `(B C E X)` of breaks,
continues, errors and exits; the ways out noted since a mark are the
newest entries beyond its counts.  `drop-exits` and `absorb-exits` cut
the lists back to a mark; `define-on-exits` rewrites the entries since
one.  No checker implementation relies on the identity of list cells.

**Enclosing constructs**

- `loop`, `loop-env`, `loop-fields`, `loop-value-used`: in a loop, Γ's
  locals and consumed fields where it began, and whether its value is
  used (a break's value is).
- `try-env`, `can-error`, `error-count`: in a try's body, Γ's locals
  where it began; whether an error may be raised yet; how many possible
  errors have been noted in the method.
- `in-try`: whether a try (its body, else or then clause) encloses the
  code, within the method or lambda.
- `recover`: how many recover expressions enclose the code.
- `unset`: in a constructor, the fields not yet set.  [unset-fields]
- `lambda-unset`: in a lambda made in a constructor, the fields unset
  where it was made.
- `outer-env`: in a lambda, the locals outside it.
- `declared`: in a lambda, the names its body, or that of a lambda
  around it, mentions in an inner scope, as a local declared there
  would be.  [inner-names]

**Fields consumed**

- `consumed-fields`: `(PATH . ROOT)` consumed in the assignments being
  checked and not yet given new values.
- `assignments`: `(LHS RHS)` of the assignments being checked; the
  innermost one's consumed paths.  [assignment-consumes]

**Values**

- `value-used`, `this-value-used`: whether the value of the expression
  (of the node) being checked is used.
- `tails`: nodes whose value is the method's result.
- `shorthand`: `(NAME . TYPE)` in the initialiser of a local NAME.

**Context**, fixed while a method is checked: `entity`, `method`,
`outer-method` (not a lambda's), `tparams` (each `(NAME . CONSTRAINT)`,
narrowed by iftype guards), `this`, `this-cap`, `this-context` (bare,
default or nil), `result`, `match-operand`, `infer-targs`,
`partial-world`, `package`, `file` and `line`.  The operation
`context` reads the plainer of them, and `loop`, `lambda` (whether
`outer-env` is set) and `value-used`.

## The program

Rules read the parse tree through a few primitive operations that
every checker implementation provides, rather than one operation per question about it.
`method-part` and `entity-part` give the parts of a method or type
definition as the program writes them (their docs list the parts);
`node-part` gives what the parser recorded about an expression beyond
its shape; `local-part` gives the parts of a local in Γ; `context`
gives what is being checked; `gamma` reads a part of Γ's record and
`set-gamma` replaces one; `table-rows` gives a table's rows.  Lookups
that follow Pony's scoping (`entity`, by name; `find-method`, through
provides and constraints; `resolve`, a written type) stay operations
of the checker implementation, and a failed lookup gives nil, never an error.

## Terms

Types are lists whose head says what they are (see `term`).  A
capability (cap) is one of `iso trn ref val box tag`, a set `:read
:send :share :alias :any`, or a series `(series STARTS OPS PARAM)` for
a type parameter's capability after operations on it.  Ephemerality
(eph) is `^`, `!` or `nil`.
