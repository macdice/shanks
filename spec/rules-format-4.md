# The rules format, version 4 (draft)

A `.rules` file, such as `pony-0.78.2.rules`, holds the judgments and
rules of Pony's type and capability checking, as one release of ponyc
implements them.  Shanks's checker (`shanks-check.el`) is compiled from
it by `shanks-rules-include` (`shanks-rules.el`), which supplies the
operations it names.  Other checker implementations, such as Schanks
and Hoof, read it too, supplying their own.  The `.goals` file beside it holds
Shanks's answers to every goal of the judgments that need no
operations, for such a reader to check itself against.

This document describes version 4, the version a file names with
`(format 4)`.  It is a draft: Schanks's `tools/format4` writes a
version 4 file from a version 3 one, and back.

## Changes from version 3

Version 4 changes how rules are written, not what they say.  Each
change is an abbreviation: a version 4 file means what the version 3
file it abbreviates means, and `tools/format4 down` writes that file
(Shanks reads a version 4 file the same way, writing each abbreviation
out as it reads it).

| Version 4 | Version 3 |
|-----------|-----------|
| `(= A B)`, `(∈ X L)` | `(equal? A B)`, `(member X L)`, comparing data; version 3's `eqv?` and `memv` become these where they compared data (see below) |
| `(eq? A B)`, `(memq X L)` | version 3's `eqv?` and `memv` where they compared host values (see below) |
| `(≠ A B)`, `(∉ X L)` | `(not (= A B))`, `(not (∈ X L))` |
| `(case X ((K...) E)... [(else E)])` | `(cond ((∈ X '(K...)) E)... [(else E)])` |
| `(J ARG...)`, J a judgment with one output, as an expression | `(first (J ARG...))` |
| `(find X ∈ L P)` | `(first (filter (fn (X) P) L))` |
| `(filter X ∈ L P)`, and so `remove`, `map`, `any`, `every` | `(filter (fn (X) P) L)` |
| `(any (A . B) ∈ L P)`, a pattern for X | `(any (fn (υ) P′) L)`, P′ with `(first υ)` for A and `(rest υ)` for B |
| `(T KEY...)`, T a table | the row of T whose key columns are KEY..., searched for in `(table-rows 'T)` |
| `(Γ PART)`, `(set-Γ PART V)` | `(gamma 'PART)`, `(set-gamma 'PART V)` |
| `(Γ PART KEY)` | `(find υ ∈ (Γ PART) (= (first υ) KEY))`; for `env`, a local's name |
| `(Δ N)`, `(∈ N (dom Δ))` | the rest of `(Γ tparams N)`, and whether there is one |
| `(context PART)`, `(method-part M PART)`, `(table-rows T)`, ... | the name quoted: `(context 'PART)`, ... |
| `(builtin T)` | `(if (entity 'T) '(nom T nil val nil) '(unknown))` |
| `(when E...)`, several | `(when (and E...))` |
| `(vocabulary ((NAME ARG...) DESCRIPTION)...)`, a template for each form of a word | `(vocabulary (NAME ARITY DESCRIPTION)...)`, the number of arguments: a number, `(MIN MAX)`, or `n` for any |
| `(unless E)`, a premise | `(if (not E))` |

The first two changes split version 3's comparisons by what they
compare.  Version 3 used `eqv?` and `memv` both for symbols and small
integers, where they agree with `equal?`, and for definitions, nodes
and Γ's lists, where they compare identity.  Version 4 writes the first
kind `=` and `∈`, which compare structurally, and the second `eq?` and
`memq`, which compare identity, as version 3's did (see "Data and host
values").  So no rule changes its meaning, and the rules give the same
answers to every goal and every program in ponyc's tests either way.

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
  `→`, `∈`, `≠`) are symbols; but no symbol starts with `#`, `?` or
  `'`, contains ``\ | [ ] ` `` or a comma, or looks like a number;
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
| `(format VERSION)` | 4: this subset of s-expressions, and the forms as described here |
| `(pony VERSION)` | the version of Pony the rules describe |
| `(source TEXT)` | where the file comes from |
| `(literals SYMBOL...)` | symbols that stand for themselves in patterns; any other symbol in a pattern is a metavariable |
| `(vocabulary ((NAME ARG...) DESCRIPTION)...)` | the words an expression may use besides operations, tables and judgments (below) |
| `(term NAME DESCRIPTION)...` | the data the rules match, and their shapes |
| `(table NAME DOC (KEY... [→ OUTPUT...]) (VALUE...)...)...` | facts the rules consult (below) |
| `(operation ASCII-NAME [NAME] DOC (arity MIN MAX))...` | the operations rules may call, which each checker implementation provides (below) |
| `(FLAG... judgment [ASCII-NAME] (NAME IN... [→ OUT...]) [DOC] [(notation TEXT)] [(source KIND TEXT...)...] RULE...)...` | the judgments and their rules |

**Vocabulary.**  Each entry gives a form of a word, a template, and
what it means: `((nth I L) "the element of L at index I, from 0; false
past the end")`.  In a template a symbol of capital Latin letters,
perhaps followed by digits, primes or subscripts (`X`, `L`, `KS`, `A′`),
stands for an argument; `...` after an item stands for any number of
such items, none included; a list stands for a list whose parts fit it;
and any other symbol stands for itself, as `∈` does in `(map X ∈ L E)`
and `Δ` in `(dom Δ)`.  A word with more than one form has an entry for
each, as `if` has `(if C A)` and `(if C A B)`.  Every call of a word in
a rule must fit one of its forms, and a reader checks that as it loads
the file.  A reader rejects, as it loads the file, one that
declares a word it doesn't implement, and rules may use only the words
declared.  A word that Scheme or SRFI-1 has means what it means there,
with these exceptions: `first`, `rest`, `second` and `nth` give false
where SRFI-1's would raise an error (past the end of a list), and
`head` gives false for anything but a pair; `=` compares any two
values as `equal?` does, not only numbers; and the words of the next
paragraphs are this format's own.  `cond`, `and`, `or` and `if` are as
in Scheme; false is `nil`, the empty list.

The format's own words:

- `(∈ X L)`: whether L has an element `=` to X, true or false (not,
  as `member`, the rest of L).  `(∉ X L)` and `(≠ A B)` are the
  negations of `∈` and `=`.  These compare data only.
- `(eq? A B)` and `(memq X L)`: as in Scheme, whether A and B are one
  value, and whether L has X itself as an element (false, or as
  `memq`, the rest of L from it).  These compare host values only.
- `(case X ((K...) E)... [(else E)])`: the value of the E of the first
  clause one of whose keys K is `=` to X's value, else that of `else`,
  else false.  The keys aren't evaluated; each clause lists them, even
  one.
- The binder forms `(find X ∈ L P)`, `(filter X ∈ L P)`, `(remove X ∈
  L P)`, `(map X ∈ L E)`, `(any X ∈ L E)` and `(every X ∈ L P)`: X is
  each element of the list L in turn, in order.  `find` gives the
  first element for which P is true, else false; `filter` and
  `remove` the elements for which P is true, or false; `map` the list
  of E's values; `any` the first true value of E, else false; `every`
  whether P is true of every element (of none, too).  Each takes the
  place of version 3's function of one argument: `(fn (X) P)`, which
  is still in the vocabulary for functions of more than one.  Each of
  these but `find` also takes version 3's form, a function value and
  the list, as `(map (function first) L)`; so does `filter`, which
  takes `(fn (X) P)` too.

  X is a name, or a pattern that takes each element apart: a list of
  names, and after a dot a name for the rest.  `(any (κ . ε) ∈ L E)`
  names each element's first part κ and its rest ε, and `(map (_ T)
  ∈ L E)` each element's second part T.  A part an element lacks is
  nil, and elements longer than the pattern are not an error: so
  `(A B)` is `(first X)` and `(second X)` of the element X, as version
  3 wrote them.  Unlike a pattern in `≡`, this one always matches.
  `_` names nothing.

**Tables**, such as the deny matrix of the capabilities, are facts.
The first list after the DOC names the columns, and each list after it
is a row, its values under the columns in order; a last column named
with `...` takes the rest of the row.  Spaces line the columns up.
The columns before `→` are the table's key, and those after it its
outputs; a table with no `→` is all key.

A table is used as a judgment is, by its name: `(T KEY...)`, used as
an expression, finds the first row whose key columns are `=` to the
KEYs, and gives

- its one output, if it has one (a `...` output is the list of the
  rest of the row);
- the list of its outputs, if it has several;
- true, if it has none: whether there is such a row;

or false if there is no such row.  `table-rows`, an operation, gives
all of a table's rows, for searching them in other ways.

**Operations**, which each checker implementation provides (Shanks's
are the reference), are the boundary between the rules and its own representation
of the program and of Γ, the checker's context (below).  An operation
whose name isn't ASCII declares its ASCII name first, as a judgment
does: `(operation gamma Γ DOC (arity 1 2))` declares `Γ`.

Some operations take a name as an argument, rather than a value, and
don't evaluate it: the first argument of `Γ`, `set-Γ`, `context`,
`table-rows`, `note`, `dom` and `builtin`, and the second of
`entity-part`, `method-part`, `local-part` and `node-part`.  Each
operation's DOC says which.  A reader rejects a call that passes such
an argument anything but a symbol.

A DOC is a string that describes what precedes it.  In a DOC, a line
break and the spaces around it read as one space, and a blank line
separates paragraphs, so a DOC's later lines may be indented to line
up under its first character.

## Data and host values

The rules handle two kinds of values, and compare them differently.

**Data** are `nil`, `t`, symbols, numbers, strings, and lists of data
that the rules build or take apart: types, capabilities, the parts of
a pattern, the rows of a table, Γ's entries, a written type's parts as
the rules read them.  Data written alike are interchangeable, so `=`,
`≠`, `∈`, `∉`, `case`, table keys and patterns compare them
structurally, as `equal?` does.

**Host values** are what a checker implementation hands to the rules
only to have them hand it back, without looking inside:

- definitions: a type's (from `entity`, or `(context entity)`) and a
  method's (from `find-method`, `(context method)`, `method-part` and
  `entity-part` where a part is a method);
- nodes of the program: an expression, or a type as written, as the
  parser made it.  Two expressions written alike in two places are two
  nodes; Γ's `tails` holds nodes.

Two host values are the same only if they are one value.  A rule
compares them with `eq?` and `memq`, and never with `=` or `∈`: a
structural comparison of two nodes would take two places in the
program for one, and of two definitions means nothing (and in a host
whose definitions refer to each other, needn't finish).  A host value
may be passed to an operation, a judgment, `node-part` and the like,
kept in a metavariable or in a list the rules build, and tested for
being false; nothing else.  A checker implementation may represent a
node as a list, but the rules don't rely on it.

One more comparison is by identity.  Γ's lists grow only by push, so a
part of Γ that is still the very list read from it before
(`(eq? before (Γ errors))`) has had nothing added: this is the one
place where the rules rely on the identity of list cells, and only of
a whole part of Γ.

The rules of the 0.78.2 file that compare host values or Γ's lists:
the use of a local in result position (`(memq e (rest (Γ tails)))`),
the call of the method being checked (`(eq? m (context method))`), the
type being checked as the one its name finds, in what it provides
(`(eq? (entity …) (context entity))`), and the checks that no error has
been reported since a point (`(eq? before (Γ errors))`).

## Names

The names of tables, and the ASCII names of operations and judgments,
are made of lower-case ASCII letters, digits and `-`, and are unique
among their kind, so that each checker implementation can build the
names of its own functions and constants from them, by its own
convention.  (Shanks makes the judgment `subtype` the function
`shanks-check--subtype-rules`, the operation `entity`
`shanks-check--entity`, the table `deny` the constant
`shanks-check-deny`.)  A judgment's or operation's ASCII name is its
name, unless written before it, for a name that isn't ASCII:
`(judgment resolve (⊢ᵀ T q → τ) ...)`, `(operation gamma Γ ...)`.

Tables, operations, judgments and vocabulary words are called alike,
so no two of them share a name.  A reader rejects a file in which they
do.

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
  operation but `table-rows` (tables they may call); have no `do` or
  `with` premise; and call only judgments that are pure too; it
  isn't coinductive, whose answers can rest on assumptions still open.
  A reader rejects a file whose pure judgments break this, and a
  checker implementation may remember a pure judgment's answers.

A rule calls an operation, a table or a judgment by its name, and
`(function F)` names a vocabulary function.

A judgment's notation TEXT says how to show a goal to people: each
`%s` is the next position's value, and `%N$s` the Nth's (from 1), as
in printf.  It means nothing to a checker.

## Rules

RULE is `(rule [(source KIND TEXT...)...] [PREMISE...] ─── NAME (J ARG...))`, written as an
inference rule: its premises, a line with the rule's name after it, as
Redex writes one, and its conclusion, the last element.  The line is a
symbol made of `─` (U+2500) alone, or of three or more hyphens
(`---`); a rule has exactly one, and an axiom, a rule with no premises,
has just the line and its name before its conclusion:
`(rule ─── NAME (J ARG...))`.

The older form, with the name first, means the same and may be mixed
with this one: `(rule NAME PREMISE... ─── (J ARG...))`, and
`(rule NAME (J ARG...))` for an axiom, with no line.  A reader tells
them apart by the element after `rule`: a line or a list is the newer
form, any other symbol the older.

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

(A binder form's pattern, above, is not one of these: it always
matches.)

### Premises

Premises are checked in order, each binding names that later ones and
the conclusion's outputs may use.

| Premise | Holds when |
|---------|------------|
| `(J ARG...)` | judgment J holds: its input positions are expressions, its output positions patterns matched against what it computes |
| `(when EXPR...)` | every EXPR is true.  Written first, it says which goals the rule is for at all |
| `(if EXPR)` | EXPR is true |
| `(unless EXPR)` | EXPR is false |
| `(≡ P EXPR)` | EXPR's value matches the pattern P |
| `(¬ PREMISE...)` | the premises do not all hold (they bind nothing outside) |
| `(∀ X ∈ EXPR PREMISE...)` | for every element X of the list EXPR, the premises hold |
| `(∃ X ∈ EXPR PREMISE...)` | for some element X, they hold (and bind what they bind, for the first such X) |
| `(do EXPR...)` | always: it evaluates, for an effect on Γ |
| `(with ((KEY EXPR)...) PREMISE...)` | the premises hold with each part KEY of Γ's record (as `Γ` names them) given EXPR's value, all the EXPRs evaluated first.  Each part is put back afterwards, whether or not the premises hold, and if checking stops inside them.  What they bind stays bound |
| `(expect PREMISE FORMAT ARG...)` | always.  PREMISE should hold; if it doesn't, report the Pony error FORMAT at the current position, and go on as if it held.  Each `%s` is replaced by the next ARG's value, printed: a string as it is, anything else as written in this file; FORMAT has no other directive.  Where PREMISE is a judgment, its outputs are `_`: nothing it would compute is used |

### Expressions

A literal, a string, a number, `nil` or `t` is itself; a metavariable
is its value; `'D`, `(quote D)`, is the datum D.  `(OP ARG...)`
applies OP, which is one of the vocabulary, an operation, a table, or
a judgment J used as a function.  With its inputs as arguments, a
judgment gives

- its output, if it has one;
- the list of its outputs, if it has several;
- true or false, if it has none (a predicate);

or false if no rule applies.  So a judgment of one output can't be
asked, as an expression, whether some rule applies, where that output
may be false: as a premise it can.  A list whose head is none of these
is a datum built from its evaluated elements.  Arguments are evaluated
left to right, but for an operation's name arguments, which aren't;
`and`, `or`, `if`, `cond` and `case` evaluate only what they need.

### Comments

Comments (`;` to the end of the line) are for people: they say why a
rule is as it is.  Shanks's typeset page of the rules
(`doc/rules.html`) is made from the DOCs.

The rules that none of ponyc's own unit-test programs applies are
listed in a file of their own, `pony-VERSION.coverage`, not marked in
the rules file.

### Where a rule comes from

A rule or a judgment may say where it comes from, the way the file
says where it does: `(source KIND TEXT...)`, first in a rule, before its
premises, and among a judgment's DOC and notation; there may be several.
KIND says how the rule was found, and each TEXT where:

| KIND | TEXT |
|------|------|
| `reverse-engineered` | read from ponyc's source: `"ponyc:FILE:LINE"`, FILE under `src/libponyc` of the release `(pony VERSION)` names, and a line of the code the rule follows |
| `observed` | what ponyc was seen to do: a program or test, say `"conformance/00123"` |
| `paper` | a paper, as people cite it: `"Deny Capabilities for Safe, Fast Actors (Clebsch et al., 2015)"` |
| `tutorial` | the Pony tutorial: a page or section |
| `issue` | a ponyc issue or pull request: `"ponylang/ponyc#7077"` |
| `model` | the rules' own: how they represent something, such as a type parameter's capability as a series of operations, or a walk over the program's tree, with no one place in ponyc to point to |

```
(rule
  (source reverse-engineered "ponyc:pass/expr.c:228")
  (when (= σ '(jump)))
  (expect (<: σ (consume-type τ))
          "an argument can't be an expression that jumps away with no value")
  ─── Fits-Jump
  (⊑ᵇ σ τ m))
```

Like a comment, a source is for people, and for tools that show the
rules to people (an editor that explains why a program is wrong can
link each rule it names to ponyc's code, or name the paper); it means
nothing to a checker, and a reader keeps a KIND it doesn't know.

A judgment's source stands for each of its rules that has none of its
own.  For a reverse-engineered one, LINE is where the ponyc function the
judgment follows begins (its header), and a rule's is the line of the
code it follows within one, as where it reports its error.

A rule that reports errors (by `expect`) and has no source is given one
by schanks's `tools/spec-sources`: reverse-engineered, from where
`pony-VERSION.errors` says ponyc reports each of its messages.  A
message ponyc reports from several places gives a TEXT for each, of
which the rule may follow only some.  Those are for people to narrow
down; `tools/spec-sources --check` checks that each `"ponyc:FILE:LINE"`
names a file and a line in one of its functions or their headers, and
lists the rules with no source, of their own or their judgment's.

## Γ, the context

A checker implementation keeps the checker's state outside the rules
and lets operations read and change it.  Every one keeps the same
record; Shanks's names are in brackets.  Lists are newest first.

`(Γ PART)` reads a part of the record, and `(set-Γ PART V)` replaces
it.  For the parts that are lists of entries named by their first
element (`env`, a local's name; `tparams`, a type parameter's),
`(Γ PART KEY)` gives the newest entry named KEY, or false.  Papers
write the type parameters as their own context, Δ, and the rules do
too: `(Δ N)` is the parameter N's constraint, the rest of its entry,
which is nil if it has none yet as well as if N isn't a type
parameter; `(∈ N (dom Δ))` asks which.

**Scope and flow facts**

- `env`: the locals in scope, each `(NAME TYPE KIND RECOVER LINE)`,
  KIND `let`, `var`, `param` or `barrier` (where a lambda or object's
  scope starts).  It only grows by push, and is restored to an earlier
  value Γ₀ on leaving a scope; the locals declared since Γ₀ are the
  newest `(length env) - (length Γ₀)`.  `(Γ env X)` is the local X in
  scope.  [env]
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
one.  No checker implementation relies on the identity of list cells,
but for the one comparison of a whole part of Γ described under "Data
and host values".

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

**The program**, kept from one method to the next for the whole
program's check:

- `ffi-functions`: the FFI functions declared so far, as ponyc's code
  generation declares one in each package at its first call:
  `(PACKAGE NAME PARAMETERS RETURN VARIADIC)`, in C types.

**Context**, fixed while a method is checked: `entity`, `method`,
`outer-method` (not a lambda's), `tparams` (each `(NAME . CONSTRAINT)`,
narrowed by iftype guards: Δ), `this`, `this-cap`, `this-context`
(bare, default or nil), `result`, `match-operand`, `infer-targs`,
`partial-world`, `package`, `file` and `line`; and, fixed for the
whole check, `target` (the build flags of the platform compiled for)
and `codegen` (whether the errors of ponyc's passes after type
checking are checked).  The operation
`context` reads the plainer of them, and `loop`, `lambda` (whether
`outer-env` is set) and `value-used`.

## The program

Rules read the parse tree through a few primitive operations that
every checker implementation provides, rather than one operation per question about it.
`method-part` and `entity-part` give the parts of a method or type
definition as the program writes them (their docs list the parts);
`node-part` gives what the parser recorded about an expression beyond
its shape; `local-part` gives the parts of a local in Γ; `context`
gives what is being checked; `Γ` reads a part of Γ's record, or an
entry of one, and `set-Γ` replaces one; `Δ` and `dom` read the type
parameters; tables are called by name, and `table-rows` gives a
table's rows.  Lookups that follow Pony's scoping (`entity`, by name;
`find-method`, through provides and constraints; `resolve`, a written
type) stay operations of the checker implementation, and a failed
lookup gives nil, never an error.  `(builtin T)` is the val type T of
the builtin package, or unknown where there is none (as without the
builtin package).

## Terms

Types are lists whose head says what they are (see `term`).  A
capability (cap) is one of `iso trn ref val box tag`, a set `:read
:send :share :alias :any`, or a series `(series STARTS OPS PARAM)` for
a type parameter's capability after operations on it.  Ephemerality
(eph) is `^`, `!` or `nil`.
