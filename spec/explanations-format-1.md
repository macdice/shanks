# Explanations of errors, format 1

A checker that runs a rules file reports each error from an `expect`
premise of some rule.  So it can say why: which rule, which premise
failed, with which values, on the way to proving what, and what the
premise's own judgments found when asked.  This format writes that down
as data, so that every implementation gives the same explanation of the
same error, and tools (an editor, a language server, a web page) can
show it however they like.

Shanks keeps these for its editor and writes them with
`shanks-check-explanation-sexp`; Schanks writes them with `schanks
--explain` and `tools/check-schanks.scm --batch --explain`, and
`tools/compare-explanations` compares the two.

## An explanation

```
(explanation
  (error FILE LINE MESSAGE)
  (rule JUDGMENT RULE)
  (premise PREMISE)
  (bindings (X TEXT)...)
  (goals (JUDGMENT RULE TEXT)...)
  (because CALL...))
```

- `error` is the error as the checker reports it: FILE, LINE and
  MESSAGE, as ponyc would print them.
- `rule`: the judgment (by its name, the symbol at the head of its
  signature, such as `⊑ᵇ`) and the rule (by its name) whose `expect`
  premise failed.
- `premise`: the premise the `expect` asks for, as the rules file writes
  it, before format 4's abbreviations are written out: a reader can find
  it in the file, and show it with the file's own notation.
- `bindings`: the metavariables bound before the premise that it
  mentions, in the order the rule bound them, each with its value as
  text.  A variable the premise binds itself, as `(∀ m ∈ L ...)` binds
  `m`, is the premise's own and is not among them.
- `goals`: the goals being proved when the premise failed, outermost
  first: each the judgment, the rule being tried for it, and the goal as
  text.  The last is the goal of `rule`.  This says where in the program
  the check was, as a stack says where a program was: a method, its
  body, a statement, an assignment, and so on.  An implementation that
  doesn't keep it writes `(goals)`.
- `because`: what the premise's judgments found, asked again just after
  the failure, with every rule they tried noted: each judgment called,
  in the order called:

```
CALL    ::= (call JUDGMENT holds|fails TEXT ATTEMPT...)
ATTEMPT ::= (rule RULE CALL...)
```

  A call that holds has no attempts.  Under one that fails, each
  attempt is a rule whose conclusion fitted the goal, and whose leading
  `when` premises held, so that the rest were tried: its calls are the
  judgments those premises called.  An attempt with no calls failed on
  a side condition.  A failed call with no attempts is one no rule's
  conclusion fitted.  A judgment with effects is not noted as a call
  (its rules are not to be asked twice), but what it asks is.
  `because` goes to a depth of 8 calls; deeper failed calls have no
  attempts.  An expect whose premise asks no judgment has `(because)`.

An error that no `expect` reported (a syntax error, or one the checker's
host reports itself, such as a failed `use`) has no explanation.  An
error is explained by the report that made it: a later report of the
same error, or a report whose error isn't kept, explains nothing.

## Values as text

TEXT, in `bindings`, `goals` and calls, is how the checker shows a value
to people, and the same in every implementation:

- a type as Pony writes it, with its capability: `String iso`, `(Bool
  val | None val)`, `A[T #any] ref^`, and `jump` for an expression that
  doesn't finish;
- a capability alone as Pony writes it: `iso`, `ref^`;
- a local by its name, a method as `Type.name`, a type by its name;
- an expression roughly as Pony source, `…` for the parts it doesn't
  show; a string as a quoted literal;
- a list of values as its items' texts, separated by `, `;
- anything else as a pattern of the rules is shown.

A goal's text is its judgment's `(notation TEXT)` filled in with its
positions' values (`%s` the next position, `%N$s` the Nth), an output
not yet known as `?`; a judgment with no notation is its name and its
positions' values, separated by spaces.

Shanks's `shanks-check--show-value` and `shanks-rules--show-call` are
the reference for these texts.

## Comparing

Two explanations are the same if they are equal as data: `'x` and
`(quote x)` are one.  `goals` is compared only when both keep it.

## Example

```pony
actor Main
  new create(env: Env) =>
    let s: String iso = recover String end
    let t: String ref = s
```

```
(explanation
  (error "main.pony" 4 "right side must be a subtype of left side")
  (rule ⊑ᵇ Fits-Not)
  (premise (<: σ (consume-type τ)))
  (bindings (σ "String iso") (τ "String ref"))
  (goals
    (⊢ᴹ Method "Γ ⊢ new(…):  => …")
    ...
    (⊢⇐ Bind "Γ ⊢ s ⇐ String ref : ?")
    (⊑ᵇ Fits-Not "String iso fits String ref"))
  (because
    (call consume-type holds "consume String ref : String ref^")
    (call <: fails "String iso <: String ref^"
      (rule S-Split ...)
      (rule S-Reduce ...)
      (rule S-Nominal
        (call ⊑ fails "iso ⊑ ref^"
          (rule Sub-Normalise
            (call ≐ holds "iso is iso")
            (call ≐ holds "ref^ is ref")
            (call ⊑ⁿ fails "iso ⊑ ref"
              (rule Sub
                (call ≤ₜ fails "iso ≤ ref")))))))))
```

That is: `String iso` doesn't fit `String ref` because the subtype
premise of rule Fits-Not fails; of the subtyping rules only S-Nominal
gets as far as its capabilities, and there `iso ≤ ref` has no rule.

## Uses

An editor or language server can show the explanation of the error
under the cursor: the rule and premise (shown with the rules file's
notation), the bindings, the `because` tree to unfold, and the goals as
a path to the expression.  It can link `rule` to the rule in the rules
file and in its documentation, MESSAGE to its entry in `.errors` (its
pass and ponyc source), and say when the rule is one ponyc's tests never
apply (`.coverage`).
