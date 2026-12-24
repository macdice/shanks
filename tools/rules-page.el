;;; rules-page.el --- Write doc/rules.html from the checker's rules  -*- lexical-binding: t -*-
;; emacs -Q --batch -L . -l tools/rules-page.el
(setq load-prefer-newer t)
(require 'shanks-check)

(defun rules-page--denies (d)
  (pcase d ('(r w) "reading and writing") ('(w) "writing") ('() "nothing")))

(defun rules-page--deny-matrix ()
  "The deny matrix, as the paper draws it: what a capability denies to
other references locally down the side, globally across the top."
  (let* ((table (alist-get 'deny shanks-rules-tables))
         (rows (plist-get table :rows))
         (kinds '((r w) (w) ())))
    (concat
     "<section><h3>The deny matrix</h3>\n"
     "<p class=\"doc\">Each capability is defined by what it denies to other references to "
     "the same object: in the same actor (locally) and in other actors (globally). A fresh "
     "(ephemeral) reference of one capability may be used as another exactly when it may do "
     "at least as much and denies at least as much; a capability is sendable when it denies "
     "globally what it denies locally (iso, val and tag, on the diagonal). From <em>Deny "
     "Capabilities for Safe, Fast Actors</em> (Clebsch, Drossopoulou, Blessing and McNeil, 2015).</p>\n"
     "<table class=\"facts\"><tr><th rowspan=\"2\">denies locally</th>"
     "<th colspan=\"3\">denies globally</th></tr><tr>"
     (mapconcat (lambda (g) (format "<th>%s</th>" (rules-page--denies g))) kinds "")
     "</tr>\n"
     (mapconcat
      (lambda (l)
        (concat "<tr><th>" (rules-page--denies l) "</th>"
                (mapconcat
                 (lambda (g)
                   (let ((row (cl-find-if (lambda (r) (and (equal (nth 2 r) l) (equal (nth 3 r) g)))
                                          rows)))
                     (if row
                         (format "<td class=\"cap\">%s<small>may %s</small></td>"
                                 (car row)
                                 (pcase (nth 1 row) ('(r w) "read and write") ('(r) "read")
                                        ('() "only be named")))
                       "<td class=\"empty\"></td>")))
                 kinds "")
                "</tr>\n"))
      kinds "")
     "</table></section>\n")))

(defun rules-page--cap-sets ()
  (let ((rows (plist-get (alist-get 'capability-sets shanks-rules-tables) :rows)))
    (concat
     "<section><h3>Capability sets</h3>\n<p class=\"doc\">A type parameter's constraint may "
     "give a set of capabilities rather than one: the parameter may have any of them.</p>\n"
     "<table class=\"facts\"><tr><th>set</th><th>members</th></tr>\n"
     (mapconcat (lambda (r) (format "<tr><td class=\"cap\">%s</td><td>%s</td></tr>\n"
                                    (car r) (mapconcat #'symbol-name (cdr r) ", ")))
                rows "")
     "</table></section>\n")))

(with-temp-file "doc/rules.html"
  (insert (shanks-rules-html
           `("Capabilities"
             (:html . ,(rules-page--deny-matrix))
             (:html . ,(rules-page--cap-sets))
             ≤ₜ ⊑ ▷ ⇝ ◁ sendable writable ⊢ₘ ⇑ ⊓ ⟶
             "Subtyping"
             <: ≺ ∋ ≤ₘ ⊑ᵇ
             "Types written in the program"
             ⊢ᵀ ⊢ᵗᵃ ⊢ᶜᵒⁿ ⊢ᵖʳᵒᵛ
             "Expressions"
             ⊢ ⊢ʲ ⊢ˢ ⊢ˢ′ ⊢ˡ ⊢ᵇ ⊢ᵒᵖ ⊢ᵒᵖ² ⊢ᵒᵖ³ ⊢ʳᵉᵗ ⊢ʳᵉᶜ ⇓ ⊢ᶜ ⊢ʷⁱᵗʰ ⊢ᵉˡᵉᵐ ⊢ˢᵉⁿᵈ
             "Branches and where they meet"
             ⊢ᵇʳ ⊢ᵒ ⊢ᵘ ⊔ ⊔ˢ ⋀ᵈ ⋁ᶜ ⊢ⁱᶠ ⊢ⁱᵗ
             "Locals and assignment"
             ⊢ₓ ⊢⁺ ⊣ ⊢ᴸ ⊢⇐ ⊢₌ ⊢ᶠᶜ ⊢ʳ ⊢ᵈ ⊢ᶠ ⊢ᶠʷ ⊢ʷ ⊢ᶠⁱ
             "Calls and fields"
             ⊢⁽⁾ ⊢ˢᵗ ⊢ᵐ ⊢ⁱ ⊢ʳᶜ ⊢ᵃˢ ⊢ᵃ ⊢ᵗʰ ⊢. ⊢ᶠʳ
             "Matching"
             ≈ ≈ᶜ ⊢ᵐᵗ ⊢ᵐᵃᵗᶜʰ ≈ᵒ ⊢ᵉᵖʰ ⊩ ⊢ᶜᵃˢᵉ ⊢ᵉˡˢᵉ
             "Lambdas and methods"
             ⊢λ ⊢ᶜᵃᵖ ⊢ʳᵉˢ ⊢? ⊢ᴹ ⊢ᵖ ⊢ᴱ ⊢ʳᵉˢᵐ ⊢ᶠˢ ⊢ᴾ)
           "Shanks: Pony's type and capability rules"
           (format "<div class=\"intro\"><p>These are the rules Shanks's checker runs: %d judgments, %d \
rules. They are kept in <code>spec/pony-0.78.2/pony-0.78.2.rules</code>, much as they appear here, premises \
above a line and the conclusion below, as data that doesn't depend on Emacs Lisp; Emacs Lisp \
macros (<code>shanks-rules.el</code>) compile them into the functions that check programs. \
This page is generated from that same file, tables and all.</p>\
<p>Notation: κ is a capability, ε its ephemerality (^ ephemeral, ! aliased, nothing \
otherwise); σ and τ are types; ⋁σs is a union, ⋀σs an intersection, ∏σs a tuple; \
⊥ is the type of an expression that never finishes and ? one the checker doesn't know; \
x@p names a pattern; · is nothing; e is an expression. Rules are tried in order, and the \
first that applies gives the result.</p>\
<p>Γ is the checker's context: the locals in scope, whether each is defined and whether it \
has been consumed on the path being checked, and the method and type being checked. The \
rules don't pass Γ around. They consult and change it through named helpers, such as \
<i>lookup(x)</i>, <i>defined(v)</i> and <i>define(x, τ)</i>, in the order their premises are \
written. So a rule decides first (its premises that choose it come before any that change Γ), \
and where the result depends on a judgment, two rules ask it: one for when it holds, and one \
for the error.</p>\
<p>Every error the checker reports is a premise of a rule, written <i>expect</i> in the \
source: if it fails, the checker reports the error and goes on. The same rules explain \
errors: in Emacs, <code>C-c C-e</code> on an error shows the rule, the premise that failed with \
the values involved, and, for a judgment, the rules it tried and why they failed, down \
through the rules those depend on.</p>\
<p>Where a program branches (if, match, try, loops), each branch is checked from the same Γ \
in a scope of its own, and its outcome noted: its type, what it leaves defined and consumed, \
and the fields it leaves unset. Γ then goes on from the join ⊔ of the branches that finish: \
a local is defined if every one defined it, and consumed if any consumed it. A try's else \
clause starts from the states where its body may raise an error; a break without a value goes \
to its loop's else clause; and and or on Bools are branches too.</p>\
<p>Some work is still done by helpers written in Lisp, which appear in the rules by name: \
automatic recovery of a value made by a call with sendable arguments, finding a method in a type, substituting type arguments, and \
viewpoints through a capability. None of them reports errors.</p>\
<p>No paper gives the complete, current rules of Pony's type system as ponyc implements \
them. These were pieced together from <em>Deny Capabilities for Safe, Fast Actors</em> \
(Clebsch, Drossopoulou, Blessing and McNeil, 2015), George Steed's <em>A Principled Design \
of Capabilities in Pony</em> (2016), Paul Liétar's idea of following type parameters' \
capabilities symbolically (<em>Formalizing Generics for Pony</em>, 2017) as ponyc implements \
it, and ponyc's own source, checked against ponyc's unit tests. Many of ponyc's rules exist \
only in its code, so where the checker could not follow them with confidence it gives the \
benefit of the doubt: viewpoints other than <code>this-&gt;</code> (S-Arrow) and tuple \
constraints here, and lambda captures elsewhere in the checker. A \
formal statement of the whole of today's type system, kept in step with ponyc, would let \
these rules be completed from a specification instead.</p></div>"
                   (cl-count-if (lambda (j) (get (car j) 'shanks-rules)) shanks-rules-judgments)
                   (apply #'+ (mapcar (lambda (j) (length (get (car j) 'shanks-rules))) shanks-rules-judgments)))
           "The inference rules of a type and capability checker for the Pony programming language: \
capabilities, subtyping, types as written, expressions, locals and assignment, calls, matching, \
lambdas and methods. Each rule is drawn as premises over a line above its conclusion, like the \
typing rules of a programming-languages paper.")))
