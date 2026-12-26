;;; shanks-check.el --- Type checking Pony programs  -*- lexical-binding: t -*-

;; Copyright (C) 2011, 2026 Thomas Munro

;; This file is not part of GNU Emacs.

;;; Commentary:

;; A checker for Pony's static rules, which the interpreter otherwise
;; ignores: types, reference capabilities, partiality, consumed and
;; undefined variables.  It works on the trees that shanks-parser.el
;; makes, using the capabilities the parser records in `shanks-caps'.
;;
;; The checker is written as inference rules, kept in
;; pony-0.78.2.rules and compiled from there (see shanks-rules.el):
;; judgments for capabilities and subtyping, for types as written, and
;; Γ ⊢ e : τ for expressions, with judgments for locals, assignment,
;; calls, matching, lambdas and methods.  Γ, the context (locals, what
;; is known of them, the method being checked), is kept in dynamic
;; variables that rules consult and change through helpers.  Every
;; error is an `expect' premise of some rule, which is how the editor
;; explains it.  `M-x shanks-rules-describe' shows a judgment's rules;
;; tools/rules-page.el writes them all to doc/rules.html.
;;
;; It is checked against ponyc's own unit tests (see
;; tools/extract-ponyc-tests.py and `shanks-check-oracle'), and aims to
;; agree with ponyc where it says anything at all.  Where it does not
;; understand something, it gives up on that expression rather than
;; guess: the type `unknown' is compatible with everything.  So it
;; reports fewer errors than ponyc, but should not report errors that
;; ponyc would not.
;;
;; Types, inside the checker:
;;
;;   (nom NAME ARGS CAP EPH)   NAME a symbol; CAP iso, trn, ref, val,
;;                             box, tag or a set (#read, #send, #share,
;;                             #alias, #any); EPH ^ (ephemeral), ! (alias)
;;                             or nil
;;   (param NAME CAP EPH)      a type parameter
;;   (union T...) (isect T...) (tuple T...)
;;   (arrow LEFT RIGHT)        viewpoint adaptation not yet worked out
;;   (thistype)                `this' in an arrow
;;   (lit int) (lit float)     a number literal, typed by context
;;   (jump)                    an expression that never finishes:
;;                             return, error, break, continue
;;   (unknown)                 something the checker cannot type

;;; Code:

(require 'shanks-match)
(require 'cl-lib)
(require 'subr-x)
(require 'shanks-lexer)
(require 'shanks-parser)
(require 'shanks)          ; shanks-source-files, shanks--find-package
(require 'shanks-rules)

(defvar shanks-partial-marks)
(defvar shanks-lambda-tparams)
(defvar shanks-lambda-bare)
(defvar shanks-check--outer-method)
(defvar shanks-check--this-context)
(defvar shanks-intrinsics)

;;; Γ, the context and the program's parts, as the rules read them
;;
;; Each is a table from a key to the Lisp that reads it, so that the
;; rules' calls with a constant key (all of them) compile to the variable
;; or accessor itself.

(eval-and-compile
  (defconst shanks-check--gamma-parts
    '((env . shanks-check--env) (state . shanks-check--state)
    (unset . shanks-check--unset-fields) (reported . shanks-check--reported-vars)
    (breaks . shanks-check--breaks) (continues . shanks-check--continues)
    (error-states . shanks-check--error-states) (exits . shanks-check--exits)
    (absorbed . shanks-check--absorbed) (loop . shanks-check--loop)
    (loop-env . shanks-check--loop-env) (loop-fields . shanks-check--loop-fields)
    (loop-value-used . shanks-check--loop-value-used)
    (consumed-fields . shanks-check--consumed-fields)
    (assignments . shanks-check--assignments)
    (line . shanks-check--line) (lambda-unset . shanks-check--lambda-unset)
    (outer-env . shanks-check--outer-env) (uses-value . shanks-check--value-used)
    (infer-targs . shanks-check--infer-targs)
    (constraint-mode . shanks-check--constraint-mode) (errors . shanks-check--errors)
    (ctor-receiver . shanks-check--ctor-receiver) (matching . shanks-check--matching)
    (shorthand . shanks-check--shorthand)
    (strict-generics . shanks-check-strict-generics)
    (assignment-consumes . shanks-check--assignment-consumes)
    (try-env . shanks-check--try-env) (in-try . shanks-check--in-try)
    (ifdef-cond . shanks-check--ifdef-cond)
    (ffi-functions . shanks-check--ffi-functions)
    (declared . shanks-check--declared)
    (can-error . shanks-check--can-error)
    (error-count . shanks-check--error-count) (recover . shanks-check--recover)
    (tparams . shanks-check--tparams) (this-context . shanks-check--this-context)
    (tails . shanks-check--tails) (entity . shanks-check--entity)
    (method . shanks-check--method) (result . shanks-check--result)
    (this . shanks-check--this) (this-cap . shanks-check--this-cap)
    (outer-method . shanks-check--outer-method) (file . shanks-check--file)
    (package . shanks-check--package) (expanding . shanks-check--expanding)
      (finding-in . shanks-check--finding-in) (nominal-pending . shanks-check--nominal-pending))
    "The parts of Γ's record that gamma and set-gamma reach, and their variables.")

  (defconst shanks-check--context-parts
    '((entity . shanks-check--entity) (method . shanks-check--method)
      (outer-method . (or shanks-check--outer-method shanks-check--method))
      (this-context . shanks-check--this-context)
      (partial-world . shanks-check--partial-world)
      (this . shanks-check--this) (result . shanks-check--result)
      (recover . shanks-check--recover) (this-cap . shanks-check--this-cap)
      (matching . shanks-check--matching) (ctor-receiver . shanks-check--ctor-receiver)
      (shorthand . shanks-check--shorthand) (explain . shanks-check-explain)
      (loop . shanks-check--loop) (lambda . (and shanks-check--outer-env t))
      (inferring-targs . shanks-check--infer-targs) (value-used . shanks-check--this-value-used)
      (package . shanks-check--package) (file . shanks-check--file) (line . shanks-check--line)
      (target . shanks-check-target-flags) (codegen . shanks-check-codegen))
    "What the context function reads for each key.")

  (defconst shanks-check--method-parts
    '((kind . shanks-method-kind) (name . shanks-method-name) (cap . shanks-method-cap)
      (bare . (lambda (m) (and (shanks-method-bare m) t)))
      (tparams . shanks-method-tparams) (params . shanks-method-params)
      (ret . shanks-method-ret) (partial . shanks-method-partial)
      (guard . shanks-method-guarded) (body . shanks-method-body)
      (annotations . shanks-method-annotations) (entity . shanks-method-entity)
      (line . shanks-method-line))
    "What method-part reads for each part.")

  (defconst shanks-check--entity-parts
    '((kind . shanks-entity-kind) (name . shanks-check--entity-name)
      (tparams . shanks-entity-tparams) (provides . shanks-entity-provides)
      (fields . shanks-entity-fields) (methods . shanks-entity-method-list)
      (specialisations . shanks-entity-specialisations)
      (alias . shanks-entity-alias) (cap . shanks-entity-cap)
      (annotations . shanks-entity-annotations)
      (package . shanks-entity-package) (file . shanks-entity-file)
      (line . shanks-entity-line) (default-ctor . shanks-check--default-ctor))
    "What entity-part reads for each part.")

  (defun shanks-check--part-call (reader x)
    (if (symbolp reader) (list reader x) (list 'funcall reader x))))

(defmacro shanks-check--declare-specials ()
  "Declare the variables that Γ's and the context's parts read."
  `(progn ,@(mapcar (lambda (v) `(defvar ,v))
                    (delete-dups
                     (append (mapcar #'cdr shanks-check--gamma-parts)
                             (let (vs)
                               (dolist (p shanks-check--context-parts vs)
                                 (dolist (s (flatten-tree (cdr p)))
                                   (when (and (symbolp s) (string-prefix-p "shanks-check" (symbol-name s)))
                                     (push s vs))))))))))
(shanks-check--declare-specials)

(defun shanks-check--gamma (key)
  "A part of Γ (see the rules file)."
  (symbol-value (or (cdr (assq key shanks-check--gamma-parts)) (error "No part %s of Γ" key))))

(defun shanks-check--set-gamma (key value)
  "Make VALUE the part KEY of Γ (see the rules file)."
  (set (or (cdr (assq key shanks-check--gamma-parts)) (error "No part %s of Γ" key)) value)
  nil)

(defmacro shanks-check--define-context ()
  `(defun shanks-check--context (key)
     "What the checker is in (see the rules file)."
     (pcase key
       ,@(mapcar (lambda (p) `(',(car p) ,(cdr p))) shanks-check--context-parts)
       (_ (error "No context %s" key)))))
(shanks-check--define-context)

(defun shanks-check--method-part (method part)
  "PART of METHOD as the program writes it (see the rules file)."
  (and method
       (let ((r (or (cdr (assq part shanks-check--method-parts)) (error "No method part %s" part))))
         (funcall r method))))

(defun shanks-check--entity-part (entity part)
  "PART of ENTITY as the program writes it (see the rules file)."
  (and entity
       (let ((r (or (cdr (assq part shanks-check--entity-parts)) (error "No entity part %s" part))))
         (funcall r entity))))

(eval-and-compile
  (defun shanks-check--constant-key (form table)
    "The entry of TABLE for FORM, if it is a quoted key that TABLE has."
    (and (eq (car-safe form) 'quote) (assq (cadr form) table))))

(defmacro shanks-check--with-gamma (bindings &rest body)
  "BODY with the parts of Γ in BINDINGS, ((KEY VALUE)...), given those
values, all evaluated first, and put back afterwards: the rules' with."
  `(let ,(mapcar (lambda (b)
                   (list (or (cdr (assq (car b) shanks-check--gamma-parts))
                             (error "No part %s of Γ" (car b)))
                         (cadr b)))
                 bindings)
     ,@body))

(cl-define-compiler-macro shanks-check--gamma (&whole form key)
  (let ((e (shanks-check--constant-key key shanks-check--gamma-parts)))
    (if e (cdr e) form)))

(cl-define-compiler-macro shanks-check--set-gamma (&whole form key value)
  (let ((e (shanks-check--constant-key key shanks-check--gamma-parts)))
    (if e `(progn (setq ,(cdr e) ,value) nil) form)))

(cl-define-compiler-macro shanks-check--context (&whole form key)
  (let ((e (shanks-check--constant-key key shanks-check--context-parts)))
    (if e (cdr e) form)))

(cl-define-compiler-macro shanks-check--method-part (&whole form method part)
  (let ((e (shanks-check--constant-key part shanks-check--method-parts)))
    (if e (let ((m (make-symbol "m"))) `(let ((,m ,method)) (and ,m ,(shanks-check--part-call (cdr e) m)))) form)))

(cl-define-compiler-macro shanks-check--entity-part (&whole form entity part)
  (let ((e (shanks-check--constant-key part shanks-check--entity-parts)))
    (if e (let ((x (make-symbol "e"))) `(let ((,x ,entity)) (and ,x ,(shanks-check--part-call (cdr e) x)))) form)))

;;; Capabilities

;; The capabilities' deny matrix (`shanks-check-deny'), the members of
;; capability sets (`shanks-check-capability-sets'), and the checker's
;; judgments and rules are in spec/pony-0.78.2/pony-0.78.2.rules, which is their
;; source: this compiles them, with the helpers in this file as the
;; operations they name.
(shanks-rules-include "spec/pony-0.78.2/pony-0.78.2.rules"
  ;; How Shanks names what the file names: the judgment subtype's rules
  ;; become shanks-check--subtype-rules, the operation lookup is
  ;; shanks-check--lookup, the table deny shanks-check-deny...
  :judgment "shanks-check--%s-rules"
  :operation "shanks-check--%s"
  :table "shanks-check-%s"
  :report shanks-check--report
  ;; ... but some judgments are used through a function that adds to
  ;; them (subtype caches its answers), two are written in Lisp, and
  ;; some operations are Shanks's public functions or the accessors of
  ;; its structures.
  :calls ((subtype . shanks-check-subtype-p)
          (safe-to-move . shanks-check-safe-to-move)
          (method-sub . shanks-check--method-sub-anywhere)
          (expr . shanks-check--expr-judged)
          (subcap-generic . shanks-check-subcap)
          (eqtype . shanks-check-eqtype))
  :with shanks-check--with-gamma
  ;; Pure judgments whose answers are worth remembering.
  :cached (short-name tuple-index)
  :value-calls ((expr . shanks-check-expr))
  :operations ((entity . shanks-check-entity)))

(defun shanks-check--subset (a b) (cl-every (lambda (x) (memq x b)) a))

(defun shanks-check-cap-members (cap)
  (if (eq (car-safe cap) 'series)
      (delete-dups (mapcar #'car (shanks-check-series-results cap)))
    (or (cdr (assq cap shanks-check-capability-sets)) (list cap))))

;;; The capability rules
;;
;; Written as inference rules (see shanks-rules.el), on capabilities
;; already normalised by `shanks-check-cap-aliasing'.  M-x
;; shanks-rules-describe shows them typeset.
;;
;; Where these rules come from, and why they are incomplete
;; --------------------------------------------------------
;;
;; No paper gives the complete, current rules of Pony's type system as
;; ponyc implements them.  The rules here were pieced together from:
;;
;;   - "Deny Capabilities for Safe, Fast Actors" (Clebsch, Drossopoulou,
;;     Blessing and McNeil, AGERE 2015): the deny matrix, and from it
;;     subcapabilities, aliasing and sendability;
;;   - "A Principled Design of Capabilities in Pony" (George Steed,
;;     Imperial College, 2016): viewpoint adaptation, safe-to-write and
;;     the extracting viewpoint used for destructive reads;
;;   - "Formalizing Generics for Pony" (Paul Liétar, Imperial College,
;;     2017), by way of ponyc: its idea of following a type parameter's
;;     capability symbolically is what ponyc's "capability series" do,
;;     and the series here follow ponyc's (the thesis itself was not to
;;     hand);
;;   - and, for everything else, ponyc's own C (src/libponyc/type/ and
;;     expr/), checked against ponyc's unit tests with
;;     `shanks-check-oracle'.
;;
;; Since those papers were written, ponyc has gained many rules that
;; exist only in its code: most are fixes for unsoundness found in
;; practice.  So where the code was too intricate to follow with
;; confidence, the checker gives the benefit of the doubt rather than
;; reject good programs, and says so where it does: arrows with no type
;; parameter or `this' to the left (the S-Arrow rules), type parameters
;; constrained by a tuple, and, outside these rules, the soundness of
;; what lambdas and object literals capture.
;;
;; A formal statement of the whole of today's type system, kept in step
;; with ponyc, would let these rules be completed from a specification
;; instead of reverse-engineered from a compiler.

(defun shanks-check--view-cap-1 (left lefteph right righteph)
  (shanks-case (shanks-check--view-cap-rules left lefteph right righteph)
    ((:list c e) (cons c e))))

(defun shanks-check--compatible-caps-1 (a aeph b beph)
  (shanks-check--compatible-caps-rules a aeph b beph))

(defun shanks-check-sendable-cap (cap)
  "Safe to send to another actor (⊢ˢᵉⁿᵈᶜ)."
  (shanks-check--sendable-cap-rules cap))

;;; Capabilities of type parameters

(defvar shanks-check--tparams)
;;
;; A type parameter stands for any type within its constraint, so its
;; capability is any of a set.  What the program does to a value of that
;; type (alias it, consume it, read it through some receiver) is
;; recorded as a series of operations rather than worked out at once,
;; as Liétar proposed in "Formalizing Generics for Pony" and ponyc does
;; with its capability series.  To compare two capabilities, the series
;; is replayed for each capability the parameter could start with.
;;
;; A series is (series START OPS): START the capabilities the parameter
;; may start with, OPS the operations in order, each one of
;;   (alias) (consume) (strip)   changes of ephemerality
;;   (view K KEPH)               the value seen through a K reference
;;   (see R REPH)                an R field seen through the value
;;   (extract ORIGIN)            taken out of an ORIGIN (iso or trn) object
;;   (convert CAP EPH)           given the capability CAP outright

(defun shanks-check-series-p (cap) (eq (car-safe cap) 'series))

(defun shanks-check-series-tracks-eph (cap)
  (memq cap '(iso trn \#send \#any)))

(defun shanks-check--series-step (state op)
  "Apply OP to STATE, (CAP . EPH); nil if it has no result."
  (shanks-case (shanks-check--series-step-rules (car state) (cdr state) op)
    ((:list c e) (cons c e))))

(defun shanks-check-series-results (series)
  "The capabilities, as (CAP . EPH) normalised, that SERIES may end with."
  (let ((results nil))
    (dolist (k (shanks-check--series-starts series))
      (let ((state (cons k nil)))
        (dolist (op (nth 2 series))
          (when state (setq state (shanks-check--series-step state op))))
        (when state
          (cl-pushnew (shanks-check-cap-aliasing (car state) (cdr state)) results :test #'equal))))
    (nreverse results)))

(defun shanks-check--series-results (series) (shanks-check-series-results series))

(defun shanks-check-series-result-for (series k)
  "The capability SERIES ends with when it starts with K, or nil."
  (let ((state (cons k nil)))
    (dolist (op (nth 2 series))
      (when state (setq state (shanks-check--series-step state op))))
    (and state (shanks-check-cap-aliasing (car state) (cdr state)))))

(defun shanks-check-series-add (series op)
  (car (shanks-check--series-add-rules series op)))

(defun shanks-check--series-starts (series)
  "The capabilities SERIES may start with.  Where its type parameter
has been narrowed since (inside an `iftype'), only those it now allows."
  (let* ((start (nth 1 series))
         (name (nth 3 series))
         (now (and name (assq name shanks-check--tparams)
                   (let ((c (cdr (assq name shanks-check--tparams))))
                     (and (eq (car-safe c) 'nom)
                          (shanks-check-cap-members (shanks-check-constraint-cap c)))))))
    (if (and now (shanks-check--subset now start)) now start)))

(defun shanks-check--series-summary (series)
  "A single capability (possibly a set) standing for SERIES, for messages."
  (let ((caps (delete-dups (mapcar #'car (shanks-check-series-results series)))))
    (cond ((null caps) 'tag)
          ((null (cdr caps)) (car caps))
          (t (or (car (cl-find-if (lambda (set) (and (shanks-check--subset caps (cdr set))
                                                     (shanks-check--subset (cdr set) caps)))
                                  shanks-check-capability-sets))
                 '\#any)))))

(defun shanks-check-cap-aliasing (cap eph)
  "CAP and EPH as ponyc normalises them (≐).  Return (CAP . EPH)."
  (let ((r (shanks-check--cap-norm-rules cap eph)))
    (cons (car r) (cadr r))))

(defvar shanks-check--constraint-mode nil
  "Non-nil while checking a type argument against its constraint, where
a capability set means any one of its members.")

(defun shanks-check-subcap (sub subeph super supeph)
  "Can a reference of capability SUB (with ephemerality SUBEPH) be
used where SUPER (SUPEPH) is expected?"
  (cond
   ((and shanks-check--constraint-mode
         (assq super shanks-check-capability-sets))
    (cl-every (lambda (k) (memq k (shanks-check-cap-members super)))
              (shanks-check-cap-members (car (shanks-check-cap-aliasing sub subeph)))))
   (t (shanks-check--subcap sub subeph super supeph))))

(defun shanks-check--subcap-normal (sub subeph super supeph)
  "⊑ on two capabilities; the rules normalise them (≐) themselves."
  (shanks-check--subcap-eph-rules sub subeph super supeph))

(defun shanks-check--subcap (sub subeph super supeph)
  (cond
   ((and (shanks-check-series-p sub) (shanks-check-series-p super))
    ;; Both from the same parameter: whatever it starts as.
    (let ((sub (car (shanks-check-cap-aliasing sub subeph)))
          (super (car (shanks-check-cap-aliasing super supeph))))
      (cl-every (lambda (k)
                  (let ((a (shanks-check-series-result-for sub k))
                        (b (shanks-check-series-result-for super k)))
                    (or (null a) (null b)
                        (shanks-check--subcap-normal (car a) (cdr a) (car b) (cdr b)))))
                (cl-intersection (shanks-check--series-starts sub)
                                 (shanks-check--series-starts super)))))
   ((shanks-check-series-p sub)
    (cl-every (lambda (r) (shanks-check--subcap (car r) (cdr r) super supeph))
              (shanks-check-series-results (car (shanks-check-cap-aliasing sub subeph)))))
   ((shanks-check-series-p super)
    (cl-every (lambda (r) (shanks-check--subcap sub subeph (car r) (cdr r)))
              (shanks-check-series-results (car (shanks-check-cap-aliasing super supeph)))))
   (t (shanks-check--subcap-normal sub subeph super supeph))))

(defun shanks-check-view-cap (left lefteph right righteph)
  "The capability of a RIGHT field seen through a LEFT reference: ponyc's
upper viewpoint.  Return (CAP . EPH), or nil if LEFT cannot see fields."
  (cond
   ((shanks-check-series-p right)
    (cons (shanks-check-series-add (car (shanks-check-cap-aliasing right righteph))
                                   (list 'view left lefteph))
          nil))
   ((shanks-check-series-p left)
    (let ((series (car (shanks-check-cap-aliasing left lefteph))))
      ;; Unless every capability the receiver could have sees the field,
      ;; it can't be seen.
      (and (cl-every (lambda (r) (shanks-check--view-cap-1 (car r) (cdr r) right righteph))
                     (shanks-check-series-results series))
           (cons (shanks-check-series-add series (list 'see right righteph)) nil))))
   (t (shanks-check--view-cap-1 left lefteph right righteph))))

(defun shanks-check-compatible-caps (a aeph b beph)
  "Can one reference have capability A and B at once, as in (A & B)?"
  (cond
   ;; A type parameter: as ponyc, by the set of capabilities it may have
   ;; (assumed to come from the same source), if nothing but aliasing or
   ;; consuming has changed it; otherwise it could be instantiated to fit.
   ((or (shanks-check-series-p a) (shanks-check-series-p b))
    (let ((sa (shanks-check--series-as-set a aeph))
          (sb (shanks-check--series-as-set b beph)))
      (if (and sa sb) (shanks-check--compatible-set-caps (car sa) (cdr sa) (car sb) (cdr sb)) t)))
   (t (shanks-check--compatible-caps-1 a aeph b beph))))


(defconst shanks-check--set-starts
  '(((iso trn ref val box tag) . \#any) ((ref val box) . \#read) ((iso val tag) . \#send)
    ((val tag) . \#share) ((ref val box tag) . \#alias))
  "The capability sets a type parameter may start as.")

(defun shanks-check--series-as-set (cap eph)
  "CAP (EPH) as (CAP . EPH) with a capability set for a type parameter
changed only by aliasing or consuming, or nil if it has been changed
otherwise.  A plain capability is itself."
  (if (not (shanks-check-series-p cap)) (cons cap eph)
    (let ((set (cdr (cl-assoc (nth 1 cap) shanks-check--set-starts
                              :test (lambda (a b) (and (null (cl-set-difference a b))
                                                       (null (cl-set-difference b a))))))))
      (when (and set (cl-every (lambda (op) (memq (car op) '(alias consume))) (nth 2 cap)))
        (let ((e eph))
          (dolist (op (nth 2 cap)) (setq e (if (eq (car op) 'consume) '^ '!)))
          (cons set (or eph e)))))))

(defun shanks-check--compatible-set-caps (a aeph b beph)
  "ponyc's is_cap_compat_cap, which takes capability sets as coming from
the same source, as a value that isn't ephemeral needs."
  (shanks-let (((a . ae) (shanks-check-cap-aliasing a aeph))
              ((b . be) (shanks-check-cap-aliasing b beph)))
    (cond
     ((or (eq ae '^) (eq be '^)) nil)
     ((or (eq a 'tag) (eq b 'tag)) t)
     (t (memq b (cdr (assq a '((\#any \#any \#alias) (iso iso) (trn trn box) (ref ref box)
                               (val val box \#share)
                               (box trn ref val box \#read \#share \#alias)
                               (\#read \#read box) (\#alias \#any \#alias box)
                               (\#send) (\#share val box \#share)))))))))

(defun shanks-check-safe-to-move (into cap direction)
  "Can a value of capability CAP be written into (or, with DIRECTION
`extract', taken out of) an object reached through INTO?"
  (cond
   ((shanks-check-series-p into)
    (cl-every (lambda (k) (shanks-check-safe-to-move k cap direction))
              (shanks-check-cap-members into)))
   ((shanks-check-series-p cap)
    (cl-every (lambda (k) (shanks-check-safe-to-move into k direction))
              (shanks-check-cap-members cap)))
   (t (shanks-check--safe-to-move-rules into cap direction))))

;;; Types

(defconst shanks-check-unknown '(unknown))
(defconst shanks-check-jump '(jump))

(defun shanks-check-unknown-p (type) (eq (car-safe type) 'unknown))
(defconst shanks-check-dontcare '(unknown . dontcare)
  "The value of an assignment to _: unknown, except that a union with
other types leaves it out, as ponyc's does with its don't-care type.")

(defun shanks-check-cap (type)
  (shanks-case type
    ((nom _ _ cap _) cap)
    ((param _ cap _) cap)))

(defun shanks-check-eph (type)
  "TYPE's ephemerality (the rules' judgment eph)."
  (car (shanks-check--eph-rules type)))

(defun shanks-check-with-cap (type cap &optional eph)
  "TYPE with its capability set to CAP (and ephemerality to EPH): the
rules' judgment with-cap."
  (car (shanks-check--with-cap-rules type cap eph)))

(defun shanks-check-with-eph (type eph)
  (shanks-case type
    ((param n (:pred shanks-check-series-p)@c _)
     (list 'param n (shanks-case eph
                      ('^ (shanks-check-series-add c '(consume)))
                      ('! (shanks-check-series-add c '(alias)))
                      (_ (shanks-check-series-add c '(strip))))
           nil))
    ((nom n a c _) (list 'nom n a c eph))
    ((param n c _) (list 'param n c eph))
    (((union isect tuple)@k . ts)
     (cons k (mapcar (lambda (ty) (shanks-check-with-eph ty eph)) ts)))
    (_ type)))

(defun shanks-check-consume-type (type)
  "The type of `consume' of something of TYPE (the judgment consume-type)."
  (car (shanks-check--consume-type-rules type)))

(defun shanks-check-alias (type)
  "The type of a second reference to a value of TYPE (alias-type)."
  (car (shanks-check--alias-type-rules type)))

(defun shanks-check-union (&rest types)
  "The union of TYPES, simplified."
  (let ((members nil))
    (dolist (ty types)
      (shanks-case ty
        ('nil nil)
        ((jump) nil)
        ((union . ts) (dolist (x ts) (unless (member x members) (push x members))))
        (_ (unless (member ty members) (push ty members)))))
    (setq members (nreverse members))
    (when (cdr members) (setq members (or (remove shanks-check-dontcare members) members)))
    (cond ((cl-some #'shanks-check-unknown-p members) shanks-check-unknown)
          ((null members) shanks-check-jump)
          ((null (cdr members)) (car members))
          (t (cons 'union members)))))

(defun shanks-check-type-string (type)
  "TYPE as ponyc would print it."
  (shanks-case type
    ((nom n a c e)
     (when (shanks-check-series-p c) (setq c (shanks-check--series-summary c)))
     (format "%s%s %s%s" n
             (if a (format "[%s]" (mapconcat #'shanks-check-type-string a ", ")) "")
             c (or e "")))
    ((param n c e) (format "%s %s%s" n (if (shanks-check-series-p c) (shanks-check--series-summary c) c)
                               (or e "")))
    ((union . ts) (concat "(" (mapconcat #'shanks-check-type-string ts " | ") ")"))
    ((isect . ts) (concat "(" (mapconcat #'shanks-check-type-string ts " & ") ")"))
    ((tuple . ts) (concat "(" (mapconcat #'shanks-check-type-string ts ", ") ")"))
    ((arrow l r) (format "%s->%s" (shanks-check-type-string l) (shanks-check-type-string r)))
    ((thistype) "this")
    ((lit k) (format "%s literal" k))
    (_ (format "%s" (car-safe type)))))

;;; The program being checked

(defvar shanks-check--entities nil "Map from type name to entity.")
(defconst shanks-check--verify-errors
  '("can't reassign to a let field" "try expression never results in an error"
    "can't assign to an element of a tuple"
    "can't reassign to a consumed identifier in a try expression if there is a partial call involved"
    "has no exportable methods" "a struct cannot have a field with a _final method" "type alias for \\c_api\\ must refer to"
    "can't reassign to a consumed field in an expression if there is a partial call involved"
    "Cannot reference consumed field or a field of the same type after consume or in any function called."
    "Cannot reassign parent object of a consumed field before the field is reassigned."
    "Cannot call functions on traits or interfaces after field consume or in any function called."
    "identity comparison with a new object will always be false"
    "identity comparison between disjoint concrete types"
    "_final cannot create actors or send messages"
    "a _final method" "a primitive _init method" "a struct cannot have a _final method"
    "a primitive with type parameters cannot have"
    "the runtime_override_defaults method of the Main actor" "must be of type RuntimeOptions"
    "the create method of the Main actor" "the create constructor of the Main actor"
    "The Main actor must have a create constructor" "must be of type Env"
    "specialization is unreachable because a previous guard matches all the same types"
    "specialization " "' has an iftype specialization but no default method"
    "Cannot consume a field on the left-hand side of an assignment."
    "field left undefined in constructor" "constructor with undefined fields is here")
  "Errors that ponyc reports in its verify pass, after its expr pass (or
the start of those that name types).")
(defconst shanks-check--refer-only-errors
  '("can't use an undefined variable in an expression"
    "can't use a consumed local or field in an expression"
    "can't consume from an outer scope in a loop condition"
    "must be in a loop" "can't reassign to a let local"
    "let or embed definition more than once"
    "consuming a field is only allowed if it is reassigned in the same expression"
    "You can't consume an expression that isn't local"
    "a then clause that this" "can't consume a let or embed field"
    "the left side is undefined but its value is used" "consume must take"
    "declaration of '" "match must have at least one case"
    "can't apply a capability to a tuple type alias")
  "Errors that only ponyc's passes before expr report: with one of these,
ponyc stops before its expr pass.")

(defvar shanks-check--early-errors)
(defvar shanks-check--refer-errors)

(defun shanks-check--refer-only-error-p (message)
  (cl-some (lambda (m) (string-prefix-p m message)) shanks-check--refer-only-errors))

(defun shanks-check--verify-error-p (message)
  "Whether MESSAGE starts as one of `shanks-check--verify-errors' does,
after the quoted name it may start with."
  (let ((rest (if (string-match "\\`'[^']*" message) (substring message (match-end 0)) message)))
    (cl-some (lambda (m) (or (string-prefix-p m message) (string-prefix-p m rest)))
             shanks-check--verify-errors)))
(defvar shanks-check--errors nil "Errors found, newest first: (FILE LINE MESSAGE).")
(defvar shanks-check--entity nil "The entity being checked.")
(defvar shanks-check--method nil "The method being checked.")
(defvar shanks-check--file nil)
(defvar shanks-check--line nil)
(defvar shanks-check--tparams nil
  "Type parameters in scope: alist from name to constraint (a checker type or nil).")
(defvar shanks-check--tails nil
  "Nodes whose value is the method's result, as (t NODE...), or nil if
they aren't tracked: a local read there is consumed automatically, as
ponyc does.")
(defvar shanks-check--shorthand nil
  "(NAME . TYPE) while checking the initialiser of a local NAME declared
with TYPE, where NAME stands for TYPE (constructor shorthand).")
(defvar shanks-check--infer-targs nil
  "Non-nil where missing type arguments can be inferred, as in a call.")
(defvar shanks-check--sendable-args (make-hash-table :test 'eq :weakness 'key)
  "Constructor calls whose arguments are all sendable, so whose result
can be recovered automatically.")

(defvar shanks-check-builtin-directory)

(defvar shanks-check--partial-world nil
  "Non-nil when some packages (such as builtin) could not be found, so
unknown names are not errors.")

(defvar shanks-check--assumptions nil
  "Subtype questions being answered, to stop recursion: list of (SUB . SUPER).")

(defvar shanks-check--part-failed nil
  "While checking an expression or a method, a cell whose car is non-nil
once a part of it has failed.  ponyc checks no further an expression a
part of which has failed, so its own errors are then left out (but
those that ponyc reports before its expr pass).")

(defun shanks-check-error (fmt &rest args)
  "Report an error at the current place.  ponyc says an assignment's
left side can't be assigned to only once, however many of its targets
can't be: so Shanks, once for a line.  Likewise ponyc stops checking an
assignment's consumed fields at the first that is used."
  (let ((e (list shanks-check--file shanks-check--line (apply #'format fmt args))))
    (unless (or (and (car shanks-check--part-failed) (shanks-check--expr-error-p (nth 2 e)))
                (and (member (nth 2 e) '("left side must be something that can be assigned to"
                                     "Cannot reference consumed field or a field of the same type after consume or in any function called."))
                     (member e shanks-check--errors)))
      (push e shanks-check--errors)))
  nil)

(defun shanks-check--short-name (name)
  "NAME without a package prefix: pkg.Type is Type."
  (let ((s (symbol-name name)))
    (if (string-match "\\.\\([^.]+\\)\\'" s) (intern (match-string 1 s)) name)))

(defvar shanks-check--ffi-functions nil
  "The FFI functions declared so far in the program's check, as code
generation would declare them (Γ's ffi-functions in the rules file).")

(defvar shanks-check-target-flags '("linux" "x86" "lp64" "littleendian")
  "The build flags of the platform the program is checked for, as ifdef
names them: which FFI calls are compiled, and how big C's types are.")

(defvar shanks-check-codegen t
  "Whether to report the errors ponyc's code generation and
reachability give (FFI calls' C types, the compiler's own names, shift
widths, ever-growing instantiations), as well as the type system's.")

(defvar shanks-check--ffi-decls nil
  "Hash table from (PACKAGE . NAME) to the FFI declarations of NAME in
PACKAGE, newest first: (NAME RET PARAM-TYPES VARIADIC PACKAGE LINE
GUARD), as parsed.")

(defvar shanks-check--package-entities nil
  "Hash table from a package to its own types: name to entity.")
(defvar shanks-check--package nil
  "The package whose code is being checked or whose type alias is being
expanded: its own types come first.")

(defvar shanks-check--file-uses nil
  "Hash table from a source file to its package aliases: alist from
the alias (a string) to the package it names.")

(defvar shanks-check--canonical nil
  "Hash table from an entity whose name another package's entity also
has to the symbol that names it in types: printed as its name, but its
own, so that a type made in one package means the same entity in
another.")

(defvar shanks-check--by-canonical nil
  "Hash table from those symbols back to their entities.")

(defun shanks-check--entity-name (entity)
  "The name ENTITY has in types (see `shanks-check--canonical')."
  (or (and shanks-check--canonical (gethash entity shanks-check--canonical))
      (shanks-entity-name entity)))

(defun shanks-check--note-canonical-names ()
  "Give each entity whose name is another package's too a name of its own."
  (let ((by-name (make-hash-table :test 'eq)))
    (maphash (lambda (pkg own)
               (unless (equal pkg "builtin")
                 (maphash (lambda (name e) (push e (gethash name by-name))) own)))
             shanks-check--package-entities)
    (maphash (lambda (name es)
               (when (cdr es)
                 (dolist (e es)
                   (let ((sym (make-symbol (symbol-name name))))
                     (puthash e sym shanks-check--canonical)
                     (puthash sym e shanks-check--by-canonical)))))
             by-name)))

(defun shanks-check-entity (name)
  (let* ((short (shanks-check--short-name name))
         (s (symbol-name name))
         ;; pkg.Type names a type of the package the file calls pkg.
         (qualified (and shanks-check--package-entities shanks-check--file-uses
                         (string-match "\\`\\([^.]+\\)\\.[^.]+\\'" s)
                         (let ((pkg (cdr (assoc (match-string 1 s)
                                                (gethash shanks-check--file shanks-check--file-uses)))))
                           (and pkg (let ((own (gethash pkg shanks-check--package-entities)))
                                      (and own (gethash short own))))))))
    (or (and shanks-check--by-canonical (gethash name shanks-check--by-canonical))
        qualified
        (and shanks-check--package shanks-check--package-entities
             (let ((own (gethash shanks-check--package shanks-check--package-entities)))
               (and own (gethash short own))))
        (gethash short shanks-check--entities)
        ;; An object literal's own type, for this in its methods.
        (and (or (string-prefix-p "$object" s) (string-prefix-p "$lambda" s))
             (gethash name shanks-object-entities)))))

(defun shanks-check-default-cap (entity)
  (or (shanks-entity-cap entity)
      (shanks-case (shanks-entity-kind entity)
        ('actor 'tag)
        ('primitive 'val)
        (_ 'ref))))

(defun shanks-check-constraint-cap (constraint)
  "The capability a type parameter gets from its CONSTRAINT."
  (shanks-case constraint
    ('nil '\#any)
    ((nom _ _ cap _) cap)
    ((param _ cap _) (or cap '\#any))
    ((isect . ts)
     ;; An intersection has the capability its nominal members agree on;
     ;; a type parameter member says nothing more.
     (let ((caps (delete-dups (delq nil (mapcar (lambda (x) (and (eq (car-safe x) 'nom)
                                                                    (shanks-check-constraint-cap x)))
                                                ts)))))
       (cond ((null caps) '\#any)
             ((null (cdr caps)) (car caps))
             (t (cl-reduce (lambda (a b)
                             (let ((common (cl-intersection (shanks-check-cap-members a)
                                                            (shanks-check-cap-members b))))
                               (cond ((null common) 'tag)
                                     ((null (cdr common)) (car common))
                                     ((cl-find-if (lambda (set) (and (shanks-check--subset common (cdr set))
                                                                     (shanks-check--subset (cdr set) common)))
                                                  shanks-check-capability-sets)
                                      (car (cl-find-if (lambda (set) (and (shanks-check--subset common (cdr set))
                                                                          (shanks-check--subset (cdr set) common)))
                                                       shanks-check-capability-sets)))
                                     (t '\#any))))
                           caps)))))
    ((union . ts)
     ;; The capabilities of all members, as a set if they differ.
     (let ((caps (delete-dups (mapcar #'shanks-check-constraint-cap ts))))
       (if (cdr caps) '\#any (car caps))))
    (_ '\#any)))

(defun shanks-check-param-cap (name)
  (let ((c (assq name shanks-check--tparams)))
    (if c (shanks-check-constraint-cap (cdr c)) '\#any)))

(defun shanks-check--param-start (name)
  "The series a reference to type parameter NAME starts with: the
capabilities its constraint allows."
  (let* ((c (cdr (assq name shanks-check--tparams)))
         (cap (shanks-case c
                ((param _ pc _) pc)
                (_ (shanks-check-constraint-cap c)))))
    (list 'series (shanks-check-cap-members cap) nil name)))

(defun shanks-check--param-ref (name)
  "The type of a plain reference to type parameter NAME."
  (list 'param name (shanks-check--param-start name) nil))

(defun shanks-check-cap-of (type)
  "The capability of TYPE, a nominal type or type parameter: the rules'
judgment cap-of."
  (shanks-check--cap-of-rules-value type))

;;; From the parser's types to the checker's

(defun shanks-check--view-arrow (cap type)
  "CAP->TYPE, as far as it can be worked out: through a type parameter it
stays an arrow."
  (shanks-case type
    (((nom param) . _) (shanks-check--view cap nil type))
    (((union isect tuple)@k . ts)
     (cons k (mapcar (lambda (x) (shanks-check--view-arrow cap x)) ts)))
    (_ (list 'arrow (list 'nom 'x nil cap nil) type))))

(defun shanks-check--apply-cap (type cap eph)
  "TYPE written with CAP and EPH after it.  The capability goes to the
members of unions and intersections but not into tuples, and with it the
modifier replaces theirs; where no capability goes, a modifier combines
with what is there: an alias of an ephemeral type is plain."
  (shanks-case type
    (((nom param) . _)
     (if cap
         (shanks-check-with-eph (shanks-check--set-cap type cap) eph)
       (shanks-check--combine-eph type eph)))
    (((union isect)@k . ts)
     (cons k (mapcar (lambda (x) (shanks-check--apply-cap x cap eph)) ts)))
    ((tuple . ts)
     (cons 'tuple (mapcar (lambda (x) (shanks-check--apply-cap x nil eph)) ts)))
    (_ type)))

(defun shanks-check--combine-eph (type eph)
  (shanks-case eph
    ('! (shanks-check-alias type))
    ('^ (shanks-check-consume-type type))
    (_ type)))

(defun shanks-check--set-cap (type cap)
  (shanks-case type
    ;; A capability written on a viewed type parameter (as when an alias
    ;; is box->X) applies under the viewpoint, which is kept.
    ((param n (:pred shanks-check-series-p)@series _)
     (if (cl-some (lambda (op) (eq (car op) 'view)) (nth 2 series))
         (list 'param n (list 'series (nth 1 series)
                              (cons (list 'convert cap nil) (nth 2 series))
                              (nth 3 series))
               nil)
       (list 'param n cap nil)))
    ((nom n a _ e) (list 'nom n a cap e))
    ((param n _ e) (list 'param n cap e))
    (((union isect)@k . ts)
     (cons k (mapcar (lambda (x) (shanks-check--set-cap x cap)) ts)))
    (_ type)))

(defvar shanks-check--expanding nil "Type aliases being expanded, to stop recursion.")

(defun shanks-check-subst (type alist)
  "TYPE with the type parameters in ALIST replaced by their arguments."
  (if (null alist) type
    (shanks-case type
      ((param n (:pred shanks-check-series-p)@series _)
       (let ((arg (cdr (assq n alist))))
         (if (null arg) type (shanks-check--replay-on series arg))))
      ((param n cap eph)
       (let ((arg (cdr (assq n alist))))
         (if (null arg) type
           (let ((arg (if cap (shanks-check-with-cap arg cap) arg)))
             (shanks-case eph
               ('^ (shanks-check-consume-type arg))
               ('! (shanks-check-alias arg))
               (_ arg))))))
      ((nom n a c e) (list 'nom n (mapcar (lambda (x) (shanks-check-subst x alist)) a) c e))
      (((union isect tuple arrow)@k . ts)
       (cons k (mapcar (lambda (x) (shanks-check-subst x alist)) ts)))
      (_ type))))

(defun shanks-check--replay-on (series type)
  "TYPE after the operations of SERIES: a type argument put in place of
the type parameter that SERIES was recorded for."
  (dolist (op (nth 2 series))
    (setq type (shanks-case op
                 ((alias) (shanks-check-alias type))
                 ((consume) (shanks-check-consume-type type))
                 ((strip) (if (eq (shanks-check-eph type) '^) (shanks-check-with-eph type nil) type))
                 ((view k ke) (shanks-check--view k ke type))
                 ((see _ _) type)
                 ((extract origin) (shanks-check--extract-isolated origin type))
                 ((convert to toeph) (shanks-check-with-cap type to toeph)))))
  type)

(defun shanks-check--entity-subst (entity targs)
  "The substitution of TARGS for ENTITY's type parameters."
  (cl-loop for tp in (shanks-entity-tparams entity)
           for i from 0
           collect (cons (car tp) (or (nth i targs)
                                      (and (nth 2 tp) (shanks-check-resolve (nth 2 tp) t))
                                      shanks-check-unknown))))

;;; Looking things up

(defun shanks-check-provides (entity)
  "The types ENTITY provides, resolved in its own scope."
  (let ((shanks-check--tparams (append (mapcar (lambda (tp) (cons (car tp) nil))
                                               (shanks-entity-tparams entity))
                                       shanks-check--tparams)))
    (mapcar (lambda (p) (shanks-check-resolve p t)) (shanks-entity-provides entity))))

(defvar shanks-check--finding-in nil "Type parameters whose constraints a method is being looked for in.")

(defun shanks-check-find-method (type name)
  "The method NAME of TYPE, as (METHOD ENTITY . SUBST), or nil: the
rules' judgment find-method."
  (shanks-check--find-method-rules-value type name))
(defvar shanks-check--default-ctors (make-hash-table :test 'eq :weakness 'key))

(defun shanks-check--default-ctor (entity)
  "The constructor ponyc adds to ENTITY if it has none, and no other
member called create: `new iso create()' for a class or struct, `new
create()' for a primitive or actor."
  (and (memq (shanks-entity-kind entity) '(class struct primitive actor))
       (not (cl-some (lambda (m) (or (eq (shanks-method-kind m) 'new)
                                     (eq (shanks-method-name m) 'create)))
                     (shanks-entity-method-list entity)))
       ;; As ponyc's has_member: a field called create stops it too.
       (not (cl-some (lambda (f) (eq (cadr f) 'create)) (shanks-entity-fields entity)))
       (or (gethash entity shanks-check--default-ctors)
           (puthash entity
                    (make-shanks-method :kind 'new :name 'create :entity entity
                                        :cap (and (memq (shanks-entity-kind entity) '(class struct)) 'iso)
                                        :body '(seq))
                    shanks-check--default-ctors))))

(defun shanks-check--member-names (type seen)
  "Names of the methods that TYPE may have, without duplicates."
  (shanks-case type
    ((nom n _ _ _)
     (let ((e (shanks-check-entity n)))
       (when (and e (not (memq e seen)))
         (delete-dups
          (append (mapcar #'shanks-method-name (shanks-entity-method-list e))
                  (and (shanks-check--default-ctor e) '(create))
                  (cl-loop for p in (shanks-check-provides e)
                           append (shanks-check--member-names p (cons e seen))))))))
    ((param n _ _)
     (let ((c (cdr (assq n shanks-check--tparams))))
       (and c (shanks-check--member-names c seen))))
    ((isect . ts) (delete-dups (cl-loop for x in ts append (shanks-check--member-names x seen))))
    ((union . ts)
     (let ((sets (mapcar (lambda (x) (shanks-check--member-names x seen)) ts)))
       (cl-reduce (lambda (a b) (cl-intersection a b)) sets)))
    ((arrow _ r) (shanks-check--member-names r seen))))

(defun shanks-check-members-of (type entities tparams)
  "What can follow `.' on a value of TYPE: a list of (NAME KIND . INFO).
KIND is method, with INFO as `shanks-check-find-method' gives it, or
field, with INFO (FIELD ENTITY).  ENTITIES and TPARAMS are the program's
types and the type parameters in scope, as the checker had them."
  (let ((shanks-check--entities entities)
        (shanks-check--tparams tparams)
        (result nil))
    (dolist (name (shanks-check--member-names type nil))
      (let ((found (ignore-errors (shanks-check-find-method type name))))
        (when found (push (cons name (cons 'method found)) result))))
    (shanks-case type
      ((nom n _ _ _)
       (let ((e (shanks-check-entity n)))
         (when e
           (dolist (f (shanks-entity-fields e))
             (push (list (nth 1 f) 'field f e) result))))))
    (nreverse result)))

(defun shanks-check-find-field (entity name)
  (cl-find name (shanks-entity-fields entity) :key #'cadr))

(defun shanks-check--method-scope (entity method)
  "Type parameters in scope inside METHOD of ENTITY."
  (append (mapcar (lambda (tp) (cons (car tp) nil)) (shanks-entity-tparams entity))
          (and method (mapcar (lambda (tp) (cons (car tp) nil)) (shanks-method-tparams method)))))

(defun shanks-check--resolve-tparams (entity method)
  "Type parameters of ENTITY and METHOD with their constraints resolved."
  (let ((shanks-check--tparams (append (shanks-check--method-scope entity method)
                                       shanks-check--tparams)))
    (let ((resolved
           (mapcar (lambda (tp)
                     (cons (car tp) (and (nth 1 tp) (shanks-check-resolve (nth 1 tp) t))))
                   (append (shanks-entity-tparams entity)
                           (and method (shanks-method-tparams method))))))
      ;; Constraints may refer to each other, so resolve them again in
      ;; a scope that knows them all.
      (let ((shanks-check--tparams (append resolved shanks-check--tparams)))
        (mapcar (lambda (tp)
                  (cons (car tp) (and (nth 1 tp) (shanks-check-resolve (nth 1 tp) t))))
                (append (shanks-entity-tparams entity)
                        (and method (shanks-method-tparams method))))))))

;;; Subtyping


(defun shanks-check-eqtype (a b)
  (or (equal a b)
      (shanks-check-unknown-p a) (shanks-check-unknown-p b)
      (and (shanks-check-subtype-p a b) (shanks-check-subtype-p b a))))

(defvar shanks-check-strict-generics nil
  "Non-nil to report subtype failures that involve the generic types the
checker does not yet follow: type parameters whose constraint is a union,
intersection or tuple, and `this->' viewpoints.  By default it gives
those the benefit of the doubt.  (Capability sets, modifiers and other
viewpoints on type parameters are followed exactly, with series.)")

(defun shanks-check--mentions-param-p (type)
  "Does TYPE mention a type parameter or a viewpoint anywhere?"
  (shanks-check--mentions-param-rules type))

(defun shanks-check--has-param-p (type)
  "Does TYPE involve a type parameter of the kinds the checker does not
yet follow ponyc through: one with a capability set, a modifier or a
compound constraint, or a viewpoint?"
  (shanks-case type
    ((param n _ _)
     ;; Capability sets and modifiers are followed with series; a
     ;; constraint made of several types is not yet.
     (let ((c (cdr (assq n shanks-check--tparams))))
       (memq (car-safe c) '(tuple arrow))))
    ;; this->T is worked out for each receiver (S-This), and other
    ;; arrows as ponyc models them (S-Split, S-Reduce): only their parts
    ;; can involve what isn't followed.
    ((arrow (thistype) r) (shanks-check--has-param-p r))
    ((arrow l r) (or (shanks-check--has-param-p l) (shanks-check--has-param-p r)))
    ((eph-val l) (shanks-check--has-param-p l))
    ((nom _ args _ _) (cl-some #'shanks-check--has-param-p args))
    (((union isect tuple) . ts) (cl-some #'shanks-check--has-param-p ts))
    (_ nil)))

(defvar shanks-check--nominal-pending nil
  "The nominal subtype checks under way, innermost first: each (SUB . SUPER).")

(defun shanks-check-subtype-p (sub super)
  "Is SUB a subtype of SUPER?"
  (or (shanks-check--subtype-rules sub super)
      (and (not shanks-check-strict-generics)
           (or (shanks-check--has-param-p sub) (shanks-check--has-param-p super)))))

;;; Subtyping, as inference rules
;;
;; Types are (nom NAME ARGS κ ε), (param NAME κ ε), (union . TS),
;; (isect . TS), (tuple . TS), (arrow LEFT RIGHT), (thistype),
;; (lit KIND) for an untyped literal, (jump) for an expression that
;; doesn't finish, and (unknown) where the checker doesn't know.

(defun shanks-check--show-cap (show c e)
  (concat (if (eq c '_) "" (funcall show c))
          (if (memq e '(_ nil)) "" (funcall show e))))

(shanks-rules-set-notation 'nom
  (lambda (p show)
    (shanks-let (((_ n a c e) (if (and (proper-list-p p) (= (length p) 5)) p '(nom N _ _ _))))
      (concat (funcall show n)
              (if (eq a '_) "" (format "[%s]" (funcall show a)))
              (let ((cap (shanks-check--show-cap show c e)))
                (if (string-empty-p cap) "" (concat " " cap)))))))
(shanks-rules-set-notation 'param
  (lambda (p show)
    (shanks-let (((_ n c e) (if (and (proper-list-p p) (= (length p) 4)) p '(param P _ _))))
      (let ((cap (shanks-check--show-cap show c e)))
        (concat (funcall show n) (if (string-empty-p cap) "" (concat " " cap)))))))
(shanks-rules-set-notation 'union (lambda (p show) (concat "⋁" (funcall show (cdr p)))))
(shanks-rules-set-notation 'isect (lambda (p show) (concat "⋀" (funcall show (cdr p)))))
(shanks-rules-set-notation 'tuple (lambda (p show) (concat "∏" (funcall show (cdr p)))))
(shanks-rules-set-notation 'lit (lambda (p show) (concat "lit " (funcall show (cadr p)))))
(shanks-rules-set-notation 'unknown (lambda (_p _show) "?"))
(shanks-rules-set-notation 'jump (lambda (_p _show) "⊥"))
(shanks-rules-set-notation 'arrow (lambda (_p _show) "_→_"))
(shanks-rules-set-notation 'thistype (lambda (_p _show) "this"))





(defvar shanks-check--this-cap nil
  "Inside a method's body, its receiver's capability: what `this' is in this->T.")
(defun shanks-check--method-sub-anywhere (m m2)
  "Method subtyping, for any receiver: this->T in signatures is generic."
  (let ((shanks-check--this-cap nil)) (shanks-check--method-sub-rules m m2)))
(defun shanks-check--this-viewed (type cap)
  "TYPE with each this->T in it seen as through CAP, the receiver's."
  (cond ((shanks-check--this-arrow-p type)
         (shanks-check--view cap nil (shanks-check--this-viewed (nth 2 type) cap)))
        ((memq (car-safe type) '(union isect tuple))
         (cons (car type) (mapcar (lambda (x) (shanks-check--this-viewed x cap)) (cdr type))))
        (t type)))
(defun shanks-check--viewed-series-p (cap)
  (and (shanks-check-series-p cap) (null (shanks-check--series-as-set cap nil)) t))




(defun shanks-check--this-arrow-p (type)
  (and (eq (car-safe type) 'arrow) (equal (nth 1 type) '(thistype))))

(defvar shanks-check--matching nil
  "Non-nil while asking whether a match could succeed, where Shanks gives
a type marked \\nosupertype\\ the benefit of the doubt.")


(defun shanks-check--empty-interface-p (name)
  (let ((e (shanks-check-entity name)))
    (and e (eq (shanks-entity-kind e) 'interface)
         (null (shanks-entity-method-list e)))))


(defun shanks-check--sets-as-series (type name)
  "TYPE with each capability set in it a series for type parameter NAME,
so that operations on it are followed for each capability in the set."
  (shanks-case type
    ((nom n a c e)
     (if (assq c shanks-check-capability-sets)
         (list 'nom n a (list 'series (shanks-check-cap-members c) nil name) e)
       type))
    (((union isect)@k . ts)
     (cons k (mapcar (lambda (x) (shanks-check--sets-as-series x name)) ts)))
    (_ type)))

(defun shanks-check-structural-p (sub super)
  "Does SUB have every method that the interface SUPER has, compatibly?"
  (cl-every (lambda (entry) (shanks-check--has-method-rules sub entry))
            (car (shanks-check--all-methods-rules super))))

(defun shanks-check-method-sub-p (sm se ssubst pm pe psubst)
  "Is method SM (of entity SE) a compatible implementation of PM (of PE)?"
  (shanks-check--method-sub-anywhere (cons sm (cons se ssubst)) (cons pm (cons pe psubst))))

(defun shanks-check-receiver-cap (method entity)
  (or (shanks-method-cap method)
      (shanks-case (shanks-method-kind method)
        ('fun 'box)
        ('be 'ref)
        ('new (shanks-case (shanks-entity-kind entity)
                ('actor 'tag)
                ('primitive 'val)
                (_ 'ref))))))

(defun shanks-check-signature (method entity subst)
  "The parameter types and result type of METHOD, as (PARAMS . RESULT)."
  (let ((shanks-check--tparams (append (shanks-check--resolve-tparams entity method)
                                       shanks-check--tparams)))
    (cons (mapcar (lambda (p) (shanks-check-subst (shanks-check-resolve (nth 1 p) t) subst))
                  (shanks-method-params method))
          (shanks-check-subst (shanks-check-result-type method entity) subst))))

(defun shanks-check-result-type (method entity)
  "The type a call of METHOD gives, in METHOD's own scope."
  (shanks-case (shanks-method-kind method)
    ('new (list 'nom (shanks-check--entity-name entity)
                (mapcar (lambda (tp) (shanks-check--param-ref (car tp))) (shanks-entity-tparams entity))
                (shanks-check-receiver-cap method entity) '^))
    ('be (shanks-check-none))
    (_ (if (shanks-method-ret method)
           (shanks-check-resolve (shanks-method-ret method) t)
         (shanks-check-none)))))

(defun shanks-check-none ()
  (if (shanks-check-entity 'None) '(nom None nil val nil) shanks-check-unknown))

(defun shanks-check-bool ()
  (if (shanks-check-entity 'Bool) '(nom Bool nil val nil) shanks-check-unknown))

;;; Scope and flow

(cl-defstruct (shanks-check-var (:constructor shanks-check-var-create))
  name type kind        ; kind: let, var, param, field-like
  recover               ; the recover depth it was defined at
  line)                 ; where it was declared

(defvar shanks-check--env nil "Variables in scope, innermost first.")
(defvar shanks-check--state nil
  "Flow facts for variables: alist from var to (DEFINED . CONSUMED),
newest first, shared with outer branches until changed.")
(defvar shanks-check--recover 0 "How many recover expressions we are inside.")
(defvar shanks-check--can-error nil "Non-nil once an error may be raised here.")
(defvar shanks-check--loop nil "Non-nil inside a loop body.")
(defvar shanks-check--this nil "The type of `this'.")
(defvar shanks-check--result nil "The result type of the method, for `return'.")
(defvar shanks-check--lambda-unset nil
  "While checking a lambda made in a constructor: the fields of this not
yet given a value where it was made, which it can't capture.")
(defvar shanks-check--unset-fields nil
  "In a constructor, the fields not yet defined.")
(defvar shanks-check--try nil "Non-nil inside the body of a try.")
(defvar shanks-check--breaks nil "Flow states at the `break's of the innermost loop.")
(defvar shanks-check--continues nil "Flow states at the `continue's of the innermost loop.")
(defvar shanks-check--exits nil
  "The jumps out of the method's scopes so far: (STATE ENV TARGET-ENV),
where TARGET-ENV is Γ's locals where the jump lands.")
(defvar shanks-check--loop-env nil "Γ's locals where the innermost loop began.")
(defvar shanks-check--try-env nil "Γ's locals where the innermost try's body began.")
(defvar shanks-check--in-try nil
  "Whether a try (its body, else or then clause) encloses the code being checked.")
(defvar shanks-check--ifdef-cond nil
  "The condition under which the code being checked is compiled, from the
ifdefs around it, or nil.")
(defvar shanks-check--declared nil
  "In a lambda, the names its body mentions in an inner scope.")
(defvar shanks-check--reported-vars nil "Locals already reported as not always assigned.")
(defvar shanks-check--absorbed nil
  "Flow states at breaks and continues in a repeat's condition that its
body never reaches.")
(defvar shanks-check--error-states nil
  "Flow states where the body of the innermost try may raise an error.")

(defun shanks-check--lookup (name)
  (cl-find name shanks-check--env :key #'shanks-check-var-name))

(defun shanks-check--facts (var)
  (or (cdr (assq var shanks-check--state)) (cons t nil)))

(defun shanks-check--set-facts (var defined consumed)
  (push (cons var (cons defined consumed)) shanks-check--state))

;;; Expressions

(defvar shanks-check-debug nil "Non-nil to stop at internal errors in the checker.")
(define-error 'shanks-check-give-up "The checker cannot type this")

(defun shanks-check--line-of (node)
  (or (gethash node shanks-statement-lines)
      (gethash node shanks-node-lines)))

(defvar shanks-check--value-used t
  "Whether the value of the expression being checked is used: `_' may
only be read where it is not.")

(defvar shanks-check--this-value-used t
  "Whether the value of the node being checked is used.")

(defvar shanks-check--loop-value-used t
  "Whether the value of the innermost loop is used: a break's value is
its value.")

(defconst shanks-check--passing-value
  '(seq if ifdef iftype while repeat for match try recover break with)
  "Expressions whose value is the value of a part of them.")

(defvar shanks-check-node-types nil
  "When a hash table, the checker records in it the type of each
expression node it checks.  The editing support uses this.")

(defvar shanks-check-node-envs nil
  "Alongside `shanks-check-node-types': each node's type parameters in
scope, as `shanks-check--tparams' was, so that its type can be
understood later.")

(defvar shanks-check-last-entities nil
  "While `shanks-check-node-types' is recorded: the program's types, as
the last check found them, for looking up their members later.")

(defvar shanks-check-node-targets nil
  "When a hash table, the checker records in it the method each call
node calls, as `shanks-check-find-method' gives it: (METHOD ENTITY . SUBST).")

(defvar shanks-check-error-traces nil
  "When a hash table, the checker records in it, for each subtyping
error, a trace of the rules it tried (see `shanks-rules-trace').  The
key is the error's (LINE MESSAGE) list, as `shanks-check-buffer-program'
returns it.")

(defun shanks-check-expr (node &optional expect)
  "Check NODE and return its type.  EXPECT is the type wanted, if known,
which is how number literals get their types."
  (let* ((before shanks-check--errors)
         (type (let ((shanks-check--part-failed (list nil)))
                 (shanks-check--expr-at node expect))))
    (when (and shanks-check-node-types (consp node))
      (puthash node type shanks-check-node-types)
      (puthash node shanks-check--tparams shanks-check-node-envs))
    (when (cl-loop for es on shanks-check--errors until (eq es before)
                   ;; A verify pass error is ponyc's after its expr
                   ;; pass, which it doesn't stop.
                   thereis (and (shanks-check--expr-error-p (nth 2 (car es)))
                                (not (shanks-check--verify-error-p (nth 2 (car es))))
                                ;; Nor does a method named without a
                                ;; call stop it: ponyc gives it a type.
                                (not (equal (nth 2 (car es))
                                            "can't reference a method without calling it"))))
      (when shanks-check--part-failed (setcar shanks-check--part-failed t)))
    type))
(defun shanks-check--expr-error-p (message)
  (not (shanks-check--errors-matching (list (list nil nil message))
                                      (append shanks-check--early-errors shanks-check--refer-errors))))

(defun shanks-check--expr-at (node expect)
  (let ((shanks-check--line (or (and (consp node) (shanks-check--line-of node))
                                shanks-check--line))
        ;; Control expressions pass on whether their value is used;
        ;; anything else uses the values of its parts.
        (shanks-check--this-value-used shanks-check--value-used)
        (shanks-check--value-used
         (cond ((eq (car-safe node) 'break) shanks-check--loop-value-used)
               ((memq (car-safe node) shanks-check--passing-value) shanks-check--value-used)
               (t t))))
    (condition-case err
        (shanks-check--expr node expect)
      (shanks-check-give-up shanks-check-unknown)
      ((debug error) (if shanks-check-debug (signal (car err) (cdr err)) shanks-check-unknown)))))



;;; Locals, as inference rules
;;
;; Reading, defining and consuming locals, and the checks at the end of
;; a scope or a loop.  What Γ knows of a local v is its type, its kind
;; (let, var, param), whether it is defined and whether it is consumed
;; on the path the checker is following.

(defun shanks-check--defined-p (var) (car (shanks-check--facts var)))
(defun shanks-check--consumed-p (var) (cdr (shanks-check--facts var)))
(defun shanks-check--own-field (name)
  (and shanks-check--entity (shanks-check-find-field shanks-check--entity name)))
(defun shanks-check--bind (name type kind defined)
  "Add a local NAME to Γ, and return it."
  (let ((var (shanks-check-var-create :name name :type type :kind kind
                                      :recover shanks-check--recover
                                      :line shanks-check--line)))
    (push var shanks-check--env)
    (shanks-check--set-facts var defined nil)
    var))
(defun shanks-check--declared-since (outer)
  "The locals declared in Γ since it was OUTER, newest first (Γ's locals
only grow, from OUTER, until restored)."
  (cl-loop for v in (shanks-check--since shanks-check--env (length outer))
           when (memq (shanks-check-var-kind v) '(let var)) collect v))


;;; Consuming fields, as inference rules
;;
;; A field can be consumed only to be given a new value in the same
;; assignment: `f = g(consume f)'.  Until then, nothing in the
;; assignment (or in the methods it calls) may use the field, reassign
;; what holds it, or raise an error, which would leave the object
;; without the field.  ponyc checks these over the assignment's syntax
;; (pass/verify.c); so do these rules.

(defvar shanks-check--assignments nil
  "The assignments being checked, innermost first: each (LHS RHS).")
(defvar shanks-check--assignment-consumes nil
  "The field paths consumed in the innermost assignment being checked.")
(defvar shanks-check--error-count 0 "Possible errors noted so far.")
(defvar shanks-check--consumed-fields nil
  "The field paths consumed in the assignments being checked and not yet
given their new value: reading one is reading a consumed field.")

(defvar shanks-check--ctor-receiver nil
  "The receiver of a constructor call being checked, which isn't read.")

(defun shanks-check--consumed-field-p (e)
  "Whether E reads a field that has been consumed (see
`shanks-check--consumed-fields')."
  (and shanks-check--consumed-fields
       (not (equal e shanks-check--ctor-receiver))
       (let ((p (shanks-check--field-path e)))
         (and p (let ((root (shanks-check--path-root p)))
                  (cl-some (lambda (c) (and (equal (car c) p) (eq (cdr c) root)
                                            ;; on this path
                                            (cddr (assq (shanks-check--path-key c)
                                                        shanks-check--state))))
                           shanks-check--consumed-fields))
              t))))

(defvar shanks-check--loop-fields nil
  "`shanks-check--consumed-fields' where the innermost loop began.")
(defvar shanks-check--path-keys (make-hash-table :test 'equal)
  "For each consumed field path and its root, the pseudo-local that
stands for it in Γ's flow facts.")

(defun shanks-check--path-key (entry)
  "The pseudo-local for ENTRY, (PATH . ROOT), in the flow facts."
  (or (gethash entry shanks-check--path-keys)
      (puthash entry (shanks-check-var-create :name (intern (shanks-check--path-name (car entry)))
                                              :kind 'field-path)
               shanks-check--path-keys)))



(defun shanks-check--path-name (path)
  "PATH as ponyc names it: x.f, or f for a field of this."
  (mapconcat #'symbol-name (if (eq (car path) 'this) (cdr path) path) "."))


(defun shanks-check--path-root (path)
  "What the root of PATH names: this, or the local (an inner one of the
same name is another root)."
  (if (eq (car path) 'this) 'this (shanks-check--lookup (car path))))

(defun shanks-check--ctor-receiver-p (r x)
  "Whether R, a local or a field of this, is used only to call its
type's constructor X, so isn't read (`let a: T = a.create()')."
  (and x
       (shanks-case r
         ((ref v)
          (let* ((var (shanks-check--lookup v))
                 (field (and (not var) (shanks-check--own-field v)))
                 (type (cond (var (shanks-check-var-type var))
                             (field (shanks-check--field-read '(this) v)))))
            (while (eq (car-safe type) 'arrow) (setq type (nth 2 type)))
            ;; With its type unknown, give it the benefit of the doubt.
            (and (or (shanks-check-unknown-p type) (shanks-check--constructor-of type x)) t)))
         ((dot (this) f _) (shanks-check--ctor-receiver-p (list 'ref f) x)))))


(defun shanks-check--receiver-consumed (r x)
  "Whether the receiver R of a call of X reads a consumed local or field.
ponyc evaluates a call's arguments before its receiver, so this is asked
again after the arguments."
  (and (not (shanks-check--ctor-receiver-p r x))
       (shanks-case r
         ((ref v) (let ((var (shanks-check--lookup v)))
                    (if var (shanks-check--consumed-p var) (shanks-check--consumed-field-p r))))
         ((dot inner _ _) (or (shanks-check--consumed-field-p r)
                              (shanks-check--receiver-consumed inner nil)))
         ((seq e) (shanks-check--receiver-consumed e x)))))

(defun shanks-check--field-path (e)
  "E as a path to a field, (ROOT NAME...) with ROOT this or a local's
name, if it is one: f, this.f, x.f, this.f.g..."
  (shanks-case e
    ((ref x) (and (not (shanks-check--lookup x)) (shanks-check--own-field x) (list 'this x)))
    ((dot inner x _) (let ((p (shanks-check--local-path inner))) (and p (append p (list x)))))))

(defun shanks-check--local-path (e)
  "Like `shanks-check--field-path', but a local, or this, counts too."
  (shanks-case e
    ((ref x) (if (shanks-check--lookup x) (list x) (shanks-check--field-path e)))
    ((this) (list 'this))
    (_ (shanks-check--field-path e))))

(defun shanks-check--field-kind (path)
  "The kind (var, let or embed) of the field PATH names, if it is one of
this object's own."
  (and (eq (car path) 'this) (= (length path) 2)
       (car (shanks-check--own-field (cadr path)))))

(defun shanks-check--other-field-kind (path)
  "The kind (var, let or embed) of the field PATH names, if it is a field
of another object than this one."
  (and path (not (and (eq (car path) 'this) (= (length path) 2)))
       (let* ((owner (shanks-check--path-owner path))
              (e (and owner (shanks-check-entity owner)))
              (f (and e (shanks-check-find-field e (car (last path))))))
         (car f))))



(defun shanks-check--targets (lhs)
  "The paths that the left side LHS of an assignment assigns."
  (shanks-case lhs
    ((tuple . ts) (apply #'append (mapcar #'shanks-check--targets ts)))
    ((seq x) (shanks-check--targets x))
    (_ (let ((p (shanks-check--local-path lhs))) (and p (list p))))))



(defun shanks-check--node-paths (node pred)
  "The nodes in NODE for which PRED holds, outermost first."
  (let ((found nil))
    (cl-labels ((walk (n) (when (consp n)
                            (when (funcall pred n) (push n found))
                            (mapc #'walk (if (proper-list-p n) n (list (car n) (cdr n)))))))
      (walk node))
    (nreverse found)))

(defun shanks-check--entity-name-of (type)
  "The name of the entity TYPE (a type or a type as written) is of, if any."
  (shanks-case type
    ((nom n . _) n)
    ((arrow _ r) (shanks-check--entity-name-of r))))

(defun shanks-check--field-type-name (entity-name field)
  (let* ((e (and entity-name (shanks-check-entity entity-name)))
         (f (and e (shanks-check-find-field e field))))
    (and f (shanks-check--entity-name-of (nth 2 f)))))

(defun shanks-check--receiver-entity (e)
  "The name of the entity the expression E is an object of, if known."
  (shanks-case e
    ((this) (and shanks-check--entity (shanks-check--entity-name shanks-check--entity)))
    ((ref y) (let ((v (shanks-check--lookup y)))
               (if v (shanks-check--entity-name-of (shanks-check-var-type v))
                 (shanks-check--field-type-name
                  (and shanks-check--entity (shanks-check--entity-name shanks-check--entity)) y))))
    ((typeref type) (shanks-check--entity-name-of type))
    ((dot r f _) (shanks-check--field-type-name (shanks-check--receiver-entity r) f))))

(defun shanks-check--path-owner (path)
  "The name of the entity whose field PATH's last step reads."
  (let ((owner (if (eq (car path) 'this)
                   (and shanks-check--entity (shanks-check--entity-name shanks-check--entity))
                 (let ((v (shanks-check--lookup (car path))))
                   (and v (shanks-check--entity-name-of (shanks-check-var-type v)))))))
    (dolist (f (butlast (cdr path)) owner)
      (setq owner (shanks-check--field-type-name owner f)))))

(defun shanks-check--ctor-p (entity-name method)
  (let* ((e (and entity-name (shanks-check-entity entity-name)))
         (m (and e (gethash method (shanks-entity-methods e)))))
    (and m (eq (shanks-method-kind m) 'new))))


(defun shanks-check--receiver-entities (r)
  "The names of the entities the receiver R may be an object of: one, or
each of a union's members."
  (or (let* ((e (shanks-check--receiver-entity r)) (en (and e (shanks-check-entity e))))
        (and en (not (eq (shanks-entity-kind en) 'type)) (list e)))
      (let ((type (shanks-case r
                    ((ref y) (let ((v (shanks-check--lookup y)))
                               (if v (shanks-check-var-type v)
                                 (let ((f (shanks-check--own-field y)))
                                   (and f (ignore-errors (shanks-check-resolve (nth 2 f)))))))))))
        (let (names)
          (cl-labels ((concrete (ty) (and (eq (car-safe ty) 'nom)
                                          (let ((e (shanks-check-entity (nth 1 ty))))
                                            (and e (not (memq (shanks-entity-kind e) '(trait interface)))))))
                      (walk (ty) (shanks-case ty
                                   ((union . ts) (mapc #'walk ts))
                                   ;; An intersection with a concrete member
                                   ;; is an object of that.
                                   ((isect . ts) (mapc #'walk (or (cl-remove-if-not #'concrete ts) ts)))
                                   ((arrow _ x) (walk x))
                                   ((nom n . _) (push n names)))))
            (walk type))
          (nreverse names)))))

(defun shanks-check--called-bodies (node)
  "The bodies of the methods of this object that NODE calls, by name or
on `this', and those they call in turn."
  (let ((seen nil) (bodies nil))
    (cl-labels ((walk (n)
                  (when (consp n)
                    (when (eq (car n) 'call)
                      (let* ((mname (shanks-case (nth 1 n) ((ref m) m) ((dot (this) m _) m)))
                             (m (and mname (not (memq mname seen)) shanks-check--entity
                                     (gethash mname (shanks-entity-methods shanks-check--entity)))))
                        (when (and m (shanks-method-body m))
                          (push mname seen)
                          (push (shanks-method-body m) bodies)
                          (walk (shanks-method-body m)))))
                    (unless (memq (car n) '(lambda object))
                      (mapc #'walk (shanks-check--children n))))))
      (walk node))
    bodies))






(defun shanks-check--define (name type kind defined)
  (car (shanks-check--define-rules name type kind defined)))

(defun shanks-check--end-scope (outer)
  "Report locals declared since OUTER that some path leaves unassigned."
  (let ((shanks-check--line shanks-check--line))
    (shanks-check--end-scope-rules outer)))

(defun shanks-check--current-facts (state)
  "The facts in STATE that hold now: the first about each local."
  (let ((seen nil))
    (cl-remove-if (lambda (f) (prog1 (memq (car f) seen) (push (car f) seen))) state)))



(defun shanks-check--loop-consumes (before after)
  "Report variables the loop body consumes without redefining."
  (shanks-check--loop-consumes-rules before (list after)))

;;; Binding and assignment, as inference rules

(defvar shanks-check-explain)


(defun shanks-check--bind-check (expr target message)
  "Check EXPR, whose value is bound to something of TARGET type."
  (car (shanks-check--bind-check-rules expr target message)))

(defun shanks-check--note-node-type (node type)
  (when shanks-check-node-types
    (puthash node type shanks-check-node-types)
    (puthash node shanks-check--tparams shanks-check-node-envs)))
(defun shanks-check--field-entity (type) (and (eq (car-safe type) 'nom) (shanks-check-entity (nth 1 type))))

(defun shanks-check--assign-field (recv name rhs)
  (car (shanks-check--assign-field-rules recv name rhs)))



(defun shanks-check--destructure (pattern type)
  "Define or assign the variables in the tuple PATTERN from TYPE."
  (shanks-check--destructure-rules pattern type))


;;; Calls and field reads, as inference rules
;;
;; As elsewhere, a rule decides before it acts: anything with an effect
;; on Γ (checking an expression, resolving a type, which may report an
;; error) comes after the premises that choose the rule, or before a
;; sub-judgment that then chooses on what it found.

(defun shanks-check--constructor-of (type name)
  "The constructor NAME of TYPE, as `shanks-check-find-method' finds it."
  (let ((found (and (eq (car-safe type) 'nom) (shanks-check-find-method type name))))
    (and found (eq (shanks-method-kind (car found)) 'new) found)))
(defun shanks-check--note-target (node found)
  (when shanks-check-node-targets (puthash node found shanks-check-node-targets)))
(defun shanks-check--method-kind (method) (shanks-method-kind method))
(defun shanks-check--method-partial (method) (shanks-method-partial method))


(defun shanks-check--field-read (recv name)
  (car (shanks-check--field-read-rules recv name)))

;;; Sequences, returns, literals, operators, lambdas and captures


(defun shanks-check--seq (exprs expect)
  (let ((shanks-check--line shanks-check--line))
    (car (shanks-check--seq-rules exprs expect))))

(defun shanks-check--comparison-p (op) (memq op '(== != < <= > >= ==~ !=~ <~ <=~ >~ >=~)))
(defun shanks-check--logical-p (op) (memq op '(and or xor)))


(defvar shanks-check--outer-env nil
  "While checking a lambda: the locals in scope outside it.")


(defun shanks-check--as-tag (type) (shanks-check-with-cap type 'tag))

(defun shanks-check--cap-pairs (cap eph)
  "The capabilities, as normalised (CAP . EPH) pairs, a CAP (possibly a
set or a series) with EPH stands for."
  (if (shanks-check-series-p cap)
      (shanks-check-series-results cap)
    (delete-dups (mapcar (lambda (k) (shanks-check-cap-aliasing k eph))
                         (shanks-check-cap-members cap)))))

(defun shanks-check--possible-caps (type)
  "The capabilities, as (CAP . EPH) pairs, a value of TYPE may have.
`this' may be ref, val or box; an arrow's left side only counts where
it can read its right side, and adapts it by ▷ as written, so iso^ ▷ ref
is iso^.  (The rules' possible-caps also reads an ephemeral iso or trn
as val on the left of an arrow ponyc would flag ARROW_EPH_VAL.)"
  (shanks-case type
    ((thistype) (list (cons 'ref nil) (cons 'val nil) (cons 'box nil)))
    ((nom _ _ cap eph) (shanks-check--cap-pairs cap eph))
    ((param _ _ eph) (shanks-check--cap-pairs (shanks-check-cap-of type) eph))
    ((arrow l r)
     (let ((result nil))
       (dolist (lc (shanks-check--possible-caps l))
         (unless (eq (car lc) 'tag)
           (dolist (rc (shanks-check--possible-caps r))
             (shanks-case (shanks-check--view-cap-rules (car lc) (cdr lc) (car rc) (cdr rc))
               ((:list k e) (cl-pushnew (shanks-check-cap-aliasing k e) result :test #'equal))))))
       (nreverse result)))
    (((union isect) . ts) (delete-dups (apply #'append (mapcar #'shanks-check--possible-caps ts))))
    (_ nil)))

(defun shanks-check--ends-in-view-p (cap)
  "Whether series CAP was last changed by viewpoint adaptation."
  (and (shanks-check-series-p cap)
       (let ((in-view nil))
         (dolist (op (nth 2 cap) in-view)
           (pcase (car-safe op)
             ((or 'see 'view) (setq in-view t))
             ('convert (setq in-view nil)))))))



(defun shanks-check--unknown-bound-p (type)
  "Whether TYPE is a type parameter whose constraint couldn't be worked
out (as without the builtin package): then its capabilities aren't known."
  (and (eq (car-safe type) 'param)
       (let ((c (assq (nth 1 type) shanks-check--tparams)))
         (and c (shanks-check--mentions-unknown-p (cdr c))))))

(defun shanks-check--mentions-unknown-p (type)
  (cond ((shanks-check-unknown-p type) t)
        ((consp type) (or (shanks-check--mentions-unknown-p (car type))
                          (shanks-check--mentions-unknown-p (cdr type))))))

(defun shanks-check--tracking-pair-p (pair)
  "Whether a value with capability PAIR, (CAP . EPH), is unique enough
that ephemerality matters for it."
  (and (not (eq (cdr pair) '!)) (shanks-check-series-tracks-eph (car pair))))

(defun shanks-check--needs-ephemeral-p (type)
  "Whether a capture of TYPE needs an ephemeral match operand: some part
of it is iso or trn (or may be), and not an alias."
  (shanks-case type
    (((union isect tuple) . ts) (cl-some #'shanks-check--needs-ephemeral-p ts))
    (((nom param) . _)
     (let ((cap (shanks-check-cap-of type)))
       (cond ((shanks-check--unknown-bound-p type) nil)
             ((shanks-check--ends-in-view-p cap)
              (let ((pairs (shanks-check--possible-caps type)))
                (or (null pairs) (cl-some #'shanks-check--tracking-pair-p pairs))))
             ((eq (shanks-check-eph type) '!) nil)
             ((shanks-check-series-p cap)
              (cl-some #'shanks-check--tracking-pair-p (shanks-check-series-results cap)))
             (t (and (shanks-check-series-tracks-eph cap) t)))))
    ((arrow _ _)
     (let ((pairs (shanks-check--possible-caps type)))
       (or (null pairs) (cl-some #'shanks-check--tracking-pair-p pairs))))
    (_ nil)))

(defun shanks-check--ephemeral-pairs-p (pairs)
  "Whether PAIRS all are ephemeral where it matters, and one at least is."
  (and (cl-some (lambda (p) (eq (cdr p) '^)) pairs)
       (cl-notany (lambda (p) (and (not (eq (cdr p) '^)) (shanks-check-series-tracks-eph (car p))))
                  pairs)))

(defun shanks-check--ephemeral-p (type)
  "Whether a value of TYPE is ephemeral: no other reference to it exists."
  (shanks-case type
    (((nom param) . _)
     (let ((cap (shanks-check-cap-of type)))
       (if (shanks-check-series-p cap)
           (shanks-check--ephemeral-pairs-p (shanks-check--possible-caps type))
         (eq (cdr (shanks-check-cap-aliasing cap (shanks-check-eph type))) '^))))
    (((union tuple) . ts) (and ts (cl-every #'shanks-check--ephemeral-p ts)))
    ;; (A iso^ & B tag) is ephemeral: B tag needn't be.
    ((isect . ts) (and (cl-notany #'shanks-check--tracking-p ts)
                       (cl-some #'shanks-check--ephemeral-p ts)))
    ((arrow _ _) (shanks-check--ephemeral-pairs-p (shanks-check--possible-caps type)))
    (_ nil)))

(defun shanks-check--tracking-p (type)
  "Whether some part of TYPE is unique (iso or trn, or may be) and not
ephemeral: a second reference to it would break its promise."
  (shanks-case type
    (((union isect tuple) . ts) (cl-some #'shanks-check--tracking-p ts))
    (((nom param arrow thistype) . _)
     (let ((pairs (shanks-check--possible-caps type)))
       (or (null pairs)
           (cl-some (lambda (p) (and (shanks-check-series-tracks-eph (car p)) (not (eq (cdr p) '^))))
                    pairs))))
    (_ nil)))



(defun shanks-check--may-equal-type (a b)
  "Whether type arguments A and B might be the same type: equal, or made
so by a type parameter or by the receiver a this-> viewpoint stands for."
  (or (equal a b)
      (and (eq (car-safe a) 'param) (shanks-check--overlap-rules b (shanks-check--param-bound a)))
      (and (eq (car-safe b) 'param) (shanks-check--overlap-rules a (shanks-check--param-bound b)))
      (and (eq (car-safe a) 'nom) (eq (car-safe b) 'nom) (shanks-check--same-class-p a b)
           (shanks-check--may-equal-args (nth 2 a) (nth 2 b))
           (equal (nth 3 a) (nth 3 b)) (equal (nth 4 a) (nth 4 b)))
      (cl-flet ((viewed (arrow other)
                  (and (eq (car-safe arrow) 'arrow) (eq (car-safe other) 'nom)
                       (let ((r (nth 2 arrow)))
                         (and (shanks-check--same-class-p r other)
                              (equal (nth 2 r) (nth 2 other))
                              (assq (shanks-check-cap-of other)
                                    (shanks-check--possible-caps arrow)))))))
        (or (viewed a b) (viewed b a)))))

(defun shanks-check--may-equal-args (as bs)
  (and (= (length as) (length bs)) (cl-every #'shanks-check--may-equal-type as bs)))

(defun shanks-check--same-class-p (a b)
  (and (eq (car-safe a) 'nom) (eq (car-safe b) 'nom) (eq (nth 1 a) (nth 1 b))))


(defun shanks-check--param-bound (type)
  "What type parameter TYPE might be: its constraint, or anything."
  (or (cdr (assq (nth 1 type) shanks-check--tparams)) shanks-check-unknown))

(defun shanks-check--operand-members (type)
  (car (shanks-check--operand-members-rules type)))




;; Matching, as ponyc's matchtype: accept, reject, or deny (a match that
;; would have to tell capabilities apart at run time).

(defvar shanks-check--match-operand nil
  "The operand whose parts a tuple pattern takes, for the alias checks.")

(defun shanks-check--top-type-p (type)
  "Whether TYPE is an empty interface (such as Any), capabilities aside."
  (shanks-case type
    (((union isect) . ts) (cl-every #'shanks-check--top-type-p ts))
    ((nom name . _) (shanks-check--empty-interface-p name))))

(defun shanks-check--leaf-caps (type)
  "The capabilities TYPE may have, aliasing resolved; nil if unknown."
  (mapcar #'car (shanks-check--possible-caps type)))




(defun shanks-check--flat-union (type)
  (car (shanks-check--flat-union-rules type)))


(defun shanks-check--alias-compat-caps (a b)
  "Whether references with capabilities A and B can be to one object."
  (or (eq a 'tag) (eq b 'tag)
      (pcase a
        ('trn (eq b 'box))
        ('ref (memq b '(ref box)))
        ('val (memq b '(val box)))
        ('box (memq b '(trn ref val box)))
        (_ nil))))

(defun shanks-check--parts-of (type)
  "The members of TYPE, a tuple or union, that a value holds: a union's
tuple member is left out where the operand is one of its other members."
  (if (and (eq (car type) 'union) shanks-check--match-operand
           (cl-some (lambda (m) (and (not (eq (car-safe m) 'tuple))
                                     (shanks-check-subtype-p shanks-check--match-operand m)))
                    (cdr type)))
      (cl-remove-if (lambda (m) (eq (car-safe m) 'tuple)) (cdr type))
    (cdr type)))

(defun shanks-check--parts-alias-compat (a b)
  (cond ((shanks-check-unknown-p a) t)
        ((shanks-check-unknown-p b) t)
        ((memq (car-safe a) '(tuple union))
         (cl-every (lambda (x) (shanks-check--parts-alias-compat x b)) (shanks-check--parts-of a)))
        ((memq (car-safe b) '(tuple union))
         (cl-every (lambda (x) (shanks-check--parts-alias-compat a x)) (shanks-check--parts-of b)))
        (t (let ((ca (shanks-check--leaf-caps a)) (cb (shanks-check--leaf-caps b)))
             (and ca cb
                  (cl-every (lambda (x) (cl-every (lambda (y) (shanks-check--alias-compat-caps x y)) cb))
                            ca))))))

(defun shanks-check--parts-self-compat (type)
  "Whether the references that one value of TYPE holds at once, the
elements of its tuples, can all be to one object."
  (shanks-case type
    ((tuple . ts)
     (cl-loop for (a . rest) on ts
              always (and (shanks-check--parts-self-compat a)
                          (cl-every (lambda (b) (shanks-check--parts-alias-compat a b)) rest))))
    ((union . _) (cl-every #'shanks-check--parts-self-compat (shanks-check--parts-of type)))
    (_ t)))

(defun shanks-check--erase-caps (type)
  "TYPE with every capability tag: what a run-time type check sees."
  (car (shanks-check--erase-caps-rules type)))

(defun shanks-check--matchtype (operand pattern)
  (car (shanks-check--matchtype-rules operand pattern)))

(defun shanks-check--check-capture (operand capture &optional match)
  "Report a match capture (or `as') of type CAPTURE from a value of type
OPERAND that could never match, or whose capability the value cannot have.
MATCH says it is a match's capture, which must also be sound."
  (let ((before shanks-check--errors))
    (shanks-check--capture-check-rules operand capture match)
    ;; As ponyc, only for a capture that is otherwise fine.
    (when (and match (eq before shanks-check--errors)
               (not (shanks-check-unknown-p operand)) (not (shanks-check-unknown-p capture)))
      (shanks-check--tuple-layout-rules operand capture))))

(defun shanks-check--tuple-parts (type)
  (car (shanks-check--tuple-parts-rules type)))

(defun shanks-check--tuple-concrete (tuple)
  (cl-every (lambda (e)
              (pcase e
                (`(tuple . ,_) (shanks-check--tuple-concrete e))
                (`(arrow ,_ ,r) (shanks-check--tuple-concrete (list 'tuple r)))
                (`(nom . ,_) (memq (shanks-entity-kind (shanks-check--provided-entity e))
                                   '(class actor primitive struct)))))
            (cdr tuple)))

(defun shanks-check--typeparam-element (type)
  (shanks-check--typeparam-element-rules type))

(defun shanks-check--all-tag (type) (shanks-check--erase-caps type))


;;; Types written in the program, recover, and declarations, as rules

(defun shanks-check--arrow-target (type)
  (if (eq (car-safe type) 'arrow) (shanks-check--arrow-target (nth 2 type)) type))
(defun shanks-check--mentions-param (type) (and (shanks-check--mentions-param-p type) t))


(defun shanks-check--constraint-cap-p (arg constraint)
  "Whether ARG's capability is the one CONSTRAINT names, where that is a
single capability rather than a set: a constraint wants exactly it (as
ponyc's is_cap_sub_cap_constraint), though only at the top."
  (shanks-case constraint
    ((isect . cs) (cl-every (lambda (c) (shanks-check--constraint-cap-p arg c)) cs))
    ((nom _ _ ccap ceph)
     (if (or (not (symbolp ccap)) (assq ccap shanks-check-capability-sets)) t
       (shanks-case arg
         ((union . as) (cl-every (lambda (a) (shanks-check--constraint-cap-p a constraint)) as))
         ((isect . as) (cl-some (lambda (a) (shanks-check--constraint-cap-p a constraint)) as))
         ((nom _ _ acap aeph)
          (or (not (symbolp acap))
              (shanks-let (((sub . subeph) (shanks-check-cap-aliasing acap aeph))
                          ((super . supeph) (shanks-check-cap-aliasing ccap ceph)))
                (and (or (not (eq supeph '^)) (eq subeph '^))
                     (eq sub super)))))
         (_ t))))
    (_ t)))

(defun shanks-check--check-type-args (entity targs quiet)
  (shanks-check--type-args-rules entity targs quiet))

(defun shanks-check-resolve (ast &optional quiet)
  "The checker's type for the parsed type AST.  Report unknown names
unless QUIET."
  (shanks-check--resolve-rules-value ast quiet))

(defun shanks-check--recover-type (type cap)
  (car (shanks-check--recover-type-rules type cap)))

(defun shanks-check--provided-entity (type)
  (and (eq (car-safe type) 'nom) (shanks-check-entity (nth 1 type))))
(defun shanks-check--note (kind node value)
  "Record, for the editor, VALUE about NODE (see the rules file)."
  (pcase kind
    ('type (shanks-check--note-node-type node value))
    ('target (shanks-check--note-target node value))
    ('sendable-args (puthash node t shanks-check--sendable-args))
    (_ (error "No note %s" kind)))
  nil)

(defun shanks-check--table-rows (name)
  "The rows of the rules file's table NAME."
  (symbol-value (intern (format "shanks-check-%s" name))))

(defun shanks-check--local-part (var part)
  "A part of the local VAR (see the rules file); nil for no local."
  (if (null var) nil
  (pcase part
    ('name (shanks-check-var-name var)) ('type (shanks-check-var-type var))
    ('kind (shanks-check-var-kind var)) ('recover (shanks-check-var-recover var))
    ('line (shanks-check-var-line var))
    (_ (error "No local part %s" part)))))

(defun shanks-check--node-part (node part)
  "What the parser recorded about NODE (see the rules file)."
  (pcase part
    ('cap (car (gethash node shanks-caps)))
    ('object-cap (cadr (gethash node shanks-caps)))
    ('partial (cddr (gethash node shanks-caps)))
    ('call-partial (gethash node shanks-partial-marks))
    ('tparams (gethash node shanks-lambda-tparams))
    ('bare (and (gethash node shanks-lambda-bare) t))
    ('intrinsic (gethash node shanks-intrinsics))
    ('annotations (gethash node shanks-node-annotations))
    ('hygienic (gethash node shanks-node-hygienic))
    ('entity (gethash node shanks-lambdatype-entities))
    ('eph (let ((w (gethash node shanks-caps))) (and (symbolp (cdr-safe w)) (cdr w))))
    ('sendable-args (gethash node shanks-check--sendable-args))
    ('line (shanks-check--line-of node))
    ('children (shanks-check--children node))
    ('target (and shanks-check-node-targets (gethash node shanks-check-node-targets)))
    ('declarations
     (and (eq (car-safe node) 'ffi) shanks-check--ffi-decls
          (mapcar (lambda (d) (list (nth 1 d) (nth 2 d) (nth 3 d) (nth 6 d)))
                  (reverse (gethash (cons (and shanks-check--entity
                                               (shanks-entity-package shanks-check--entity))
                                          (nth 1 node))
                                    shanks-check--ffi-decls)))))
    (_ (error "No node part %s" part))))

;; Primitives for making what the rules check.

(defun shanks-check--make-method (kind name ret partial bare)
  "A method record of KIND and NAME, with result type RET as written,
PARTIAL and BARE (see the rules file)."
  (make-shanks-method :kind kind :name name :ret ret :partial partial :bare bare))

(defun shanks-check--node-like (node like)
  "Record about the new NODE what the parser recorded about LIKE: a
call's partial mark and the statement line (see the rules file)."
  (when (gethash like shanks-partial-marks) (puthash node t shanks-partial-marks))
  (when (gethash like shanks-statement-lines)
    (puthash node (gethash like shanks-statement-lines) shanks-statement-lines)))

(defun shanks-check--dontcares (p)
  (cond ((eq p '_) (list p))
        ((consp p) (apply #'append (mapcar #'shanks-check--dontcares p)))))

(defun shanks-check--note-exit (target)
  "Note a jump from here to where Γ's locals are TARGET."
  (push (list shanks-check--state shanks-check--env target) shanks-check--exits))
(defun shanks-check--uninit-var-p (var)
  "Whether VAR is a `var' declared without a value."
  (and (eq (shanks-check-var-kind var) 'var)
       (let ((oldest nil))
         (dolist (f shanks-check--state) (when (eq (car f) var) (setq oldest f)))
         (and oldest (not (cadr oldest))))))

;;; Branches and where they meet, as inference rules
;;
;; A construct that branches (if, match, try, loops) checks each branch
;; in a scope of its own, starting from Γ as it was before, and notes
;; where the branch ends: its outcome (τ σ u), its type, the flow facts
;; σ (for each local, whether it is defined and whether it is consumed)
;; and the fields u still unset in a constructor.  Γ goes on from the
;; join (⊔) of the outcomes of the branches that finish: a local is
;; defined if every one defined it, and consumed if any consumed it.  A
;; branch that jumps away (return, error, break) adds only its type, ⊥,
;; to the union.  A loop's outcomes may say outright whether they count.

(defun shanks-check--locals-of (states)
  (delete-dups (apply #'append (mapcar (lambda (st) (mapcar #'car st)) states))))


(defun shanks-check--enter-loop ()
  "Start a loop's body or condition: return what to restore after."
  (prog1 (list shanks-check--loop shanks-check--breaks shanks-check--continues shanks-check--absorbed
               shanks-check--loop-env shanks-check--loop-fields shanks-check--loop-value-used)
    (setq shanks-check--loop t shanks-check--breaks nil shanks-check--continues nil
          shanks-check--absorbed nil shanks-check--loop-env shanks-check--env
          shanks-check--loop-fields shanks-check--consumed-fields
          shanks-check--loop-value-used shanks-check--this-value-used)))
(defun shanks-check--since (list mark)
  "The entries of LIST, newest first, noted since it had MARK entries."
  (cl-subseq list 0 (max 0 (- (length list) mark))))
(defun shanks-check--before (list mark)
  "LIST as it was when it had MARK entries."
  (nthcdr (max 0 (- (length list) mark)) list))
(defun shanks-check--drop-exits (marks)
  "Forget the jumps out of scopes, and the errors, noted since MARKS:
they are never taken."
  (setq shanks-check--exits (shanks-check--before shanks-check--exits (nth 3 marks))
        shanks-check--error-states (shanks-check--before shanks-check--error-states (nth 2 marks))))
(defun shanks-check--save-can-error ()
  "Start a try's body: return what to restore after it."
  (prog1 (cl-list* shanks-check--can-error shanks-check--try-env shanks-check--error-states)
    (setq shanks-check--can-error nil shanks-check--error-states nil
          shanks-check--try-env shanks-check--env)))
(defun shanks-check--exits-now ()
  "A mark of the ways out noted so far: how many breaks, continues,
error states and jumps out of scopes there are, (B C E X).  Each list
only grows, newest first, until restored, so the entries noted since a
mark are the first ones beyond its count (`shanks-check--since')."
  (list (length shanks-check--breaks) (length shanks-check--continues)
        (length shanks-check--error-states) (length shanks-check--exits)))

(defun shanks-check--then-start (marks type)
  "Begin a try's then clause, which runs however the try is left: at its
end (unless TYPE says it never ends), and at the breaks, continues,
errors and returns noted since MARKS, from `shanks-check--exits-now'.
Return Γ's facts at the try's end."
  (let ((states (append
                 (unless (equal type shanks-check-jump) (list shanks-check--state))
                 (mapcar #'car (shanks-check--since shanks-check--breaks (nth 0 marks)))
                 (mapcar #'car (shanks-check--since shanks-check--continues (nth 1 marks)))
                 (shanks-check--since shanks-check--error-states (nth 2 marks))
                 (cl-loop for x in (shanks-check--since shanks-check--exits (nth 3 marks))
                          when (null (nth 2 x)) collect (nth 0 x)))))
    (prog1 shanks-check--state
      (when (cdr states) (setq shanks-check--state (shanks-check--merge-states states))))))




(defun shanks-check--merge-states (states)
  "The flow facts where STATES meet (as ⊔ˢ), or Γ's own, if none."
  (cond ((null states) shanks-check--state)
        ((null (cdr states)) (car states))
        (t (car (shanks-check--merge-rules (shanks-check--locals-of states) states
                                           shanks-check--state)))))

;;; Expression typing, as inference rules
;;
;; Γ ⊢ e : τ, one rule for each kind of expression, in the order the
;; checker tries them.  Γ is the checker's context: the locals in scope
;; and what is known of them (defined, consumed), the method and type
;; being checked, whether we are in a loop or a recover.  The rules
;; don't pass it around; they consult it and change it through helpers,
;; as `defined(x)' or `define(x, τ)', and the premises run in order, so
;; an effect on Γ is seen by the premises after it.  A rule whose
;; premises have begun to change Γ must not then fail: where the
;; outcome depends on a judgment, a pair of rules asks it, the first
;; for when it holds, the second with `expect' for the error.
;;
;; The larger constructs (calls, matches, loops, lambdas) are helpers
;; here and are written as rules of their own below, as far as they go.

(defvar shanks-check--scope-errors (make-hash-table :test 'eq :weakness 'key)
  "Errors whose message is also reported by a later pass of ponyc's, but
that ponyc reports here in its scope pass: a name reused in one scope,
which ponyc's traits pass reports too for a local named as a member.")

(defun shanks-check--report (message judge &optional context)
  "Report MESSAGE as an error from a rule's `expect' premise: JUDGE asks
the premise again, and CONTEXT says which it was (see
`shanks-rules-format-explanation')."
  (let ((before shanks-check--errors))
    (shanks-check-error "%s" message)
    (when (and (not (eq before shanks-check--errors))
               (string-prefix-p "can't reuse name" message)
               (not (shanks-check--tree-mentions-p (plist-get context :premise) 'member-names)))
      (puthash (car shanks-check--errors) t shanks-check--scope-errors))
    ;; An error is explained by the report that made it: a later report
    ;; of the same error, or one not kept, explains nothing (and would be
    ;; filed under whichever error came last).
    (unless (or (eq before shanks-check--errors)
                (and shanks-check-error-traces
                     (gethash (cdr (car shanks-check--errors)) shanks-check-error-traces)))
      (shanks-check--explain-error judge context))))

(defun shanks-check--tree-mentions-p (tree x)
  "Whether X appears anywhere in TREE."
  (or (eq tree x)
      (and (consp tree)
           (or (shanks-check--tree-mentions-p (car tree) x)
               (shanks-check--tree-mentions-p (cdr tree) x)))))

(defun shanks-check--value-used () shanks-check--this-value-used)
(defun shanks-check--throw-intrinsic () (throw 'shanks-check-intrinsic nil))




(defun shanks-check--expr-judged (node expect)
  "NODE's type, as the ⊢ judgment's premises want it: a list of it."
  (list (shanks-check-expr node expect)))

(defun shanks-check--expr (node expect)
  (car (shanks-check--expr-rules node expect)))

(defun shanks-check--may-error ()
  (setq shanks-check--can-error t)
  (cl-incf shanks-check--error-count)
  (push shanks-check--state shanks-check--error-states))



(defun shanks-check--view (cap eph type)
  "TYPE seen through a reference of capability CAP (EPH)."
  (shanks-case type
    ((nom n a c e)
     (let ((v (shanks-check-view-cap cap eph c e)))
       (if v (list 'nom n a (car v) (cdr v)) shanks-check-unknown)))
    ((param n (:pred shanks-check-series-p)@c _)
     (list 'param n (shanks-check-series-add c (list 'view cap eph)) nil))
    ((param n c e)
     (let ((v (shanks-check-view-cap cap eph (or c (shanks-check-param-cap n)) e)))
       (if v (list 'param n (car v) (cdr v)) shanks-check-unknown)))
    ;; Two references taken out of an ephemeral iso or trn may be to one
    ;; object: where two places of a tuple hold references that aren't
    ;; sendable, those are seen as through a val.
    (((tuple isect)@k . ts)
     (if (and (eq eph '^) (memq cap '(iso trn))
              (>= (shanks-check--aliasing-positions type) 2))
         (cl-labels ((leaf (x) (cond ((eq (car-safe x) 'tuple) (cons 'tuple (mapcar #'leaf (cdr x))))
                                     ((shanks-check--non-sendable-leaves-p x) (shanks-check--view 'val nil x))
                                     (t (shanks-check--view cap eph x)))))
           (cons k (mapcar #'leaf ts)))
       (cons k (mapcar (lambda (x) (shanks-check--view cap eph x)) ts))))
    ((union . ts)
     (cons 'union (mapcar (lambda (x) (shanks-check--view cap eph x)) ts)))
    (_ type)))

(defun shanks-check--aliasing-positions (type)
  "How many places of TYPE, a tuple (or an intersection of tuples), hold
references that aren't sendable.  An intersection of anything else is
one object, and has none to count."
  (shanks-case type
    ((tuple . ts) (apply #'+ (mapcar (lambda (x) (if (eq (car-safe x) 'tuple)
                                                     (shanks-check--aliasing-positions x)
                                                   (if (shanks-check--non-sendable-leaves-p x) 1 0)))
                                     ts)))
    ((isect . ts)
     (if (cl-every (lambda (x) (eq (car-safe x) 'tuple)) ts)
         (let ((n (apply #'max (mapcar #'length ts))))
           (cl-loop for i from 1 below n
                    count (cl-some (lambda (x) (and (nth i x) (shanks-check--non-sendable-leaves-p (nth i x)))) ts)))
       0))
    (_ 0)))

(defun shanks-check--non-sendable-leaves-p (type)
  "Whether TYPE holds a reference that isn't sendable (not iso, val or tag)."
  (shanks-case type
    (((union isect tuple) . ts) (cl-some #'shanks-check--non-sendable-leaves-p ts))
    ((arrow _ r) (shanks-check--non-sendable-leaves-p r))
    (((nom param) . _)
     (let ((pairs (shanks-check--possible-caps type)))
       (cl-some (lambda (p) (not (memq (car p) '(iso val tag)))) pairs)))
    (_ nil)))

;;; Calls

(defun shanks-check--creates-object (expr)
  "Whether EXPR, an operand of `is' or `isnt', makes a new object: a
constructor call (or a type, which is one), unless of a primitive or a
Pointer; the last of a sequence; any element of a tuple."
  (shanks-case expr
    ((seq . es) (shanks-check--creates-object (car (last es))))
    ((tuple . es) (cl-some #'shanks-check--creates-object es))
    ((typeref _) (shanks-check--constructs-object (shanks-check--quiet-type expr)))
    ((call (dot r m _) . _)
     (let* ((rtype (if (eq (car-safe r) 'typeref)
                       (let ((shanks-check--infer-targs t)) (ignore-errors (shanks-check-resolve (nth 1 r))))
                     (shanks-check--quiet-type r)))
            (found (and rtype (not (shanks-check-unknown-p rtype))
                        (ignore-errors (shanks-check-find-method rtype m)))))
       (and found (eq (shanks-method-kind (car found)) 'new)
            (if (eq (car-safe rtype) 'nom) (shanks-check--constructs-object rtype) t))))
    (_ nil)))

(defun shanks-check--constructs-object (type)
  "Whether a constructor of TYPE makes a new object (not for a primitive,
a Pointer or a NullablePointer; for a type parameter, it may)."
  (shanks-case type
    ((nom n . _) (let ((e (shanks-check-entity n)))
                   (not (or (and e (eq (shanks-entity-kind e) 'primitive))
                            (memq n '(Pointer NullablePointer))))))
    ((param . _) t)
    (_ nil)))

(defun shanks-check--quiet-type (expr)
  "The type of EXPR, checked without reporting or changing anything."
  (let ((shanks-check--errors nil)
        (shanks-check--state shanks-check--state)
        (shanks-check--env shanks-check--env))
    (ignore-errors (shanks-check-expr expr))))

(defun shanks-check--concrete-def (type)
  "The name of the class, actor, primitive or struct that TYPE is (seen
through any viewpoint), or nil."
  (shanks-case type
    ((arrow _ r) (shanks-check--concrete-def r))
    ((nom n . _) (let ((e (shanks-check-entity n)))
                   (and e (memq (shanks-entity-kind e) '(class actor primitive struct)) n)))
    (_ nil)))

(defun shanks-check--method-cap (method)
  "The receiver capability of METHOD as written, or box for a fun."
  (or (shanks-method-cap method) (and (eq (shanks-method-kind method) 'fun) 'box)))




(defun shanks-check--converted-param (type)
  (pcase type
    (`(param ,n ,c ,_) (and c (or (not (shanks-check-series-p c)) (assq 'convert (nth 2 c))) n))
    ((pred consp) (cl-some #'shanks-check--converted-param (cdr type)))))

(defun shanks-check--init-lookup-1 (type)
  (pcase type
    (`(,(or 'union 'isect) . ,ts)
     (let ((rs (delq nil (mapcar #'shanks-check--init-lookup-1 ts))))
       (or (car (memq 'primitive rs)) (car rs))))
    (`(nom ,n . ,_)
     (let* ((e (ignore-errors (shanks-check-entity n)))
            (m (and e (car-safe (ignore-errors (shanks-check-find-method type '_init))))))
       (cond ((null m) nil)
             ((eq (shanks-entity-kind e) 'primitive) 'primitive)
             ((and (eq (shanks-entity-kind e) 'trait) (eq (shanks-method-kind m) 'fun)
                   (memq (shanks-check--method-cap m) '(box val))
                   (null (shanks-method-tparams m)) (null (shanks-method-params m)))
              'trait))))))

(defun shanks-check--guard-leaves (g)
  (if (memq (car-safe g) '(and or))
      (append (shanks-check--guard-leaves (nth 1 g)) (shanks-check--guard-leaves (nth 2 g)))
    (list g)))


(defvar shanks-check--this-context nil
  "bare in a bare method's body, default in a default argument, else nil.")
(defun shanks-check--this-context () shanks-check--this-context)

(defvar shanks-check--outer-method nil
  "The method being checked, not a lambda's apply method in it.")




(defun shanks-check--children (n)
  "The parts of the AST node N: all its elements where it is a list of
nodes, the rest where it starts with its kind; an `if' clause's
condition and body."
  (if (eq (car n) 'if)
      ;; (if ((COND . BODY)...) ELSE)
      (append (cl-mapcan (lambda (c) (list (car c) (cdr c))) (copy-sequence (nth 1 n)))
              (list (nth 2 n)))
    (let ((parts (if (consp (car n)) n (cdr n))) (result nil))
      (while (consp parts) (push (car parts) result) (setq parts (cdr parts)))
      (when parts (push parts result))
      (nreverse result))))

(defun shanks-check--walk-children (f n)
  "Call F on each part of the AST node N (`shanks-check--children')."
  (mapc f (shanks-check--children n)))

(defun shanks-check--result-through (rtype result)
  "RESULT with `this->' worked out for a receiver of type RTYPE."
  (shanks-case result
    ((arrow (thistype) r)
     (if (memq (car rtype) '(nom param))
         (shanks-check--view (shanks-check-cap-of rtype) (shanks-check-eph rtype) r)
       shanks-check-unknown))
    (((union isect tuple)@k . ts)
     (cons k (mapcar (lambda (x) (shanks-check--result-through rtype x)) ts)))
    (_ result)))


(defvar shanks-check-explain nil
  "Non-nil to add the types involved to subtype errors, for debugging.")

(defun shanks-check--explain-error (judge &optional context)
  "Keep, for the editor's explanation of the error just reported, a trace
of JUDGE, a function asking the judgment that failed, and CONTEXT, the
rule premise that failed, if it came from one.  JUDGE runs now, while
the type parameters and the rest are in scope as they were.  Only when
`shanks-check-error-traces' is recording; it keeps (TRACE . CONTEXT)."
  ;; (An error the host reports itself has no premise to ask again.)
  (when (and shanks-check-error-traces judge)
    (puthash (cdr (car shanks-check--errors))
             (cons (shanks-rules-trace judge) context)
             shanks-check-error-traces)))

(defun shanks-check-explanation-text (explanation)
  "EXPLANATION, as `shanks-check-error-traces' keeps it, as text."
  (shanks-rules-format-explanation (car explanation) (cdr explanation)
                                   #'shanks-check--show-value))

;;; Explanations as data (spec/explanations-format-1.md)

(defvar shanks-check-explanation-depth 8
  "How deep an explanation's `because' goes.")

(defun shanks-check-explanation-sexp (error explanation)
  "ERROR, (FILE LINE MESSAGE), and its EXPLANATION, as
`shanks-check-error-traces' keeps it, as an s-expression in the form
spec/explanations-format-1.md describes.  Shanks keeps no goals."
  (let ((trace (car explanation)) (context (cdr explanation)))
    `(explanation (error ,@error)
                  ,@(when context
                      `((rule ,(plist-get context :judgment) ,(plist-get context :rule))
                        (premise ,(or (plist-get context :written) (plist-get context :premise)))
                        (bindings ,@(mapcar (lambda (b) (list (car b) (shanks-check--show-value (cdr b))))
                                            (plist-get context :bindings)))))
                  (goals)
                  (because ,@(mapcar (lambda (c) (shanks-check--explanation-call c shanks-check-explanation-depth))
                                     (and trace (shanks-rules-attempt-calls trace)))))))

(defun shanks-check--explanation-call (call depth)
  "CALL, from a trace, as an explanation's (call J holds|fails TEXT
ATTEMPT...): under a failed call, each rule whose conclusion fitted,
to DEPTH."
  (let ((holds (and (shanks-rules-call-result call) t)))
    (append (list 'call (shanks-rules-call-judgment call) (if holds 'holds 'fails)
                  (shanks-rules--show-call call #'shanks-check--show-value))
            (unless (or holds (<= depth 0))
              (mapcar (lambda (a)
                        (cons 'rule (cons (shanks-rules-attempt-rule a)
                                          (mapcar (lambda (c) (shanks-check--explanation-call c (1- depth)))
                                                  (shanks-rules-attempt-calls a)))))
                      (cl-remove-if-not #'shanks-rules-attempt-matched
                                        (shanks-rules-call-attempts call)))))))

(defun shanks-check--fact-p (x)
  "Whether X is a flow fact: (LOCAL DEFINED . CONSUMED)."
  (and (consp x) (shanks-check-var-p (car x)) (consp (cdr x))
       (booleanp (cadr x)) (booleanp (cddr x))))

(defun shanks-check--show-value (x)
  "X, a type, capability, name, local, method or expression from the
checker, as text."
  (cond ((null x) "")
        ((shanks-check-var-p x) (symbol-name (shanks-check-var-name x)))
        ((shanks-method-p x)
         (format "%s.%s" (let ((e (shanks-method-entity x))) (if e (shanks-entity-name e) "?"))
                 (shanks-method-name x)))
        ((shanks-entity-p x) (symbol-name (shanks-entity-name x)))
        ((symbolp x) (symbol-name x))
        ((stringp x) (format "%S" x))
        ((and (consp x) (memq (car x) '(nom param union isect tuple arrow thistype unknown jump)))
         (shanks-check-type-string x))
        ((and (consp x) (eq (car x) 'lit) (not (memq (cadr x) '(int float))))
         (shanks-check--show-expression x))
        ((and (consp x) (eq (car x) 'lit)) (shanks-check-type-string x))
        ((and (consp x) (symbolp (car x))) (shanks-check--show-expression x))
        ;; A flow fact: (LOCAL DEFINED . CONSUMED).
        ((shanks-check--fact-p x)
         (format "%s%s%s" (shanks-check--show-value (car x))
                 (if (cadr x) "" " (undefined)") (if (cddr x) " (consumed)" "")))
        ;; Flow facts σ: the first fact about a local is the one that holds.
        ((and (consp x) (proper-list-p x) (cl-every #'shanks-check--fact-p x))
         (let ((seen nil))
           (format "{%s}"
                   (mapconcat #'shanks-check--show-value
                              (cl-remove-if (lambda (f) (prog1 (memq (car f) seen) (push (car f) seen)))
                                            x)
                              ", "))))
        ((and (consp x) (not (proper-list-p x)))
         (format "%s . %s" (shanks-check--show-value (car x)) (shanks-check--show-value (cdr x))))
        ((consp x) (mapconcat #'shanks-check--show-value x ", "))
        (t (format "%S" x))))

(defun shanks-check--show-expression (e)
  "The expression E, roughly as Pony source, for explanations."
  (shanks-case e
    ((lit 't) "true")
    ((lit 'nil) "false")
    ((lit v) (format "%s" v))
    ((str s) (format "%S" s))
    ((this) "this")
    ((ref x) (symbol-name x))
    ((typeref (nom n . _)) (symbol-name n))
    ((dot r x _) (format "%s.%s" (shanks-check--show-expression r) x))
    ((call f args _) (format "%s(%s)" (shanks-check--show-expression f)
                             (mapconcat #'shanks-check--show-expression args ", ")))
    ((binop op a b) (format "%s %s %s" (shanks-check--show-expression a) op
                            (shanks-check--show-expression b)))
    ((consume x) (format "consume %s" (shanks-check--show-expression x)))
    ((tuple . es) (format "(%s)" (mapconcat #'shanks-check--show-expression es ", ")))
    (_ "…")))

;;; Operators

;;; Assignment

(defun shanks-check--infer-local (rtype)
  "The type of a local declared without a type and given RTYPE."
  (shanks-case rtype
    ((lit 'int) (if (shanks-check-entity 'I64) '(nom I64 nil val nil) shanks-check-unknown))
    ((lit 'float) (if (shanks-check-entity 'F64) '(nom F64 nil val nil) shanks-check-unknown))
    ((jump) shanks-check-unknown)
    (_ (shanks-check-alias rtype))))


(defun shanks-check--extract-isolated (origin type)
  (shanks-case type
    (((union isect tuple)@k . ts)
     (cons k (mapcar (lambda (x) (shanks-check--extract-isolated origin x)) ts)))
    ((param n (:pred shanks-check-series-p)@series _)
     (list 'param n (shanks-check-series-add series (list 'extract origin)) nil))
    (((nom param) . _)
     (let ((c (car (shanks-check-cap-aliasing (shanks-check-cap-of type) (shanks-check-eph type)))))
       (shanks-case c
         ((:or 'iso '\#send) (shanks-check-consume-type type))
         ((:or 'val 'tag '\#share) (shanks-check-with-eph type nil))
         ('trn (shanks-check-with-cap type 'val))
         (_ (shanks-check-with-cap type (if (eq origin 'trn) 'box 'tag))))))
    (_ type)))

(defun shanks-check--aliased-cap (cap eph)
  "CAP, with ephemerality EPH, as it is once aliased (see
`shanks-check-cap-aliasing')."
  (car (shanks-check-cap-aliasing cap eph)))

;;; Control

(defun shanks-check--guard-refinements (guard)
  "What an iftype GUARD tells about type parameters: (NAME . CONSTRAINT)."
  (shanks-case guard
    ((sub (nom name nil) super)
     (and (assq name shanks-check--tparams)
          (list (cons name (shanks-check-resolve super t)))))
    ;; A tuple of type parameters against a tuple: element by element.
    ((sub (ttuple . subs) (ttuple . supers))
     (and (= (length subs) (length supers))
          ;; Not to another type parameter: (A, B) <: (B, A) would make
          ;; a loop of constraints, which ponyc gives no methods.
          (cl-remove-if (lambda (r) (eq (car-safe (cdr r)) 'param))
                        (apply #'append (cl-mapcar (lambda (a b) (shanks-check--guard-refinements (list 'sub a b)))
                                                   subs supers)))))
    ((and . gs) (apply #'append (mapcar #'shanks-check--guard-refinements gs)))
    (_ nil)))

(defun shanks-check--facts-in (var state)
  (or (cdr (assq var state)) (cons t nil)))

(defun shanks-check--operand-as-written (node type)
  "A match operand NODE of TYPE as ponyc sees it: a field of `this' is
this->T, whatever the receiver, rather than viewed from it."
  (let* ((name (shanks-case node
                 ((ref x) (and (not (shanks-check--lookup x)) x))
                 ((dot (this) x _) x)))
         (field (and name (shanks-check--own-field name))))
    (cond ((and field (nth 2 field))
           (list 'arrow '(thistype) (shanks-check-resolve (nth 2 field) t)))
          ((and (eq (car-safe node) 'tuple) (eq (car-safe type) 'tuple)
                (= (length node) (length type)))
           (cons 'tuple (cl-mapcar #'shanks-check--operand-as-written (cdr node) (cdr type))))
          (t type))))

(defun shanks-check--array-element-type (expect &optional visited)
  "The element type an array literal gets from the type EXPECT.
VISITED holds the type parameters whose constraints have been followed,
so a cycle of constraints (X: Y, Y: X) gives none, as in ponyc."
  (shanks-case expect
    ((nom 'Array (:list a) _ _) a)
    ((param n _ _)
     (let ((c (and (not (memq n visited)) (cdr (assq n shanks-check--tparams)))))
       (and c (shanks-check--array-element-type c (cons n visited)))))
    (((union isect) . ts)
     (let ((found (delq nil (mapcar (lambda (ty) (shanks-check--array-element-type ty visited)) ts))))
       (and (= (length found) 1) (car found))))))

;;; Methods and entities

(defun shanks-check-method (entity method)
  (let* ((shanks-check--entity entity)
         ;; ponyc checks a method no further once a part of it has failed.
         (shanks-check--part-failed (list nil))
         (shanks-check--method method)
         (shanks-check--tparams (append (shanks-check--resolve-tparams entity method)
                                        shanks-check--tparams))
         ;; A specialised method knows what its guard says.
         (shanks-check--tparams (append (and (shanks-method-guarded method)
                                             (shanks-check--guard-refinements
                                              (shanks-method-guarded method)))
                                        shanks-check--tparams))
         (shanks-check--line (or (shanks-method-line method) shanks-check--line))
         (kind (shanks-method-kind method))
         (cap (shanks-check-receiver-cap method entity))
         (shanks-check--this (list 'nom (shanks-check--entity-name entity)
                                   (mapcar (lambda (tp) (shanks-check--param-ref (car tp)))
                                           (shanks-entity-tparams entity))
                                   (cond ((eq (shanks-entity-kind entity) 'primitive) 'val)
                                         ((eq kind 'fun) cap)
                                         (t 'ref))
                                   nil))
         (shanks-check--env nil)
         (shanks-check--state nil)
         (shanks-check--recover 0)
         (shanks-check--can-error nil)
         (shanks-check--error-states nil)
         (shanks-check--exits nil)
         (shanks-check--reported-vars nil)
         (shanks-check--loop-env nil)
         (shanks-check--try-env nil)
         (shanks-check--in-try nil)
         (shanks-check--ifdef-cond nil)
         (shanks-check--declared nil)
         (shanks-check--loop nil)
         (shanks-check--this-cap (if (eq kind 'fun) cap 'ref))
         (shanks-check--this-context (and (shanks-method-bare method) 'bare))
         (shanks-check--outer-method method)
         (shanks-check--outer-env nil)
         (shanks-check--result (and (eq kind 'fun) (shanks-method-ret method)
                                    ;; Inside the method, `this' is its receiver.
                                    (shanks-check--this-viewed
                                     (shanks-check-resolve (shanks-method-ret method)) cap)))
         (shanks-check--unset-fields
          (and (eq kind 'new)
               (mapcar #'cadr (cl-remove-if (lambda (f) (nth 3 f)) (shanks-entity-fields entity)))))
         (body (shanks-method-body method)))
    (shanks-check--method-form-rules method (shanks-entity-kind entity))
    (shanks-check--special-method-rules method (shanks-entity-kind entity) (shanks-entity-tparams entity))
    (dolist (tp (shanks-method-tparams method))
      (when (nth 1 tp) (shanks-check--constraint-shape-rules (nth 1 tp))))
    ;; The method's scope is set up; the rules (⊢ᴹ) check it.
    (shanks-check--method-rules (shanks-method-params method) body kind shanks-check--result
                                (shanks-method-partial method)
                                (and (memq (shanks-entity-kind entity) '(trait interface)) t)
                                (eq (shanks-entity-kind entity) 'actor))))

(defun shanks-check-entity-definition (entity)
  (let ((shanks-check--entity entity)
        (shanks-check--file (or (shanks-entity-file entity) shanks-check--file))
        (shanks-check--line (or (shanks-entity-line entity) 1))
        (shanks-check--tparams (append (shanks-check--resolve-tparams entity nil)
                                       shanks-check--tparams)))
    (shanks-check--entity-form-rules entity)
    (if (eq (shanks-entity-kind entity) 'type)
        (shanks-check-resolve (shanks-entity-alias entity))
      (dolist (tp (shanks-entity-tparams entity))
        (when (nth 1 tp) (shanks-check--constraint-shape-rules (nth 1 tp))))
      (dolist (p (shanks-entity-provides entity))
        (shanks-check--provides-rules (shanks-check-resolve p)))
      (dolist (f (shanks-entity-fields entity))
        (let* ((shanks-check--line (or (gethash f shanks-field-lines) shanks-check--line))
               (ftype (progn (shanks-check--name-ok-rules (nth 1 f))
                             (shanks-check-resolve (nth 2 f)))))
          (when (nth 3 f)
            (let ((shanks-check--this (list 'nom (shanks-check--entity-name entity) nil 'ref nil))
                  (shanks-check--method (make-shanks-method :kind 'new :name '$field))
                  (shanks-check--env nil) (shanks-check--state nil)
                  (shanks-check--exits nil) (shanks-check--reported-vars nil))
              (shanks-check--field-init-rules (nth 3 f) ftype)))))
      (dolist (m (shanks-entity-method-list entity))
        (let ((shanks-check--file (or (shanks-entity-file entity) shanks-check--file)))
          ;; A method that is compiler magic has nothing to check.
          (catch 'shanks-check-intrinsic
            (shanks-check-method entity m))))
      ;; Each method's specialisations, in order.
      (let ((names nil))
        (dolist (s (shanks-entity-specialisations entity))
          (cl-pushnew (shanks-method-name s) names))
        (dolist (n (nreverse names))
          (let* ((specs (cl-remove-if-not (lambda (s) (eq (shanks-method-name s) n))
                                          (shanks-entity-specialisations entity)))
                 (shanks-check--line (or (shanks-method-line (car (last specs))) shanks-check--line)))
            (shanks-check--method-group-match-rules (shanks-check--group-mismatch entity n specs))
            (let* ((keys (mapcar (lambda (s) (shanks-check--guard-key (shanks-method-guarded s) s))
                                 specs))
                   (inherited (cl-loop for s in (shanks-check--inherited-specialisations entity n)
                                       for k = (shanks-check--guard-key (shanks-method-guarded s) s)
                                       unless (member k keys) collect k))
                   (inherited (cl-remove-duplicates inherited :test #'equal :from-end t)))
              (when (cdr (append keys inherited))
                (shanks-check--method-group-rules keys inherited)))))))))

(defun shanks-check--inherited-specialisations (entity name)
  "The specialisations of the method NAME that ENTITY gets from the types
it provides, however indirectly, nearest first.  (Those that a guard of
its own replaces are the caller's to leave out.)"
  (let ((seen (list (shanks-entity-name entity))) (queue (list entity)) (result nil))
    (while queue
      (let ((e (pop queue)))
        (dolist (p (shanks-entity-provides e))
          (let* ((n (and (eq (car-safe p) 'nom) (nth 1 p)))
                 (d (and n (symbolp n) (not (memq n seen)) (gethash n shanks-check--entities))))
            (when d
              (push n seen)
              (setq queue (append queue (list d)))
              (dolist (s (shanks-entity-specialisations d))
                (when (eq (shanks-method-name s) name) (push s result))))))))
    (nreverse result)))

(defun shanks-check--group-mismatch (entity name specs)
  "What is wrong, if anything, with the specialisations SPECS of ENTITY's
method NAME against its default: ponyc's first complaint, or nil."
  (let* ((default (cl-find-if (lambda (m) (and (eq (shanks-method-name m) name)
                                               (not (shanks-method-guarded m))))
                              (shanks-entity-method-list entity))))
    (if (null default)
        (and (not (memq (shanks-entity-kind entity) '(trait interface)))
             (null (cdr specs))
             ;; One may come from a trait or interface it provides.
             (not (cl-some (lambda (p)
                             (let ((ty (ignore-errors (shanks-check-resolve p t))))
                               (and (eq (car-safe ty) 'nom)
                                    (ignore-errors (shanks-check-find-method ty name)))))
                           (shanks-entity-provides entity)))
             (format "'%s' has an iftype specialization but no default method (without a guard)" name))
      (cl-some
       (lambda (s)
         (cond ((and (not (shanks-method-partial default)) (shanks-method-partial s))
                "specialization is partial but the default is not")
               ((and (memq 'noalloc (shanks-method-annotations default))
                     (not (memq 'noalloc (shanks-method-annotations s))))
                "specialization is not 'noalloc' but the default is")
               ((not (eq (shanks-check--method-cap default) (shanks-check--method-cap s)))
                "specialization receiver capability does not match the default")
               ((not (eq (shanks-method-kind default) (shanks-method-kind s)))
                "specialization method kind does not match the default")
               ((/= (length (shanks-method-tparams default)) (length (shanks-method-tparams s)))
                "specialization has a different number of type parameters than the default")
               ((cl-some (lambda (d e) (not (equal (nth 1 d) (nth 1 e))))
                         (shanks-method-tparams default) (shanks-method-tparams s))
                "specialization type parameter constraint does not match the default")
               ((/= (length (shanks-method-params default)) (length (shanks-method-params s)))
                "specialization has a different number of parameters than the default")
               ;; As written: the guard narrows the type's parameters
               ;; alike on both sides.
               ((cl-some (lambda (d e) (not (equal (nth 1 d) (nth 1 e))))
                         (shanks-method-params default) (shanks-method-params s))
                "specialization parameter type does not match the default")
               ((let ((dr (shanks-method-ret default)) (sr (shanks-method-ret s)))
                  (and dr sr (not (equal dr sr))
                       (let ((dt (ignore-errors (shanks-check-resolve dr t)))
                             (st (ignore-errors (shanks-check-resolve sr t))))
                         (and dt st
                              (not (shanks-check--mentions-unknown-p dt))
                              (not (shanks-check--mentions-unknown-p st))
                              (not (shanks-check-subtype-p st dt))))))
                "specialization return type is not a subtype of the default return type")))
       specs))))

(defun shanks-check--mentions-viewpoint (type)
  "Whether TYPE has a viewpoint in it: an arrow, or a type parameter
viewed through something."
  (cond ((not (consp type)) nil)
        ((memq (car type) '(arrow view see)) t)
        (t (or (shanks-check--mentions-viewpoint (car type))
               (shanks-check--mentions-viewpoint (cdr type))))))

(defun shanks-check--guard-key (guard method)
  "GUARD, of METHOD, with each subject made comparable with another
method's: its capabilities written in, and METHOD's own type parameters
by position."
  (let ((tps (mapcar #'car (shanks-method-tparams method))))
    (cl-labels
        ((key (ty)
           (pcase ty
             (`(nom ,n ,args)
              (let ((i (cl-position n tps)))
                (list 'nom (if i (list 'tparam i) n) (mapcar #'key args) (gethash ty shanks-caps))))
             ((pred consp) (cons (car ty) (mapcar #'key (cdr ty))))
             (_ ty)))
         (walk (g)
           (pcase g
             (`(sub ,s ,τ) (list 'sub (key s) τ))
             (`(,k . ,gs) (cons k (mapcar #'walk gs)))
             (_ g))))
      (walk guard))))

;;; Programs

;; ponyc's use command: each scheme, whether it may have an alias, and
;; what its locator must be.  (Guards aren't kept by the parser.)
(defconst shanks-check--use-schemes
  '(("package:" . t) ("lib:") ("path:") ("cincludedir:") ("cdefine:") ("test:" . t))
  "The schemes a use command's URI may start with, and whether each may
have an alias.")

(defvar shanks-check-magic-paths nil
  "Package names and the directories they load from, ahead of any other
place, as ponyc's module_add_magic_path sets them: (NAME . DIR).")

(defvar shanks-check-safe-packages nil
  "If non-nil, the only packages that may do C FFI, as ponyc's --safe
sets them: a package not among them can't have C source files.")

(defvar shanks-check-output-directory nil
  "Where ponyc would write its objects, as --output says, if given: a C
shim's object goes there.")

(defvar shanks-check-target-triple nil
  "The target ponyc would compile for, as --triple says, if not the
machine's own: a C shim is compiled for it.")

(defconst shanks-check--c-keywords
  '("auto" "break" "case" "char" "const" "continue" "default" "do" "double"
    "else" "enum" "extern" "float" "for" "goto" "if" "inline" "int" "long"
    "register" "restrict" "return" "short" "signed" "sizeof" "static" "struct"
    "switch" "typedef" "union" "unsigned" "void" "volatile" "while" "_Bool")
  "C's keywords.")

(defconst shanks-check--c-type-words
  '("char" "const" "double" "float" "int" "long" "short" "signed" "unsigned"
    "void" "volatile" "_Bool" "static" "extern" "register" "inline" "restrict")
  "C's words that a declaration's type is made of.")

(defun shanks-check--c-undeclared (file)
  "The first identifier the C source FILE uses that it doesn't declare,
as clang reports it: (LINE NAME), or nil.  Only for a file with no
preprocessor lines, whose every name is in the file itself; its
declarations are the names after a type's words (or `*'), and struct,
union and enum tags."
  (with-temp-buffer
    (insert-file-contents file)
    (goto-char (point-min))
    (unless (re-search-forward "^[ \t]*#" nil t)
      (goto-char (point-min))
      (let ((tokens nil) (line 1))
        ;; Identifiers, punctuation and numbers, without comments or strings.
        (while (not (eobp))
          (cond ((looking-at "\n") (cl-incf line) (forward-char))
                ((looking-at "[ \t\r\f]+") (goto-char (match-end 0)))
                ((looking-at "/\\*\\(.\\|\n\\)*?\\*/")
                 (cl-incf line (cl-count ?\n (match-string 0))) (goto-char (match-end 0)))
                ((looking-at "//.*") (goto-char (match-end 0)))
                ((looking-at "\"\\(\\\\.\\|[^\"\\\\\n]\\)*\"\\|'\\(\\\\.\\|[^'\\\\\n]\\)*'")
                 (push (list 'lit line) tokens) (goto-char (match-end 0)))
                ((looking-at "[A-Za-z_][A-Za-z0-9_]*")
                 (push (list 'id line (match-string 0)) tokens) (goto-char (match-end 0)))
                ((looking-at "[0-9][A-Za-z0-9_.]*")
                 (push (list 'lit line) tokens) (goto-char (match-end 0)))
                ((looking-at "->") (push (list 'punct line "->") tokens) (forward-char 2))
                (t (push (list 'punct line (string (char-after))) tokens) (forward-char))))
        (let* ((toks (vconcat (nreverse tokens)))
               (n (length toks))
               (declared nil)
               (text (lambda (i) (and (< -1 i n) (nth 2 (aref toks i)))))
               (typey (lambda (i)
                        (let ((j i))
                          (while (equal (funcall text j) "*") (cl-decf j))
                          (or (member (funcall text j) shanks-check--c-type-words)
                              ;; struct S x, or a typedef's name before x
                              (and (eq (car-safe (and (< -1 j n) (aref toks j))) 'id)
                                   (member (funcall text (1- j)) '("struct" "union" "enum")))
                              (and (eq (car-safe (and (< -1 j n) (aref toks j))) 'id)
                                   (member (funcall text j) declared)
                                   (member (funcall text (1- j)) '("typedef"))))))))
          (dotimes (i n)
            (let ((tk (aref toks i)))
              (when (and (eq (car tk) 'id)
                         (not (member (nth 2 tk) shanks-check--c-keywords))
                         (or (funcall typey (1- i))
                             (member (funcall text (1- i)) '("struct" "union" "enum" "goto"))
                             ;; a declaration list: int a, b
                             (and (equal (funcall text (1- i)) ",")
                                  (cl-loop for j downfrom (- i 2) to 0
                                           for x = (funcall text j)
                                           until (member x '(";" "{" "}" "(" ")" "="))
                                           thereis (member x shanks-check--c-type-words)))
                             ;; a label
                             (equal (funcall text (1+ i)) ":")))
                (push (nth 2 tk) declared))))
          (cl-loop for i below n
                   for tk = (aref toks i)
                   when (and (eq (car tk) 'id)
                             (not (member (nth 2 tk) shanks-check--c-keywords))
                             (not (member (nth 2 tk) declared))
                             (not (member (funcall text (1- i)) '("." "->"))))
                   return (list (nth 1 tk) (nth 2 tk))))))))

(defun shanks-check--c-shim-problems (dir)
  "Report what ponyc's C shim pass would about the C source files in
DIR: a cross build with no sysroot to find, an object path too long, a
name a file doesn't declare."
  (let ((cs (directory-files dir t "\\.c\\'" t)))
    (when cs
      (cond
       ((and shanks-check-target-triple
             (not (cl-some #'file-directory-p
                           (list (concat "/usr/" shanks-check-target-triple)
                                 (concat "/usr/local/" shanks-check-target-triple)))))
        (shanks-check--report
         (format "cross-compiling for %s requires --sysroot=<path>" shanks-check-target-triple)
         nil))
       (t
        (let ((index 0))
          (dolist (c cs)
            (let* ((base (file-name-sans-extension (file-name-nondirectory c)))
                   (obj (format "%s/main-%s.shim.%d.o"
                                (or shanks-check-output-directory ".") base index)))
              (cl-incf index)
              (if (>= (length obj) 4096)
                  (shanks-check--report "output path for C shim object is too long" nil)
                (let ((u (shanks-check--c-undeclared c)))
                  (when u
                    (let ((shanks-check--file c) (shanks-check--line (car u)))
                      (shanks-check--report
                       (format "use of undeclared identifier '%s'" (cadr u)) nil)))))))))))))

(defvar shanks-check-test-use-handler nil
  "How ponyc's UseTest sets up its handler for the test: scheme, as
\(ALIAS GUARD RETURN): whether it takes an alias or a guard, and whether
it succeeds; nil for the scheme's ordinary use.")

(defun shanks-check--test-use-handler (source)
  "The test: handler settings that SOURCE, a program ponyc's UseTest
checks, ends by stating in a comment, as extract-ponyc-tests.py writes
them; else nil."
  (and (string-match "// ponyc test use handler: alias \\(\\w+\\) guard \\(\\w+\\) return \\(\\w+\\)"
                     source)
       (mapcar (lambda (i) (equal (match-string i source) "true")) '(1 2 3))))

(defun shanks-check--use-ok (uri alias &optional guard)
  "Report what is wrong with the use command for URI with ALIAS and GUARD."
  (let* ((colon (string-search ":" uri))
         (scheme (if colon (substring uri 0 (1+ colon)) "package:"))
         (locator (if colon (substring uri (1+ colon)) uri))
         (known (assoc scheme shanks-check--use-schemes))
         (test (and (equal scheme "test:") shanks-check-test-use-handler)))
    (cond
     ((null known)
      (shanks-check--report (format "Use scheme %s not found" scheme) nil))
     ((and alias (if test (not (nth 0 test)) (not (cdr known))))
      (shanks-check--report (format "Use scheme %s may not have an alias" scheme) nil))
     ((and guard test (not (nth 1 test)))
      (shanks-check--report (format "Use scheme %s may not have a guard" scheme) nil))
     ((and test (not (nth 2 test)))
      (shanks-check--report (format "Use scheme %s failed for %s" scheme locator) nil))
     ((and (equal scheme "cincludedir:") (equal locator ""))
      (shanks-check--report "cincludedir: requires a path" nil))
     ((equal scheme "cdefine:")
      (let ((name (substring locator 0 (string-search "=" locator))))
        (cond ((equal name "")
               (shanks-check--report "cdefine: requires a macro name" nil))
              ((not (let ((case-fold-search t))
                      (string-match-p "\\`[A-Za-z_][A-Za-z0-9_]*\\'" name)))
               (shanks-check--report
                "cdefine: macro name (the text before '=') must be a C identifier" nil))))))))

(defconst shanks-check--late-errors
  '(("cross-compiling" . "c") ("output path for C shim object is too long" . "c")
    ("use of undeclared identifier" . "c")
    ("reached the maximum type instantiation depth" . "reach")
    ("shift amount greater than type width" . "ir")
    ("conflicting calls for FFI function" . "ir")
    ("conflicting declarations for FFI function" . "ir")
    ("as an FFI name: name is already in use by the internal ABI" . "ir"))
  "Errors that ponyc gives after its finaliser pass, and the pass that
gives each: its C shim pass, reachability, code generation.")

(defconst shanks-check--pass-order
  '("parse" "syntax" "sugar" "scope" "import" "name" "flatten" "traits" "docs"
    "refer" "expr" "completeness" "verify" "final" "c" "reach" "paint" "ir"
    "bitcode" "all")
  "ponyc's passes, in order.")

(defun shanks-check--late-pass (msg)
  "The pass after ponyc's finaliser that gives the error MSG, or nil."
  (cdr (cl-find-if (lambda (l) (string-match-p (regexp-quote (car l)) msg))
                   shanks-check--late-errors)))

(defun shanks-check-modules (modules &optional builtin-modules)
  "Check MODULES, with the types of BUILTIN-MODULES (checked less) also
in scope.  Return the errors, in order: (FILE LINE MESSAGE)."
  (let ((shanks-check--entities (make-hash-table :test 'eq))
        (shanks-check--package-entities (make-hash-table :test 'equal))
        (shanks-check--canonical (make-hash-table :test 'eq))
        (shanks-check--by-canonical (make-hash-table :test 'eq))
        (shanks-check--file-uses (make-hash-table :test 'equal))
        ;; Rules recurse as deeply as the types they compare.
        (max-lisp-eval-depth (max max-lisp-eval-depth 20000))
        (shanks-check--errors nil)
        (shanks-check--ffi-functions nil)
        (shanks-check--tparams nil))
    ;; The program's own types first, then the others in the order given;
    ;; the first definition of a name wins.
    (when shanks-check-node-types
      (setq shanks-check-last-entities shanks-check--entities))
    (setq shanks-check--ffi-decls (make-hash-table :test 'equal))
    (dolist (m (append modules builtin-modules))
      (dolist (d (shanks-module-ffi m))
        (push d (gethash (cons (nth 4 d) (car d)) shanks-check--ffi-decls)))
      (puthash (shanks-module-file m)
               (cl-loop for u in (shanks-module-uses m)
                        when (and (consp u) (stringp (car u)) (cadr u))
                        collect (cons (cadr u) (car u)))
               shanks-check--file-uses)
      (dolist (e (shanks-module-entities m))
        (unless (gethash (shanks-entity-name e) shanks-check--entities)
          (puthash (shanks-entity-name e) e shanks-check--entities))
        (let ((own (or (gethash (shanks-entity-package e) shanks-check--package-entities)
                       (puthash (shanks-entity-package e) (make-hash-table :test 'eq)
                                shanks-check--package-entities))))
          (unless (gethash (shanks-entity-name e) own)
            (puthash (shanks-entity-name e) e own)))))
    (shanks-check--note-canonical-names)
    (let ((shanks-check-node-targets (or shanks-check-node-targets (make-hash-table :test 'eq)))
          (c-directive-packages nil))
      (dolist (m modules)
        (let ((shanks-check--file (shanks-module-file m))
              (shanks-check--line 1))
          (dolist (u (shanks-module-uses m))
            (when (and (consp u) (stringp (car u)))
              (shanks-check--use-ok (car u) (cadr u) (nth 2 u))
              (when (nth 2 u)
                (let ((shanks-check--line (nth 3 u)))
                  (shanks-check--use-guard-rules (nth 2 u))))))
          ;; The parser's syntax-pass errors that leave the rest to check.
          (dolist (se (gethash m shanks-module-syntax-errors))
            (let ((shanks-check--line (car se)))
              (shanks-check--report (cadr se) nil)))
          ;; Each package used must load: a directory of Pony source
          ;; files, and C ones only where C FFI is allowed (ponyc's
          ;; package loading).
          (dolist (u (shanks-module-uses m))
            (let* ((name (if (consp u) (car u) u))
                   (name (and (stringp name)
                              (if (string-prefix-p "package:" name) (substring name 8) name)))
                   (dir (and name (not (string-match-p ":" name))
                             (or (cdr (assoc name shanks-check-magic-paths))
                                 (and (shanks-module-file m)
                                      (file-name-absolute-p (shanks-module-file m))
                                      (ignore-errors
                                        (shanks-check--find-package
                                         name (file-name-directory (shanks-module-file m)))))))))
              (when (and dir (file-directory-p dir))
                (let ((shanks-check--line (or (and (consp u) (nth 3 u)) 1))
                      (problem
                       (cond ((not (cl-some #'file-regular-p
                                            (directory-files dir t "\\.pony\\'" t)))
                              (format "no Pony source files in module '%s'" dir))
                             ((and shanks-check-safe-packages
                                   (not (member name shanks-check-safe-packages))
                                   (directory-files dir nil "\\.c\\'" t 1))
                              "this module isn't allowed to do C FFI, so its C source files can't be compiled as shims"))))
                  (if problem
                      (progn
                        (shanks-check--report problem nil)
                        (shanks-check--report (format "can't load module '%s'" name) nil))
                    (shanks-check--c-shim-problems dir))))))
          ;; A cdefine: or cincludedir: is for the package's C source
          ;; files, so a package with none can't have one (ponyc's C shim
          ;; pass), reported once.
          (let ((directive (cl-find-if
                            (lambda (u) (and (consp u) (stringp (car u))
                                             (string-match-p "\\`c\\(define\\|includedir\\):"
                                                             (car u))))
                            (shanks-module-uses m)))
                (dir (and (shanks-module-file m)
                          (file-name-directory (expand-file-name (shanks-module-file m))))))
            (when (and directive
                       (not (member (or dir (shanks-module-file m)) c-directive-packages))
                       (not (and dir (file-directory-p dir)
                                 (directory-files dir nil "\\.c\\'" t 1))))
              (push (or dir (shanks-module-file m)) c-directive-packages)
              (let ((shanks-check--line (or (nth 3 directive) 1)))
                (shanks-check--report
                 "cdefine:/cincludedir: in a module with no C source files" nil))))
          ;; Its FFI declarations' types, as ponyc's expr pass resolves them.
          (dolist (d (shanks-module-ffi m))
            (let ((shanks-check--line (or (nth 5 d) shanks-check--line)))
              (shanks-check--ffi-declaration-rules d)))
          ;; A package alias is a name too.
          (dolist (u (shanks-module-uses m))
            (when (and (consp u) (cadr u))
              (let ((alias (if (stringp (cadr u)) (intern (cadr u)) (cadr u)))
                    (shanks-check--line (or (nth 3 u) shanks-check--line)))
                ;; As ponyc's check_id_module.
                (shanks-check--id-ok-rules alias "module" '(lower underscore))
                (shanks-check--name-ok-rules alias))))
          (dolist (e (shanks-module-entities m))
            (shanks-check-entity-definition e))))
      ;; ponyc's finaliser pass: with every body checked, what each call
      ;; calls is known.
      (dolist (m modules)
        (let ((shanks-check--file (shanks-module-file m)))
          (dolist (e (shanks-module-entities m))
            (when (and (eq (shanks-entity-kind e) 'actor) (eq (shanks-entity-name e) 'Main)
                       ;; Not where there is no Env to take, as in a test's builtin.
                       (shanks-check-entity 'Env))
              ;; As ponyc's verify_main_create.
              (let* ((added (shanks-check--default-ctor e))
                     (f (or (cl-find 'create (shanks-entity-method-list e) :key #'shanks-method-name)
                            added)))
                (when f
                  (let ((shanks-check--entity e) (shanks-check--method f)
                        (shanks-check--line (or (shanks-method-line f) (shanks-entity-line e)
                                                shanks-check--line)))
                    (shanks-check--main-create-rules f (and (eq f added) t))))))
            (when (memq (shanks-entity-kind e) '(class actor struct primitive))
              (dolist (f (shanks-entity-method-list e))
                (when (and (eq (shanks-method-name f) '_final) (eq (shanks-method-kind f) 'fun))
                  (let ((shanks-check--entity e) (shanks-check--method f)
                        (shanks-check--line (or (shanks-method-line f) shanks-check--line)))
                    (shanks-check--finaliser-rules f)))
                (when (and (eq (shanks-method-name f) 'runtime_override_defaults)
                           (eq (shanks-entity-kind e) 'actor) (eq (shanks-entity-name e) 'Main))
                  (let ((shanks-check--entity e) (shanks-check--method f)
                        (shanks-check--line (or (shanks-method-line f) shanks-check--line)))
                    (shanks-check--runtime-override-rules f)))))))))
    ;; ponyc keeps its errors in source order, and runs its verify pass
    ;; only if no earlier pass found an error.
    (let ((errors (nreverse shanks-check--errors)))
      ;; A type name that can't be found stops ponyc's name pass where
      ;; it is (names_nominal's AST_FATAL ends the visit), so the same
      ;; name again on that line isn't reported.  (How far the visit
      ;; stops is narrowed to the line here: ponyc's tests show no more.)
      (let ((seen nil))
        (setq errors (cl-remove-if
                      (lambda (e)
                        (and (string-prefix-p "can't find definition of '" (nth 2 e))
                             (let ((key (list (nth 0 e) (nth 1 e) (nth 2 e))))
                               (prog1 (member key seen) (push key seen)))))
                      errors)))
      ;; The passes after the finaliser run only if the type system
      ;; found nothing, and each only if those before it found nothing.
      (let ((late (delete-dups (delq nil (mapcar (lambda (e) (shanks-check--late-pass (nth 2 e)))
                                                 errors)))))
        (when late
          (setq errors
                (if (cl-some (lambda (e) (not (shanks-check--late-pass (nth 2 e)))) errors)
                    (cl-remove-if (lambda (e) (shanks-check--late-pass (nth 2 e))) errors)
                  (let ((first (car (sort late (lambda (a b)
                                                 (< (cl-position a shanks-check--pass-order :test #'equal)
                                                    (cl-position b shanks-check--pass-order :test #'equal)))))))
                    (cl-remove-if-not (lambda (e) (equal (shanks-check--late-pass (nth 2 e)) first))
                                      errors))))))
      (when (cl-some (lambda (e) (not (shanks-check--verify-error-p (nth 2 e)))) errors)
        (setq errors (cl-remove-if (lambda (e) (shanks-check--verify-error-p (nth 2 e))) errors)))
      ;; Nor its later passes, if its scope pass found one; nor its
      ;; expr pass, if its refer pass found one.
      (when (shanks-check--errors-matching errors shanks-check--early-errors)
        (setq errors (shanks-check--errors-matching errors shanks-check--early-errors)))
      (when (cl-some (lambda (e) (shanks-check--refer-only-error-p (nth 2 e))) errors)
        (setq errors (shanks-check--errors-matching
                      errors (append shanks-check--early-errors shanks-check--refer-errors))))
      (cl-stable-sort errors (lambda (a b) (< (or (nth 1 a) 0) (or (nth 1 b) 0)))))))

;;; Checking programs

(declare-function shanks-source-files "shanks" (path))
(declare-function shanks--find-package "shanks" (name from-dir))

(defvar shanks-check--package-cache (make-hash-table :test 'equal)
  "Map from a file name to (MODIFICATION-TIME . MODULE).")

(defun shanks-check--parse-file-cached (file package)
  (let ((time (file-attribute-modification-time (file-attributes file)))
        (cached (gethash file shanks-check--package-cache)))
    (if (and cached (equal (car cached) time))
        (cdr cached)
      (let ((module (condition-case nil
                        (let ((shanks--package package)) (shanks-parse-file file))
                      (error nil))))
        (puthash file (cons time module) shanks-check--package-cache)
        module))))

(defun shanks-check--test-module-p (module)
  "Whether MODULE is a package's unit tests, which only matter to the
package's own test program: it uses pony_test."
  (cl-some (lambda (u) (equal (if (consp u) (car u) u) "pony_test"))
           (shanks-module-uses module)))

(defun shanks-check--used-packages (modules dir)
  "Modules of the packages that MODULES use, found from DIR, and of the
packages those use in turn."
  (let ((seen nil) (result nil) (queue (list (cons modules dir))))
    (while queue
      (shanks-let (((mods . from) (pop queue)))
        (dolist (m mods)
          (dolist (use (shanks-module-uses m))
            (let* ((name (if (consp use) (car use) use))
                   (pkg (and (stringp name) (not (string-match-p ":" name))
                             (shanks-check--find-package name from))))
              (when (and pkg (not (member pkg seen)))
                (push pkg seen)
                (let ((pmods (cl-remove-if
                              (lambda (m) (and m (not (equal name "pony_test"))
                                               (shanks-check--test-module-p m)))
                              (delq nil (mapcar (lambda (f) (shanks-check--parse-file-cached f name))
                                                (directory-files pkg t "\\.pony\\'"))))))
                  (setq result (append result pmods))
                  (push (cons pmods pkg) queue))))))))
    result))

(defun shanks-check--find-package (name from)
  "The directory of package NAME, preferring ponyc's own packages to the
stand-ins that come with Shanks, since the checker wants the real API."
  (let ((real (or (cdr (assoc name shanks-check-magic-paths))
                  (and shanks-check-builtin-directory
                   (let ((d (expand-file-name name (file-name-directory
                                                    (directory-file-name shanks-check-builtin-directory)))))
                     (and (file-directory-p d) d))))))
    (or real (ignore-errors (shanks--find-package name from)))))

(defun shanks-check-program (modules dir)
  "Check MODULES, the main package of a program in DIR.  Return the errors."
  (let* ((builtin (shanks-check-real-builtin))
         (shanks-check--partial-world (null builtin))
         (used (shanks-check--used-packages modules dir)))
    (shanks-check-modules modules (append builtin used))))


(defun shanks-check-path (path)
  "Check the Pony program in PATH, a file or a directory, and return the
errors: (FILE LINE MESSAGE)."
  (let* ((path (expand-file-name path))
         (dir (if (file-directory-p path) path (file-name-directory path)))
         (files (if (file-directory-p path) (shanks-source-files path) (list path)))
         (syntax nil)
         (modules (let ((shanks--package "$main"))
                    (delq nil
                          (mapcar (lambda (f)
                                    (condition-case err (shanks-parse-file f)
                                      ;; ponyc's syntax pass reports every
                                      ;; error, and goes no further.
                                      (shanks-syntax-error
                                       (setq syntax (append syntax
                                                            (shanks-check-syntax-errors
                                                             err f (shanks-check-real-builtin))))
                                       nil)))
                                  files)))))
    (or syntax (shanks-check-program modules dir))))

(defun shanks-check-buffer-program (module file &optional only-module)
  "Check MODULE, the parse of a buffer visiting FILE (or nil), together
with the other source files in FILE's directory, as `shanks-run-buffer'
would run them.  Return the errors in MODULE: (LINE MESSAGE).
ONLY-MODULE means to check only MODULE's code, with the other files'
types in scope as a library's are: much quicker in a large package."
  (let* ((dir (if file (file-name-directory file) default-directory))
         (others (and file
                      (delq nil
                            (mapcar (lambda (f)
                                      (unless (file-equal-p f file)
                                        (shanks-check--parse-file-cached f "$main")))
                                    (shanks-source-files dir)))))
         (defines-main (lambda (m)
                         (cl-some (lambda (e) (eq (shanks-entity-name e) 'Main))
                                  (shanks-module-entities m)))))
    (when (funcall defines-main module)
      (setq others (cl-remove-if defines-main others)))
    (let ((own (mapcar (lambda (e) (or (shanks-entity-file e) file))
                       (shanks-module-entities module))))
      (cl-loop for e in (if only-module
                            (let* ((builtin (shanks-check-real-builtin))
                                   (shanks-check--partial-world (null builtin))
                                   (used (shanks-check--used-packages (cons module others) dir)))
                              (shanks-check-modules (list module) (append others builtin used)))
                          (shanks-check-program (cons module others) dir))
               when (or (null (nth 0 e)) (member (nth 0 e) own)
                        (and file (nth 0 e) (file-equal-p (nth 0 e) file)))
               collect (cdr e)))))

(defun shanks-check-format-error (e)
  (let ((file (nth 0 e)))
    (format "%s:%s: %s"
            (cond ((null file) "?")
                  ((string-prefix-p (expand-file-name default-directory) (expand-file-name file))
                   (file-relative-name file))
                  (t file))
            (or (nth 1 e) "?") (nth 2 e))))

;;; ponyc's own tests

(defun shanks-check--find-builtin ()
  "Where ponyc's builtin package is: on PONYPATH, beside the ponyc
program, or where ponyup puts it."
  (let ((candidates
         (append (split-string (or (getenv "PONYPATH") "") path-separator t)
                 (let ((ponyc (executable-find "ponyc")))
                   (and ponyc
                        (let ((dir (file-name-directory (file-truename ponyc))))
                          (list (expand-file-name "../packages" dir)
                                (expand-file-name "../lib/pony/packages" dir)))))
                 (file-expand-wildcards (expand-file-name "~/.local/share/ponyup/ponyc-*/packages"))
                 (file-expand-wildcards "/usr/local/lib/pony/*/packages")
                 (file-expand-wildcards "/usr/lib/pony/*/packages"))))
    (cl-loop for dir in candidates
             for b = (expand-file-name "builtin" dir)
             when (file-exists-p (expand-file-name "builtin.pony" b)) return b)))

(defvar shanks-check-builtin-directory (shanks-check--find-builtin)
  "ponyc's builtin package, whose declarations the checker needs for
real programs.  Without it, the checker still checks what it can, but
cannot know the types of numbers, strings and the like.")

(defvar shanks-check--real-builtin nil)

(defun shanks-check-real-builtin ()
  "The modules of ponyc's builtin package, parsed, or nil."
  (or shanks-check--real-builtin
      (and shanks-check-builtin-directory
           (setq shanks-check--real-builtin
                 (let ((shanks--package "builtin"))
                   (mapcar #'shanks-parse-file
                           (directory-files shanks-check-builtin-directory t "\\.pony\\'")))))))

(defvar shanks-oracle-builtin)
(defvar shanks-oracle-cases)

(defconst shanks-check--syntax-pass-errors
  '(" cannot specify " " must specify body" " must specify return type" "s are not allowed"
    "a bare lambda can only" "a bare lambda cannot"
    "can only use 'this' for a viewpoint in a" "Main must be an actor"
    "the Main actor cannot have type parameters" "Can't have fields in "
    "type. Can only be interfaces, traits and intersects of those"
    "return must occur in a method body" "A return in a constructor or a behaviour can't return a value"
    "Can't call an FFI function in a default method or behavior"
    "a 'noalloc' annotation cannot appear on an interface method"
    "generic types cannot be exported directly" "only public types can be exported"
    "traits and interfaces cannot be exported"
    "exported type alias must have a target type" "Local variables cannot be embedded"
    "object literal fields must be initialized" "use a named capture to capture 'this'"
    "value missing for lambda expression capture" "methods with bodies must put docstrings in the body"
    "can't specify a capability in a provides type" "can't specify ephemeral"
    "arrow types can't be used as type constraints" "tuple types can't be used as type constraints"
    "in a type, 'this' can only be used as a viewpoint" "refcaps cannot appear to the right of a viewpoint"
    "'this' cannot appear to the right of a viewpoint" "a capability set can only appear in a type constraint"
    "a type cannot be only a capability" "FFIs cannot take named arguments"
    "FFIs parameters cannot have default values")
  "Errors of ponyc's syntax pass that the checker, not the parser, finds.")

(defun shanks-check-syntax-errors (err file &optional builtin-modules)
  "The errors, (FILE LINE MESSAGE), of the syntax error ERR in FILE, as
ponyc's syntax pass reports them: the parser's, and the syntax pass's
others, which the checker finds in what the parser could convert.
Those on a line come before the parser's, as they are a definition's,
which ponyc checks before what is within it."
  (let* ((parsed (or (nth 4 err) (list (list (nth 2 err) (or (nth 3 err) (nth 1 err))))))
         (module (nth 5 err))
         (checked (and module
                       (cl-remove-if-not
                        (lambda (e) (cl-some (lambda (m) (string-match-p (regexp-quote m) (nth 2 e)))
                                             shanks-check--syntax-pass-errors))
                        (ignore-errors (shanks-check-modules (list module) builtin-modules)))))
         (all (append (cl-loop for e in checked collect (list 0 (nth 1 e) (nth 2 e)))
                      (cl-loop for e in parsed collect (list 1 (car e) (cadr e))))))
    (mapcar (lambda (e) (list file (nth 1 e) (nth 2 e)))
            (cl-stable-sort all (lambda (a b)
                                  (let ((la (or (nth 1 a) 0)) (lb (or (nth 1 b) 0)))
                                    (if (/= la lb) (< la lb) (< (car a) (car b)))))))))

(defun shanks-check-source (source &optional builtin)
  "Check the Pony SOURCE, with BUILTIN (source) as the builtin package.
Return the errors: (FILE LINE MESSAGE), or the syntax error as one."
  (condition-case err
      (let* ((builtin-module (and builtin
                                  (let ((shanks--package "builtin"))
                                    (shanks-parse-string builtin "builtin.pony"))))
             (module (let ((shanks--package "$main"))
                       (shanks-parse-string source "main.pony"))))
        (shanks-check-modules (list module) (and builtin-module (list builtin-module))))
    (shanks-syntax-error
     (shanks-check-syntax-errors
      err "main.pony"
      (and builtin (let ((shanks--package "builtin"))
                     (list (shanks-parse-string builtin "builtin.pony"))))))))

(defconst shanks-check--name-errors
  '("can't find" "can't reuse name" "type parameter shadows existing type" "can't be infinitely recursive" "match must have at least one case" "appears after use" "type arguments" "outside its constraint"
    "undefined variable" "can't use a consumed" "is consumed when the loop exits"
    "consumed identifier in a try expression unless" "can't consume from an outer scope in a loop condition"
    ;; (ponyc's verify pass, but it goes no further with the method.)
    "can't reassign to a consumed field in an expression if there is a partial call" "a then clause that this" "can't consume a let or embed field"
    "the left side is undefined" "not assigned a value" "must be in a loop"
    "unreachable code" "can't read from '_'" "can't reassign to a let local"
    "let or embed definition more than once" "this parameter must be sendable"
    "left side must be something that can be assigned to" "consume must take"
    "differs only in case from"
    "constraint contains a tuple" "constraint contains an arrow type"
    "can't apply a capability to a tuple type alias"
    "consuming a field is only allowed if it is reassigned in the same expression"
    "You can't consume an expression that isn't local")
  "Errors that ponyc reports before its expr pass.")

(defconst shanks-check--refer-errors
  (cl-set-difference shanks-check--name-errors
                     '("not assigned a value" "unreachable code") :test #'equal)
  "The name errors that ponyc's expr pass never reports.  The two left
out are expr's, but Shanks's checker finds some of ponyc's refer errors
as these.")

(defconst shanks-check--early-errors
  '("which differs from 'this' only by case"
    "generic types cannot be exported directly" "only public types can be exported"
    "can't mix method kinds in overloaded" "has no default method (without a guard)"
    "duplicate default for overloaded"
    "ifdef condition will never be true" "ifdef condition is always true"
    "use guard condition will never be true"
    "match captures may not be declared with `var`, use `let`"
    "capture types cannot be inferred, please specify type of"
    "can't capture a tuple, change this into a tuple of capture expressions"
    "cannot start with underscores" "must start a-z" "must start A-Z"
    "cannot contain underscores" "cannot contain double underscores"
    "cannot have a trailing underscore" "cannot contain prime (')"
    "prime(') can only appear at the end of" " name cannot be \""
    "can only use 'this' for a viewpoint in a box function"
    "cannot specify bareness" "cannot specify receiver capability"
    "cannot specify return type" "cannot specify ?" "cannot specify body"
    "must specify body" "s are not allowed"
    "a bare lambda can only" "a bare lambda cannot"
    "a 'noalloc' annotation cannot appear on an interface method"
    "the subtype in an iftype" "iftype subtype is a tuple but"
    "must have the same cardinality" "all branches of an 'or' guard must constrain the same type parameter"
    "Main must be an actor" "return must occur in a method body" "name cannot be \"_\"" "cannot specify default capability"
    "Can't have fields in " "in a provides type" "invalid provides type"
    "traits and interfaces can't be recursive"
    "Use scheme " "cincludedir: requires a path" "cdefine: "
    "no Pony source files in module" "can't load module" "isn't allowed to do C FFI"
    "can't use '_' as a type name" "can't have a case with `_` only"
    "annotation can only appear on" "annotation isn't valid here"
    "cannot both appear on the same method" "duplicate 'inline' annotations"
    "cannot be exported" "only type aliases for a single concrete type"
    ;; Its syntax pass's, for a tuple or arrow written in a constraint;
    ;; not its flatten pass's for a tuple through an alias, which ends
    ;; with the same words.
    (start "tuple types can't be used as type constraints")
    (start "arrow types can't be used as type constraints"))
  "Errors that ponyc reports in its syntax and scope passes, which
Shanks's checker finds too.  An entry (start M) is a message that starts
with M, the others are part of one.")

(defun shanks-check--errors-matching (errors messages)
  "The ERRORS whose message contains one of MESSAGES, or starts with M
for one written (start M); for ponyc's early passes' messages, those its
scope pass reports too."
  (cl-remove-if-not (lambda (e) (or (and (eq messages shanks-check--early-errors)
                                         (gethash e shanks-check--scope-errors))
                                    (cl-some (lambda (m)
                                               (if (consp m)
                                                   (string-prefix-p (cadr m) (nth 2 e))
                                                 (string-match-p (regexp-quote m) (nth 2 e))))
                                             messages)))
                    errors))

(defun shanks-check--errors-by-pass (errors pass)
  "The ERRORS that ponyc would report when stopping after PASS."
  (let ((at (cl-position pass shanks-check--pass-order :test #'equal)))
    (when at
      (setq errors
            (cl-remove-if
             (lambda (e)
               (let ((late (shanks-check--late-pass (nth 2 e))))
                 (and late (> (cl-position late shanks-check--pass-order :test #'equal)
                              at))))
             errors))))
  (cond
   ((equal pass "parse") nil)
   ((member pass '("syntax" "sugar" "scope" "import"))
    (shanks-check--errors-matching errors shanks-check--early-errors))
   ((member pass '("name" "flatten" "traits" "docs" "refer"))
    (shanks-check--errors-matching errors (append shanks-check--early-errors
                                                  shanks-check--name-errors)))
   ;; ponyc stops after a pass that finds errors: one before expr
   ;; leaves only its own.
   ((shanks-check--errors-matching
     errors (cl-set-difference shanks-check--refer-errors
                               ;; Messages ponyc's expr pass gives too.
                               '("left side must be something that can be assigned to"
                                 "can't find" "this parameter must be sendable"
                                 "type arguments" "outside its constraint")
                               :test #'equal))
    (shanks-check--errors-matching errors (append shanks-check--early-errors
                                                  shanks-check--name-errors)))
   ;; ponyc's verify pass comes after expr.
   ((equal pass "expr")
    (cl-remove-if (lambda (e) (shanks-check--verify-error-p (nth 2 e))) errors))
   (t errors)))

(defun shanks-check--test-errors (src pass builtins root fixture)
  "The errors ponyc's test of the program SRC would see, running to
PASS with the builtin package BUILTINS.  ROOT is the directory the
test's FIXTURE files are in: (\"magic\" NAME PATH), (\"safe\"),
(\"output\" PATH) and (\"triple\" TRIPLE) are the options it sets."
  (let ((shanks-check-magic-paths
         (cl-loop for f in fixture when (equal (car f) "magic")
                  collect (cons (nth 1 f) (expand-file-name (nth 2 f) root))))
        (shanks-check-safe-packages (and (assoc "safe" fixture) '("builtin")))
        (shanks-check-output-directory (cadr (assoc "output" fixture)))
        (shanks-check-target-triple (cadr (assoc "triple" fixture))))
    (condition-case err
        (let ((shanks-check-test-use-handler (shanks-check--test-use-handler src))
              (module (let ((shanks--package "$main"))
                        (shanks-parse-string src "main.pony"))))
          (shanks-check--errors-by-pass
           (shanks-check-modules
            (cons module
                  ;; The packages the test gives as source, as magic
                  ;; paths.
                  (and shanks-check-magic-paths
                       (cl-remove-if-not
                        (lambda (m) (string-prefix-p root (or (shanks-module-file m) "")))
                        (shanks-check--used-packages (list module) root))))
            builtins)
           pass))
      (shanks-syntax-error (shanks-check-syntax-errors err nil builtins)))))

(defun shanks-check-conformance (dir &optional filter verbose)
  "Run the programs of the conformance suite in DIR (a copy of
spec/pony-0.78.2), and report how often the checker does what ponyc
does: accepts, rejects, gives exactly ponyc's messages, or the same
first error.  FILTER, a regexp, limits the cases by their directory.
VERBOSE lists disagreements.  Returns a plist of the counts."
  (let* ((cases (with-temp-buffer
                  (insert-file-contents (expand-file-name "pony-0.78.2.conformance" dir))
                  (goto-char (point-min))
                  (let (cs)
                    (condition-case nil
                        (while t (let ((f (read (current-buffer))))
                                   (when (eq (car-safe f) 'case) (push f cs))))
                      (end-of-file nil))
                    (nreverse cs))))
         (small (let ((shanks--package "builtin"))
                  (mapcar #'shanks-parse-file
                          (directory-files (expand-file-name "conformance/small/builtin" dir)
                                           t "\\.pony\\'"))))
         (real (shanks-check-real-builtin))
         (counts (list :accept 0 :accept-ok 0 :reject 0 :reject-ok 0
                       :errors 0 :errors-ok 0 :first 0 :first-ok 0 :crash 0)))
    (cl-flet ((bump (k) (plist-put counts k (1+ (plist-get counts k)))))
      (dolist (c cases)
        (let* ((d (nth 1 c))
               (part (lambda (k) (cdr (assq k (cddr c)))))
               (pass (symbol-name (car (funcall part 'pass))))
               (builtins (if (eq (car (funcall part 'builtin)) 'real) real small))
               (fixture (mapcar (lambda (f) (cons (symbol-name (car f)) (cdr f)))
                                (funcall part 'fixture)))
               (expect (car (funcall part 'expect)))
               (root (expand-file-name (concat "conformance/" d) dir)))
          (when (and (or (null filter) (string-match-p filter d)) builtins)
            (let* ((src (with-temp-buffer
                          (insert-file-contents (expand-file-name "main.pony" root))
                          (buffer-string)))
                   (errs (condition-case err (shanks-check--test-errors src pass builtins root fixture)
                           (error (bump :crash)
                                  (when verbose (message "CRASH %s: %S" d err))
                                  'crash)))
                   (msgs (and (listp errs) (mapcar (lambda (e) (nth 2 e)) errs)))
                   (prefix (lambda (want got) (and got (string-search want got)))))
              (pcase expect
                ('accept (bump :accept)
                         (if (and (listp errs) (null errs)) (bump :accept-ok)
                           (when verbose (message "FALSE %s: %s" d (car msgs)))))
                ('reject (bump :reject)
                         (if msgs (bump :reject-ok)
                           (when verbose (message "MISSED %s" d))))
                (`(errors . ,want)
                 (bump :errors)
                 (if (and (= (length want) (length msgs))
                          (cl-every prefix want msgs))
                     (bump :errors-ok)
                   (when verbose (message "%s %s: want %S got %S"
                                          (if msgs "INEXACT" "MISSED") d want msgs))))
                (`(first-error ,line ,want)
                 (bump :first)
                 (if (and errs (listp errs)
                          (eql (nth 1 (car errs)) line)
                          (funcall prefix want (car msgs)))
                     (bump :first-ok)
                   (when verbose (message "FIRST %s: want %s %S got %S"
                                          d line want (and (listp errs) (car errs)))))))))))
      (message "%S" counts)
      counts)))

(defun shanks-check-oracle (&optional file-filter verbose)
  "Run ponyc's unit tests for the type checker, as extracted by
tools/extract-ponyc-tests.py and loaded first, and report how often the
checker agrees.  FILE-FILTER, a regexp, limits
the test files.  VERBOSE lists disagreements."
  (let ((case-fold-search nil)            ; ponyc's tests compare with strstr
        (compile-ok 0) (compile-n 0) (reject-ok 0) (reject-n 0) (exact 0) (errors-n 0)
        (crashes 0) (false-errors (make-hash-table :test 'equal))
        (missed (make-hash-table :test 'equal))
        (builtin (let ((shanks--package "builtin"))
                   (shanks-parse-string shanks-oracle-builtin "builtin.pony")))
        (real-builtin (shanks-check-real-builtin)))
    (dolist (c shanks-oracle-cases)
      (shanks-let (((file name kind pass src expected real fixture) c))
        (when (and (or (null file-filter) (string-match-p file-filter file))
                   (or (not real) real-builtin))
          (let* ((root (and fixture (make-temp-file "shanks-fixture" t)))
                 (errs (progn
                        ;; The directories and files the test writes.
                        (dolist (f fixture)
                          (pcase (car f)
                            ("dir" (make-directory (expand-file-name (nth 1 f) root) t))
                            ("file" (make-directory (file-name-directory
                                                     (expand-file-name (nth 1 f) root))
                                                    t)
                             (with-temp-file (expand-file-name (nth 1 f) root)
                               (insert (nth 2 f))))))
                        (unwind-protect
                            (condition-case err
                                (shanks-check--test-errors
                                 src pass (if real real-builtin (list builtin)) root fixture)
                              (error (cl-incf crashes)
                                     (when verbose (message "CRASH %s: %S" name err))
                                     nil))
                          (when root (delete-directory root t))))))
            (if (eq kind 'compile)
                (progn
                  (cl-incf compile-n)
                  (if (null errs) (cl-incf compile-ok)
                    (cl-incf (gethash (nth 2 (car errs)) false-errors 0))
                    (when verbose (message "FALSE %s: %s" name (nth 2 (car errs))))))
              (cl-incf reject-n)
              (if errs (cl-incf reject-ok)
                (dolist (e expected) (cl-incf (gethash e missed 0)))
                (when verbose (message "MISSED %s: %S" name expected)))
              (when (eq kind 'errors)
                (cl-incf errors-n)
                (when (and (= (length errs) (length expected))
                           (cl-every (lambda (got want) (string-match-p (regexp-quote want) (nth 2 got)))
                                     errs expected))
                  (cl-incf exact))
                (when (and verbose errs
                           (not (and (= (length errs) (length expected))
                                     (cl-every (lambda (got want) (string-match-p (regexp-quote want) (nth 2 got)))
                                               errs expected))))
                  (message "INEXACT %s: %S" name (mapcar (lambda (e) (nth 2 e)) errs)))))))))
    (let ((top (lambda (table n)
                 (let (l) (maphash (lambda (k v) (push (cons v k) l)) table)
                      (seq-take (sort l (lambda (a b) (> (car a) (car b)))) n)))))
      (list :accepted (cons compile-ok compile-n)
            :rejected (cons reject-ok reject-n)
            :exact (cons exact errors-n)
            :crashes crashes
            :false-errors (funcall top false-errors 15)
            :missed (funcall top missed 15)))))

(provide 'shanks-check)

;;; shanks-check.el ends here
